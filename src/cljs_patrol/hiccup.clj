(ns cljs-patrol.hiccup
  "Hiccup-shape helpers for rule groups analyzing literal Hiccup vectors.

  Every helper here is conservative — it returns nil / a sentinel when the
  form isn't a plain literal (dynamic tag, computed keys, spliced attrs,
  quoted vectors, etc.). Callers can then decide whether to silently skip
  or flag; this ns never makes that policy call."
  (:require
   [cljs-patrol.heads :as heads]
   [cljs-patrol.parser :as parser]
   [clojure.set :as set]
   [clojure.string :as str]
   [rewrite-clj.node :as n]
   [rewrite-clj.zip :as z])
  (:import
   (java.util
    IdentityHashMap
    Map)))

(def ^:private dynamic-attr-tags
  "Zipper tags that indicate the attrs slot is a non-literal form.
  Covers function calls, quoted / spliced forms, metadata-wrapped values, reader macros, etc."
  #{:list :fn :syntax-quote :unquote :unquote-splicing :reader-macro :meta})

(def ^:private unrendered-parent-tags
  "Parent tags whose children never reach the DOM.

  A quoting form turns its child vector into a data literal — Hiccup written as test
  data or in a macro body — and `#_` discards its child outright. Neither renders, so
  no rule should report what it finds inside one."
  #{:quote :syntax-quote :unquote :unquote-splicing :uneval})

(def ^:private style-decl-forms
  "Spade / garden macros whose body contains CSS declarations, not Hiccup.
  A vector like `[:button {:font-family …}]` inside these forms is a CSS
  selector + property map, not a Hiccup element."
  #{"defclass" "defattrs" "defglobal" "defkeyframes"})

(def html-tags
  "Element names a Hiccup tag keyword can name, plus the `:<>` fragment.

  Written out rather than inferred, because a keyword heading a vector is Hiccup only
  some of the time: `[:enum …]` is a Malli schema, `[:cart :items]` a re-frame db path,
  `[:checkout :submit]` an event vector. Only a name HTML actually has says element.

  `:map` is left out on purpose. The HTML `<map>` element is vanishingly rare in
  application code, while `[:map {:closed true} …]` is the everyday shape of a Malli
  schema, so reading one as Hiccup costs more than missing the other. `:search`, and the SVG
  `:filter`, `:image` and `:desc`, are left out for the same reason: each is an everyday db
  path or event id, as in `[:search :query]` or `[:filter :status]`."
  #{:<>
    ;; document and sections
    :html :head :body :header :footer :main :nav :aside :article :section :address :hgroup
    :h1 :h2 :h3 :h4 :h5 :h6 :div :span :p :hr :br :wbr :pre :blockquote
    ;; text
    :a :em :strong :b :i :u :s :small :mark :sub :sup :q :cite :abbr :dfn :time :data
    :code :kbd :samp :var :ruby :rt :rp :bdi :bdo :ins :del
    ;; lists
    :ul :ol :li :dl :dt :dd :menu
    ;; tables
    :table :thead :tbody :tfoot :tr :td :th :caption :colgroup :col
    ;; forms
    :form :input :textarea :select :option :optgroup :button :label :fieldset :legend
    :datalist :output :progress :meter
    ;; embedded content
    :img :picture :source :video :audio :track :canvas :svg :iframe :embed :object :param
    :figure :figcaption :area
    ;; interactive and metadata
    :details :summary :dialog :template :slot :noscript :script :style :link :title :base
    ;; svg
    :g :path :circle :ellipse :rect :line :polyline :polygon :defs :use :text :tspan
    :mask :pattern :clipPath :linearGradient :radialGradient :stop :marker :symbol :foreignObject
    :textPath :animate :animateMotion :animateTransform :feBlend :feColorMatrix :feComposite
    :feDropShadow :feFlood :feGaussianBlur :feMerge :feMergeNode :feOffset})

(def svg-tags
  "The SVG element names in [[html-tags]], `:svg` included. HTML-only attributes such as `inert` do nothing on them."
  #{:svg :g :path :circle :ellipse :rect :line :polyline :polygon :defs :use :text :tspan
    :mask :pattern :clipPath :linearGradient :radialGradient :stop :marker :symbol :foreignObject
    :textPath :animate :animateMotion :animateTransform :feBlend :feColorMatrix :feComposite
    :feDropShadow :feFlood :feGaussianBlur :feMerge :feMergeNode :feOffset})

(defn html-tag?
  "True when `tag` names an HTML/SVG element or the fragment."
  [tag]
  (contains? html-tags tag))

(defn parse-tag
  "Return the base HTML tag keyword from a Hiccup tag string.

  Handles plain (`:img`), class (`:img.hero`), id (`:img#logo`), and mixed
  (`:img.a.b#c`) forms. Bare `:.class` / `:#id` shorthand — where the tag is
  omitted — is treated as `:div`, matching Hiccup's runtime convention.
  Returns nil for non-keyword tokens, namespaced keywords, or `::` aliases."
  [raw-str]
  (when (and raw-str
             (str/starts-with? raw-str ":")
             (not (str/starts-with? raw-str "::"))
             (not (str/includes? raw-str "/")))
    (let [body (subs raw-str 1)
          dot (str/index-of body ".")
          hash (str/index-of body "#")
          end (cond
                (and dot hash) (min dot hash)
                dot dot
                hash hash)
          tag-name (if end (subs body 0 end) body)]
      (cond
        (seq tag-name) (keyword tag-name)
        (or dot hash) :div))))

(defn literal-map
  "Return `{kw → value-zloc}` for a literal map zloc.

  Returns nil if any key is a non-keyword (e.g. computed keys), letting
  callers distinguish 'no such key' from 'unclassifiable map'."
  [map-loc]
  (loop [key-loc (z/down map-loc)
         acc {}]
    (cond
      (nil? key-loc) acc

      (not (parser/kw-node? key-loc)) nil

      :else
      (let [value-loc (z/right key-loc)]
        (recur (some-> value-loc z/right)
               (assoc acc (z/sexpr key-loc) value-loc))))))

(def ^:private map-binding-heads
  "Binding forms whose `[name init]` pairs we read a literal map out of.
  All of them bind left to right and shadow what encloses them, so the nearest
  binding of a symbol is the one that reaches the usage."
  #{"let" "let*" "when-let" "if-let" "when-some" "if-some"})

(def ^:private then-branch-binding-heads
  "Binding forms whose binding reaches only one of their branches.
  In the else branch the symbol is whatever an enclosing scope says it is, so the
  search has to carry on past the form rather than answer from its binding."
  #{"if-let" "if-some"})

(def ^:private opaque-pair-binding-heads
  "Forms with ordered binding pairs whose values are unknown to the props reader."
  #{"loop" "loop*" "go-loop" "dotimes" "when-first" "with-let" "binding" "with-open" "with-local-vars"})

(def ^:private parameter-binding-heads
  "Forms whose parameter vectors bind symbols for the body that follows.
  A `deftype` / `defrecord` field vector binds for every method of the type, so it
  reaches a Hiccup vector the same way a parameter list does."
  #{"fn" "fn*" "defn" "defn-" "defmethod" "defmacro" "deftype" "defrecord"})

(def ^:private method-holder-heads
  "Forms whose bodies are `(name [params] …)` method implementations.
  A method's parameter vector binds for its body exactly as a `fn`'s does, and
  `this` plus the arguments routinely carry the same names as a surrounding `let`."
  #{"reify" "specify" "specify!" "deftype" "defrecord" "definterface"
    "extend-type" "extend-protocol" "proxy"})

(def ^:private symbol-binding-heads
  "Forms binding one symbol written a fixed number of children after the head.
  `(catch js/Error error …)`, `(as-> expr name …)` and `(this-as me …)` each bind a
  name no binding vector holds, and each shadows the body that follows."
  {"catch" 1
   "as->" 1
   "this-as" 0})

(def ^:private parameter-list-offsets
  "Children to skip after the head before a parameter vector can appear.
  Only `defmethod` can put a vector — its dispatch value — before the parameters."
  {"defmethod" 2})

(defn unqualified-symbol-name
  "Return the name of a bare symbol token, or nil for anything else.
  A qualified symbol names something another namespace binds, which no local
  binding form can shadow, so `ui/props` must not answer to a local `props`."
  [loc]
  (let [symbol-name (parser/sym-name loc)]
    (when (and symbol-name (= symbol-name (parser/raw loc)))
      symbol-name)))

(defn same-node? [a b]
  (boolean (and a b (identical? (z/node a) (z/node b)))))

(defn- same-site? [a b]
  (and a b (same-node? (heads/site a) (heads/site b))))

(defn- skip-right [loc n]
  (->> n
       range
       (reduce (fn [current _] (some-> current z/right)) loc)))

(defn- parameter-vectors
  "Return the vectors binding parameters in a fn-like form, one per arity, read by [[heads/arities]]."
  [list-loc]
  (let [head (z/down list-loc)
        start (skip-right (some-> head z/right)
                          (get parameter-list-offsets (some-> head parser/sym-name) 0))]
    (->> start
         heads/arities
         (keep :params))))

(defn- cljs-binding-splice [loc]
  (when (= "?@" (parser/reader-conditional-kind loc))
    (parser/reader-conditional-branch loc #{":cljs"})))

(defn- cljs-binding-names [loc]
  (heads/binding-names (z/node loc) #(map z/node (parser/cljs-child-locs (z/of-node* %)))))

(defn- binding-pairs [bindings]
  (partition-all 2 (parser/cljs-child-locs bindings)))

(defn- before-binding? [cut [form init]]
  (not (or (same-site? form cut) (same-site? init cut))))

(defn- bound-init
  "Return the init a let-style binding vector binds symbol-name to.

  `::shadowed` when a destructuring form binds it instead, nil when it is not bound
  here. Pairs from `cut` — the binding the usage itself sits in — on are not in scope
  yet, and the last binding left of it wins."
  [bindings-loc symbol-name cut]
  (->> bindings-loc
       binding-pairs
       (take-while (partial before-binding? cut))
       (reduce (fn [found [form init]]
                 (cond
                   (= symbol-name (unqualified-symbol-name (heads/unwrap-meta form))) init
                   (contains? (cljs-binding-names form) symbol-name) ::shadowed
                   :else found))
               nil)))

(defn- enclosing-child [loc parent]
  (loop [child loc]
    (when child
      (if (same-node? parent (z/up child))
        child
        (recur (z/up child))))))

(defn- binding-cut [bindings usage]
  (when-let [child (enclosing-child usage bindings)]
    (if-let [branch (cljs-binding-splice child)]
      (recur branch usage)
      child)))

(defn- comprehension-init [bindings symbol-name cut usage]
  (let [[clauses [[modifier init]]] (split-with (partial before-binding? cut) (binding-pairs bindings))]
    (or (when (and (same-node? init cut) (= ":let" (parser/raw modifier)))
          (let [bindings (heads/unwrap-meta init)]
            (bound-init bindings symbol-name (binding-cut bindings usage))))
        (reduce (fn [found [form value]]
                  (case (parser/raw form)
                    ":let" (or (bound-init (heads/unwrap-meta value) symbol-name nil) found)
                    (":when" ":while") found
                    (if (contains? (cljs-binding-names form) symbol-name)
                      ::shadowed
                      found)))
                nil
                clauses))))

(defn- fn-like-head?
  "True for a head that plausibly defines a function, and so binds a parameter list.

  Only the name can say so: `[props on-select]` and the Reagent `[photo-props alt]`
  in `(if wide? [wide-photo props] [:img props])` are the same vector of symbols, so
  reading contents alone would take an `if` arm for a parameter list and abandon a
  name it could have resolved. A macro naming itself neither `def…` nor `…fn…` —
  `(component [props] …)` — is left unread rather than read wrongly: a var then
  answers for a parameter only when one of that exact name is defined in the file."
  [head-name]
  (and head-name
       (or (str/starts-with? head-name "def")
           (str/includes? head-name "fn"))))

(defn- parameter-list?
  "True when a vector reads as a parameter list rather than as data.

  Parameters are binding forms — a symbol, a destructuring map or vector, `&` — and
  never a keyword, a string or a number, so the Hiccup value of `(def thumbnail
  [:img props])` is not one. Metadata rides along on a parameter (`^js props`) and a
  discarded one is not there at all, so neither disqualifies the list."
  [vector-loc]
  (loop [element (z/down vector-loc)]
    (let [value (some-> element heads/unwrap-meta)]
      (cond
        (nil? element) true
        (= :uneval (z/tag element)) (recur (z/right element))
        (contains? #{:map :vector} (z/tag value)) (recur (z/right element))
        (some? (unqualified-symbol-name value)) (recur (z/right element))
        :else false))))

(defn- unknown-form-parameters
  "Return the parameter lists a fn-like form binds for the body holding `child`.

  A form that defines a function is the dangerous case: reading it as binding nothing
  lets a var of the same name answer for what is really a parameter. Its vectors count
  except the one the usage itself sits in, which is the form's body, and except those
  holding something no parameter list holds, which are data it was handed."
  [list-loc child]
  (->> (parameter-vectors list-loc)
       (remove #(same-node? % child))
       (filter parameter-list?)))

(defn- letfn-spec-holder? [holder]
  (when (= :vector (some-> holder z/tag))
    (let [site (heads/site holder)]
      (if (= "?@" (parser/reader-conditional-kind site))
        (recur (z/up site))
        (= "letfn" (some-> site z/up z/down parser/sym-name))))))

(defn- method-form?
  "True when list-loc is a `(name [params] …)` method inside a form that holds methods.
  Its head is the method name rather than anything we can recognize on its own, so
  the enclosing form is what identifies it."
  [list-loc]
  (let [holder (z/up list-loc)]
    (and (some? (some-> list-loc z/down parser/sym-name))
         (or (and (= :list (some-> holder z/tag))
                  (contains? method-holder-heads (some-> holder z/down parser/sym-name)))
             (letfn-spec-holder? holder)))))

(defn- in-scope-branch?
  "True when child is a branch the binding of a binding form reaches.
  Only `if-let` and `if-some` leave one out: their else branch runs with the symbol
  unbound, so a binding there is not the one the usage sees."
  [head-name child binding-site then-branch]
  (or (not (contains? then-branch-binding-heads head-name))
      (same-node? child binding-site)
      (same-node? child then-branch)))

(defn- threaded-as-step? [loc]
  (let [site (heads/site loc)
        parent (z/up site)
        [head _ & steps] (parser/written-child-locs parent)]
    (and (contains? #{"->" "some->"} (some-> head parser/sym-name))
         (some #(same-node? site %) steps))))

(defn- ordered-binding-names [loc]
  (let [loc (heads/unwrap-meta loc)
        children (parser/cljs-child-locs loc)]
    (case (z/tag loc)
      :map (->> children
                (partition 2)
                (mapcat (fn [[key value]]
                          (let [kw (when (parser/kw-node? key) (z/sexpr key))]
                            (cond
                              (= :or kw) nil
                              (= :as kw) (ordered-binding-names value)
                              (and kw (contains? #{"keys" "syms" "strs"} (name kw)))
                              (map #(name (z/sexpr %)) (parser/cljs-child-locs value))
                              :else (ordered-binding-names key))))))
      :vector (mapcat ordered-binding-names children)
      (when-let [name (unqualified-symbol-name loc)] [name]))))

(defn- default-binds? [form usage symbol-name]
  (when (= :map (some-> form heads/unwrap-meta z/tag))
    (let [form (heads/unwrap-meta form)
          defaults (some (fn [[key value]] (when (= ":or" (parser/raw key)) value))
                         (binding-pairs form))
          default-name (some (fn [[key value]]
                               (when (or (same-node? usage value) (enclosing-child usage value))
                                 (unqualified-symbol-name key)))
                             (when defaults (binding-pairs defaults)))]
      (and default-name
           (some #{symbol-name} (->> form
                                     ordered-binding-names
                                     (take-while #(not= default-name %))))))))

(defn- parameters-bind? [params usage symbol-name]
  (let [cut (binding-cut params usage)]
    (or (default-binds? cut usage symbol-name)
        (some #(contains? (cljs-binding-names %) symbol-name) (->> params
                                                                   parser/cljs-child-locs
                                                                   (take-while #(not (same-site? % cut))))))))

(defn- binder-lookup
  "Look up symbol-name in the bindings one enclosing form makes.
  `child` is the form's own child the usage descends from. A usage inside the binding
  vector sees only bindings to its left."
  [list-loc child usage symbol-name ns-info]
  (let [[head & args] (parser/written-child-locs list-loc)
        head-name (some-> head parser/sym-name)
        [binding-site then-branch] args
        bindings (heads/unwrap-meta binding-site)
        binding-vector? (= :vector (some-> bindings z/tag))
        cut (when (and binding-vector? (same-node? child binding-site))
              (binding-cut bindings usage))]
    (cond
      (and binding-vector?
           (or (contains? map-binding-heads head-name)
               (and ns-info (heads/resolve-head list-loc ns-info #{'reagent.core/with-let}))))
      (when (in-scope-branch? head-name child binding-site then-branch)
        (if (default-binds? cut usage symbol-name)
          ::shadowed
          (bound-init bindings symbol-name cut)))

      (and binding-vector? (contains? #{"for" "doseq"} head-name))
      (comprehension-init bindings symbol-name cut usage)

      (and binding-vector? (contains? opaque-pair-binding-heads head-name))
      (when (bound-init bindings symbol-name cut) ::shadowed)

      (and binding-vector? (= "with-redefs" head-name))
      (when (and (not (same-node? child binding-site)) (bound-init bindings symbol-name nil))
        ::shadowed)

      (and binding-vector? (= "letfn" head-name))
      (when (some #(= symbol-name (some->> % heads/unwrap-meta parser/written-child-locs
                                           first heads/unwrap-meta unqualified-symbol-name))
                  (parser/cljs-child-locs bindings))
        ::shadowed)

      (contains? symbol-binding-heads head-name)
      (let [offset (if (and (= "as->" head-name) (threaded-as-step? list-loc))
                     0
                     (get symbol-binding-heads head-name))
            [bound & body] (drop offset args)]
        (when (and (= symbol-name (unqualified-symbol-name bound))
                   (some #(same-node? child %) body))
          ::shadowed))

      (or (contains? parameter-binding-heads head-name) (method-form? list-loc))
      (when (or (and (contains? #{"fn" "fn*"} head-name)
                     (= symbol-name (unqualified-symbol-name bindings)))
                (some (fn [params]
                        (let [owner (z/up (heads/site params))]
                          (and (or (same-node? owner list-loc) (same-node? owner child))
                               (parameters-bind? params usage symbol-name))))
                      (parameter-vectors list-loc)))
        ::shadowed)

      (fn-like-head? head-name)
      (when (some #(parameters-bind? % usage symbol-name) (unknown-form-parameters list-loc child))
        ::shadowed))))

(defn lexically-bound-value
  "Return the zloc an enclosing binding form binds symbol-name to.

  `::shadowed` when a form binds the name to something we cannot read, nil when no
  enclosing form binds it at all — callers need the difference, since only the second
  leaves a var of the same name free to answer. Innermost first. A fn is followed
  through, since a closure really does see the binding around it; what stops the
  search is a form that binds the name itself. Given ns-info, also read the initializers
  of Reagent's resolved `with-let`, whose bindings persist across renders. A binding
  rejected by `accept-binding?` still shadows outer bindings."
  ([loc symbol-name]
   (lexically-bound-value loc symbol-name nil))
  ([loc symbol-name ns-info]
   (lexically-bound-value loc symbol-name ns-info (constantly true)))
  ([loc symbol-name ns-info accept-binding?]
   (loop [child loc
          parent (z/up loc)]
     (when (some? parent)
       (let [found (when (= :list (z/tag parent))
                     (binder-lookup parent child loc symbol-name ns-info))]
         (if (some? found)
           (if (or (= ::shadowed found) (accept-binding? parent)) found ::shadowed)
           (recur parent (z/up parent))))))))

(def ^:private top-level-def-heads #{"def" "defonce"})

(defn- defined-name
  "Find the symbol name in the name slot of a `def` form, or nil.

  Metadata stacks, as in `(def ^:private ^:const x …)`. Every metadata layer is peeled off the name."
  [name-loc]
  (case (some-> name-loc z/tag)
    :meta (recur (some-> name-loc z/down z/rightmost))
    :token (when (symbol? (z/sexpr name-loc))
             (parser/raw name-loc))
    nil))

(defn- def-binding
  "Find the name and the value a `def` form binds, as `[name value-loc]`, or nil.

  `#_` forms are dropped before the slots are read, so the value is the last written form. A `def` with no
  symbol in its name slot or no value binds nothing."
  [def-loc]
  (let [[_ name-loc & more] (parser/written-child-locs def-loc)
        defined (defined-name name-loc)
        value (last more)]
    (when (and defined value)
      [defined value])))

(defn- top-level-def?
  "True when loc is a `def` or `defonce` list that is a top-level form of the tree."
  [loc]
  (let [parent (z/up loc)]
    (and (or (nil? parent) (= :forms (z/tag parent)))
         (= :list (z/tag loc))
         (contains? top-level-def-heads (some-> loc z/down parser/raw)))))

(defn file-root
  "Return the root of the tree loc sits in."
  [loc]
  (loop [current loc]
    (if-let [parent (z/up current)]
      (recur parent)
      current)))

(defn- first-top-level-form [root]
  (if (= :forms (z/tag root))
    (z/down root)
    (z/leftmost root)))

(defn- file-ns-info [loc]
  @@(parser/file-state ::file-ns-info
                       (delay (or (-> loc file-root first-top-level-form parser/find-ns-info) {}))))

(def ^:private component-def-heads
  "Forms defining a component that renders the last form of its body."
  #{'cljs.core/defn 'cljs.core/defn- 'reagent.core/defc 'rum.core/defc})

(defn- definition-name
  "Return the name a top-level form defines, or nil.
  A `def` binding a value counts, and so does a function [[local-component]] reads; a
  look-alike such as `mx/defn` defines nothing here."
  [form ns-info]
  (cond
    (top-level-def? form) (first (def-binding form))

    (and (= :list (z/tag form))
         (heads/resolve-head form ns-info component-def-heads))
    (some-> (parser/declared-name-loc form) parser/sym-name)))

(defn- scan-top-level-definitions
  "Return `{name → form-loc}` holding the last top-level definition of every name in the file.
  The last definition of a name wins, the way it does at load time: a re-`def` rebinds the
  var, and a function body called afterwards sees the value that rebinding left."
  [first-form]
  (let [ns-info (file-ns-info first-form)]
    (loop [form first-form
           definitions {}]
      (if (nil? form)
        definitions
        (recur (z/right form)
               (if-let [defined (definition-name form ns-info)]
                 (assoc definitions defined form)
                 definitions))))))

(defn- definition-index
  "Find the top-level definitions of each tree of the file being read, kept in [[parser/file-state]] for that file alone.

  A file's vectors ask about its vars over and over, so this turns a scan per question
  into a scan per file: the difference between linear and quadratic on a namespace with
  a thousand `def`s. Keyed by identity of the tree's root node, so a tree rewritten from
  the file, such as one with interop calls unwrapped, gets definitions of its own."
  ^IdentityHashMap []
  @(parser/file-state ::definition-index (IdentityHashMap.)))

(defn- top-level-definitions [loc]
  (let [root (file-root loc)
        root-node (z/node root)
        index (definition-index)]
    (or (.get index root-node)
        (let [scanned (scan-top-level-definitions (first-top-level-form root))]
          (.put index root-node scanned)
          scanned))))

(defn- top-level-def-value
  "Return the value a `def` in the same file binds symbol-name to, or nil.

  A file is where a var is visible, so a `def` answers wherever no local binding
  does. Nothing is read across a namespace: a symbol another file defines stays
  unknown, as it was before anything was looked up at all."
  [loc symbol-name]
  (let [form (get (top-level-definitions loc) symbol-name)]
    (when (and form (top-level-def? form))
      (second (def-binding form)))))

(defn resolved-value
  "Return what a bare symbol names, or nil when nothing here answers for it.
  A local binding answers first, and a same-file `def` only when none does — a local
  that binds the name to something unreadable answers by stopping the search, so a
  shadowed symbol never falls through to a var that happens to share its name."
  [loc]
  (when-let [symbol-name (unqualified-symbol-name loc)]
    (let [local (lexically-bound-value loc symbol-name)]
      (cond
        (= ::shadowed local) nil
        (some? local) local
        :else (top-level-def-value loc symbol-name)))))

(defn- resolved-map
  "Return the map literal a bare symbol names, or nil."
  [loc]
  (let [value (resolved-value loc)]
    (when (= :map (some-> value z/tag))
      value)))

(def ^:private attrs-slot-kinds
  "Classifications whose second child holds attrs rather than body content."
  #{:map :dynamic-map})

(def ^:private attr-construction-heads
  "Calls that build a map from a base plus literal keys we can still read."
  #{'cljs.core/assoc 'cljs.core/merge 'cljs.core/assoc-in})

(declare construction-attrs)

(def ^:private opaque-contribution
  {:attrs {}
   :complete? false
   :final #{}})

(defn- contributed
  "Return `{:attrs {kw → value-loc} :complete? bool :final #{kw}}` for one argument of such a call.
  `:complete?` says the argument's whole key set is known, not merely a floor of it. `:final` holds the keys whose
  value no unread part written after them can replace."
  [loc]
  (let [literal (fn [map-loc]
                  (let [attrs (literal-map map-loc)]
                    {:attrs (or attrs {})
                     :complete? (some? attrs)
                     :final (set (keys attrs))}))]
    (cond
      (nil? loc) {:attrs {}
                  :complete? true
                  :final #{}}
      (= :map (z/tag loc)) (literal loc)
      (= :list (z/tag loc)) (or (construction-attrs loc) opaque-contribution)
      (= :token (z/tag loc)) (if-let [resolved (resolved-map loc)]
                               (literal resolved)
                               opaque-contribution)
      :else opaque-contribution)))

(defn- splice-form?
  "True when loc is a `#?@` splice, which writes any number of forms where the source shows one."
  [loc]
  (and (= :reader-macro (z/tag loc))
       (= "?@" (some-> loc z/down parser/raw))))

(defn construction-attrs
  "Return `{:attrs {kw → value-loc} :complete? bool :final #{kw}}` for a map-building call.

  Handles `(assoc base :k v …)`, `(merge base {:k v} …)` and `(assoc-in base [:k] v)`,
  nesting through each other and through a symbol naming a map literal. Returns nil
  when the call does not resolve to one of those core functions.

  `:complete?` is the whole point of the distinction: with an opaque base or a
  computed key the attrs are a floor, enough to answer that a key is present and
  never that one is absent. With every part readable the call states the whole map,
  and reads the same as one written out.

  `:final` holds the keys whose written value is the value of the built map: no part that cannot be read comes after
  them. `(assoc base :k v)` makes `:k` final, `(merge {:k v} base)` does not."
  [list-loc]
  (when (= :list (z/tag list-loc))
    (when-let [head (heads/resolve-head list-loc (file-ns-info list-loc) attr-construction-heads
                                        #(some? (lexically-bound-value list-loc %)))]
      (let [args (rest (parser/written-child-locs list-loc))]
        (case (name head)
          "merge"
          (reduce (fn [acc arg]
                    (let [{:keys [attrs complete? final]} (contributed arg)]
                      {:attrs (merge (:attrs acc) attrs)
                       :complete? (and (:complete? acc) complete?)
                       :final (if complete?
                                (into (:final acc) final)
                                final)}))
                  {:attrs {}
                   :complete? true
                   :final #{}}
                  args)

          "assoc"
          (->> args
               rest
               (partition-all 2)
               (reduce (fn [acc [key-loc value-loc]]
                         (cond
                           (or (nil? value-loc) (splice-form? value-loc))
                           (reduced (assoc acc
                                           :complete? false
                                           :final #{}))

                           (parser/kw-node? key-loc)
                           (update (assoc-in acc [:attrs (z/sexpr key-loc)] value-loc) :final conj (z/sexpr key-loc))

                           :else
                           (assoc acc
                                  :complete? false
                                  :final #{})))
                       (contributed (first args))))

          "assoc-in"
          (let [[base path-loc value-loc] args
                path-keys (when (= :vector (some-> path-loc z/tag))
                            (vec (parser/written-child-locs path-loc)))
                outer-key (first path-keys)
                readable-key? (and outer-key (parser/kw-node? outer-key))]
            (cond-> (contributed base)
              ;; Only a one-key path states a value. A deeper one leaves the outer
              ;; key holding a map that was not read, and an entry whose value is
              ;; not the value is worse than no entry: rules read those values.
              (and readable-key? (not (next path-keys)))
              (-> (assoc-in [:attrs (z/sexpr outer-key)] value-loc)
                  (update :final conj (z/sexpr outer-key)))

              (or (not readable-key?) (next path-keys))
              (assoc :complete? false)

              (and readable-key? (next path-keys))
              (update :final disj (z/sexpr outer-key))

              (not readable-key?)
              (assoc :final #{}))))))))

(defn attrs-info
  "Classify the second child of a Hiccup vector.

  Returns one of:
    {:kind :absent}                       ; [:img] with no children
    {:kind :map :attrs {kw → value-loc}}  ; literal map — attrs returned
    {:kind :map :attrs nil}               ; literal map with non-kw keys
    {:kind :non-map}                      ; e.g. [:img \"child\"] — no attrs slot
    {:kind :dynamic-map :attrs {kw → …}   ; (assoc base :k v) — the keys still readable
     :final-attrs {kw → …}}               ; the keys no unread part can replace
    {:kind :dynamic}                      ; non-literal (e.g. (build-attrs))

  Every classification that carries attrs also carries `:slot`, the child holding
  them, so a caller splitting attrs from body children asks once and gets both
  answers from the same reading.

  `:dynamic-map` carries a partial view, so it answers only that a key is present. Its
  `:final-attrs` also answer what a key's value is: `(assoc base :tab-index 1)` sets it,
  while `(merge {:tab-index 1} base)` lets the base replace it.
  Rules asserting something is missing need `:map` — which a built map earns too, once
  every part of the call is readable: `(assoc {:class \"c\"} :on-click f)` states its
  whole key set, while `(assoc opaque :on-click f)` states a floor of it.

  A symbol in the slot is looked up in the binding forms enclosing it and in the
  file's own `def`s, and classifies as what it names: a map literal reads as that
  literal, and a map-building call as the call would where it stands. Naming a form
  costs nothing either way. Every other symbol stays `:non-map`."
  [vec-loc]
  (let [second-child (second (parser/written-child-locs vec-loc))
        with-slot (fn [info]
                    (cond-> info
                      (contains? attrs-slot-kinds (:kind info)) (assoc :slot second-child)))
        built (fn [construction]
                (let [{:keys [attrs complete? final]} construction]
                  (cond
                    complete? {:kind :map
                               :attrs attrs}
                    (seq attrs) {:kind :dynamic-map
                                 :attrs attrs
                                 :final-attrs (select-keys attrs final)}
                    :else {:kind :dynamic})))]
    (with-slot
      (cond
        (nil? second-child) {:kind :absent}
        (= :map (z/tag second-child)) {:kind :map
                                       :attrs (literal-map second-child)}
        (contains? dynamic-attr-tags (z/tag second-child))
        (if-let [construction (construction-attrs second-child)]
          (built construction)
          {:kind :dynamic})

        :else
        (let [value (resolved-value second-child)]
          (case (some-> value z/tag)
            :map {:kind :map
                  :attrs (literal-map value)}

            ;; A call we cannot read at all stays `:non-map`, the way an unresolved
            ;; symbol does. A construction we can read answers as it would in the slot.
            :list (if-let [construction (construction-attrs value)]
                    (built construction)
                    {:kind :non-map})

            {:kind :non-map}))))))

(defn attrs-slot
  "Return the zloc occupying the element's attrs slot, or nil when nothing does.

  Whatever [[attrs-info]] read attrs out of occupies the slot, so the body begins
  after it — a symbol naming a map and a call building one included. A slot nothing
  could be read from is left where it was: callers have always treated it as body
  content, and narrowing that is a separate question from reading attrs."
  [vec-loc]
  (:slot (attrs-info vec-loc)))

(defn unrendered-form?
  "True when loc is itself a quoting or discarding node."
  [loc]
  (contains? unrendered-parent-tags (some-> loc z/tag)))

(def ^:private tail-result-heads
  "Forms whose value is the value of the last form written inside them."
  #{'cljs.core/binding 'cljs.core/do 'cljs.core/let 'cljs.core/let* 'cljs.core/letfn 'cljs.core/when
    'cljs.core/when-first 'cljs.core/when-let 'cljs.core/when-not 'cljs.core/when-some 'cljs.core/with-redefs
    'reagent.core/with-let})

(def ^:private branch-result-heads
  "Forms whose value is the value of one of two branches, written after a test or bindings."
  #{'cljs.core/if 'cljs.core/if-let 'cljs.core/if-not 'cljs.core/if-some})

(def ^:private result-heads
  "Every form [[result-locs]] reads."
  (into tail-result-heads (conj branch-result-heads 'cljs.core/case 'cljs.core/cond 'cljs.core/or 'cljs.core/and)))

(def ^:private result-head-by-name
  "Every form [[result-locs]] reads, by its bare name."
  (into {} (map (juxt name identity)) result-heads))

(defn- result-branches [loc head-of children-of]
  (let [head (when (= :list (z/tag loc)) (head-of loc))
        args (when head (rest (children-of loc)))]
    (cond
      (contains? tail-result-heads head) (take-last 1 args)
      (contains? branch-result-heads head) (take 2 (rest args))
      (contains? #{'cljs.core/or 'cljs.core/and} head) args
      (= 'cljs.core/cond head) (take-nth 2 (rest args))
      (= 'cljs.core/case head) (let [clauses (rest args)]
                                 (concat (take-nth 2 (rest clauses))
                                         (when (odd? (count clauses)) (take-last 1 clauses)))))))

(defn- result-locs* [loc head-of]
  (if-let [branches (seq (result-branches loc head-of parser/written-child-locs))]
    (mapcat #(result-locs* % head-of) branches)
    [loc]))

(defn result-locs
  "Return the locs whose value can become the value of `loc`.

  A form written in one of these positions is one the expression yields; one written
  anywhere else — an argument, a map value, the target of a `with-meta` — is not, and
  reading it as a result answers about the wrong form. A form this does not recognize
  answers for itself, which is right for a call, a literal, or a symbol. A `#_` form is
  no argument, so it shifts no `cond` or `case` clause.

  Given `ns-info`, a head counts only when it resolves to core's form or Reagent's
  `with-let`, so a look-alike such as `x/when` answers for itself: the arity for a rule
  that flags what it reads. Without it, a head counts by its bare name: the arity for a
  guard, which gives up a finding when anything might yield what it looks for."
  ([loc]
   (result-locs* loc #(get result-head-by-name (some-> % z/down parser/sym-name))))
  ([loc ns-info]
   (result-locs* loc #(heads/resolve-head % ns-info result-heads))))

(defn local-function
  "Return the same-file function named at `head`, with its parameter and body locs, or nil.
  A binding around the name shadows the file's definition, and the last definition wins."
  [head]
  (let [head-name (unqualified-symbol-name head)
        def-loc (when (and head-name (not (heads/locally-bound? head head-name)))
                  (get (top-level-definitions head) head-name))]
    (when (and def-loc (not (top-level-def? def-loc)))
      {:name head-name
       :def-loc def-loc
       :arities (heads/arities (some-> def-loc z/down z/right))})))

(defn local-component
  "Return `{:name … :def-loc … :arities […]}` for a Hiccup vector headed by a component its own file defines, or nil.

  The head must be a bare symbol that no binding around the vector shadows, whose last
  top-level definition in the file is a `defn`, `defn-` or `defc`. Each arity is
  `{:params … :results […]}`, the results being the locs it can return, read through
  [[result-locs]]. Nothing is read across a namespace: a component another file defines
  stays unknown."
  [vec-loc ns-info]
  (when-let [function (local-function (z/down vec-loc))]
    (update function :arities
            (partial map (fn [{:keys [params body]}]
                           {:params params
                            :results (some-> (->> body
                                                  (remove #(= :uneval (z/tag %)))
                                                  last)
                                             (result-locs ns-info))})))))

(defn- yields-hiccup?
  "True when the expression can yield a Hiccup vector rather than a value.
  Only the positions whose value becomes the expression's own are read: a vector held as
  an argument or a map value is data the call is given, not markup the call renders."
  [loc]
  (boolean (some #(and (= :vector (z/tag %))
                       (= :token (some-> % z/down z/tag)))
                 (result-locs loc))))

(defn binding-or-parameter-vector?
  "True when loc is a binding or parameter vector, which the file walk also visits as a vector."
  [loc]
  (let [site (heads/site loc)
        parent (z/up site)
        head (heads/parent-head loc)]
    (or (and (contains? #{"let" "let*" "loop" "loop*" "when-let" "if-let" "when-some" "if-some"
                          "when-first" "binding" "with-open" "with-redefs" "with-let" "with-local-vars"
                          "doseq" "for" "dotimes" "go-loop" "letfn" "letfn*"} head)
             (identical? (z/node site) (some-> parent parser/written-child-locs second z/node)))
        (and (= ":let" (some-> site z/left parser/raw))
             (= :vector (some-> parent z/tag))
             (binding-or-parameter-vector? parent))
        (some (fn [function]
                (let [function-head (some-> function z/down parser/sym-name)]
                  (when (or (contains? #{"fn" "fn*" "defn" "defn-" "defmacro" "defmethod" "defc"} function-head)
                            (and function (heads/method-definition? function))
                            (contains? #{"letfn" "letfn*"} (some-> function z/up heads/parent-head)))
                    (some #(identical? (z/node loc) (z/node (:params %)))
                          (heads/arities (cond-> (some-> function z/down z/right)
                                           (= "defmethod" function-head) z/right
                                           (= "defmethod" function-head) z/right))))))
              [parent (some-> parent z/up)]))))

(defn props-slot
  "Return the child occupying the element's props slot, readable or not.

  Markup handed to an element as a prop is rendered wherever that element puts it, not
  where the prop is written, so a rule asking what an element renders must skip the whole
  slot — which [[attrs-slot]] cannot answer for, since it reports only a slot attrs can be
  read out of.

  A call in the slot is the hard case, and [[result-locs]] separates them: `(when open?
  [:a …])` yields that vector, so it is a body child, while `(build {:tooltip [:a …]})`
  yields whatever the call returns and merely holds a vector as a map value. Reagent draws
  the same line at runtime — a second child that is not a map is a child. Only a call is
  weighed this way; a quoted or metadata-wrapped second child is far more often the first
  body child than it is props."
  [vec-loc]
  (let [{:keys [kind slot]} (attrs-info vec-loc)
        second-child (second (parser/written-child-locs vec-loc))]
    (or slot
        (when (and (= :dynamic kind)
                   (= :list (some-> second-child z/tag))
                   (not (yields-hiccup? second-child)))
          second-child))))

(defn- form-kind
  "Return what loc's own form keeps from rendering: `:unrendered`, `:style-decl`, `:ns`, or nil."
  [loc]
  (cond
    (unrendered-form? loc) :unrendered
    (= :list (z/tag loc)) (let [head (some-> loc z/down parser/sym-name)]
                            (cond
                              (contains? style-decl-forms head) :style-decl
                              (= "ns" head) :ns))))

(defn- file-memo-table
  "Find the table by node that `file-memo`, the memo of the file being analyzed, keeps under `k`, or nil outside a file."
  ^Map [^Map file-memo k]
  (when file-memo
    (or (.get file-memo k)
        (let [table (IdentityHashMap.)]
          (.put file-memo k table)
          table))))

(declare clear-data?)

(defn- data-def-value-node
  "Find the node of the value of def-loc when def-loc is a top-level `def` whose value is a vector that is clearly data.

  A value with metadata of its own is not clearly data. With `memo`, the table of the file being analyzed, each
  top-level `def` is tested once, however many of the forms in it ask. Any other form is no `def` and needs no entry."
  [^Map memo def-loc]
  (when (top-level-def? def-loc)
    (let [node (z/node def-loc)]
      (if (and memo (.containsKey memo node))
        (.get memo node)
        (let [[_ value] (def-binding def-loc)
              value-node (when (and (= :vector (some-> value z/tag))
                                    (clear-data? value))
                           (z/node value))]
          (when memo (.put memo node value-node))
          value-node)))))

(defn- data-def-value?
  "True when loc is the value of a top-level `def` whose value is clearly data."
  [memo loc]
  (identical? (z/node loc) (some->> (z/up loc) (data-def-value-node memo))))

(defn- as-element-symbol-node? [node]
  (let [value (:value node)]
    (and (symbol? value) (= "as-element" (name value)))))

(defn- written-inner? [node]
  (and (n/inner? node) (not= :uneval (n/tag node))))

(defn- data-def-cut?
  "True when loc is a `#(…)` or a form that holds a symbol named `as-element` anywhere inside it, outside `#_`.

  The name is not resolved, as a `.cljc` file can require Reagent inside a reader conditional. A `fn` or
  `fn*` needs no check: its parameter vector is never clearly data, so no data `def` holds one."
  [loc]
  (or (= :fn (z/tag loc))
      (boolean (some as-element-symbol-node? (tree-seq written-inner? n/children (z/node loc))))))

(defn- children-kinds
  "Return the kinds of form that enclose the children of loc, given the kinds that enclose loc."
  [data-defs kinds loc]
  (let [own-kind (form-kind loc)
        kinds (cond-> kinds
                (data-def-value? data-defs loc) (conj :data-def)
                own-kind (conj own-kind))]
    (cond-> kinds
      (and (contains? kinds :data-def) (data-def-cut? loc)) (disj :data-def))))

(defn enclosing-forms
  "Return the set of the kinds of form that enclose loc at any depth: `:unrendered`, `:style-decl`, `:ns`, `:data-def`.

  `:data-def` marks the value of a top-level `def` whose value is a vector that [[clear-data?]] accepts, the value
  itself and every form in it, except the forms under a `#(…)` or a form that holds a symbol named `as-element`
  outside `#_`. One walk up to the root answers all four. While [[parser/analyze-file]] reads a file, every ancestor the walk passes
  keeps its answer, so the next vector in the same form stops at the first ancestor already asked about."
  [loc]
  (let [file-memo parser/*file-memo*
        memo (file-memo-table file-memo ::enclosing-forms)
        data-defs (file-memo-table file-memo ::data-defs)]
    (loop [below ()
           current (some-> loc z/up)]
      (if-let [known (cond
                       (nil? current) #{}
                       memo (.get memo (z/node current)))]
        (cond-> (reduce (fn [kinds ancestor]
                          (let [kinds (children-kinds data-defs kinds ancestor)]
                            (when memo (.put memo (z/node ancestor) kinds))
                            kinds))
                        known
                        below)
          (data-def-value? data-defs loc) (conj :data-def))
        (recur (cons current below) (z/up current))))))

(defn inside-non-hiccup-form?
  "True when a quoting, discarding, style-declaration or `ns` form encloses loc, or loc is in the value of a data `def`."
  [loc]
  (boolean (seq (enclosing-forms loc))))

(def ^:private re-frame-calls
  "Calls whose vector arguments are event or subscription vectors."
  #{'re-frame.core/dispatch 're-frame.core/dispatch-sync 're-frame.core/dispatch-n
    're-frame.core/subscribe 're-frame.core/sub 're-frame.core/reg-event-db 're-frame.core/reg-event-fx
    're-frame.core/reg-event-ctx 're-frame.core/reg-sub 're-frame.core/reg-sub-raw})

(def ^:private event-effect-keys
  "Effect keys whose value is an event vector, or a vector of them."
  #{":dispatch" ":dispatch-sync" ":dispatch-later" ":dispatch-n"})

(defn- re-frame-call? [loc ns-info]
  (let [active-ns @@(parser/file-state ::cljs-ns-info
                                       (delay (-> loc file-root first-top-level-form parser/cljs-ns-info)))]
    (when (heads/resolve-head loc (or active-ns ns-info) re-frame-calls)
      (let [bare-name (some-> loc z/down unqualified-symbol-name)]
        (not (and bare-name (lexically-bound-value loc bare-name)))))))

(defn- cljs-parent
  "Find the parent a form sits in after the reader expands splices."
  [loc]
  (when-let [parent (z/up loc)]
    (let [site (heads/site parent)]
      (if (= "?@" (parser/reader-conditional-kind site))
        (recur site)
        parent))))

(defn- result-context [loc ns-info]
  (let [site (heads/site loc)
        node (z/node site)
        memo (file-memo-table parser/*file-memo* ::result-context)]
    (or (when memo (.get memo node))
        (let [context (loop [site site]
                        (if-let [parent (cljs-parent site)]
                          (let [branches (when (= :list (z/tag parent))
                                           (result-branches parent #(heads/resolve-head % ns-info result-heads)
                                                            parser/cljs-child-locs))]
                            (if (some #(same-node? site (heads/site %)) branches)
                              (recur (heads/site parent))
                              [site parent]))
                          [site nil]))]
          ;; Every initializer asks about the same binding vector and the body's result position.
          (when memo (.put memo node context))
          context))))

(defn- effect-map-key [[site parent]]
  (when (= :map (some-> parent z/tag))
    (some (fn [[key value]]
            (when (same-node? site (heads/site value)) (parser/raw key)))
          (partition 2 (parser/cljs-child-locs parent)))))

(defn- fx-entry? [[_ collection] ns-info]
  (and (= :vector (some-> collection z/tag))
       (= ":fx" (effect-map-key (result-context collection ns-info)))))

(defn- effect-key [[site parent :as context] ns-info]
  (or (effect-map-key context)
      (when (and (= :vector (some-> parent z/tag))
                 (fx-entry? (result-context parent ns-info) ns-info))
        (let [[key value] (parser/cljs-child-locs parent)]
          (when (and value (same-node? site (heads/site value))) (parser/raw key))))))

(defn- re-frame-position? [loc ns-info]
  (let [[_ parent :as context] (result-context loc ns-info)
        tag (some-> parent z/tag)]
    (case tag
      (:list :fn) (re-frame-call? parent ns-info)
      :map (contains? event-effect-keys (effect-map-key context))
      :vector (or (contains? event-effect-keys (effect-key context ns-info))
                  (fx-entry? context ns-info)
                  (contains? #{":dispatch-n" ":dispatch-later"}
                             (effect-key (result-context parent ns-info) ns-info)))
      false)))

(def ^:private re-frame-binding-heads
  #{'cljs.core/let 'cljs.core/let* 'cljs.core/when-let 'cljs.core/if-let
    'cljs.core/when-some 'cljs.core/if-some 'reagent.core/with-let})

(def ^:private pair-declaration-heads
  (into #{'reagent.core/with-let 'cljs.core.async/go-loop 'cljs.core.async.macros/go-loop}
        (map #(symbol "cljs.core" %))
        (disj (into map-binding-heads opaque-pair-binding-heads) "with-let" "go-loop")))

(def ^:private parameter-declaration-heads
  (set (map #(symbol "cljs.core" %) parameter-binding-heads)))

(def ^:private use-binding-heads
  (into (into pair-declaration-heads parameter-declaration-heads)
        (map #(symbol "cljs.core" %))
        (concat ["for" "doseq" "with-redefs" "letfn"] (keys symbol-binding-heads))))

(def ^:private max-followed-bindings
  "The most bindings a binding form may have for its locals to be followed to re-frame calls.
  A larger form keeps its findings, so its cost stays bounded."
  50)

(defn- oversized-binding-form? [form]
  (and (= :list (z/tag form))
       (some-> (second (parser/cljs-child-locs form))
               (as-> bindings (when (= :vector (z/tag bindings)) bindings))
               parser/cljs-child-locs
               (nthnext (* 2 max-followed-bindings))
               some?)))

(defn- bounded-bound-value
  "Return what an enclosing form binds symbol-name to, like [[lexically-bound-value]].
  An enclosing form with more than [[max-followed-bindings]] bindings answers `::shadowed`,
  so the caller keeps its findings without reading that form."
  [loc symbol-name ns-info]
  (loop [child loc
         parent (z/up loc)]
    (when (some? parent)
      (if (oversized-binding-form? parent)
        ::shadowed
        (let [found (when (= :list (z/tag parent))
                      (binder-lookup parent child loc symbol-name ns-info))]
          (if (some? found)
            found
            (recur parent (z/up parent))))))))

(defn- resolved-binding-head [form ns-info candidates]
  (when (= :list (z/tag form))
    (when-let [head (heads/resolve-head form ns-info candidates)]
      (let [bare-name (some-> form z/down unqualified-symbol-name)]
        (when-not (and bare-name (bounded-bound-value form bare-name ns-info))
          head)))))

(defn- re-frame-binding-uses [scope ns-info]
  (let [[head binding-site then-branch] (parser/cljs-child-locs scope)
        bindings (heads/unwrap-meta binding-site)
        pairs (binding-pairs bindings)
        before (IdentityHashMap.)
        uses (IdentityHashMap.)
        [body-values names]
        (reduce (fn [[values names] [bound init]]
                  ;; Persistent environments share their prefixes without rescanning them for each reference.
                  (doseq [form [bound init] :when form]
                    (.put before (z/node (heads/site form)) values))
                  (if-let [symbol-name (unqualified-symbol-name bound)]
                    (do
                      (when init (.put uses (z/node (heads/site init)) []))
                      [(assoc values symbol-name init) (conj names symbol-name)])
                    [(into values (map #(vector % ::shadowed)) (cljs-binding-names bound)) names]))
                [{} #{}] pairs)]
    (letfn [(children [form]
              (let [forms (parser/cljs-child-locs form)
                    [_ binding-vector & body] forms]
                (cond
                  ;; Look-alike calls can render their arguments.
                  (and (= :vector (some-> binding-vector z/tag))
                       (resolved-binding-head form ns-info pair-declaration-heads))
                  (concat (->> binding-vector
                               binding-pairs
                               (mapcat (fn [[bound init]]
                                         (if (unqualified-symbol-name bound) (when init [init]) [bound init]))))
                          body)

                  (resolved-binding-head form ns-info parameter-declaration-heads)
                  ;; Destructuring defaults can still use an outer local.
                  (let [params (->> form
                                    parameter-vectors
                                    (filter #(every? unqualified-symbol-name (parser/cljs-child-locs %))))]
                    (remove #(some (partial same-site? %) params) forms))

                  :else forms)))
            (value [usage symbol-name]
              (loop [child usage
                     parent (z/up usage)]
                (when parent
                  (let [found (if (same-node? parent scope)
                                (when (in-scope-branch? (parser/sym-name head) child binding-site then-branch)
                                  (if (same-node? child binding-site)
                                    (let [cut (binding-cut bindings usage)]
                                      (if (default-binds? cut usage symbol-name)
                                        ::shadowed
                                        (get (.get before (z/node (heads/site cut))) symbol-name)))
                                    (get body-values symbol-name)))
                                (when (resolved-binding-head parent ns-info use-binding-heads)
                                  (binder-lookup parent child usage symbol-name ns-info)))]
                    (if (some? found)
                      found
                      (recur parent (z/up parent)))))))]
      (doseq [usage (tree-seq #(n/inner? (z/node %)) children scope)
              :let [symbol-name (names (unqualified-symbol-name usage))]
              :when symbol-name
              :let [init (value usage symbol-name)]
              :when (and init (not= ::shadowed init))]
        (let [node (z/node (heads/site init))]
          (when (.containsKey uses node)
            (.put uses node (conj (.get uses node) usage)))))
      uses)))

(defn- re-frame-binding? [loc ns-info]
  (let [[site bindings] (result-context loc ns-info)
        scope (some-> bindings heads/site cljs-parent)]
    (when (and (= :vector (some-> bindings z/tag))
               (not (nthnext (parser/cljs-child-locs bindings) (* 2 max-followed-bindings)))
               (= :list (some-> scope z/tag))
               (same-site? bindings (second (parser/cljs-child-locs scope)))
               (resolved-binding-head scope ns-info re-frame-binding-heads))
      (let [memo (file-memo-table parser/*file-memo* ::re-frame-binding-uses)
            node (z/node scope)
            ^Map index (or (when memo (.get memo node))
                           (let [index (re-frame-binding-uses scope ns-info)]
                             (when memo (.put memo node index))
                             index))
            uses (.get index (z/node (heads/site site)))]
        (and (seq uses)
             (every? (fn [usage]
                       (and (not (inside-non-hiccup-form? usage))
                            (not (some #(heads/resolve-head % ns-info #{'cljs.core/quote 'cljs.core/comment})
                                       (->> (iterate z/up usage)
                                            rest
                                            (take-while some?))))
                            (re-frame-position? usage ns-info)))
                     uses))))))

(defn re-frame-vector?
  "True when a vector supplies a re-frame call or occupies a recognized effect slot.

  Follow result positions through conditions and reader forms, and simple let-like
  bindings with at least one use, all in those same positions. Other uses keep the
  vector's meaning. A vector inside an event payload keeps its own meaning too."
  [loc ns-info]
  (or (re-frame-position? loc ns-info)
      (re-frame-binding? loc ns-info)))

(def ^:private markup-call-names
  "Names of calls that render or build markup from their vector arguments."
  #{"conj" "cons" "into" "list" "mount" "mount!" "render" "render!" "vector"})

(defn keyword-vector-argument?
  "True when a plain call takes a vector of bare keywords as data.
  The written call head and argument position decide this without inspecting the callee."
  [loc]
  (let [site (heads/site loc)
        parent (z/up site)]
    (when (and (= :vector (z/tag loc))
               (= :list (some-> parent z/tag))
               (->> loc parser/written-child-locs (every? parser/kw-node?)))
      (let [operator (->> parent parser/written-child-locs first)
            head (heads/unwrap-meta operator)
            head-name (parser/sym-name head)]
        (and (not (same-node? site operator))
             (not (method-form? parent))
             (if head-name
               (not (or (contains? markup-call-names head-name)
                        (heads/core-macro? head-name)
                        (contains? heads/let-like-heads head-name)
                        (= "defc" head-name)))
               (not (binding-or-parameter-vector? head))))))))

(defn explicitly-quoted?
  "True when an explicit quote form encloses loc."
  [loc]
  (->> (iterate z/up (z/up loc))
       (take-while some?)
       (filter #(= :list (z/tag %)))
       (some #(= "quote" (->> % parser/written-child-locs first parser/raw)))))

(defn inside-unrendered-form?
  "True when a quoting or discarding form encloses loc at any depth.

  Every ancestor is asked, not just the parent: the vectors inside `'[:div [:img …]]`
  have an ordinary vector for a parent, and a rule reading one level would report the
  inner `[:img …]` while correctly skipping the outer one."
  [loc]
  (contains? (enclosing-forms loc) :unrendered))

(defn inside-style-decl?
  "True when loc has any ancestor list beginning with defclass / defattrs.
  Those macros use `[:tag {…}]` for CSS selectors + property maps, not
  Hiccup elements — rules that assume Hiccup should skip these."
  [loc]
  (contains? (enclosing-forms loc) :style-decl))

(defn inside-ns-form?
  "True when loc has an ancestor list beginning with `ns`.
  Data vectors inside `(ns … (:require […])) …` are library shapes, not
  Hiccup — rules that assume Hiccup should skip them."
  [loc]
  (contains? (enclosing-forms loc) :ns))

(defn inside-data-def?
  "True when loc is in the value of a top-level `def` whose value is a vector that [[clear-data?]] accepts.
  A form under a `#(…)` or a form that holds a symbol named `as-element` outside `#_` in that value is not."
  [loc]
  (contains? (enclosing-forms loc) :data-def))

(def malli-child-kinds
  "Malli keyword types, each with the kind of its children.

  The types are the keyword types of the `malli.core` base, type, sequence and comparator schemas at Malli 0.20.3. An
  `:entry` child is `[key properties? schema]`, a `:literal` child is a literal value, and a `:schema` child is a
  Malli schema."
  (merge (zipmap [:map :multi :catn :altn :orn :andn] (repeat :entry))
         (zipmap [:enum := :not= :< :<= :>= :re :ref] (repeat :literal))
         (zipmap [:and :or :not :map-of :vector :sequential :seqable :every :set :maybe :tuple :fn :=> :-> :function
                  :schema :malli.core/schema :any :some :nil :string :int :float :double :boolean :keyword :symbol
                  :qualified-keyword :qualified-symbol :uuid :+ :* :? :repeat :cat :alt :>]
                 (repeat :schema))))

(def ^:private data-types
  "Malli keyword types that make a vector head read as data.

  The tags in [[html-tags]], the Reagent interop `:>` and the Garden selectors `:*` and `:+` are left out. `:map`
  and `:set` stay, though they also name the HTML `<map>` and the SVG `<set>` elements, which [[html-tags]] leaves out."
  (set/difference (set (keys malli-child-kinds)) html-tags #{:> :* :+}))

(declare clear-data-element?
         unwrap-clear-meta)

(defn- clear-value?
  "True when every vector in the form at loc is clearly data.

  With inside-list? set, a vector of keywords counts only when its head is no HTML tag."
  [inside-list? loc]
  (let [value (unwrap-clear-meta loc)]
    (case (z/tag value)
      nil false
      :vector (clear-data-element? inside-list? value)
      (every? #(clear-value? inside-list? %) (parser/written-child-locs value)))))

(defn- unwrap-clear-meta
  "Find the value under the metadata of loc, or nil when a vector in that metadata is not clearly data."
  [loc]
  (if (= :meta (z/tag loc))
    (let [[metadata value] (parser/written-child-locs loc)]
      (when (clear-value? false metadata)
        (recur value)))
    loc))

(defn- vector-elements [loc]
  (let [value (unwrap-clear-meta loc)]
    (when (= :vector (z/tag value))
      (parser/written-child-locs value))))

(defn- clear-properties? [loc]
  (or (nil? loc) (clear-value? false loc)))

(defn- split-properties [elements]
  (if (= :map (z/tag (first elements)))
    [(first elements) (rest elements)]
    [nil elements]))

(declare malli-schema?)

(defn- literal-of?
  "True when loc is a token or string whose value passes one of the type predicates."
  [predicates loc]
  (and (contains? #{:token :multi-line} (z/tag loc))
       (let [literal (z/sexpr loc)]
         (some #(% literal) predicates))))

(defn- literal-value? [loc]
  (or (= :regex (z/tag loc))
      (literal-of? [keyword? symbol? string? number? boolean? nil?] loc)))

(defn- malli-entry? [loc]
  (let [[entry-key & more] (vector-elements loc)
        [properties [schema & extra]] (split-properties more)]
    (and (literal-of? [keyword? string? number?] entry-key)
         (clear-properties? properties)
         (malli-schema? schema)
         (nil? extra))))

(defn- malli-vector? [[head & more]]
  (let [[properties children] (split-properties more)
        type (when (parser/kw-node? head) (z/sexpr head))]
    (and (contains? data-types type)
         (clear-properties? properties)
         (every? (case (malli-child-kinds type)
                   :entry malli-entry?
                   :literal literal-value?
                   :schema malli-schema?)
                 children))))

(defn- malli-schema? [loc]
  (let [value (unwrap-clear-meta loc)]
    (case (z/tag value)
      :vector (malli-vector? (parser/written-child-locs value))
      :list (clear-value? true value)
      :regex true
      :token (let [literal (z/sexpr value)]
               (or (keyword? literal) (symbol? literal)))
      false)))

(defn malli-schema-vector?
  "True when the vector at loc is a Malli schema all through, as [[clear-data?]] reads one.

  Metadata on the vector is looked through, and a `#_` form is no element."
  [loc]
  (boolean (some-> (vector-elements loc) malli-vector?)))

(defn- clear-data-element? [inside-list? loc]
  (let [elements (vector-elements loc)
        head (first elements)]
    (cond
      (parser/kw-node? head) (or (malli-vector? elements)
                                 (and (next elements)
                                      (every? parser/kw-node? elements)
                                      (not (and inside-list? (html-tag? (parse-tag (parser/raw head)))))))
      head (every? #(clear-data-element? true %) elements))))

(defn clear-data?
  "True when the vector at loc has a shape that a data model has and markup does not.

  A vector is clearly data when it is a Malli schema all through, when it has two or more
  elements and each is a keyword, or when its head is a vector and each element is clearly
  data. Inside such a list, or inside a call in a schema position, a vector of keywords counts
  only when its head, read without class and id shorthand, is no HTML tag. Every key and value
  of a properties map is clearly data too. A `#_` form is no element, and metadata on a vector
  is looked through, but every vector in that metadata must be clearly data."
  [loc]
  (boolean (clear-data-element? false loc)))

(declare schema-parts)

(defn- properties-parts [properties]
  (when properties
    (->> properties
         parser/written-child-locs
         (remove #(clear-value? false %)))))

(defn- entry-parts [loc]
  (let [[entry-key & more] (vector-elements loc)
        [properties [schema & extra]] (split-properties more)]
    (if (and (literal-of? [keyword? string? number?] entry-key) schema)
      (concat (properties-parts properties) (schema-parts schema) extra)
      [loc])))

(defn- malli-vector-parts [loc]
  (let [[head & more] (vector-elements loc)
        [properties children] (split-properties more)
        type (when (parser/kw-node? head) (z/sexpr head))]
    (if (contains? data-types type)
      (concat (properties-parts properties)
              (mapcat (case (malli-child-kinds type)
                        :entry entry-parts
                        :literal #(when-not (literal-value? %) [%])
                        :schema schema-parts)
                      children))
      [loc])))

(defn- schema-parts [loc]
  (cond
    (malli-schema? loc) []
    (vector-elements loc) (malli-vector-parts loc)
    :else [loc]))

(defn- top-level-form [loc]
  (loop [current loc]
    (let [parent (z/up current)]
      (if (or (nil? parent) (= :forms (z/tag parent)))
        current
        (recur parent)))))

(defn- inside? [loc ancestor]
  (let [node (z/node ancestor)]
    (boolean (some #(identical? node (z/node %)) (take-while some? (iterate z/up loc))))))

(defn- snippet [loc]
  (let [text (str/replace (parser/raw loc) #"\s+" " ")]
    (if (< 40 (count text)) (str (subs text 0 37) "...") text)))

(defn- cut-node?
  "True when node is a `#(…)` or a symbol named `as-element`, either of which ends the data `def` rule."
  [node]
  (or (= :fn (n/tag node)) (as-element-symbol-node? node)))

(defn- reads-as-data-without?
  "True when the vector at value-loc is a data `def` value once a symbol takes the place of part, which value-loc holds.

  The value must be clearly data and hold no `#(…)` and no `as-element`, since either ends the data `def` rule."
  [value-loc part]
  (let [depth (->> (iterate z/up part)
                   (take-while #(not (identical? (z/node %) (z/node value-loc))))
                   count)
        value (nth (iterate z/up (z/replace part (n/token-node 'extracted))) depth)]
    (and (clear-data? value)
         (not-any? cut-node? (tree-seq written-inner? n/children (z/node value))))))

(defn mixed-schema-part
  "Show the one part that keeps the top-level Malli schema `def` around loc from reading as data, or nil.

  The `def`'s value is a vector, with no metadata of its own, that [[clear-data?]] does not accept because of exactly
  one part, such as Hiccup in a property value or a function. Moving that part into its own `def` or function must make
  the value read as data, so a symbol is put in its place and the value is tested again. A loc inside that part gets
  nil: it stays markup once the part moves out."
  [loc]
  (let [top (top-level-form loc)
        [_ value] (when (top-level-def? top) (def-binding top))]
    (when (and (= :vector (some-> value z/tag))
               (inside? loc value))
      (let [[part & more] (malli-vector-parts value)]
        (when (and part
                   (empty? more)
                   (not (inside? loc part))
                   (reads-as-data-without? value part))
          (snippet part))))))

(defn mixed-schema-note
  "Build the hint note for a finding at loc in a Malli schema that one part keeps from reading as data, or nil."
  [loc]
  (when-let [part (mixed-schema-part loc)]
    (str "The Malli schema around it reads as markup because of " part
         ". Move that part into its own def or function, so the schema reads as data.")))

(defn add-note
  "Add note to the hint of finding, after the hint it already has."
  [finding note]
  (cond-> finding
    note (update :hint #(if % (str % " " note) note))))
