---
id: CP-0078
title: "Clojure support: tag each rule with the platforms it applies to"
status: Done
labels: ["core", "tests", "clj", "cljs"]
milestone: m-1
created_date: "2026-11-27"
updated_date: "2026-12-01"
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

Rules that only make sense in ClojureScript still run on `.clj` files, and some messages assume ClojureScript.

### Why

A finding that means nothing on the JVM costs the user time and makes the mode look unfinished.

### Fix

Apply the decisions from CP-0077 as data. Give each group a default set of platforms and let a rule override it:

```clojure
{:tests {:platforms #{:clj :cljs}
         :rules {:js-hint-in-test   {:platforms #{:cljs}}
                 :var-deref-in-test {:platforms #{:cljs}}}}}
```

- A `.clj` file runs the rules for `:clj`, a `.cljs` file the rules for `:cljs`, and a `.cljc` file both, each on its
  own branches (CP-0088).
- Turn off `js-hint-in-test` and `var-deref-in-test` on `:clj`: `^js` is a ClojureScript hint, and `@#'private-fn` is an
  accepted idiom on the JVM. Keep their ids and their ClojureScript behavior.
- Validate that every rule has a platform set, and that `--fail-on` names stay known though a platform excludes them.
- Show the platforms in `--list-rules` and on each rule page. Keep tiers as they are.
- Adjust the messages and hints that name ClojureScript where the rule also holds for Clojure, and add a `.clj` example
  to each rule doc that applies, as an executable example (CP-0087).

### Notes

About 20 rules hold on `.clj` with no change to their logic: the docstrings, layout, idioms and comments rules, and
`deftest-leading-article`, `assertion-message-inline`, `conditional-assertion` and `literal-constant-assertion`. The
groups that read Hiccup, re-frame or Spade stay on `:cljs`.

### Order

After CP-0077 and CP-0087.

<!-- SECTION:DESCRIPTION:END -->
