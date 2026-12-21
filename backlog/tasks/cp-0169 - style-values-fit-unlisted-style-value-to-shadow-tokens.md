---
id: CP-0169
title: "style-values: fit unlisted-style-value to shadow tokens"
status: Next
assignee: []
created_date: "2026-12-21T16:00:00Z"
labels:
  - style-values
priority: medium
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A project that limits `:box-shadow` to tokens can already add an entry to `:style-values`:

```clojure
{:style-values
 [{:properties #{:box-shadow}
   :allow #{"none" app.tokens/shadow-s app.tokens/shadow-m app.ring/focus-shadow}
   :message "Use an app.tokens/shadow-* token."}]}
```

A shadow is a list of parts, and often a ring rather than an elevation, so the entry gets five things wrong.

1. **A shadow in a `def` of the same file is not checked.** A symbol without a namespace is left alone, so a private
   `def` hides a raw value:

   ```clojure
   (def ^:private lifted (str "0 2px 8px " (tint app.tokens/ink 0.07)))
   (def ^:private edge "-4px 0 16px rgba(0,0,0,0.04)")

   (defclass card []
     {:box-shadow lifted})
   ```

2. **A variable that holds one part is checked as a whole value.** The variable gets a color or a length, and the rule
   compares it with the shadow tokens:

   ```clojure
   (defclass chip-tone []
     {"--chip-ring-color" app.tokens/border-medium})

   (defclass chip []
     {:box-shadow "inset 0 0 0 1px var(--chip-ring-color, transparent)"})
   ```

   The finding is at `--chip-ring-color`, where nothing is wrong.

3. **`none` is allowed everywhere or nowhere.** Focus resets need `:none`, since the focus-ring rules accept only that
   keyword there. Elsewhere, `:none` should be the `shadow-none` token. The allow list has no way to say that.

4. **An inset ring is reported.** No elevation token covers `"inset 0 0 0 1px …"`, so every inset ring needs an allow or
   a baseline entry.

5. **A family of component tokens needs one entry each.** A project with eighteen button shadow tokens lists eighteen
   symbols.

### Proposed

1. Follow a symbol without a namespace to a `def` of the same file, like a shared style. Report at the `def`.
2. When a variable is one part of a value, such as inside `"inset 0 0 0 1px var(--x)"`, leave the values that the
   variable gets alone. Check them only when the variable is the whole value or a whole fallback.
3. An entry option, `:allow-under`, a map from selector heads to values allowed only below them:
   `{:allow-under {#{:&:focus :&:focus-visible} #{"none"}}}`.
4. An entry option, `:skip-parts`, a set of words. A value with one of them as a part is left alone:
   `{:skip-parts #{"inset"}}`.
5. `ns/*` in `:allow`, as `:components` already reads it: `app.button-theme/*` allows every `def` of that namespace.

### Open questions

- Whether `:skip-parts` is better as a per-entry setting or a fixed rule for `box-shadow`.
- Whether `:allow-under` also matches a selector written as a string, such as `"&:focus-visible"`.
- Each item can ship alone. Items 1 and 2 also change the findings of existing entries, such as `:opacity`, so they need
  a note in the changelog.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] #1 After merge, delete the branch locally and on GitHub, and remove its worktree when the work used one

<!-- DOD:END -->
