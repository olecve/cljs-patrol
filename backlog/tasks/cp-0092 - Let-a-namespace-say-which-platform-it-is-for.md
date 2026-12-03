---
id: CP-0092
title: "Let a namespace say which platform it is for"
status: Idea
labels: ["core", "clj"]
milestone: m-1
created_date: "2026-11-28"
updated_date: "2026-11-28"
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

Many namespaces are written for one side only: a `.cljc` file that only the frontend loads, or shared code that is
really backend code. cljs-patrol cannot know that, so it runs the rules of both platforms on such a file.

### Why

A ClojureScript rule on backend-only code, or a JVM rule on frontend-only code, gives findings that mean nothing.

### Fix

Read the platforms from the namespace, with a config map for code the user cannot or will not annotate:

```clojure
(ns ^{:cljs-patrol/platforms #{:cljs}} my.app.widgets)
```

```clojure
;; .cljs-patrol/config.edn
{:platforms {"my.app.server" #{:clj}
             "src/frontend"  #{:cljs}}}
```

The namespace annotation wins over the config. A platform the file cannot have, such as `:cljs` on a `.clj` file, is a
config error.

### Order

After CP-0078 and CP-0088.

<!-- SECTION:DESCRIPTION:END -->
