# Mutation testing

[← back to the README](../README.md)

Every branch a change adds needs a test that fails when the branch breaks. A test that stays green when its code is
wrong gives false confidence, and a review cannot see it. The mutation runner checks this: it plants one small bug at a
time in the code under test, such as `when` to `when-not` or `<` to `<=`, and runs the tests that call that code. A
planted bug that every test lets through marks a line no test really checks.

The runner is [mutacio-clj](https://github.com/olecve/mutacio-clj). It started in this repository, and
[ADR 0016](adr/0016-extract-the-mutation-runner.md) records why it moved. The `:mutate` alias in `deps.edn` gets it as a
git dependency.

## Run it

```bash
# the lines your branch changed, with a page to read
clojure -M:clj-kondo-deps:test:mutate cljs-patrol.groups.reagent -s main --html reagent.html

# several namespaces at once, the lines the branch changed in each
clojure -M:clj-kondo-deps:test:mutate cljs-patrol.parser cljs-patrol.heads -s main

# one definition
clojure -M:clj-kondo-deps:test:mutate cljs-patrol.groups.reagent -d holds-focus?

# the whole namespace
clojure -M:clj-kondo-deps:test:mutate cljs-patrol.groups.reagent
```

The runner needs JDK 21 or later. With no `-t`, the runner loads every test namespace under `test/` and runs only the
tests that call each changed function. Some of them need clj-kondo, so add the `:clj-kondo-deps` alias. Name test
namespaces with `-t` to make the first run shorter. The run exits 1 when a planted bug survived or no test reached it, 2
when it cannot start or stops early, and 0 otherwise.

## Read more

- [The guide](https://github.com/olecve/mutacio-clj/blob/v0.1.5/docs/mutation-testing.md): why, how to run it, how to
  read the report, and how to watch a new test fail with `--apply`.
- [The reference](https://github.com/olecve/mutacio-clj/blob/v0.1.5/docs/reference.md): every option, outcome and file.
- The decisions behind it: ADRs [0005](adr/0005-mutation-testing-in-one-jvm.md) to
  [0012](adr/0012-mutation-test-guard-skips-what-git-ignores.md) in this repository.
