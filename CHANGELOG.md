# Changelog

## [v0.0.84] - 2026-12-25

* Allow opt-in rules that default to off by @olecve in https://github.com/olecve/cljs-patrol/pull/246
* Add an opt-in rule that reports the :f> shorthand by @olecve in https://github.com/olecve/cljs-patrol/pull/247
* Add an opt-in rule that reports a computed color compared with a color literal by @olecve in https://github.com/olecve/cljs-patrol/pull/248
* Report a hand-rolled callback atom that mocks/create replaces by @olecve in https://github.com/olecve/cljs-patrol/pull/249
* Report a nested text element selector in a Spade style by @olecve in https://github.com/olecve/cljs-patrol/pull/250

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.83...v0.0.84

## [v0.0.83] - 2026-12-24

* Read a qualified symbol whose name starts with a digit by @olecve in https://github.com/olecve/cljs-patrol/pull/243
* Fail the run when a file cannot be read by @olecve in https://github.com/olecve/cljs-patrol/pull/244
* Leave alone a conditional that only picks the code under test by @olecve in https://github.com/olecve/cljs-patrol/pull/245

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.82...v0.0.83

## [v0.0.82] - 2026-12-22

* Report a style call in the wrong slot of an element by @olecve in https://github.com/olecve/cljs-patrol/pull/242

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.81...v0.0.82

## [v0.0.81] - 2026-12-22

* Check the def behind a style value written without a namespace by @olecve in https://github.com/olecve/cljs-patrol/pull/236
* Leave a variable part alone when its value is reported where it is written by @olecve in https://github.com/olecve/cljs-patrol/pull/237
* Allow style values only below listed selectors with :allow-under by @olecve in https://github.com/olecve/cljs-patrol/pull/238
* Leave values with a listed word alone with :skip-parts by @olecve in https://github.com/olecve/cljs-patrol/pull/239
* Thread the skip-parts comma test by @olecve in https://github.com/olecve/cljs-patrol/pull/240
* Allow every token of a namespace with ns/* in :allow by @olecve in https://github.com/olecve/cljs-patrol/pull/241

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.80...v0.0.81

## [v0.0.80] - 2026-12-21

* Report a selector in source code that reads a test id by @olecve in https://github.com/olecve/cljs-patrol/pull/235

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.79...v0.0.80

## [v0.0.79] - 2026-12-18

* Keep core names known when a require has :only by @olecve in https://github.com/olecve/cljs-patrol/pull/234

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.78...v0.0.79

## [v0.0.78] - 2026-12-18

* Report a str call that joins style values with spaces by @olecve in https://github.com/olecve/cljs-patrol/pull/233

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.77...v0.0.78

## [v0.0.77] - 2026-12-17

* Report a vector that gives commas where a property takes spaces by @olecve in https://github.com/olecve/cljs-patrol/pull/232

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.76...v0.0.77

## [v0.0.76] - 2026-12-17

* Read the elements of a vector in style values by @olecve in https://github.com/olecve/cljs-patrol/pull/231

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.75...v0.0.76

## [v0.0.75] - 2026-12-17

* Check CSS variables where they are set by @olecve in https://github.com/olecve/cljs-patrol/pull/230

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.74...v0.0.75

## [v0.0.74] - 2026-12-17

* Leave a guard alone when its condition is asserted just before it by @olecve in https://github.com/olecve/cljs-patrol/pull/229
* Ask native inputs and selects for a name by @olecve in https://github.com/olecve/cljs-patrol/pull/228

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.73...v0.0.74

## [v0.0.73] - 2026-12-16

* Read style values in calls, shared styles and props by @olecve in https://github.com/olecve/cljs-patrol/pull/227

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.72...v0.0.73

## [v0.0.72] - 2026-12-16

* Propose allow lists for configured style properties by @olecve in https://github.com/olecve/cljs-patrol/pull/225
* Follow let and if tails in effect-returns-undefined by @olecve in https://github.com/olecve/cljs-patrol/pull/224
* Add the style-values rule group by @olecve in https://github.com/olecve/cljs-patrol/pull/226

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.71...v0.0.72

## [v0.0.71] - 2026-12-14

* Keep an empty fragment props map when its first child may be nil by @olecve in https://github.com/olecve/cljs-patrol/pull/222
* Flag an effect setup that ends in js/undefined by @olecve in https://github.com/olecve/cljs-patrol/pull/223

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.70...v0.0.71

## [v0.0.70] - 2026-12-14

* Weight higher-order calls in our own sources by @olecve in https://github.com/olecve/cljs-patrol/pull/216
* Bump mutacio-clj to v0.1.7 by @olecve in https://github.com/olecve/cljs-patrol/pull/217
* Read the Spade list handler when the groups ask for it, not at load time by @olecve in https://github.com/olecve/cljs-patrol/pull/218
* Run mutation in two steps: own tests while iterating, every test once by @olecve in https://github.com/olecve/cljs-patrol/pull/219
* Bump mutacio-clj to v0.1.8 by @olecve in https://github.com/olecve/cljs-patrol/pull/220
* Set each rule's level in one :rules map, with a fail level by @olecve in https://github.com/olecve/cljs-patrol/pull/221

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.69...v0.0.70

## [v0.0.69] - 2026-12-10

* Suggest no bang-binding name that the body binds again by @olecve in https://github.com/olecve/cljs-patrol/pull/214
* Count higher-order calls as two and flag threads with too few steps by @olecve in https://github.com/olecve/cljs-patrol/pull/215

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.68...v0.0.69

## [v0.0.68] - 2026-12-08

* Bump mutacio-clj to v0.1.6 by @olecve in https://github.com/olecve/cljs-patrol/pull/211
* Turn off single rules with :disabled-rules and --disable-rules by @olecve in https://github.com/olecve/cljs-patrol/pull/212
* Identify a bang-prefixed-binding finding by its binding by @olecve in https://github.com/olecve/cljs-patrol/pull/213

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.67...v0.0.68

## [v0.0.67] - 2026-12-07

* Bump mutacio-clj to v0.1.5 by @olecve in https://github.com/olecve/cljs-patrol/pull/206
* Leave a guard on the actual side of a literal comparison alone by @olecve in https://github.com/olecve/cljs-patrol/pull/207
* Resolve local bindings before imports with one scope model by @olecve in https://github.com/olecve/cljs-patrol/pull/208
* Suggest ref and state names in bang-prefixed-binding by @olecve in https://github.com/olecve/cljs-patrol/pull/209
* Drop the -state suggestion from bang-prefixed-binding by @olecve in https://github.com/olecve/cljs-patrol/pull/210

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.66...v0.0.67

## [v0.0.66] - 2026-12-04

* Treat a let-bound vector passed to re-frame as data, also in a11y by @olecve in https://github.com/olecve/cljs-patrol/pull/202
* Join cross-file evidence across all roots by @olecve in https://github.com/olecve/cljs-patrol/pull/203
* Use mutacio-clj v0.1.4 by @olecve in https://github.com/olecve/cljs-patrol/pull/205
* Read namespace imports exactly in the shared reader by @olecve in https://github.com/olecve/cljs-patrol/pull/204

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.65...v0.0.66

## [v0.0.65] - 2026-12-02

* Flag a literal :role that is not a WAI-ARIA role, and add an opt-in :role-value spelling by @olecve in https://github.com/olecve/cljs-patrol/pull/191
* Flag a native button whose whole props are a defattrs call by @olecve in https://github.com/olecve/cljs-patrol/pull/192
* Treat inert and hidden as ways out on an aria-hidden element by @olecve in https://github.com/olecve/cljs-patrol/pull/193
* Flag a controlled text input that dispatches a re-frame event on every change by @olecve in https://github.com/olecve/cljs-patrol/pull/194
* Use the mutation runner from mutacio-clj by @olecve in https://github.com/olecve/cljs-patrol/pull/195
* Read each .cljc branch for its own platform by @olecve in https://github.com/olecve/cljs-patrol/pull/196
* Resolve test heads in the tests rules, and map wrapper macros with :lint-as by @olecve in https://github.com/olecve/cljs-patrol/pull/197
* Run docs examples as .clj and .cljc files when the fence asks by @olecve in https://github.com/olecve/cljs-patrol/pull/198
* Tag each rule with the platforms it applies to by @olecve in https://github.com/olecve/cljs-patrol/pull/199
* Add bang-prefixed-binding rule by @olecve in https://github.com/olecve/cljs-patrol/pull/200
* Add inline-handler-logic rule by @olecve in https://github.com/olecve/cljs-patrol/pull/201

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.64...v0.0.65

## [v0.0.64] - 2026-11-26

* Prefer :tab-index in native Reagent Hiccup by @olecve in https://github.com/olecve/cljs-patrol/pull/189
* Replace prefer-tab-index with forbid-props config for native tags by @olecve in https://github.com/olecve/cljs-patrol/pull/190

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.63...v0.0.64

## [v0.0.63] - 2026-11-24

* Read and write files through NIO paths in the callers of fs by @olecve in https://github.com/olecve/cljs-patrol/pull/180
* Deprecate the string functions of fs by @olecve in https://github.com/olecve/cljs-patrol/pull/181
* Run the file unit tests on an in-memory file system by @olecve in https://github.com/olecve/cljs-patrol/pull/182
* Remove the string functions of fs, and keep java.io out of src by @olecve in https://github.com/olecve/cljs-patrol/pull/183

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.62...v0.0.63

## [v0.0.62] - 2026-11-24

* Mutation runner: cache results to resume a run and rerun only the gaps by @olecve in https://github.com/olecve/cljs-patrol/pull/175
* Stop a mutation run when a test changes a file by @olecve in https://github.com/olecve/cljs-patrol/pull/176
* Skip what git ignores in the mutation runner's file guard by @olecve in https://github.com/olecve/cljs-patrol/pull/177
* Keep the file guard running when git and its ignore check disagree by @olecve in https://github.com/olecve/cljs-patrol/pull/178
* Read and write files through NIO paths in fs by @olecve in https://github.com/olecve/cljs-patrol/pull/179

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.61...v0.0.62

## [v0.0.61] - 2026-11-21

* Report a presence check on a get-by helper by @olecve in https://github.com/olecve/cljs-patrol/pull/162
* Flag a condition whose branches remount the same child by @olecve in https://github.com/olecve/cljs-patrol/pull/163
* Add a dev-only mutation testing runner by @olecve in https://github.com/olecve/cljs-patrol/pull/164
* Mutation runner: run only the tests that call a mutated function by @olecve in https://github.com/olecve/cljs-patrol/pull/165
* Mutation runner: HTML report that leads with the test gaps by @olecve in https://github.com/olecve/cljs-patrol/pull/166
* Mutation runner: skip a harmless mutant with a marker and a reason by @olecve in https://github.com/olecve/cljs-patrol/pull/167
* Mutation runner: --apply one mutant and --restore the code by @olecve in https://github.com/olecve/cljs-patrol/pull/168
* Mutation runner: plant bugs in integer literals by @olecve in https://github.com/olecve/cljs-patrol/pull/170
* Split the mutation runner into one namespace for each job by @olecve in https://github.com/olecve/cljs-patrol/pull/172
* Mutation runner: show each survivor's line before and after the swap by @olecve in https://github.com/olecve/cljs-patrol/pull/173
* Mutation runner: plant a bug that replaces a function body with nil by @olecve in https://github.com/olecve/cljs-patrol/pull/174
* Record the mutation runner's later decisions as ADRs 0006 to 0009 by @olecve in https://github.com/olecve/cljs-patrol/pull/171

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.60...v0.0.61

## [v0.0.60] - 2026-11-20

* Judge a focus ring that reads a custom property by the values the file sets it to by @olecve in https://github.com/olecve/cljs-patrol/pull/161

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.59...v0.0.60

## [v0.0.59] - 2026-11-19

* Leave other tests' bodies out of a test id lookup's evidence by @olecve in https://github.com/olecve/cljs-patrol/pull/160

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.58...v0.0.59

## [v0.0.58] - 2026-11-19

* Leave alone a defclass used in a tagged map such as a #js object by @olecve in https://github.com/olecve/cljs-patrol/pull/159

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.57...v0.0.58

## [v0.0.57] - 2026-11-17

* Read the text of a same-file component for a button's name, and skip aria-hidden text by @olecve in https://github.com/olecve/cljs-patrol/pull/154
* Let a commented docs example span blank lines by @olecve in https://github.com/olecve/cljs-patrol/pull/155
* Run every rule docs code block as a test, and record why by @olecve in https://github.com/olecve/cljs-patrol/pull/156
* Flag a ^js hint in test code only when no interop call reads the value by @olecve in https://github.com/olecve/cljs-patrol/pull/157
* Flag a literal button with no valid type by @olecve in https://github.com/olecve/cljs-patrol/pull/158

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.56...v0.0.57

## [v0.0.56] - 2026-11-16

**Breaking:** the spade rule `defattrs-in-merge` is now `defattrs-as-data` (#148). Baseline entries under the old key read as fixed, and the same findings come back under the new key until the next `--baseline-write --allow-new`. `--fail-on defattrs-in-merge` is now an unknown token: use `--fail-on defattrs-as-data`.

* Add a11y label components for field wrappers that label their control by @olecve in https://github.com/olecve/cljs-patrol/pull/144
* Skip private element shells that every caller fills in a11y by @olecve in https://github.com/olecve/cljs-patrol/pull/143
* List every candidate shadow in the focus-ring raw-shadow hint by @olecve in https://github.com/olecve/cljs-patrol/pull/145
* Add the clear-data test for telling data vectors from Hiccup by @olecve in https://github.com/olecve/cljs-patrol/pull/146
* Read the value of a clearly data def as data by @olecve in https://github.com/olecve/cljs-patrol/pull/147
* Read a nested Malli type in a label as a schema entry by @olecve in https://github.com/olecve/cljs-patrol/pull/149
* Align ADR 0003 with the code and accept it by @olecve in https://github.com/olecve/cljs-patrol/pull/150
* Flag a defattrs whose result is changed or read as a map by @olecve in https://github.com/olecve/cljs-patrol/pull/148
* Read the final keys of built props maps in three a11y rules by @olecve in https://github.com/olecve/cljs-patrol/pull/151
* Note the one part that keeps a Malli schema def from reading as data by @olecve in https://github.com/olecve/cljs-patrol/pull/152

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.55...v0.0.56

## [v0.0.55] - 2026-11-12

* Reject the G1 collector ADR with the Linux measurement by @olecve in https://github.com/olecve/cljs-patrol/pull/140
* Add focus-ring group for forced-colors companions and preset shadows by @olecve in https://github.com/olecve/cljs-patrol/pull/141
* Add forbid-props group for props a codebase forbids on tags or components by @olecve in https://github.com/olecve/cljs-patrol/pull/142

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.54...v0.0.55

## [v0.0.54] - 2026-11-12

* Add a --timings option that reports where a run spends its time by @olecve in https://github.com/olecve/cljs-patrol/pull/137
* Analyze files in parallel with a --jobs option by @olecve in https://github.com/olecve/cljs-patrol/pull/138
* Add an ADR for building the Linux native binary with the G1 collector by @olecve in https://github.com/olecve/cljs-patrol/pull/139

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.53...v0.0.54

## [v0.0.53] - 2026-11-10

* Start the snippet truncation loop where a candidate can fit by @olecve in https://github.com/olecve/cljs-patrol/pull/132
* Test a snippet whose longest fitting prefix sits at the bound by @olecve in https://github.com/olecve/cljs-patrol/pull/133
* Read node positions from parser metadata instead of tracking them in the zipper by @olecve in https://github.com/olecve/cljs-patrol/pull/134
* Walk for locals only when a head could be one the caller asks about by @olecve in https://github.com/olecve/cljs-patrol/pull/135
* Walk up once for the forms that hide Hiccup and remember the answers per file by @olecve in https://github.com/olecve/cljs-patrol/pull/136

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.52...v0.0.53

## [v0.0.52] - 2026-11-10

* Flag a comment that restates the line after it by @olecve in https://github.com/olecve/cljs-patrol/pull/130
* Flag a vec of a map or filter that mapv or filterv builds at once by @olecve in https://github.com/olecve/cljs-patrol/pull/131

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.51...v0.0.52

## [v0.0.51] - 2026-11-10

* Add a comments group flagging commented-out code by @olecve in https://github.com/olecve/cljs-patrol/pull/128
* Flag a docstring that only repeats its var's name by @olecve in https://github.com/olecve/cljs-patrol/pull/129

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.50...v0.0.51

## [v0.0.50] - 2026-11-10

* Resolve reagent rule heads through the ns form by @olecve in https://github.com/olecve/cljs-patrol/pull/125
* Resolve result-form heads for rules that flag what they read by @olecve in https://github.com/olecve/cljs-patrol/pull/126

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.49...v0.0.50

## [v0.0.49] - 2026-11-10

* Add aria-label-beside-visible-label a11y rule by @olecve in https://github.com/olecve/cljs-patrol/pull/123
* Add discarded-hiccup reagent rule by @olecve in https://github.com/olecve/cljs-patrol/pull/122
* Resolve form heads through the ns form in one shared place by @olecve in https://github.com/olecve/cljs-patrol/pull/124

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.48...v0.0.49

## [v0.0.48] - 2026-11-09

* Flag every empty fragment props map by @olecve in https://github.com/olecve/cljs-patrol/pull/121

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.47...v0.0.48

## [v0.0.47] - 2026-11-09

* Let a test id elements entry name the role of its element by @olecve in https://github.com/olecve/cljs-patrol/pull/119

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.46...v0.0.47

## [v0.0.46] - 2026-11-09

* Flag a cond-> or cond->> clause whose test is true by @olecve in https://github.com/olecve/cljs-patrol/pull/111
* Keep a finding's identity when a formatter wraps the value it shows by @olecve in https://github.com/olecve/cljs-patrol/pull/112
* Flag a fragment's empty props map that no child needs by @olecve in https://github.com/olecve/cljs-patrol/pull/113
* Flag a fragment around a single element where its value renders by @olecve in https://github.com/olecve/cljs-patrol/pull/114
* Read a one-argument range as a step, and join steps at a turn to the ->> part by @olecve in https://github.com/olecve/cljs-patrol/pull/115
* Flag a lookup by test id of an element a role query finds by its role and name by @olecve in https://github.com/olecve/cljs-patrol/pull/116
* Let a component that sets its test id on one element be read as that element by @olecve in https://github.com/olecve/cljs-patrol/pull/117
* Flag a let binding holding a component written inline by @olecve in https://github.com/olecve/cljs-patrol/pull/118

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.45...v0.0.46

## [v0.0.45] - 2026-10-28

* Flag an assertion comparing a string literal with the constant defined as that string by @olecve in https://github.com/olecve/cljs-patrol/pull/110

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.44...v0.0.45

## [v0.0.44] - 2026-10-27

* Flag a reg-fx registering a public fn of its own file by @olecve in https://github.com/olecve/cljs-patrol/pull/109

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.43...v0.0.44

## [v0.0.43] - 2026-10-26

* Lay out console output like ESLint's stylish format by @olecve in https://github.com/olecve/cljs-patrol/pull/108

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.42...v0.0.43

## [v0.0.42] - 2026-10-23

* Read React interop calls an a11y alias maps the way wrapper calls are read by @olecve in https://github.com/olecve/cljs-patrol/pull/107

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.41...v0.0.42

## [v0.0.41] - 2026-10-23

* Require a name of each focusable separator when a run holds more than one by @olecve in https://github.com/olecve/cljs-patrol/pull/106

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.40...v0.0.41

## [v0.0.40] - 2026-10-21

* Add a react-testing-library-cljs group that flags a presence check on a get-by lookup by @olecve in https://github.com/olecve/cljs-patrol/pull/104
* Flag a lookup helper not named for the lookup it returns by @olecve in https://github.com/olecve/cljs-patrol/pull/105

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.39...v0.0.40

## [v0.0.39] - 2026-10-21

* Report an :id no other literal in the run can point a label at by @olecve in https://github.com/olecve/cljs-patrol/pull/102
* Cut every rule suggestion to a sentence or two and link its docs by @olecve in https://github.com/olecve/cljs-patrol/pull/103

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.38...v0.0.39

## [v0.0.38] - 2026-10-21

* Refuse a baseline write that adds findings unless --allow-new by @olecve in https://github.com/olecve/cljs-patrol/pull/101

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.37...v0.0.38

## [v0.0.37] - 2026-10-20

* Require a name of a wrapper aliased to a widget role by @olecve in https://github.com/olecve/cljs-patrol/pull/97
* Let an a11y alias name the props its wrapper takes an accessible name from by @olecve in https://github.com/olecve/cljs-patrol/pull/98

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.36...v0.0.37

## [v0.0.36] - 2026-10-20

* Lead every rule's docs with flagged, fix and left-alone examples the build checks by @olecve in https://github.com/olecve/cljs-patrol/pull/90
* Run CI once per PR commit, so no cancelled run shows as a failed check by @olecve in https://github.com/olecve/cljs-patrol/pull/92
* Flag a cond closing on an :else nil it returns anyway by @olecve in https://github.com/olecve/cljs-patrol/pull/91
* Flag an if or when whose test is a not by @olecve in https://github.com/olecve/cljs-patrol/pull/93
* Flag an into an empty vector or set that vec or set builds by name by @olecve in https://github.com/olecve/cljs-patrol/pull/94
* Flag a + or - of a trailing literal 1 that inc or dec names by @olecve in https://github.com/olecve/cljs-patrol/pull/95
* Flag a not of an = that not= names by @olecve in https://github.com/olecve/cljs-patrol/pull/96

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.35...v0.0.36

## [v0.0.35] - 2026-10-19

* Stop giving every release two headings in the changelog by @olecve in https://github.com/olecve/cljs-patrol/pull/84
* Flag the staircase cljfmt's keypair split leaves behind by @olecve in https://github.com/olecve/cljs-patrol/pull/85
* Flag nested one-argument call chains a thread would read better by @olecve in https://github.com/olecve/cljs-patrol/pull/86
* Let nested-call-chain thread through a call's data slot, first or last by @olecve in https://github.com/olecve/cljs-patrol/pull/87
* Share the child and right-sibling loc walks through parser by @olecve in https://github.com/olecve/cljs-patrol/pull/88
* Walk a call's arguments with parser/right-siblings in idioms by @olecve in https://github.com/olecve/cljs-patrol/pull/89

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.34...v0.0.35

## [v0.0.34] - 2026-10-05

* Flag a ^js type hint written in test code by @olecve in https://github.com/olecve/cljs-patrol/pull/80
* Read .clj files behind --experimental-clj by @olecve in https://github.com/olecve/cljs-patrol/pull/81
* Move the fixture projects out of the test classpath root by @olecve in https://github.com/olecve/cljs-patrol/pull/82
* Cover props-slot, and stop writing the body walk three times by @olecve in https://github.com/olecve/cljs-patrol/pull/83

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.33...v0.0.34

## [v0.0.33] - 2026-10-01

* Guard a rule declared in either place, not only one by @olecve in https://github.com/olecve/cljs-patrol/pull/77
* Normalize a form the same way everywhere, brackets included by @olecve in https://github.com/olecve/cljs-patrol/pull/79
* Flag a test reading a private var through its var quote by @olecve in https://github.com/olecve/cljs-patrol/pull/78

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.32...v0.0.33

## [v0.0.32] - 2026-10-01

* Give every rule a baseline identity, and fail the build when one lacks it by @olecve in https://github.com/olecve/cljs-patrol/pull/76

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.31...v0.0.32

## [v0.0.31] - 2026-09-30

* Flag a test var whose name opens with an article by @olecve in https://github.com/olecve/cljs-patrol/pull/73
* Flag an assertion message sharing a line with its expression by @olecve in https://github.com/olecve/cljs-patrol/pull/74
* Flag a test that decides what to assert while it runs by @olecve in https://github.com/olecve/cljs-patrol/pull/75

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.30...v0.0.31

## [v0.0.30] - 2026-09-30

* Flag a label that labels nothing by @olecve in https://github.com/olecve/cljs-patrol/pull/72

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.29...v0.0.30

## [v0.0.29] - 2026-09-28

* Stop the focus rules reporting the ways out of them they cannot read by @olecve in https://github.com/olecve/cljs-patrol/pull/62
* Read a caption candidate's head safely so an empty child cannot end the run by @olecve in https://github.com/olecve/cljs-patrol/pull/63
* Fix the shared helpers the focus rules were working around by @olecve in https://github.com/olecve/cljs-patrol/pull/64
* Keep the line a finding sits on out of what identifies it by @olecve in https://github.com/olecve/cljs-patrol/pull/66
* Tell props from body by what a call yields, and stop following what cannot take focus by @olecve in https://github.com/olecve/cljs-patrol/pull/68
* Ask a name of tablist, menu and menubar, and say that the spec does not by @olecve in https://github.com/olecve/cljs-patrol/pull/65
* Wrap the markdown at 120 columns with prettier by @olecve in https://github.com/olecve/cljs-patrol/pull/69
* Split the README into reference pages under docs/, and merge the duplicate config section by @olecve in https://github.com/olecve/cljs-patrol/pull/70
* Drop the docstrings that only restate the name, and let summaries stand out by @olecve in https://github.com/olecve/cljs-patrol/pull/71

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.28...v0.0.29

## [v0.0.28] - 2026-09-28

* Flag aria-hidden on focusable elements, nested controls, and unnamed container roles by @olecve in https://github.com/olecve/cljs-patrol/pull/61

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.27...v0.0.28

## [v0.0.27] - 2026-09-23

* Flag a redundant into around hiccup only when the mapped body keys its elements by @olecve in https://github.com/olecve/cljs-patrol/pull/60

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.26...v0.0.27

## [v0.0.26] - 2026-09-22

* Flag Spade selectors that Garden compiles into CSS matching nothing by @olecve in https://github.com/olecve/cljs-patrol/pull/57
* Flag Spade style maps written out of CSS property order by @olecve in https://github.com/olecve/cljs-patrol/pull/58
* Read a style declaration whole: through its metadata and into its nesting by @olecve in https://github.com/olecve/cljs-patrol/pull/59

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.25...v0.0.26

* Flag Spade selectors that Garden compiles into CSS matching nothing by @olecve in https://github.com/olecve/cljs-patrol/pull/57
* Flag Spade style maps written out of CSS property order by @olecve in https://github.com/olecve/cljs-patrol/pull/58
* Read a style declaration whole: through its metadata and into its nesting by @olecve in https://github.com/olecve/cljs-patrol/pull/59

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.25...v0.0.26

## [v0.0.26] - 2026-09-22

* Flag Spade selectors that Garden compiles into CSS matching nothing by @olecve in https://github.com/olecve/cljs-patrol/pull/57
* Flag Spade style maps written out of CSS property order by @olecve in https://github.com/olecve/cljs-patrol/pull/58
* Read a style declaration whole: through its metadata and into its nesting by @olecve in https://github.com/olecve/cljs-patrol/pull/59

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.25...v0.0.26

## [v0.0.25] - 2026-09-18

* Resolve :aria-label through let-bound map literals so shared props helpers stop tripping missing-accessible-name by @olecve in https://github.com/olecve/cljs-patrol/pull/55
* Read a built map as complete when every part of it is readable by @olecve in https://github.com/olecve/cljs-patrol/pull/56

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.24...v0.0.25

## [v0.0.24] - 2026-09-14

* Run CI on every branch push, not only on main and pull requests by @olecve in https://github.com/olecve/cljs-patrol/pull/53
* Flag a literal accessible name repeated by every item of a list by @olecve in https://github.com/olecve/cljs-patrol/pull/54

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.23...v0.0.24

## [v0.0.23] - 2026-09-08

* Require an accessible name on role=img, not just dialog by @olecve in https://github.com/olecve/cljs-patrol/pull/52

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.22...v0.0.23

## [v0.0.22] - 2026-09-07

* See :on-click through assoc, merge and assoc-in attr wrappers by @olecve in https://github.com/olecve/cljs-patrol/pull/51

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.21...v0.0.22

## [v0.0.21] - 2026-09-07

* Add a11y rule: aria-live-contradicts-role by @olecve in https://github.com/olecve/cljs-patrol/pull/46
* Add clj-kondo, with the linters it ships switched off turned on by @olecve in https://github.com/olecve/cljs-patrol/pull/47
* Explain the rule in console output, not only in html and markdown by @olecve in https://github.com/olecve/cljs-patrol/pull/48
* Catch icon-as-clickable and icon-only unnamed buttons by @olecve in https://github.com/olecve/cljs-patrol/pull/49
* Document svg, namespace-glob aliases, and icon-only button bodies in the README by @olecve in https://github.com/olecve/cljs-patrol/pull/50

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.20...v0.0.21

## [v0.0.20] - 2026-09-01

* Fix --baseline-write crashing in native builds by @olecve in https://github.com/olecve/cljs-patrol/pull/44
* Write the baseline atomically so a failed write cannot destroy it by @olecve in https://github.com/olecve/cljs-patrol/pull/45

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.19...v0.0.20

## [v0.0.19] - 2026-07-23

* Add :summary block to baseline for PR-diff friendly counts by @olecve in https://github.com/olecve/cljs-patrol/pull/43

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.18...v0.0.19

## [v0.0.18] - 2026-07-17

* Extract filesystem helpers into cljs-patrol.fs by @olecve in https://github.com/olecve/cljs-patrol/pull/41
* Add :redundant-into-hiccup rule to the reagent group by @olecve in https://github.com/olecve/cljs-patrol/pull/42

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.17...v0.0.18

## [v0.0.17] - 2026-07-13

* Keep baseline lines under 120 columns by @olecve in https://github.com/olecve/cljs-patrol/pull/39

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.16...v0.0.17

## [v0.0.16] - 2026-07-13

* Sort baseline entries by rule then file then form by @olecve in https://github.com/olecve/cljs-patrol/pull/38

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.15...v0.0.16

## [v0.0.15] - 2026-07-13

* Stack rule descriptions under the title and linkify URLs in HTML report by @olecve in https://github.com/olecve/cljs-patrol/pull/35
* Add Expand all / Collapse all buttons to the HTML report by @olecve in https://github.com/olecve/cljs-patrol/pull/36
* Content-based identity for Hiccup baseline entries by @olecve in https://github.com/olecve/cljs-patrol/pull/37

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.14...v0.0.15

## [v0.0.14] - 2026-07-10

* Bake cljs-patrol version into a resource so baselines record real version by @olecve in https://github.com/olecve/cljs-patrol/pull/32
* Refresh README for rules added in v0.0.13 by @olecve in https://github.com/olecve/cljs-patrol/pull/33
* Extend :missing-accessible-name to dialog / drawer shapes by @olecve in https://github.com/olecve/cljs-patrol/pull/34

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.13...v0.0.14

## [v0.0.13] - 2026-07-10

* Add :onclick-on-non-interactive rule by @olecve in https://github.com/olecve/cljs-patrol/pull/24
* Fix :.class/:#id shorthand + reconcile onclick suggestion by @olecve in https://github.com/olecve/cljs-patrol/pull/25
* Value-aware :role/handler checks + pointer events by @olecve in https://github.com/olecve/cljs-patrol/pull/26
* Add :empty-interactive-element rule + Spade-context skip by @olecve in https://github.com/olecve/cljs-patrol/pull/27
* Widen :empty-interactive-element (role= and icon-only) by @olecve in https://github.com/olecve/cljs-patrol/pull/28
* Detect misplaced pseudo-selectors in Spade main style map by @olecve in https://github.com/olecve/cljs-patrol/pull/29
* Detect consecutive self-selectors in Spade sibling vectors by @olecve in https://github.com/olecve/cljs-patrol/pull/30
* Add :missing-accessible-name a11y rule with config-driven component aliases by @olecve in https://github.com/olecve/cljs-patrol/pull/31

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.12...v0.0.13

## [v0.0.12] - 2026-07-07

* Include source snippet in a11y findings by @olecve in https://github.com/olecve/cljs-patrol/pull/23

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.11...v0.0.12

## [v0.0.11] - 2026-07-07

* Add a11y rule group with :img-alt-missing by @olecve in https://github.com/olecve/cljs-patrol/pull/20
* Extract shared Hiccup helpers into cljs-patrol.hiccup by @olecve in https://github.com/olecve/cljs-patrol/pull/21
* Add :invalid-tabindex rule to a11y group by @olecve in https://github.com/olecve/cljs-patrol/pull/22

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.10...v0.0.11

## [v0.0.10] - 2026-06-16

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.9...v0.0.10

## [v0.0.9] - 2026-06-10

* Detect reg-event-db returning an effects-style map by @olecve in https://github.com/olecve/cljs-patrol/pull/19

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.8...v0.0.9

## [v0.0.8] - 2026-06-10

* Add docstrings rule group by @olecve in https://github.com/olecve/cljs-patrol/pull/18

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.7...v0.0.8

## [v0.0.7] - 2026-05-19

* Fix release workflow: fetch main before checkout by @olecve in https://github.com/olecve/cljs-patrol/pull/12
* Add --list-rules flag by @olecve in https://github.com/olecve/cljs-patrol/pull/13
* Unify blocking/warning count helpers in severity ns by @olecve in https://github.com/olecve/cljs-patrol/pull/14
* Detect reg-sub :=> with 1-arity fn by @olecve in https://github.com/olecve/cljs-patrol/pull/15
* Detect reg-event-fx with empty effects or only :db returned by @olecve in https://github.com/olecve/cljs-patrol/pull/16

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.6...v0.0.7

## [v0.0.6] - 2026-05-19

* Add severity tiers and --fail-on flag by @olecve in https://github.com/olecve/cljs-patrol/pull/8
* Remove leftover cljstyle config by @olecve in https://github.com/olecve/cljs-patrol/pull/9
* Tidy docstrings and inline short defn signatures by @olecve in https://github.com/olecve/cljs-patrol/pull/10
* Extract HTML report CSS to its own resource file by @olecve in https://github.com/olecve/cljs-patrol/pull/11

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.5...v0.0.6

## [v0.0.5] - 2026-04-30

* Switch formatting tool from cljstyle to cljfmt by @olecve in https://github.com/olecve/cljs-patrol/pull/6
* Add baseline support for incremental adoption by @olecve in https://github.com/olecve/cljs-patrol/pull/7

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.4...v0.0.5

## [v0.0.4] - 2026-03-18

* Fix reagent group to reuse spade parse handlers by @olecve in https://github.com/olecve/cljs-patrol/pull/5

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.3...v0.0.4

## [v0.0.3] - 2026-03-18

* Add defclass/defattrs usage rules by @olecve in https://github.com/olecve/cljs-patrol/pull/3
* Add :class vector detection and reagent rule group by @olecve in https://github.com/olecve/cljs-patrol/pull/4

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.2...v0.0.3

## [v0.0.2] - 2026-03-17

* Add markdown output format by @olecve in https://github.com/olecve/cljs-patrol/pull/2

**Full Changelog**: https://github.com/olecve/cljs-patrol/compare/v0.0.1...v0.0.2

## [v0.0.1] - 2026-03-17

* Decouple reporter logic from rule groups by @olecve in https://github.com/olecve/cljs-patrol/pull/1

### New Contributors

* @olecve made their first contribution in https://github.com/olecve/cljs-patrol/pull/1

**Full Changelog**: https://github.com/olecve/cljs-patrol/commits/v0.0.1
