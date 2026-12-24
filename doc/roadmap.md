# Sayid Roadmap

This document is a proposed direction for Sayid, not a commitment. It captures
*why the project exists* and the handful of changes that would make it deliver on
that promise for real-world code rather than blog-post examples.

## North star

Sayid's defensible edge is not a prettier UI - [FlowStorm](https://github.com/flow-storm/flow-storm-debugger)
already owns the slick stepping-debugger experience. Sayid is different in three
ways worth leaning into deliberately:

1. **nREPL-native** - it lives where Clojure developers already work, driven from
   the REPL and the editor, no separate process or window.
2. **Programmatic** - tracing is code (`trace a ns, a fn, a dir`), so it composes
   with scripts, fixtures, and CI.
3. **Data-first** - the recorded execution is a queryable data structure, not a
   view. This is the crown jewel; it used to be trapped behind a renderer, but the
   data ops (initiative 3) now expose it directly.

Every initiative below should push Sayid further toward *"the execution of your
program, as data, that you can script."* When a design choice is ambiguous,
that's the tie-breaker.

## The codebase today

~4,400 lines of Clojure. Much of the accreted-rewrite cruft has been cleared out:

| namespace | LOC | role |
|-----------|-----|------|
| `nrepl_middleware` | 709 | wire protocol / nREPL ops (data + rendered) |
| `string-output` | 625 | rendering to text + text-property spans (legacy path) |
| `core` | 621 | public REPL API / engine hub |
| `trace` | 491 | outer tracing + recording bounds |
| `query` | 458 | the query DSL |
| `util/other` | 237 | grab-bag utilities |
| `golden` / `data` | 217 / 58 | golden-trace testing, the data-first API |
| `inner-ast` | 202 | inner tracing via the analyzed AST |
| `workspace` / `recording` / `shelf` | 181 / 89 / 49 | the in-memory capture store |
| `view` / `profiling` / `sayid_multifn` | 109 / 109 / 56 | views, profiling, AOT multimethod support |

The version-suffixed names (`query2`, `string_output2`, `inner_trace3`) are gone,
the layers are decoupled (initiative 1), the wire protocol returns data
(initiative 3), and the fragile source-rewriting inner tracer has been replaced by
an AST-based one and deleted (initiative 4). The main entanglement that remains is
the *legacy text renderer* (`string-output` + the rendered ops + the `tamarin`
dependency), now that the client renders from data - see initiative 6.

## Initiatives

Sequenced so each one unblocks the next. Start at the foundation.

### 1. Consolidate and decouple the core *(done)*

**Goal:** a core where *engine*, *wire protocol*, and *rendering* are cleanly
separated, with no version-suffixed namespaces.

**Why first:** it's the lowest-risk work (mostly mechanical restructuring, no new
behavior) and it's the prerequisite that makes initiatives 2 and 3 tractable. We
gave the Emacs client this treatment recently; the Clojure core deserves the same
pass.

**Approach:**
- *Done.* Locked `core`'s public surface with a `clojure.test` characterization
  suite before touching anything - the safety net for the moves below.
- *Done.* Dropped the version suffixes: `query2` -> `query`, `string_output2` ->
  `string-output`, `inner_trace3` -> `inner-trace`. No aliases; Sayid has no
  external clients.
- *Done.* Broke up `util/other`: deleted the dead code and split the
  symbol/namespace and source-reading helpers into `util.sym` and `util.source`.
- *Done.* Drew a hard line between three layers and stopped letting them reach
  across it:
  - **engine** - `trace`, `inner-ast`, `workspace`, `recording`, `shelf`
  - **query/render** - `query`, `string-output`, `view`
  - **protocol** - `nrepl_middleware`, which calls the engine and *returns data*
    (see initiative 3).

  The engine has no upward deps; removing a stray unused require and a dead scratch
  block stopped `query`/`view`/`string-output` reaching into it; and the last knot
  - the protocol owning rendering - was untied in initiative 3, where the
  middleware moved to returning data or calling a small `*->text-prop-pair` render
  API in `string-output` instead of composing rendering steps itself.

**Risks:** `sayid_multifn` is AOT-compiled and the namespace names are part of the
deployed contract; renames need deprecated forwarders. Inner-trace rewriting reads
namespace/source by name, so any move there must keep symbol resolution intact.

**Done when:** no `\d`-suffixed namespaces remain, the layers don't have circular
requires, and the characterization suite is green.

### 2. Bound the recording so it's safe on real workloads *(done, bar a snapshot refinement)*

**Goal:** tracing a whole namespace and running a test suite should never OOM or
capture values that mutate out from under you.

**Why:** this is *the* adoption blocker. The workspace holds every call (and every
inner expression value) with no cap, sampling, or eviction, and it captures live
references rather than snapshots. That's why Sayid feels like a toy-example tool.

**Approach:**
- *Done.* A `*suppress-recording*` flag is the foundation: skipping a call now
  runs it (and its whole subtree) untraced without the nested calls leaking in as
  spurious roots, and inner tracing honours it, which also closed a latent
  nil-parent NPE. On top of it, a full set of bounds: `trace/*record-limit*`
  (default 50k) bounds the recorded top-level calls (breadth), `trace/*max-trace-depth*`
  (default nil) bounds recording depth, `trace/*sample-rate*` (default 1) records
  one in every N top-level calls for hot entry points, `trace/*per-fn-limit*`
  (default nil) caps how many calls of any single function are recorded, and
  `trace/*evict-old-calls*` switches the record limit from keep-first-N to a
  keep-last-N ring (the root end-trace is looked up by node id, not position, so
  eviction is safe even with concurrent root calls).
- Snapshot values at capture time honoring `*print-length*` / `*print-level*`
  (and a configurable size budget), so a fat map, a mutable object, or a lazy/
  infinite seq can't blow the heap or change after the fact. *First cut done at
  the serialization boundary: the data ops print captured values under bounded
  `*print-length*`/`*print-level*` (`*value-print-length*`/`*value-print-level*`),
  so an infinite seq can't hang the serializer or produce a runaway payload.
  Capture-time snapshotting (to also cap heap and freeze reference types) is still
  to do.*
- Surface a clear signal when a bound kicks in ("hit the 1000-call cap on `foo`")
  rather than silently truncating. *(Done for the global cap.)*

**Risks:** snapshotting changes what users see for reference types; it must be
opt-outable for the cases where you genuinely want the live value. Bounds interact
with the query layer (a truncated tree must still be queryable).

**Done when:** `trace-ns` + a realistic test run completes in bounded memory, and
capturing an infinite seq doesn't hang.

### 3. Return data, not pre-rendered strings *(done)*

**Goal:** the middleware returns the trace tree *as data*; clients render.

**Why:** today `sayid-get-workspace` ships a `[text text-properties query-args]`
triple - the server owns presentation and the Emacs client is a dumb terminal.
That single decision is why there's one client and why the data can't flow into
the modern Clojure inspection ecosystem.

**Approach:**
- *Done.* Documented a stable data shape for a recorded call tree (ids, fn, args,
  arg-map, return or throw, children, timings) - see doc/nrepl-api.md.
- *Done.* Added data ops alongside the rendered ones (`sayid-get-workspace-data`,
  `sayid-query-data` and friends), and moved rendering composition into a small
  `*->text-prop-pair` API in `string-output`, so the middleware no longer owns it.
  The Emacs client now renders the workspace and traced-fn views from these data
  ops on CIDER's `cider-tree-view`, with value inspection via CIDER's inspector.
- *Done.* Inner-trace captured values are in the data shape too: each node carries
  its recorded `form` and value, so the data ops expose the inner-expression
  tree, not just the outer calls.
- Once data ops exist, the payoffs are nearly free: tap a workspace into
  [Portal](https://github.com/djblue/portal) / Reveal / Morse, or `(->> (ws-deref)
  (filter ...))` with plain Clojure and the existing query DSL.

**Risks:** value encoding over bencode (the `clj->nrepl` rules) needs to round-trip
the new shape without forcing clients to re-read strings - the same class of bug as
the #29 fix. Keep the rendered ops until clients migrate.

**Done when:** an editor-agnostic client (or a REPL one-liner) can fetch and
navigate a workspace without any Sayid-specific rendering.

### 4. Make inner tracing robust via the AST *(done)*

**Goal:** inner tracing that doesn't detonate on missing source, reader
conditionals, or the next macro nobody tested.

**Why:** `inner-trace` re-reads the `.clj` from disk and rewrites raw forms,
which is why it throws on `NO_SOURCE_FILE` and needed a fix just for `letfn`. It's
the least trustworthy part of an otherwise solid tool (and the `inner_trace3` it
grew out of had been rewritten twice already).

**Approach:**
- *Done.* Rebuilt instrumentation on
  [`tools.analyzer.jvm`](https://github.com/clojure/tools.analyzer.jvm) in
  `sayid.inner-ast`: it walks the analyzed AST, wraps each call-like
  sub-expression with a capture call, and emits the result. Macros and special
  forms are already expanded in the AST, so there's no per-macro special-casing.
  Two analyzer facts replace machinery the legacy code reinvents by hand -
  `:raw-forms` recovers the surface syntax for display, and node context marks
  tail position so `recur` is left legal. The runtime capture re-raises after
  recording, so it's exception-transparent (an inner-traced `try/catch` now sees
  the exception, which the legacy rewriter swallowed).
- *Done.* Grew the AST impl to parity behind a flag, diffing both impls across a
  corpus (`sayid.inner-ast-test`): instrumenting never changes a fn's result, and
  the AST impl captures a superset of the old one's sub-expression values. Then
  made it the default and **deleted the legacy rewriter** outright - the whole
  `sayid.inner-trace` namespace, with its disk-source reading and path-symbol
  correlation machinery, is gone.
- *Known limit (inherent, not a to-do).* On-demand tracing still needs the source
  *form* (you can't analyze a compiled fn), so a genuinely source-less fn can't be
  inner-traced. That's a property of the on-demand model, not the instrumenter;
  lifting it would need compile-time instrumentation.

**Risks:** this is the largest single chunk and the highest-cleverness code in the
project. It must preserve evaluation semantics exactly (no double-eval of
side-effecting forms, correct `recur`/`loop`/`letfn` handling).

**Done when:** inner tracing works on a corpus that breaks the current rewriter,
with no special-case patches per macro. *(Met: the AST impl handles the corpus
uniformly, is the default, and the legacy rewriter has been deleted.)*

### 5. Position and extend *(golden-trace testing done; the next move is open)*

**Goal:** turn the data-first foundation into reach and a clear identity.

**Why:** once the execution is safe (2), exposed as data (3), and the engine is
clean (1), the strategic moves become possible rather than aspirational.

**Approach (pick based on appetite):**
- **Golden-trace testing** *(done in 0.7.0)* - because captures are bounded,
  comparable data, a test can assert "this run's trace matches the recorded
  baseline." `sayid.golden` captures a run's call tree as a normalized baseline
  and `gold/matches-golden?` checks a run against it (set `SAYID_GOLDEN_UPDATE`
  to refresh it). `gold/diff-traces` reports exactly which calls and values
  changed, and the editor drives the same flow with `C-c s d b` and `C-c s d d`.
  It was the chosen first move: the best value-to-effort ratio, and the clearest
  thing that's *Sayid's own* rather than a lesser version of what FlowStorm
  offers.
- **ClojureScript capture** - wide-open territory; the data-first protocol makes a
  cljs engine a backend swap rather than a rewrite of everything.
- **Ecosystem integrations** - *partly done.* `sayid.data/tap-trace!`
  (`sayid-tap-trace` in Emacs) sends the call tree to `tap>` as plain data, so it
  ends up in Portal, Reveal or Morse, or in CIDER 2.0's `cider-tap` buffer out of
  the box. A small web UI that consumes the data ops is still open.

**Done when:** Sayid has at least one capability (golden-trace or cljs) that is
clearly its own, not a worse version of what FlowStorm or a debugger offers.
*(Met by golden-trace testing.)*

### 6. Retire the legacy text renderer *(parity done; removal planned for 0.10.0)*

**Goal:** finish the data-first migration by removing the server-side text
renderer, so rendering lives entirely in the client.

**Why:** with the Emacs client rendering from the data ops (initiative 3), the
text-output path - `string-output`, the rendered nREPL ops, and the `tamarin`
value-pretty-printer dependency - is now largely legacy. It's the last place the
protocol layer owns presentation, and the biggest chunk of code the data-first
direction makes redundant.

**Approach:**
- *Done.* Checked which rendered ops and Emacs commands are still live. In 0.8.0
  the tree view caught up with the text view: `c d` defs a captured value, `c p`
  pretty-prints one, `c r` copies an expression reproducing the call, and
  `sayid-query-form-at-point` renders in the tree view from
  `sayid-query-form-at-point-data`. `sayid-def-value` and `sayid-gen-instance-expr`
  don't render anything, so they stay.
- What still depends on the server-side renderer:
  - The classic `*sayid*` buffer (`M-x sayid-get-workspace`) and the commands that
    only work there: `sayid-refresh-view` (`sayid-query`), `sayid-query-id` and
    `sayid-query-fn` (the rendered `sayid-query-by-id` and `sayid-query-by-fn`),
    `sayid-get-meta-at-point` and the `sayid-buf-*` commands.
  - The views (`sayid-set-view`, `sayid-toggle-view`, `sayid-get-views`), which
    only the rendered queries apply. They either move to the data ops or go.
  - The fallback in `sayid-query-form-at-point` to the rendered op, for a
    middleware that predates the data op.
  - `sayid-pprint-value`, which backs `c p` in the tree view. It still prints with
    `tamarin`, so it needs another printer first (e.g. `clojure.pprint` or CIDER's
    own).
- The rendered `sayid-show-traced` op has no caller left in the client, so it can
  go with the rest.
- Deprecate the classic buffer's commands in 0.9.0. Then, in 0.10.0, delete
  `string-output` and the rendered ops, and drop `tamarin`.

**Risks:** it's a user-visible change. Some people may rely on the text buffer, and
doc/nrepl-api.md documents the rendered ops for third-party clients. That's why the
deprecation comes a release ahead of the removal.

**Done when:** the middleware returns only data, `tamarin` is gone, and no Emacs
command depends on a server-rendered op.

### 7. Keep up with CIDER 2 and current nREPL *(proposed, 0.9.0)*

**Goal:** Sayid should feel like part of CIDER 2, and its test suite should catch
CIDER and nREPL changes before users do.

**Why:** CIDER 2.0 added features that overlap with Sayid, or that Sayid should
build on: a live `cider-trace` buffer and `cider-list-traced`, a `cider-tap`
buffer, and source navigation that copes with jars (`cider-find-file`,
`cider-jump-to`). CIDER master adds `cider-inspect-diff` on top. nREPL, in turn,
gets a bit stricter with every release. 1.6 deprecated pulling in middleware
through `:requires`/`:expects`, and master nils out empty lists for keys ending in
`?`. As of December 2026 nothing breaks Sayid: the client compiles cleanly and its
specs pass against CIDER master, and the middleware works on a live nREPL 1.8.0
server. But the test setup wouldn't notice if that changed. The dev profile pins
nREPL 1.3.1, Eldev picks the CIDER release rather than the snapshot, and the
middleware tests drive the ops through a recording transport, never a real server.

**Approach:**
- Resolve source locations on the server
  ([#31](https://github.com/clojure-emacs/sayid/issues/31)). Turn a var's
  classpath-relative `:file` into a `file:` or `jar:` URL with `io/resource`, open
  it with `cider-find-file` and `cider-jump-to`, and drop `sayid-find-all-ns-roots`.
  That op infers the source roots from loaded vars, so it fails on a fresh REPL
  and can't reach sources in jars. The tree view and the text buffer can then
  share one jump helper.
- Point the docs at `cider-tap`, which shows what `sayid-tap-trace` and
  `sayid-diff-traces` send with no setup at all. Also compare Sayid with CIDER's
  own tracing, next to the tools.trace comparison. CIDER now covers watching calls
  as they happen, so Sayid's pitch is the recorded, queryable tree, inner tracing
  and golden traces.
- Reply with a clear error to an unknown `action` in `sayid-trace-fn` and
  `sayid-trace-ns`, instead of a `NullPointerException` and a `case` failure.
  doc/nrepl-api.md invites third-party clients, so they should get a proper error.
- Test against what users run. Bump the dev nREPL to 1.8.0, add a test that starts
  a real nREPL server with `wrap-sayid` and talks to it over bencode, and add a CI
  job against the CIDER snapshot that can fail without blocking a merge (like the
  Emacs master one).
- Once CIDER 2.1 is out, show `sayid-diff-traces` in `cider-inspect-diff` instead
  of tapping the raw diff.
- Font-lock traced vars. CIDER highlights vars marked `:orchard.trace/traced` or
  `:orchard.profile/profiled`, so Sayid's vars (marked `:sayid.trace/traced`) get
  nothing. Borrowing orchard's key would make `cider-untrace-all` try to untrace
  Sayid's vars, so the fix belongs in CIDER and cider-nrepl: a way for other tools
  to register their own marker.

**Risks:** clients that read the data ops' `file` field as a path would break on a
URL there, so the URL should go in a new field.

**Done when:** jumping to source works on a fresh REPL and into a dependency's jar,
and CI runs the middleware on a real nREPL server and the client against the
CIDER snapshot.

## Sequencing rationale

```
(1) decouple the core   ─┬─►  (3) data, not strings  ──►  (5) position & extend
     [done]              │         [done]                      [golden traces done]
                         └─►  (4) AST inner tracing  ──►  (6) retire text renderer
                                   [done]                      [parity done]
(2) bound the recording  ────────────────────────────►  (5)
     [done]
(7) keep up with CIDER 2 / nREPL                           [proposed]
```

Initiatives 1-4 are done: the core is decoupled, the recording is bounded, the
protocol returns data, and inner tracing runs off the AST. Golden-trace testing,
the first move of initiative 5, shipped in 0.7.0, so Sayid now has a capability
that's clearly its own. What's left is the last cleanup and keeping up with the
editor. Initiative 7 goes first. It's the one users will notice (jumping to source
just works), and its new tests protect initiative 6, which removes a whole layer
of rendered ops.

## Release plan

This is where things stand as of 2026-12-24.

### 0.9.0

Source navigation and a better fit with CIDER 2. That's initiative 7, except for
the items that wait on CIDER 2.1, plus the deprecation of the classic text
buffer's commands (initiative 6). It ships when CI is green (the CIDER snapshot
job included) and jumping to source works on a fresh REPL and into a dependency's
jar.

### 0.10.0

Data only. That's the rest of initiative 6: give `c p` a printer that isn't
`tamarin`, then delete `string-output`, the rendered ops and `tamarin`. It's a
breaking change for third-party clients of the rendered ops, and 0.9.0 warns them
about it.

### After CIDER 2.1

`sayid-diff-traces` in `cider-inspect-diff`, font-locking for traced vars once
CIDER can take a marker from other tools, capture-time snapshots (the rest of
initiative 2), and whatever the next move for initiative 5 turns out to be.
