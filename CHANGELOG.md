# Changelog

## 0.7.16 — 2026-12-14

- Link oatp-proofwidgets from the README now that it is public.

## 0.7.15 — 2026-12-14

- Ship the standard Apache-2.0 license text so GitHub detects it.
- Refresh every first-party dependency to its license-fix release.

## 0.7.14 — 2026-11-20

- Support Lean v4.36.0.

## 0.7.13 — 2026-11-20

- Adopt Lean v4.36.0 and refresh Grip to v0.4.3, Grip JSON to v0.1.9, TPTP to v0.5.10 and Argus
  to v0.5.7.
- Install with Homebrew from the shared `jonaprieto/tap`.

## 0.7.12 — 2026-10-24

- Refresh Grip to v0.4.1, Grip JSON to v0.1.8, TPTP to v0.5.9, Argus to v0.5.6 and TermColor
  REPL to v0.8.9. Grip JSON 0.1.8 decodes unpaired surrogate escapes to U+FFFD instead of
  dropping them or corrupting the next character.
- Lay out declarations one binder group per line.

## 0.7.11 — 2026-09-09

- Refresh TPTP to v0.5.8 for UTF-8 validation and document diagnostics.
- Correct the compiled version and check it without an environment override.

## 0.7.10 — 2026-09-09

- Refresh dependencies and document the contribution policy and package problem.

## 0.7.9 — 2026-09-09

- Remove private-repository instructions and references from the public README.

## 0.7.8 — 2026-09-08

- Refresh first-party dependencies for the Lean 4.33.1 ecosystem releases.

## 0.7.7 — 2026-08-13

- Pin `grip-json` to its newest release and document the direct relationship.

## 0.7.6 — 2026-08-13

- Pin every first-party dependency to its newest released tag.
- Adapt JSON configuration parsing to the standalone `grip-json` package.

## 0.7.5 — 2026-08-13

- Use a local error transformer for recursive Lean formula translation.

## 0.7.4 — 2026-08-13

- Publish the dependency-graph README cleanup.

## 0.7.2 — 2026-08-12

- Adopt Lean v4.33.0 and precommit-lean v0.1.6.

## 0.7.1 — 2026-08-12

- expose effective configuration through the CLI and REPL;
- add deterministic drawer toggles and improve state navigation;
- clarify indexed context editing and empty state sections.

## 0.7.0

- add indexed context editing and deterministic state-drawer toggling;
- add `all` and `first-success` prover run strategies;
- collapse `/help` history entries while keeping full output expandable;
- preserve local and online prover artifacts for each request;
- clarify run status, cached online prover information, and REPL workflow.

## 0.6.0

- use published Git dependencies for Argus `v0.5.0` and TermColor REPL
  `v0.8.1`;
- make OATP application bindings consume typed `KeyContext` values and derive
  displayed aliases from binding specifications;
- keep the live run drawer open while the main input remains focused;
- make command/help completion cover every command and `/help /COMMAND` form;
- keep transcript command text at command-level highlighting instead of
  coloring prose as TPTP roles/formats;
- add executable, help, keymap-conflict, and run-drawer regression gates.

## 0.5.1

- retain the prior release notes in repository history.
