# AGENTS.md — Regenesca

## Build system: Deder (NOT SBT)

- Install: `brew install sake92/tap/deder`
- Build config: `deder.pkl` (Pkl format)
- Scala version: **2.13.18** (compilation and runtime)

### Commands

| Task | Command |
|------|---------|
| Compile | `deder exec -t compile` |
| Run tests | `deder exec -t test` |
| Publish local | `deder exec -t publishLocal` |
| Run hello example | `deder exec -t run -m helloExample` |
| Run migration example | `deder exec -t run -m migrationExample` |
| Clean | `deder clean` |

## Architecture

- **Package:** `ba.sake.regenesca`
- **Language:** Scala 2.13 (Scala 2 source, not Scala 3)
- **Dependencies:** Scalameta (AST), Scalafix-core 0.14.2 (patch-based rewriting)

### Key types

- `RegenescaGenerator` — top-level orchestrator. Takes `SourceMerger`, calls `generate(Seq[GeneratedFileSource])`
- `SourceMerger` — the merge engine. Accepts `mergeDefBodies: Boolean` (default `true`), `ForComprehensionMergeStrategy` (default `PreserveUserExpressions`) and `DefMatchStrategy` (default `BySignatureOrName`)
- `KeepMarkers` — finds `// regenesca: keep` comments; marked stats/cases are matched but not patched, and a lost or invalid marker is an error
- `GeneratedFileSource(path: Path, source: Source)` — pairs a file path with a Scalameta `Source` AST

### How merging works

The merger builds Scalafix `Patch` operations (replace, add, addGlobalImport) and applies them via `PatchInternals.tokenPatchApply` to rewrite the *original* token stream. It is **not** string-based — it's structural/AST-level.

Merge rules:
- `extension` — match by param types and at least one common method name; merge members
- `class`/`object`/`package object`/`trait` — merge member bodies recursively; add missing modifiers and parent types (when the user already has parents, a missing first generated parent is not added, it could be a replaced superclass)
- annotations (on definitions, params, type params, enum cases) — match by type; overwrite generated arguments (by name or position), keep the others, also when the definition itself is overwritten; repeated annotations match only as a whole
- abstract `def`/`val`/`var`/`type`/`given` — match like the concrete ones; overwrite
- secondary constructor — match by param types; keep (or overwrite if `mergeDefBodies=false`)
- `def` — match by full signature, then by unique name (`DefMatchStrategy.BySignature` turns the latter off, so a changed signature is added as an overload); merge bodies (or overwrite if `mergeDefBodies=false`)
- `val`/`var` — match by name (patterns by all bound names); overwrite; a new one goes before the vals that follow it in the generated code
- class params — match by name; overwrite; a new one goes in its generated position
- code that is not patched keeps its formatting; only new or changed for-comprehensions are laid out
- `enum` — merge header (also missing `derives`) and members like a class; match cases by name (also inside `case A, B`), overwrite them, add new ones in their generated position; cases that are no longer generated stay
- `type` — overwrite entirely
- `given` — match by name, or by type if anonymous; one without params also by type when it was renamed; overwrite
- `import`/`export` — add if not already present (imports: only the missing names, after the last import in the same scope)
- `case` branches — merge by pattern and guard, then by pattern; new ones go in their generated position, and never after a catch-all
- Expressions inside method bodies are preserved (not managed)
- User-added members not in generated source are left untouched

## Tests

- **Framework:** MUnit 1.0.1 (`org.scalameta::munit`)
- **Base class:** `BaseSuite` extends `munit.FunSuite`, provides `assertEqStructure(obtained: String, expected: Source)`
- Tests use Scalameta quasiquotes (`source"..."`) inline — no external fixture files
- `assertEqStructure` compares **AST structure**, not string equality (formatting differences are ignored)
- Idempotency is tested: `merge(merge(first, generated), generated) == merge(first, generated)`
- Test dialect is `Scala34`

## Formatting

- **Scalafmt 3.7.15**, `maxColumn = 120`, `runner.dialect = scala3`
- Note: scalafmt dialect is scala3 but the project compiles as Scala 2.13

## Release

```
./scripts/release.sh <version>
```

The script checks that the version is `X.Y.Z` and the tag doesn't exist yet, then makes an empty "Release X.Y.Z" commit, tags it, and pushes `main` and the tag together.

Pushing a tag triggers `.github/workflows/release.yml` which runs CI tests then publishes to Sonatype (Maven Central).

## CI

- `.github/workflows/ci.yml` — runs on push to `main` and PRs
- Installs deder via Homebrew, then `deder exec -t compile` and `deder exec -t test`
- `continue-on-error: true` is set (noted as temporary)
