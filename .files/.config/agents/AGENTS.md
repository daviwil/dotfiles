# Instructions for every agent session (Claude Code and Codex)

- Don't mention Claude or AI in commit messages.
- Use American English everywhere: prose, docs, comments, commit messages, identifiers and file names. Write `color`, `colors.sgl`, `behavior`, `initialize`, `center`, `license` (noun and verb), not `colour`, `colours.sgl`, `behaviour`, `initialise`, `centre`, `licence`. Write `cancelled` with two l's, as David does. Exception: names you don't control, such as an upstream API, a CSS property or a quoted title, keep their own spelling.

## Scripts in Sigil projects are written in Sigil

In any Sigil project (the Sigil monorepo and every other repo under `~/Projects/Code/sigil`), write new scripts, test harnesses, gates, job drivers and automation with `(sigil shell)`. Don't write new Bash, Python or JavaScript for these. The goal is for Sigil to be as good a scripting language as Bash, Python and JS, or better, and every script you write is evidence for or against that.

Read these before writing a script:
- the guide: `~/Projects/Code/sigil/sigil/docs/guides/shell-scripting.md`, and `docs/guides/shell-cookbook.md` once it exists;
- the API: `~/Projects/Code/sigil/sigil/packages/sigil-shell/` (its README and `src/`);
- known rough edges: `~/Ops/folio/notes/topics/sigil-shell-agent-feedback.md` and `sigil-shell-field-feedback.md`.

When `(sigil shell)` can't do what you need, never fall back to Bash, Python or JS without saying so. Do one of these:
1. Fix it in Sigil, with tests, on your branch, under the normal review rules for Sigil changes. Prefer this when the fix is small.
2. File it as a folio task tagged `sigil-shell-gap`, giving the exact job you were trying to do. Then record a temporary exception in your task note that names the gap.
Either way, add the pattern you needed to the cookbook, or note it for the cookbook.

These exceptions are allowed. Name the one you're using in your task note:
- the script runs before a Sigil toolchain exists (bootstrap, first build);
- the script runs on a host that has no Sigil (Guix system configs, runner provisioning);
- it's a test harness that can't depend on the compiler under test;
- it's JavaScript that loads or runs WebAssembly output (direct-WASM and Wasm runtime tests run in Node by design).

Existing Bash, Python and JS scripts stay until they're rewritten. Small fixes to them in place are fine.

## Sigil code conventions

- `(sigil core)` is implicit. Don't import it explicitly.
- Use hierarchical module namespaces, such as `(cloudflare r2 signing)` or `(slate editor buffers)`. Don't flatten module groups into hyphenated names. Established hyphenated package or procedure names are fine.
- Write readable Sigil, with proper line breaks and consistent indentation. Give substantial bindings, condition branches and body expressions their own lines. Don't compress whole procedures into dense one-line expressions.
- Read the relevant library APIs before using them. Keep reusable infrastructure in shared libraries and product-specific policy in the application.
- Build every command line on `(sigil args)`, and every app's configuration on sigil-config, so the apps feel like one family. If `(sigil args)` lacks something other programs would want too, add it there with tests. Don't write another parser.
- Keep these shared conventions here, not duplicated in each repo's AGENTS.md. Project-specific architecture, commands and exceptions belong in that repo.
