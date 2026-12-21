# Instructions for Claude

## Documentation goes with every change

A change is not finished until the documentation it affects is updated, in the
same commit: `README.md` (examples must still compile; version numbers must
name the current release; keep the configuration and metric-name tables in step
with `StatConfig`, `defStatConfig` and the names the code sends),
`CHANGELOG.md` (under Unreleased, Keep a Changelog format), and the Haddock of
`src` (every new declaration gets one, and comments that the change made wrong
are fixed). If a change needs no documentation update, say so and why.

Write for a human reader: start with what a thing is for, then how to use it;
plain words, short sentences; say what problem it solves and when not to use it.
Keep to the structure the README has.

## Line length

Every line of code, in Haskell, YAML, cabal, workflows, scripts and documentation
examples, is under 120 columns. Split long strings with `unwords [...]`,
`unlines [...]` or string gaps (`\` at the end of a line and at the start of
the next); split long constants such as hex vectors into equal pieces. Leave
a line long only where a tool needs it so (a URL, a lock file) and say why.

## Scripts

Put multi-line scripts in their own files (for example under `scripts/`), not
inside workflows. If one must stay embedded, put one command per line.

## Checks

`haskell-dev docs` must build with no warnings about broken markup. List the
long lines with
`git ls-files '*.hs' '*.yaml' '*.md' | xargs grep -n '.\{120,\}'`.

## Tests rest on events, not on time

A test passes or fails only on an event: a message seen, a thread's state, a
variable the code fills, a count. No sleep-then-look, no "nothing happens
within N ms", no elapsed-time bound, no timeout whose expiry is the pass. A
timeout is a generous backstop whose expiry is a failure; polling in place of
an event backs off from tens of milliseconds to a few hundred. (JP, 21 Dec 2026)
