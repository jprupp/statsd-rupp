---
name: statsd-rupp
description: Work on statsd-rupp. Use before any change, review or release of this package, above all to its metric names or configuration.
---
# statsd-rupp

## Rules

- Keep the README's metric tables in step with the code.

The tables of configuration and metric names in `README.md` follow `StatConfig`, `defStatConfig` and the names that
the code sends.

The general workflows are the [skills of jprupp/haskoin](https://github.com/jprupp/haskoin/tree/master/.agents/skills): `feature`, `run-tests`,
`merge-feature` and `release`.
