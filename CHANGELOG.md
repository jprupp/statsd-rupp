# Changelog for `statsd-rupp`

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to the
[Haskell Package Versioning Policy](https://pvp.haskell.org/).

## [Unreleased]

## 0.8.0 - 2026-12-31

### Changed

- Metrics and sets are kept in `containers` (`Data.Map.Strict`, `Data.Set`)
  and the timing statistics in plain lists, so the package no longer needs
  `unordered-containers` or `vector`. The fields `timings`, `cumsums` and
  `cumsquares` of `TimingStats` are lists, and `Metrics` is a `Map`. Reports
  of one flush now come in the sorted order of the metric keys.

### Removed

- `stack.yaml` and `flake.nix`: those of [jprupp/haskoin](https://github.com/jprupp/haskoin)
  build the package.

## 0.7.0 - 2026-12-15

### Added

- `flake.nix`: the package (its build runs the tests) and a development shell
  (`nix develop`) for Cabal without Hackage.

### Removed

- `catKey` of `System.Metrics.StatsD.Internal`, which nothing used.

### Changed

- `newStatGauge` throws an `IOError` for a negative initial value (a gauge
  never goes below zero; before, the first increment overflowed).
- The test suite is named `spec`, the name `haskell-dev test` runs.
- `Setup.hs` is gone (the build type is Simple), and so are the unneeded
  language pragmas and the template comments of `package.yaml`.
- The Haddock no longer tells the history of versions before 0.6.0.
- The package asks for `base >= 4.16` (GHC 9.2), which `OverloadedRecordDot`
  needs, not `base >= 4.7`.
- `Key` is exported from `System.Metrics.StatsD`, so the pages of the functions
  that take one link to it.
- CI runs through the workflow shared by jprupp's Haskell packages in
  [jprupp/tools](https://github.com/jprupp/tools), with the check of
  `stack.yaml` for local paths (`check-stack-paths`).
- A property of the tests runs 10 cases, set once in `main`; edge cases that
  random inputs reached only by chance are now fixed examples. Five tests that
  repeated others are gone.

## 0.6.0 - 2026-11-15

- Every function runs in plain `IO` instead of any `MonadIO` or
  `MonadUnliftIO` monad. This breaks backwards compatibility. Names and
  argument orders are the same.
- Remove the dependency on `unliftio`. The library now depends on `async` and
  `stm` directly.
- `withStats` closes its UDP socket when it returns. It was left open, so a
  program that opened clients again and again lost a file descriptor each
  time. A handle that outlives the scope still counts and sends nothing.
- Test `withStats` over UDP, and the errors for bad keys and sampling rates.

### Migrating

- Code that already runs in `IO` needs no change.
- Code in another monad has to lift each call: `liftIO (incrementCounter c 1)`.
- `withStats` takes a function in `IO`. To use it from a monad transformer
  stack, run the stack inside that function. With `ReaderT env IO`, for
  example:

  ```haskell
  env <- ask
  liftIO $ withStats cfg $ \stats -> runReaderT (app stats) env
  ```

- Behaviour is unchanged: the same errors are thrown as `IOError`, network
  errors are ignored when sending, and the flushing thread is linked to the
  caller of `withStats`.

## 0.5.0.2 - 2026-11-07

- Lots of documentation.

## 0.5.0.1 - 2025-05-09

- Bump LTS Haskell.
- Simplify author name.

## 0.5.0.0 - 2024-05-22

- Fix namespace not showing up in samples.

## 0.4.0.4 - 2023-09-11

- Relax constraints on values to avoid runtime errors.

## 0.4.0.3 - 2023-09-11

- Show invalid value and key.

## 0.4.0.2 - 2023-09-05

- Flush interval cannot be zero or below.

## 0.4.0.1 - 2023-09-05

- Improve resilience against bad input.

## 0.4.0.0 - 2023-09-04

- Use vectors where pertient.
- Use bytestrings internally.
- Change configuration parameters.
- Code and test refactoring.

## 0.3.0.1 - 2023-09-02

- Ignore IO errors when sending UDP packets to the network.

## 0.3.0.0 - 2023-09-02

- Throw errors instead of returning Maybe when creating metrics sharing a key.

## 0.2.0.0 - 2023-09-02

- Fix gauges.

## 0.1.0.0 - 2023-09-02

- Initial release.
