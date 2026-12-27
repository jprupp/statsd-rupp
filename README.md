# statsd-rupp

[![Hackage](https://img.shields.io/hackage/v/statsd-rupp.svg)](https://hackage.haskell.org/package/statsd-rupp)
[![License: BSD-3-Clause](https://img.shields.io/badge/license-BSD--3--Clause-blue.svg)](https://github.com/jprupp/statsd-rupp/blob/master/LICENSE)

A [StatsD](https://github.com/statsd/statsd) client for Haskell. It sends
metrics (counters, gauges, timings and sets) over UDP, in two modes that you can
use separately or together:

- **Client**: each sample goes to the StatsD server as it happens, with optional
  sampling.
- **Aggregator**: samples are kept in memory, and once per flush interval the
  library sends statistics (counts, rates, means, medians, percentiles) as a
  StatsD server would. Use it with backends that speak the StatsD line protocol
  but do not aggregate, such as some Graphite and InfluxDB relays: the traffic
  stays constant however busy the program is.

Sending is fire-and-forget and errors are ignored, so a missing StatsD server
never breaks your program. The library was written to monitor
[Haskoin Store](https://github.com/jprupp/haskoin-store).

Links: [API documentation](https://hackage.haskell.org/package/statsd-rupp),
[changelog](CHANGELOG.md), [bug reports](https://github.com/jprupp/statsd-rupp/issues).

Not included: tags (the DogStatsD extension), histogram or distribution types,
TCP, batching of several lines in one packet, and a server.

## Install

Add `statsd-rupp` to your dependencies, in `package.yaml`:

```yaml
dependencies:
  - statsd-rupp
```

or in the `build-depends` of your `.cabal` file. If your Stack snapshot has no
`statsd-rupp` or an older one, add `statsd-rupp-0.6.0` to `extra-deps` in
`stack.yaml`. It needs GHC 9.2 or later (`OverloadedRecordDot`) and has no C
dependencies.

To see what it sends while you develop, listen on UDP port 8125:

```sh
nc -u -l 8125          # some versions need: nc -u -l -p 8125
```

## Quick start

```haskell
import System.Metrics.StatsD

main :: IO ()
main = do
  let cfg = defStatConfig {namespace = "myapp", statsdServer = "127.0.0.1"}
  withStats cfg $ \stats -> do
    requests <- newStatCounter stats "requests" 1 -- send every sample
    latency <- newStatTiming stats "latency" 10 -- send 1 sample in 10
    users <- newStatGauge stats "users" 0 -- start at 0
    visitors <- newStatSet stats "visitors"

    incrementCounter requests 1
    addTiming latency 42
    incrementGauge users 1
    newSetElement visitors "alice"
```

With the default configuration, this sends `myapp.requests:1|c`,
`myapp.users:+1|g` and `myapp.visitors:alice|s` right away. Every second it
also sends the aggregated statistics, such as `myapp.stats.counters.requests.count`
and `myapp.stats.timers.latency.mean` (see [Metric names](#metric-names)).

## How it works

- **`withStats`** resolves the server address, opens a UDP socket and gives your
  function a `Stats` handle, which any thread can use. If aggregation is on, it
  also runs a thread that flushes statistics. All stop when the function
  returns. Everything runs in `IO`; from a monad transformer stack, call the
  functions with `liftIO`.
- **Register once, update cheaply.** Each `newStat*` function creates a metric
  and returns a handle. Updating it is one short STM transaction and at most
  one UDP packet. Keys may contain only ASCII letters, digits, `.`, `_` and `-`.
  A bad or duplicate key, or a bad configuration, fails when you create it (an
  `IOError`, or `error` for the configuration), so a typo shows up at start-up.
- **Sampling saves traffic, not accuracy.** A counter or timing takes a
  sampling rate `n`: with samples on, one reading in `n` is sent, tagged with
  the rate `1/n` (`|@0.100000` for `n = 10`) so that the server can scale it
  up. Use `1` to send everything and `0` to send nothing. Aggregated statistics
  always count every reading.
- **Flushing.** Every `flushInterval` milliseconds, the statistics of every
  metric are sent and reset: counters go back to zero, timings and sets are
  emptied, gauges keep their value.

## Choose the mode

- A real StatsD daemon aggregates for you: set `reportStats = False`, so the
  library is a plain client.
- Your collector stores raw lines: set `reportSamples = False`, so the library
  aggregates and sends nothing between flushes.
- Not sure: leave both on while you find out.

## Metric types

```haskell
c <- newStatCounter stats "jobs.done" 1
incrementCounter c 5

g <- newStatGauge stats "queue.length" 0
setGauge g 10
incrementGauge g 3
decrementGauge g 1

t <- newStatTiming stats "db.query" 1
addTiming t 42 -- whole numbers, normally milliseconds

s <- newStatSet stats "active_users"
newSetElement s userId -- counts distinct elements per flush interval
```

An aggregated gauge never drops below zero and saturates at `maxBound`. In the
StatsD protocol a negative sample means "decrease", so a server reads
`setGauge g (-1)` as a decrement.

## Example: instrumenting a request handler

Start with the four questions that most incidents come down to: how much
traffic, how many errors, how slow, how full.

| Question       | Metric         | Type    |
| -------------- | -------------- | ------- |
| How much?      | `requests`     | counter |
| How many fail? | `errors`       | counter |
| How slow?      | `latency`      | timing  |
| How full?      | `queue.length` | gauge   |

Create the metrics once, at start-up, and pass the handles to the code that
needs them. Sample frequent events and send rare, important ones whole:

```haskell
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ScopedTypeVariables #-}

import Control.Exception (SomeException, throwIO, try)
import GHC.Clock (getMonotonicTimeNSec)
import System.Metrics.StatsD

data Metrics = Metrics
  { requests :: StatCounter,
    errors :: StatCounter,
    latency :: StatTiming,
    queue :: StatGauge
  }

newMetrics :: Stats -> IO Metrics
newMetrics s =
  Metrics
    <$> newStatCounter s "requests" 10 -- busy: send 1 sample in 10
    <*> newStatCounter s "errors" 1 -- rare: send them all
    <*> newStatTiming s "latency" 10
    <*> newStatGauge s "queue.length" 0

handle :: Metrics -> Request -> IO Response
handle m req = do
  incrementCounter m.requests 1
  start <- getMonotonicTimeNSec
  r <- try (serve req)
  end <- getMonotonicTimeNSec
  addTiming m.latency (fromIntegral ((end - start) `div` 1000000))
  case r of
    Left (e :: SomeException) -> incrementCounter m.errors 1 >> throwIO e
    Right resp -> return resp
```

Use a monotonic clock for durations, so that clock adjustments do not give
negative or huge timings. `try` also catches asynchronous exceptions, such as a
timeout; that is wanted here, because the request is still timed and counted,
and `throwIO` lets the exception carry on. Never swallow it.

With aggregation on, alert on `stats.timers.latency.upper_95` (the 95th
percentile) and on the ratio of `stats.counters.errors.count` to
`stats.counters.requests.count`.

## Configuration

Start from `defStatConfig` and override the fields you need.

| Field               | Default       | Meaning                                               |
| ------------------- | ------------- | ----------------------------------------------------- |
| `reportStats`       | `True`        | Aggregate and send statistics every flush interval    |
| `reportSamples`     | `True`        | Send each (sampled) reading as it happens             |
| `namespace`         | `""`          | Prefix for all metric names                           |
| `prefixStats`       | `"stats"`     | Prefix for aggregated statistics, after the namespace |
| `prefixCounter`     | `"counters"`  | Prefix for counter statistics                         |
| `prefixTimer`       | `"timers"`    | Prefix for timing statistics                          |
| `prefixGauge`       | `"gauges"`    | Prefix for gauge statistics                           |
| `prefixSet`         | `"sets"`      | Prefix for set statistics                             |
| `statsdServer`      | `"127.0.0.1"` | StatsD host name or address                           |
| `statsdPort`        | `8125`        | StatsD UDP port                                       |
| `flushInterval`     | `1000`        | Milliseconds between flushes; must be positive        |
| `timingPercentiles` | `[90, 95]`    | Percentiles to compute for timings, each from 1 to 99 |
| `appendNewline`     | `False`       | End each line with a newline, as some servers need    |

`withStats` fails with `error` if a prefix or the namespace is not a valid key,
the flush interval is not positive, a percentile is out of range, or the
server name cannot be resolved.

## Metric names

With `namespace = "myapp"` and the default prefixes:

| What               | Names                                                    |
| ------------------ | -------------------------------------------------------- |
| Samples            | `myapp.<key>`                                            |
| Counter statistics | `myapp.stats.counters.<key>.count`, `.rate` (per second) |
| Gauge statistics   | `myapp.stats.gauges.<key>`                               |
| Set statistics     | `myapp.stats.sets.<key>.count`                           |
| Timing statistics  | `myapp.stats.timers.<key>.<stat>`                        |

Timing statistics are `count`, `count_ps` (per second), `std`, `mean`, `upper`,
`lower`, `sum`, `sum_squares` and `median`. For each percentile `N`, the same
statistics except `count_ps` and `std` are also sent with an `_N` suffix,
computed over the lowest `N`% of the timings: `mean_90` is the mean of the
fastest 90%, `upper_95` is the 95th percentile.

Without a namespace, names start at `stats.` and samples at the key.

## Modules

`System.Metrics.StatsD` is the public API. `System.Metrics.StatsD.Internal`
(aggregation, the line format and its parser) is exposed for the tests and may
change between minor versions.

## Develop

The `stack.yaml` and the Nix flake that build this package are in
[jprupp/haskoin](https://github.com/jprupp/haskoin), which has every package of the
project as a submodule, this one in `repos/statsd-rupp`. In a clone of it:

```sh
stack test statsd-rupp                                       # build and test with Stack
nix build '.?submodules=1#statsd-rupp'                       # the library
nix build '.?submodules=1#checks.x86_64-linux.statsd-rupp'   # the same, with its tests run in Nix's sandbox
nix develop '.?submodules=1#statsd-rupp'                     # a shell with GHC and the dependencies
```

[haskell-dev](https://github.com/jprupp/tools) is the everyday tool: in the folder of this package, `haskell-dev build`,
`haskell-dev test` and `haskell-dev docs` run Cabal in that shell, compiling only what changed; `--stack` runs one of
them with Stack instead.

Nix sees only files that git knows: `git add -N` a new file before building. The flake names the project's binary
cache, `https://packages.haskoin.com/nix`; Nix uses it for a user it trusts, or with `--accept-flake-config`.

`package.yaml` is the source of the package description; change it, not
`statsd-rupp.cabal`, which [hpack](https://github.com/sol/hpack) generates.

The tests (`test/Spec.hs`, [hspec](https://hspec.github.io/) and QuickCheck)
check the line format against its parser, the statistics against simple
reference implementations, and what each metric type sends through a local
socket pair. A property runs 10 cases, set in `main`; pass `--qc-max-success=1000`
to the test program to search longer (`stack test statsd-rupp --test-arguments=...`).

Tools from [jprupp/tools](https://github.com/jprupp/tools):

```sh
haskell-dev docs           # build the Haddock pages and check the comments
haskell-format             # format every Haskell file with ormolu
haskell-release --dry-run  # build, test and pack a release without publishing
```

Pull requests are welcome. Format with [Ormolu](https://github.com/tweag/ormolu),
add tests for the behaviour you change, and describe the change in
`CHANGELOG.md` ([Keep a Changelog](https://keepachangelog.com/en/1.0.0/), with
[PVP](https://pvp.haskell.org/) versions).

## License

BSD 3-Clause; see [LICENSE](LICENSE).
