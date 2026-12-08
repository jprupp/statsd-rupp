{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-orphans #-}

import Control.Concurrent.Async (link, withAsync)
import Control.Concurrent.STM
  ( atomically,
    newTQueueIO,
    newTVarIO,
    readTQueue,
    readTVarIO,
    writeTQueue,
    writeTVar,
  )
import Control.Exception (bracket)
import Control.Monad
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as C
import Data.Char
import Data.HashMap.Strict qualified as HashMap
import Data.List (sort)
import Data.Maybe
import Data.Vector qualified as V
import Network.Socket
import Network.Socket.ByteString
import System.Metrics.StatsD
import System.Metrics.StatsD.Internal
import System.Timeout (timeout)
import Test.Hspec
import Test.Hspec.QuickCheck
import Test.Hspec.Runner (configQuickCheckMaxSuccess, defaultConfig, hspecWith)
import Test.QuickCheck

-- | The suite. A property runs 10 cases, not the 100 of QuickCheck, unless
-- the command line says otherwise (@--qc-max-success@): the edges that more
-- cases would meet by chance (each kind of value, a rate of one, a sign, an
-- empty list or one of one timing) are examples of their own.
main :: IO ()
main = hspecWith defaultConfig {configQuickCheckMaxSuccess = Just 10} $ do
  describe "parser" $ do
    prop "formats and parses a report" $ \r ->
      (parseReport . formatReport) r `shouldBe` Just r
    it "writes each kind of value as StatsD does, and reads it back" $
      forM_
        [ (Report "a" (Counter 7) 1.0, "a:7|c"),
          (Report "a" (Counter 0) 0.25, "a:0|c|@0.25"),
          (Report "b" (Gauge 5 False) 1.0, "b:5|g"),
          (Report "b" (Gauge 0 True) 1.0, "b:+0|g"),
          (Report "b" (Gauge (-3) True) 1.0, "b:-3|g"),
          (Report "t" (Timing 12) 0.5, "t:12|ms|@0.5"),
          (Report "s" (Set "x.y") 1.0, "s:x.y|s")
        ]
        $ \(r, line) -> do
          formatReport r `shouldBe` line
          parseReport line `shouldBe` Just r
    it "refuses a rate of one or none, a bad key, and an unknown type" $
      forM_ ["a:7|c|@1.0", "a:7|c|@0", "a:7|c|0.5", "a b:7|c", "a:7|x", "a:-7|c", "a:7", "a:7|c|@0.5|z"] $ \line ->
        (line, parseReport line :: Maybe Report) `shouldBe` (line, Nothing)
  describe "statistics" $ do
    prop "calculates timing lengths" $ \ps -> do
      let ts = makeTimingStats ps
      length ts.timings `shouldBe` length ps
    prop "calculates p75 and p95 timing lengths" $ \ps -> do
      let ts = makeTimingStats ps
      length (trimPercentile 95 ts).timings `shouldBe` length (percent 95 ps)
      length (trimPercentile 75 ts).timings `shouldBe` length (percent 75 ps)
    prop "computes median" $ \ps ->
      not (null ps) ==> do
        let ts = makeTimingStats ps
        median ts `shouldBe` med ps
    prop "computes p75 and p95 median" $ \ps ->
      2 <= length ps ==> do
        let ts = makeTimingStats ps
        median (trimPercentile 95 ts) `shouldBe` med (percent 95 ps)
        median (trimPercentile 75 ts) `shouldBe` med (percent 75 ps)
    prop "computes mean" $ \ps ->
      not (null ps) ==> do
        let ts = makeTimingStats ps
        mean ts `shouldBe` mea ps
    prop "computes p75 and p95 mean" $ \ps ->
      2 <= length ps ==> do
        let ts = makeTimingStats ps
        mean (trimPercentile 95 ts) `shouldBe` mea (percent 95 ps)
        mean (trimPercentile 75 ts) `shouldBe` mea (percent 75 ps)
    prop "computes stdev" $ \ps ->
      not (null ps) ==> do
        let ts = makeTimingStats ps
        stdev ts `shouldBe` std ps
    prop "computes sums" $ \ps ->
      not (null ps) ==> do
        let ts = makeTimingStats ps
        V.last ts.cumsums `shouldBe` sum ps
    prop "computes p75 and p95 sums" $ \ps ->
      2 <= length ps ==> do
        let ts = makeTimingStats ps
        V.last (trimPercentile 95 ts).cumsums `shouldBe` sum (percent 95 ps)
        V.last (trimPercentile 75 ts).cumsums `shouldBe` sum (percent 75 ps)
    prop "computes sum of squares" $ \ps ->
      not (null ps) ==> do
        let ts = makeTimingStats ps
        V.last ts.cumsquares `shouldBe` sumsq ps
    prop "computes p75 and p95 sum of squares" $ \ps ->
      2 <= length ps ==> do
        let ts = makeTimingStats ps
        V.last (trimPercentile 95 ts).cumsquares `shouldBe` sumsq (percent 95 ps)
        V.last (trimPercentile 75 ts).cumsquares `shouldBe` sumsq (percent 75 ps)
    it "takes no timing, one, and both sides of the median" $ do
      let stats = makeTimingStats
      median (stats []) `shouldBe` 0
      length (stats []).timings `shouldBe` 0
      (median (stats [7]), mean (stats [7]), stdev (stats [7])) `shouldBe` (7, 7, 0)
      median (stats [9, 3]) `shouldBe` 6
      median (stats [9, 1, 3]) `shouldBe` 3
      -- a percentile of too few timings leaves none, or the lowest
      length (trimPercentile 95 (stats [7])).timings `shouldBe` 0
      (trimPercentile 75 (stats [9, 3])).timings `shouldBe` V.fromList [3]
      V.last (trimPercentile 95 (stats [4, 2, 2])).cumsquares `shouldBe` 8
  describe "client" $ do
    it "sends samples and statistics over UDP" $ do
      withUdpServer $ \(port, receive) -> do
        let cfg = testConfig {statsdServer = "127.0.0.1", statsdPort = port}
            sent = Report "comets" (Counter 7) 1.0
            flushed = Report "stats.counters.comets.count" (Counter 7) 1.0
            -- A flush may come before the increment and report a count of
            -- zero, so wait for the reports wanted instead of the first ones.
            wait [] = return ()
            wait rs = receive >>= \r -> wait (filter ((/= r) . Just) rs)
        withStats cfg $ \stats -> do
          c <- newStatCounter stats "comets" 1
          incrementCounter c 7
          timeout (5 * 1000 * 1000) (wait [sent, flushed])
            `shouldReturn` Just ()
    it "closes its socket when it is done, and sends nothing after" $ do
      withUdpServer $ \(port, _) -> do
        let cfg = testConfig {statsdServer = "127.0.0.1", statsdPort = port}
        (stats, c) <- withStats cfg $ \stats -> do
          c <- newStatCounter stats "comets" 1
          -- open while the function runs
          void (getPeerName stats.socket)
          return (stats, c)
        getPeerName stats.socket `shouldThrow` anyIOException
        -- a metric that outlives the scope is harmless
        incrementCounter c 1 `shouldReturn` ()
    it "closes its socket when the function fails" $ do
      withUdpServer $ \(port, _) -> do
        let cfg = testConfig {statsdServer = "127.0.0.1", statsdPort = port}
        kept <- newTVarIO Nothing
        withStats cfg (\stats -> atomically (writeTVar kept (Just stats)) >> ioError (userError "stop"))
          `shouldThrow` anyIOException
        Just stats <- readTVarIO kept
        getPeerName stats.socket `shouldThrow` anyIOException
  around (withMockStats testConfig) $ do
    describe "counter" $ do
      it "creates two counters" $ \(stats, _) -> do
        _ <- newStatCounter stats "planets" 1
        _ <- newStatCounter stats "moons" 1
        return () :: Expectation
      it "refuses an invalid key" $ \(stats, _) ->
        newStatCounter stats "dwarf planets" 1 `shouldThrow` anyIOException
      it "refuses a key that is taken" $ \(stats, _) -> do
        _ <- newStatCounter stats "planets" 1
        newStatGauge stats "planets" 0 `shouldThrow` anyIOException
      it "refuses a negative sampling rate" $ \(stats, _) ->
        newStatCounter stats "planets" (-1) `shouldThrow` anyIOException
      it "reports on two counters" $ \(stats, report) -> do
        planets <- newStatCounter stats "planets" 1
        moons <- newStatCounter stats "moons" 1
        incrementCounter planets 10
        incrementCounter moons 20
        rs <- replicateM 2 report
        let rs' =
              [ Report "planets" (Counter 10) 1.0,
                Report "moons" (Counter 20) 1.0
              ]
        rs `shouldMatchList` rs'
      it "filters reported samples" $ \(stats, report) -> do
        c <- newStatCounter stats "moons" 4
        let counts = [11 .. 30]
        forM_ counts (incrementCounter c)
        rs <- replicateM 5 report
        let rs' =
              [ Report "moons" (Counter x) 0.25
              | (i, x) <- zip [(1 :: Int) ..] counts,
                i `mod` 4 == 0
              ]
        rs `shouldMatchList` rs'
        r <- report
        r.key `shouldNotBe` "moons"
      it "reports stats" $ \(stats, report) -> do
        c <- newStatCounter stats "planets" 4
        replicateM_ 20 (incrementCounter c 10)
        replicateM_ 5 report
        do
          rs <- replicateM 2 report
          let rs' =
                [ Report "stats.counters.planets.count" (Counter 200) 1.0,
                  Report "stats.counters.planets.rate" (Counter 4000) 1.0
                ]
          rs `shouldMatchList` rs'
        do
          rs <- replicateM 2 report
          let rs' =
                [ Report "stats.counters.planets.count" (Counter 0) 1.0,
                  Report "stats.counters.planets.rate" (Counter 0) 1.0
                ]
          rs `shouldMatchList` rs'
    describe "timing" $ do
      it "reports events" $ \(stats, report) -> do
        let timings = [51 .. 55]
        t <- newStatTiming stats "trips" 1
        forM_ timings (addTiming t)
        rs <- replicateM (length timings) report
        let rs' = map (\n -> Report "trips" (Timing n) 1.0) timings
        rs `shouldMatchList` rs'
      it "reports empty stats" $ \(stats, report) -> do
        _ <- newStatTiming stats "holes" 1
        replicateM_ 2 $ do
          let rs' =
                [ Report "stats.timers.holes.count" (Counter 0) 1.0,
                  Report "stats.timers.holes.count_ps" (Counter 0) 1.0,
                  Report "stats.timers.holes.count_90" (Counter 0) 1.0,
                  Report "stats.timers.holes.count_95" (Counter 0) 1.0
                ]
          rs <- replicateM (length rs') report
          rs `shouldMatchList` rs'
      it "filters reported samples" $ \(stats, report) -> do
        let timings = [1001 .. 2000]
        t <- newStatTiming stats "cats" 100
        forM_ timings (addTiming t)
        rs <- replicateM 10 report
        let rs' =
              [ Report "cats" (Timing x) 0.01
              | (i, x) <- zip [(1 :: Int) ..] timings,
                i `mod` 100 == 0
              ]
        rs `shouldMatchList` rs'
      it "reports stats" $ \(stats, report) -> do
        let timings = [5 .. 1500]
        t <- newStatTiming stats "kittens" 0
        forM_ timings (addTiming t)
        let l = length timings
            r k v = Report ("stats.timers.kittens." <> k) v 1.0
        do
          let rs' =
                [ r "count" (Counter l),
                  r "count_ps" (Counter (l * 20)),
                  r "std" (Timing 432),
                  r "mean" (Timing 752),
                  r "lower" (Timing 5),
                  r "upper" (Timing 1500),
                  r "sum" (Timing 1125740),
                  r "sum_squares" (Timing 1126125220),
                  r "median" (Timing 752),
                  r "count_95" (Counter 1421),
                  r "mean_95" (Timing 715),
                  r "lower_95" (Timing 5),
                  r "upper_95" (Timing 1425),
                  r "sum_95" (Timing 1016015),
                  r "sum_squares_95" (Timing 965562395),
                  r "median_95" (Timing 715),
                  r "count_90" (Counter 1346),
                  r "mean_90" (Timing 677),
                  r "lower_90" (Timing 5),
                  r "upper_90" (Timing 1350),
                  r "sum_90" (Timing 911915),
                  r "sum_squares_90" (Timing 821036445),
                  r "median_90" (Timing 677)
                ]
          rs <- replicateM (length rs') report
          rs `shouldMatchList` rs'
        do
          let rs' =
                concatMap
                  (replicate 2)
                  [ r "count" (Counter 0),
                    r "count_ps" (Counter 0),
                    r "count_90" (Counter 0),
                    r "count_95" (Counter 0)
                  ]
          rs <- replicateM (length rs') report
          rs `shouldMatchList` rs'
    describe "gauge" $ do
      it "reports set events" $ \(stats, report) -> do
        let gauges = [51 .. 55]
        g <- newStatGauge stats "speed" 50
        forM_ gauges (setGauge g)
        rs <- replicateM (length gauges) report
        let rs' = map (\n -> Report "speed" (Gauge n False) 1.0) gauges
        rs `shouldMatchList` rs'
      it "reports stats" $ \(stats, report) -> do
        let gauges = [51 .. 55]
        g <- newStatGauge stats "radius" 50
        r <- report
        r `shouldBe` Report "stats.gauges.radius" (Gauge 50 False) 1.0
        forM_ gauges (setGauge g)
        replicateM_ (length gauges) report
        rs <- replicateM 2 report
        let rs' =
              replicate 2 $
                Report "stats.gauges.radius" (Gauge 55 False) 1.0
        rs `shouldMatchList` rs'
      it "increments and decrements value" $ \(stats, report) -> do
        g <- newStatGauge stats "breadth" 50
        let sk = "breadth"
            tk = "stats.gauges.breadth"
            r k v t = Report k (Gauge v t) 1.0
        incrementGauge g 5
        report `shouldReturn` r sk 5 True
        report `shouldReturn` r tk 55 False
        incrementGauge g (-10)
        report `shouldReturn` r sk (-10) True
        report `shouldReturn` r tk 45 False
        decrementGauge g 50
        report `shouldReturn` r sk (-50) True
        report `shouldReturn` r tk 0 False
        decrementGauge g (-25)
        report `shouldReturn` r sk 25 True
        report `shouldReturn` r tk 25 False
        incrementGauge g maxBound
        report `shouldReturn` r sk maxBound True
        report `shouldReturn` r tk maxBound False
        decrementGauge g minBound
        report `shouldReturn` r sk minBound True
        report `shouldReturn` r tk 0 False
        incrementGauge g maxBound
        report `shouldReturn` r sk maxBound True
        report `shouldReturn` r tk maxBound False
        decrementGauge g 5
        report `shouldReturn` r sk (-5) True
        report `shouldReturn` r tk (maxBound - 5) False
    describe "set" $ do
      it "reports events" $ \(stats, report) -> do
        let set = ["one", "two", "three", "three"]
        s <- newStatSet stats "potatoes"
        forM_ set (newSetElement s)
        rs <- replicateM (length set) report
        let rs' = map (\x -> Report "potatoes" (Set (C.pack x)) 1.0) set
        rs `shouldMatchList` rs'
      it "reports stats" $ \(stats, report) -> do
        let set = ["two", "three", "one", "two", "three", "three"]
        s <- newStatSet stats "bananas"
        forM_ set (newSetElement s)
        let rs' =
              [ Report "stats.sets.bananas.count" (Counter 3) 1.0,
                Report "stats.sets.bananas.count" (Counter 0) 1.0
              ]
        rs <- replicateM (length set + length rs') report
        rs `shouldEndWith` rs'

withMockStats :: StatConfig -> ((Stats, IO Report) -> IO a) -> IO a
withMockStats cfg go =
  withMockSockets $ \(s1, s2) -> do
    q <- newTQueueIO
    withAsync (fwd s2 q) $ \a1 -> do
      link a1
      m <- newTVarIO HashMap.empty
      let s = newStats cfg {appendNewline = True} m s1
      withAsync (statsLoop s) $ \a2 -> do
        link a2
        go (s, atomically (readTQueue q))
  where
    fwd s2 q = forever $ do
      bs <- C.lines <$> recv s2 (2 ^ (20 :: Int))
      let rs = map (fromJust . parseReport) bs
      mapM_ (atomically . writeTQueue q) rs

withMockSockets :: ((Socket, Socket) -> IO a) -> IO a
withMockSockets =
  bracket
    (socketPair AF_UNIX Stream 0)
    (\(s1, s2) -> close s1 >> close s2)

-- | Listen for UDP on a free local port. Passes the port and an action that
-- waits for a packet and parses it as a report.
withUdpServer :: ((Int, IO (Maybe Report)) -> IO a) -> IO a
withUdpServer go =
  bracket (socket AF_INET Datagram defaultProtocol) close $ \sock -> do
    bind sock (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
    port <- socketPort sock
    go (fromIntegral port, parseReport <$> recv sock 4096)

testConfig :: StatConfig
testConfig = defStatConfig {flushInterval = 50}

med :: [Int] -> Int
med ls
  | odd (length ls) =
      sort ls !! (length ls `div` 2)
  | otherwise =
      let ix = length ls `div` 2
          x = sort ls !! ix
          y = sort ls !! (ix - 1)
       in (x + y) `div` 2

mea :: [Int] -> Int
mea ls = sum ls `div` length ls

sumsq :: [Int] -> Int
sumsq = sum . map (\x -> x * x)

percent :: Int -> [Int] -> [Int]
percent pc ls = take (length ls * pc `div` 100) (sort ls)

std :: [Int] -> Int
std ls =
  let l = fromIntegral (length ls)
      ds = map (subtract (mea ls)) ls
      s = fromIntegral $ sumsq ds :: Double
      v = s / l
   in round (sqrt v)

genValidString :: Gen ByteString
genValidString =
  C.pack <$> listOf1 (arbitraryASCIIChar `suchThat` isValidChar)

isValidChar :: Char -> Bool
isValidChar c =
  isAscii c && (isAlpha c || isNumber c || isWhitelist c)
  where
    isWhitelist = flip elem (".-_" :: [Char])

genRate :: Gen Double
genRate = arbitrary `suchThat` \n -> n > 0.0 && n <= 1.0

genNatural :: Gen Int
genNatural = arbitrary `suchThat` (0 <=)

instance Arbitrary Value where
  arbitrary =
    oneof [counter, gauge, timing, set]
    where
      counter = Counter <$> genNatural
      timing = Timing <$> genNatural
      set = Set <$> genValidString
      gauge = do
        t <- arbitrary
        v <- if t then arbitrary else genNatural
        return $ Gauge v t

instance Arbitrary Report where
  arbitrary = do
    key <- genValidString
    value <- arbitrary
    rate <- case value of
      Counter {} -> genRate
      Gauge {} -> pure 1.0
      Timing {} -> genRate
      Set {} -> pure 1.0
    return $ Report key value rate
