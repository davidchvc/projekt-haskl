-- | Building the final test report and computing statistics.
--
-- This module assembles a 'TestReport' from the results of test execution,
-- computes aggregate statistics, and builds the per-category success-rate
-- histogram.
module SOLTest.Report
  ( buildReport,
    groupByCategory,
    computeStats,
    computeHistogram,
    rateToBin,
  )
where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import SOLTest.Types

-- ---------------------------------------------------------------------------
-- Top-level report assembly
-- ---------------------------------------------------------------------------

-- | Assemble the complete 'TestReport'.
--
-- Parameters:
--
-- * @discovered@ – all 'TestCaseDefinition' values that were successfully parsed.
-- * @unexecuted@ – tests that were not executed for any reason (filtered, malformed, etc.).
-- * @executionResults@ – 'Nothing' in dry-run mode; otherwise the map of test
--   results keyed by test name.
-- * @selected@ – the tests that were selected for execution (used for stats).
-- * @foundCount@ – total number of @.test@ files discovered on disk.
buildReport ::
  [TestCaseDefinition] ->
  Map String UnexecutedReason ->
  Maybe (Map String TestCaseReport) ->
  [TestCaseDefinition] ->
  Int ->
  TestReport
buildReport discovered unexecuted mResults selected foundCount =
  let mCategoryResults = fmap (groupByCategory selected) mResults
      stats = computeStats foundCount (length discovered) (length selected) mCategoryResults
   in TestReport
        { trDiscoveredTestCases = discovered,
          trUnexecuted = unexecuted,
          trResults = mCategoryResults,
          trStats = stats
        }

-- ---------------------------------------------------------------------------
-- Grouping and category reports
-- ---------------------------------------------------------------------------

-- | Group a flat map of test results into a map of 'CategoryReport' values,
-- one per category.
--
-- The @definitions@ list is used to look up each test's category and points.
--

-- | Seskupí výsledky testů do CategoryReport per kategorie.
-- Iteruje přes definitions pomocí foldl, pro každý test vyhledá výsledek
-- v results přes Map.lookup. Pokud existuje, aktualizuje nebo vytvoří CategoryReport
-- pro danou kategorii — přičte body a vloží výsledek do crTestResults.
groupByCategory ::
  [TestCaseDefinition] ->
  Map String TestCaseReport ->
  Map String CategoryReport
groupByCategory definitions results =
  let foldFn acc def =
        case Map.lookup (tcdName def) results of
          Nothing -> acc
          Just rep ->
            let cat = tcdCategory def
                pts = tcdPoints def
                passed = case tcrResult rep of
                  Passed -> True
                  _ -> False
                existing = Map.findWithDefault (CategoryReport 0 0 Map.empty) cat acc
                newTotal = crTotalPoints existing + pts
                newPassed = crPassedPoints existing + (if passed then pts else 0)
                newResults = Map.insert (tcdName def) rep (crTestResults existing)
             in Map.insert cat (CategoryReport newTotal newPassed newResults) acc
   in foldl foldFn Map.empty definitions

-- ---------------------------------------------------------------------------
-- Statistics
-- ---------------------------------------------------------------------------

-- | Compute the 'TestStats' from available information.
--

-- | Sestaví TestStats z dostupných hodnot.
-- Počet úspěšných testů spočítá rozbalením mCategoryResults — sebere všechny
-- TestCaseReport přes concatMap a filtruje ty s výsledkem Passed.
-- Histogram deleguje na computeHistogram, v dry-run módu vrátí prázdný.
computeStats ::
  -- | Total @.test@ files found on disk.
  Int ->
  -- | Number of successfully parsed tests.
  Int ->
  -- | Number of tests selected after filtering.
  Int ->
  -- | Category reports (Nothing in dry-run mode).
  Maybe (Map String CategoryReport) ->
  TestStats
computeStats foundCount loadedCount selectedCount mCategoryResults =
  let passedCount = case mCategoryResults of
        Just catMap ->
          let allReports = concatMap (Map.elems . crTestResults) (Map.elems catMap)
           in length (filter (\r -> tcrResult r == Passed) allReports)
        Nothing -> 0
      histogram = case mCategoryResults of
        Just catMap -> computeHistogram catMap
        Nothing -> emptyHist
   in TestStats
        { tsFoundTestFiles = foundCount,
          tsLoadedTests = loadedCount,
          tsSelectedTests = selectedCount,
          tsPassedTests = passedCount,
          tsHistogram = histogram
        }
  where
    emptyHist = Map.fromList [(rateToBin (fromIntegral (i :: Int) / 10), 0) | i <- [0 .. 9]]

-- ---------------------------------------------------------------------------
-- Histogram
-- ---------------------------------------------------------------------------

-- | Compute the success-rate histogram from the category reports.
--
-- For each category, the relative pass rate is:
--
-- @rate = passed_test_count \/ total_test_count@
--
-- The rate is mapped to a bin key (@\"0.0\"@ through @\"0.9\"@) and the count
-- of categories in each bin is accumulated. All ten bins are always present in
-- the result, even if their count is 0.
--

-- | Sestaví histogram úspěšnosti kategorií.
-- Začíná s emptyHist, pak přes Map.foldl
-- pro každou kategorii spočítá rate = passed/total a inkrementuje příslušný bin
-- přes Map.insertWith +
computeHistogram :: Map String CategoryReport -> Map String Int
computeHistogram categories = Map.foldl' updateBin emptyHist categories
  where
    emptyHist = Map.fromList [(rateToBin (fromIntegral (i :: Int) / 10), 0) | i <- [0 .. 9]]
    updateBin acc cat =
      let total = crTotalPoints cat
          passed = crPassedPoints cat
          rate = if total == 0 then 1.0 else fromIntegral passed / fromIntegral total
       in Map.insertWith (+) (rateToBin rate) 1 acc

-- | Map a pass rate in @[0, 1]@ to a histogram bin key.
--
-- Bins are defined as @[0.0, 0.1)@, @[0.1, 0.2)@, ..., @[0.9, 1.0]@.
-- A rate of exactly @1.0@ maps to the @\"0.9\"@ bin.
rateToBin :: Double -> String
rateToBin rate =
  let binIndex = min 9 (floor (rate * 10) :: Int)
      -- Format as "0.N" for bin index N
      whole = binIndex `div` 10
      frac = binIndex `mod` 10
   in show whole ++ "." ++ show frac
