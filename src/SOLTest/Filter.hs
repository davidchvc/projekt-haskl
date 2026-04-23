-- | Filtering test cases by include and exclude criteria.
--
-- The filtering algorithm is a two-phase set operation:
--
-- 1. __Include__: if no include criteria are given, all tests are included;
--    otherwise only tests matching at least one include criterion are kept.
--
-- 2. __Exclude__: tests matching any exclude criterion are removed from the
--    included set.
module SOLTest.Filter
  ( filterTests,
    matchesCriterion,
    matchesAny,
    trimFilterId,
  )
where

import Data.Char (isSpace)
import Data.List (partition)
import SOLTest.Types

-- ---------------------------------------------------------------------------
-- Public API
-- ---------------------------------------------------------------------------

-- | Apply a 'FilterSpec' to a list of test definitions.
--
-- Returns a pair @(selected, filteredOut)@ where:
--
-- * @selected@ are the tests that passed both include and exclude checks.
-- * @filteredOut@ are the tests that were removed by filtering.
--
-- The union of @selected@ and @filteredOut@ always equals the input list.
--
-- | Rozdělí testy na (vybrané, odfiltrované) podle FilterSpec.
-- Vytáhne includes/excludes ze spec, definuje predikát isSelected přes matchesAny
-- a rozdělí seznam pomocí partition.
filterTests ::
  FilterSpec ->
  [TestCaseDefinition] ->
  ([TestCaseDefinition], [TestCaseDefinition])
filterTests spec tests =
  let useRegex = fsUseRegex spec
      includes = fsIncludes spec
      excludes = fsExcludes spec
      isSelected t =
        (null includes || matchesAny useRegex includes t)
          && not (matchesAny useRegex excludes t)
   in partition isSelected tests

-- | Check whether a test matches at least one criterion in the list.
matchesAny :: Bool -> [FilterCriterion] -> TestCaseDefinition -> Bool
matchesAny useRegex criteria test =
  any (matchesCriterion useRegex test) criteria

-- | Check whether a test matches a single 'FilterCriterion'.
--
-- When @useRegex@ is 'False', matching is case-sensitive string equality.
-- When @useRegex@ is 'True', the criterion value is treated as a POSIX
-- regular expression matched against the relevant field(s).
--


-- | Ověří shodu testu s jedním FilterCriterion přes case na konstruktoru.
-- _useRegex je ignorován, regex větev není implementována.
-- ByAny hledá shodu v názvu, kategorii nebo tazích přes any,
-- ByCategory a ByTag porovnávají příslušné pole.
-- Všechny stringy jsou před porovnáním oříznuty přes trimFilterId.
matchesCriterion :: Bool -> TestCaseDefinition -> FilterCriterion -> Bool
matchesCriterion _useRegex test criterion =
  let trimId = trimFilterId
   in case criterion of
        ByAny s ->
          trimId s == tcdName test
            || trimId s == tcdCategory test
            || any (== trimId s) (tcdTags test)
        ByCategory s -> trimId s == tcdCategory test
        ByTag s -> any (== trimId s) (tcdTags test)

-- | Trim leading and trailing whitespace from a filter identifier.
trimFilterId :: String -> String
trimFilterId = reverse . dropWhile isSpace . reverse . dropWhile isSpace
