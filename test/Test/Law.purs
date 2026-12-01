-- | The law check on made-up flows: the totals are the same under every
-- | cut of every grouping (or a fixed selection, past 256 cuts), on 300
-- | well-made flows, and on those of the 400 generated files that are well
-- | made.
module Test.Law (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (sum)
import Data.Traversable (for)
import Effect (Effect)
import Effect.Console (log)
import Effect.Exception (throw)
import Hylograph.Flow.File (FlowFile)
import Hylograph.Flow.File.Law (invariance, problems)
import Test.Generate as Generate

main :: Effect Unit
main = do
  let wellMade = Generate.wellMadeCases 300
  for_' wellMade \i f -> unless (Array.null (problems f)) (throw ("well-made case " <> show i <> " is not well made: " <> show (problems f)))
  cutsRead <- invariantOn "well-made case" wellMade
  let generated = Array.filter (Array.null <<< problems) (Generate.cases 400)
  moreRead <- invariantOn "generated case" generated
  log ("law: totals unchanged under " <> show cutsRead <> " cuts of 300 well-made flows, and " <> show moreRead <> " cuts of the " <> show (Array.length generated) <> " generated files that are well made")

invariantOn :: String -> Array FlowFile -> Effect Int
invariantOn label files = do
  counts <- for (Array.mapWithIndex (\i f -> { i, f }) files) \{ i, f } -> do
    let inv = invariance 256 f
    unless inv.holds (throw (label <> " " <> show i <> ": a cut changes the totals: " <> show (inv.groupings <#> _.differing) <> " against " <> show inv.totals))
    pure (sum (inv.groupings <#> _.read))
  pure (sum counts)

for_' :: Array FlowFile -> (Int -> FlowFile -> Effect Unit) -> Effect Unit
for_' files f = void (for (Array.mapWithIndex (\i x -> { i, x }) files) \r -> f r.i r.x)
