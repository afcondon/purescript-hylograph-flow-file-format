-- | The law check: a function of the file alone.
-- |
-- | THE BALANCE. For every element (item and step) and every quantity the
-- | law conserves:
-- |
-- | ```
-- | residual = inflow + supplied - outflow - kept
-- | ```
-- |
-- | where a step's inflow is what the wires reading into it carry and its
-- | outflow what the wires it writes carry; an item's inflow is what is
-- | written to it and its outflow what is read from it; `supplied` and
-- | `kept` are what the element declares. Under `ConservesExactly` an
-- | element passes when its residual is nought; under `ConservesWithin`,
-- | when it is no more than the tolerance either way. Under
-- | `ConservesNothing` there is no balance; the law is that every item read
-- | is written by a step, or is declared given.
-- |
-- | THE TOTAL. For each conserved quantity: what is supplied in all, what is
-- | kept in all, and the residuals added up. Read from the flow through a
-- | cut, the same three figures come out for every cut of every grouping:
-- | `collapse` keeps every payload (a closed group's step carries all it
-- | shuts in), and a wire inside a group adds to one element's inflow what
-- | it adds to another's outflow. `throughCut` reads them from the
-- | collapsed flow and not from the finest one, so the invariance is
-- | checked, not assumed (`invariance`). A closed group's residual is the
-- | sum of the residuals of what it shuts in, which is why a group with a
-- | failing member can pass: the fault is shown where it is, at the finest
-- | cut.
module Hylograph.Flow.File.Law
  ( Tally(..)
  , tallyOf
  , amountOf
  , tallied
  , withTallies
  , Facts
  , Balance
  , Total
  , Verdict
  , check
  , throughCut
  , verdictOf
  , Cuts
  , cutsOf
  , Invariance
  , invariance
  , Problem(..)
  , problems
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (foldl, foldMap, product)
import Data.Int as Int
import Data.Number as Number
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import Hylograph.Flow (ElementKey(..), Flow(..), ItemId, WireId(..))
import Hylograph.Flow as Flow
import Hylograph.Flow.File (FlowFile(..), GroupIdentifier, ItemDeclaration, ItemIdentifier(..), StepDeclaration, Law(..), Measure, Member(..), Provenance(..), QuantityName, SourceIdentifier, StepIdentifier(..), lawQuantities)
import Hylograph.Flow.File.Amount (Amount, absolute)
import Hylograph.Flow.File.Amount as Amount
import Hylograph.Flow.File.Convert (groupId, toFlow, toGrouping)
import Hylograph.Flow.Grouping (Collapsed(..), CollapsedItem(..), collapse)
import Hylograph.Flow.Grouping as Grouping

-- | Figures added up, quantity by quantity. Two wires merged carry what
-- | both carried.
newtype Tally = Tally (Map QuantityName Amount)

derive instance Eq Tally

instance Show Tally where
  show (Tally m) = "(Tally " <> show (Map.toUnfoldable m :: Array (Tuple QuantityName Amount)) <> ")"

instance Semigroup Tally where
  append (Tally a) (Tally b) = Tally (Map.unionWith (<>) a b)

instance Monoid Tally where
  mempty = Tally Map.empty

tallyOf :: Array Measure -> Tally
tallyOf = foldMap \m -> Tally (Map.singleton m.quantity m.amount)

amountOf :: QuantityName -> Tally -> Amount
amountOf q (Tally m) = fromMaybe Amount.zero (Map.lookup q m)

-- | What an element declares, added up: what it supplies, what it keeps,
-- | and whether it is given (an item taken from outside).
type Facts = { supplied :: Tally, kept :: Tally, given :: Boolean }

-- | The file's flow with each element's declaration and each wire's
-- | figures added up: what a picture draws, and what `collapse` can merge
-- | (a `Tally` is a `Semigroup`; a wire's declaration is not).
withTallies :: FlowFile -> Flow ItemDeclaration StepDeclaration Tally
withTallies file = Flow.mapPayloads identity identity (\w -> tallyOf w.carried) (toFlow file)

-- | The file's flow with each element's facts and each wire's figures.
tallied :: FlowFile -> Flow Facts Facts Tally
tallied file = Flow.mapPayloads
  (\it -> { supplied: tallyOf it.supplies, kept: tallyOf it.keeps, given: it.provenance == Given })
  (\st -> { supplied: tallyOf st.supplies, kept: tallyOf st.keeps, given: false })
  (\w -> tallyOf w.carried)
  (toFlow file)

type Balance =
  { element :: ElementKey
  , quantity :: QuantityName
  , inflow :: Amount
  , outflow :: Amount
  , supplied :: Amount
  , kept :: Amount
  , residual :: Amount
  , within :: Boolean
  }

type Total = { quantity :: QuantityName, supplied :: Amount, kept :: Amount, residual :: Amount }

-- | `balances`: every element and conserved quantity, items first, in the
-- | flow's order, then quantity by quantity. `failures`: those not within
-- | the law. `worst`: for each quantity, the balance whose residual is
-- | largest either way (the first, on a tie). `unwritten`: under
-- | `ConservesNothing`, the items read and neither written nor given.
type Verdict =
  { law :: Law
  , holds :: Boolean
  , balances :: Array Balance
  , failures :: Array Balance
  , worst :: Array Balance
  , totals :: Array Total
  , unwritten :: Array ItemId
  }

-- | The law, at the finest cut.
check :: FlowFile -> Verdict
check file@(FlowFile f) = verdictOf f.law (tallied file)

-- | The law through a cut: `forest` (a grouping's members) with the groups
-- | in `closed` drawn shut.
throughCut :: FlowFile -> Array Member -> Set GroupIdentifier -> Verdict
throughCut file@(FlowFile f) forest closed =
  verdictOf f.law
    ( Flow.mapPayloads onItem onStep identity
        (collapse (toGrouping <$> forest) (Set.map groupId closed) (tallied file))
    )
  where
  onItem = case _ of
    KeptItem facts -> facts
    -- what a summary stands for is inside its group, and counted there
    Summary _ _ -> { supplied: mempty, kept: mempty, given: false }
  onStep = case _ of
    Kept facts -> facts
    Closed _ inside ->
      let
        all = inside.steps <> inside.items
      in
        { supplied: foldMap _.supplied all, kept: foldMap _.kept all, given: false }

-- | The law over any flow of facts and figures (the file's, or one through
-- | a cut).
verdictOf :: Law -> Flow Facts Facts Tally -> Verdict
verdictOf law (Flow f) =
  { law
  , holds: Array.null failures && Array.null unwritten
  , balances
  , failures
  , worst
  , totals
  , unwritten
  }
  where
  quantities = lawQuantities law
  tolerance q = case law of
    ConservesWithin ts -> fromMaybe Amount.zero (_.tolerance <$> Array.find (\t -> t.quantity == q) (NonEmptyArray.toArray ts))
    _ -> Amount.zero

  -- per element, what enters it and what leaves it by wires
  entering = Map.fromFoldableWith (<>) $ f.wires <#> \w -> case w.id of
    Reads _ s _ -> Tuple (StepKey s) w.payload
    Writes _ _ i -> Tuple (ItemKey i) w.payload
  leaving = Map.fromFoldableWith (<>) $ f.wires <#> \w -> case w.id of
    Reads i _ _ -> Tuple (ItemKey i) w.payload
    Writes s _ _ -> Tuple (StepKey s) w.payload
  on key m = fromMaybe mempty (Map.lookup key m)

  elements = (f.items <#> \it -> { key: ItemKey it.id, facts: it.payload }) <> (f.steps <#> \st -> { key: StepKey st.id, facts: st.payload })

  balances = elements >>= \e -> quantities <#> \q ->
    let
      inflow = amountOf q (on e.key entering)
      outflow = amountOf q (on e.key leaving)
      supplied = amountOf q e.facts.supplied
      kept = amountOf q e.facts.kept
      residual = inflow <> supplied <> Amount.negate outflow <> Amount.negate kept
    in
      { element: e.key, quantity: q, inflow, outflow, supplied, kept, residual, within: absolute residual <= tolerance q }

  failures = Array.filter (not <<< _.within) balances

  worst = quantities # Array.mapMaybe \q ->
    foldl
      ( \best b -> case best of
          Just x | absolute x.residual >= absolute b.residual -> best
          _ -> Just b
      )
      Nothing
      (Array.filter (\b -> b.quantity == q) balances)

  totals = quantities <#> \q ->
    let
      mine = Array.filter (\b -> b.quantity == q) balances
    in
      { quantity: q
      , supplied: foldMap _.supplied mine
      , kept: foldMap _.kept mine
      , residual: foldMap _.residual mine
      }

  unwritten = case law of
    ConservesNothing ->
      let
        written = Set.fromFoldable $ f.wires # Array.mapMaybe \w -> case w.id of
          Writes _ _ i -> Just i
          _ -> Nothing
        read = Array.nub $ f.wires # Array.mapMaybe \w -> case w.id of
          Reads i _ _ -> Just i
          _ -> Nothing
        given = Set.fromFoldable (f.items # Array.filter _.payload.given <#> _.id)
      in
        Array.filter (\i -> not (Set.member i written) && not (Set.member i given)) read
    _ -> []

-- ---------------------------------------------------------------------------
-- Cuts
-- ---------------------------------------------------------------------------

-- | The cuts of a grouping: every one, when there are no more than the
-- | limit (`complete`), and otherwise a fixed selection: every group open;
-- | each group shut alone; each outermost group open and all else shut;
-- | every group shut; and as many more drawn at random (from a fixed seed,
-- | so the same each time) as make up the limit. A cut is the set of groups
-- | drawn shut; two sets that shut the same elements are the same cut, so
-- | only sets in which no shut group is under another are counted.
type Cuts = { count :: Number, complete :: Boolean, cuts :: Array (Set GroupIdentifier) }

cutsOf :: Int -> Array Member -> Cuts
cutsOf limit forest =
  if total <= Int.toNumber limit then { count: total, complete: true, cuts: everyCut forest }
  else { count: total, complete: false, cuts: Array.nub (chosen <> drawn) }
  where
  total = countForest forest
  groups = Array.concatMap groupsUnder forest
  alone = groups <#> Set.singleton
  outermost = Set.fromFoldable (Array.concatMap topGroups forest)
  allButOne = Array.concatMap topGroups forest <#> \open -> Set.fromFoldable (Array.concatMap (shutAllBut open) forest)
  shutAllBut open = case _ of
    Group g _ inner
      | g == open -> Array.concatMap topGroups inner
      | otherwise -> [ g ]
    _ -> []
  chosen = [ Set.empty ] <> alone <> allButOne <> [ outermost ]
  drawn = (foldl (\acc _ -> let next = randomCut acc.seed forest in { seed: next.seed, cuts: Array.snoc acc.cuts next.cut }) { seed: 20261201.0, cuts: [] } (Array.replicate (max 0 (limit - Array.length chosen)) unit)).cuts

-- | A cut drawn at random: each group, met from the outside in, shut with
-- | chance one in three (and then nothing under it is met). Park and
-- | Miller's generator, exact in a `Number`.
randomCut :: Number -> Array Member -> { seed :: Number, cut :: Set GroupIdentifier }
randomCut seed0 forest = foldl visit { seed: seed0, cut: Set.empty } forest
  where
  visit acc = case _ of
    Group g _ inner ->
      let
        seed = next acc.seed
      in
        if seed / 2147483647.0 < (1.0 / 3.0) then { seed, cut: Set.insert g acc.cut }
        else foldl visit (acc { seed = seed }) inner
    _ -> acc
  next x = let y = 48271.0 * x in y - 2147483647.0 * floor (y / 2147483647.0)
  floor = Number.floor

countForest :: Array Member -> Number
countForest forest = product (forest <#> countTree)
  where
  countTree = case _ of
    Group _ _ inner -> 1.0 + countForest inner
    _ -> 1.0

everyCut :: Array Member -> Array (Set GroupIdentifier)
everyCut forest = foldl (\acc tree -> do
  a <- acc
  b <- treeCuts tree
  pure (Set.union a b)) [ Set.empty ] forest
  where
  treeCuts = case _ of
    Group g _ inner -> [ Set.singleton g ] <> everyCut inner
    _ -> [ Set.empty ]

groupsUnder :: Member -> Array GroupIdentifier
groupsUnder = case _ of
  Group g _ inner -> [ g ] <> Array.concatMap groupsUnder inner
  _ -> []

topGroups :: Member -> Array GroupIdentifier
topGroups = case _ of
  Group g _ _ -> [ g ]
  _ -> []

-- | For each grouping, how many cuts there are, how many were read, and
-- | the cuts whose totals differ from the finest cut's.
type Invariance =
  { holds :: Boolean
  , totals :: Array Total
  , groupings ::
      Array
        { name :: String
        , count :: Number
        , complete :: Boolean
        , read :: Int
        , differing :: Array { closed :: Set GroupIdentifier, totals :: Array Total }
        }
  }

-- | The total under every cut of every grouping (or, past `limit` cuts in a
-- | grouping, under the selection `cutsOf` makes), against the finest
-- | cut's.
invariance :: Int -> FlowFile -> Invariance
invariance limit file@(FlowFile f) =
  { holds: Array.all (Array.null <<< _.differing) groupings
  , totals: finest
  , groupings
  }
  where
  finest = (check file).totals
  groupings = f.groupings <#> \g ->
    let
      c = cutsOf limit g.forest
      differing = c.cuts # Array.mapMaybe \closed ->
        let
          t = (throughCut file g.forest closed).totals
        in
          if t == finest then Nothing else Just { closed, totals: t }
    in
      { name: g.name, count: c.count, complete: c.complete, read: Array.length c.cuts, differing }

-- ---------------------------------------------------------------------------
-- Well-formedness
-- ---------------------------------------------------------------------------

-- | What keeps a file from being well made, beyond what the parser refuses:
-- | the flow's own problems; a figure of a quantity not declared; a source
-- | not declared; a quantity declared twice; one quantity twice in one list
-- | of figures; a grouping that is not a partition; a run's mark for a step
-- | the flow does not have.
data Problem
  = FlowProblem Flow.Problem
  | UndeclaredQuantity QuantityName
  | UndeclaredSource SourceIdentifier
  | QuantityTwice QuantityName
  | FigureTwice ElementKey QuantityName
  | GroupingProblem String Grouping.GroupingProblem
  | MarkForUnknownStep StepIdentifier

derive instance Eq Problem
instance Show Problem where
  show = case _ of
    FlowProblem p -> "(FlowProblem " <> show p <> ")"
    UndeclaredQuantity q -> "(UndeclaredQuantity " <> show q <> ")"
    UndeclaredSource s -> "(UndeclaredSource " <> show s <> ")"
    QuantityTwice q -> "(QuantityTwice " <> show q <> ")"
    FigureTwice e q -> "(FigureTwice " <> show e <> " " <> show q <> ")"
    GroupingProblem g p -> "(GroupingProblem " <> show g <> " " <> show p <> ")"
    MarkForUnknownStep s -> "(MarkForUnknownStep " <> show s <> ")"

problems :: FlowFile -> Array Problem
problems file@(FlowFile f) =
  (FlowProblem <$> Flow.problems (toFlow file))
    <> (UndeclaredQuantity <$> Array.nub (Array.filter (not <<< flip Set.member declared) (figureQuantities <> lawQuantities f.law)))
    <> (UndeclaredSource <$> Array.nub (Array.filter (not <<< flip Set.member sourceIds) (Array.mapMaybe _.source figures)))
    <> (QuantityTwice <$> twice (f.quantities <#> _.name))
    <> repeatedFigures
    <> (f.groupings >>= \g -> GroupingProblem g.name <$> Grouping.groupingProblems (toGrouping <$> g.forest))
    <> (MarkForUnknownStep <$> Array.nub (Array.filter (not <<< flip Set.member stepIds) (fromMaybe [] (f.run <#> \r -> r.marks <#> _.step))))
  where
  declared = Set.fromFoldable (f.quantities <#> _.name)
  sourceIds = Set.fromFoldable (f.sources <#> _.id)
  stepIds = Set.fromFoldable (f.steps <#> _.id)
  lists =
    (f.items >>= \it -> [ { key: ItemKey (Flow.ItemId (unItem it.id)), figures: it.holds }, { key: ItemKey (Flow.ItemId (unItem it.id)), figures: it.supplies }, { key: ItemKey (Flow.ItemId (unItem it.id)), figures: it.keeps } ])
      <> (f.steps >>= \st -> [ { key: StepKey (Flow.StepId (unStep st.id)), figures: st.supplies }, { key: StepKey (Flow.StepId (unStep st.id)), figures: st.keeps } ])
  figures = (lists >>= _.figures) <> (f.wires >>= _.carries)
  figureQuantities = figures <#> _.quantity
  repeatedFigures = lists >>= \l -> FigureTwice l.key <$> twice (l.figures <#> _.quantity)
  twice :: forall a. Ord a => Array a -> Array a
  twice xs = Array.nub (Array.filter (\x -> Array.length (Array.filter (_ == x) xs) > 1) xs)
  unItem (ItemIdentifier i) = i
  unStep (StepIdentifier s) = s
