-- | Flow files made up at random, every kind of law, item, step, wire,
-- | grouping and run mark among them, and every clause the printer may
-- | leave out both left out and written.
module Test.Generate
  ( flowFile
  , cases
  , coverage
  , allMeasures
  , wellMade
  , wellMadeCases
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set (Set)
import Data.Set as Set
import Data.String.CodeUnits as CodeUnits
import Data.Traversable (traverse)
import Hylograph.Flow.File (Connection(..), FlowFile(..), GroupIdentifier(..), ItemIdentifier(..), Law(..), Mark(..), Measure, Member(..), PortIdentifier(..), Provenance(..), Quantity, QuantityName(..), SourceIdentifier(..), StepIdentifier(..), UnitName(..), derivedInputs, derivedOutputs, markWord, marks, unFlowFile)
import Hylograph.Flow.File.Amount (Amount(..))
import Random.LCG (mkSeed)
import Test.QuickCheck.Gen (Gen, chooseInt, elements, evalGen, frequency, oneOf, shuffle, vectorOf)
import Data.Tuple (Tuple(..))

-- | `n` files from a fixed seed, so a failure is the same failure next time.
cases :: Int -> Array FlowFile
cases n = evalGen (vectorOf n flowFile) { newSeed: mkSeed 20261201, size: 10 }

infixr 5 NonEmptyArray.cons' as :|

-- | `n` well-made flows from a fixed seed.
wellMadeCases :: Int -> Array FlowFile
wellMadeCases n = evalGen (vectorOf n wellMade) { newSeed: mkSeed 1202, size: 10 }

pick :: forall a. a -> Array a -> Gen a
pick first rest = elements (first :| rest)

maybeOf :: forall a. Gen a -> Gen (Maybe a)
maybeOf g = frequency (Tuple 1.0 (pure Nothing) :| [ Tuple 1.0 (Just <$> g) ])

-- | Text with whatever a string can hold: quotes, backslashes, new lines,
-- | tabs, letters outside ASCII, a character outside the BMP.
text :: Gen String
text = do
  n <- chooseInt 0 12
  pieces <- vectorOf n (pick "a" [ "b", "Z", " ", "\"", "\\", "\n", "\t", "\r", "é", "→", "😀", ">", ",", "-", "0", "9", ".", "#", "from", "named" ])
  pure (Array.fold pieces)

-- | A bare word: a quantity's name, a unit, a source's identifier. Some
-- | are the format's own keywords.
bareWord :: Gen String
bareWord = do
  first <- pick 'a' [ 'q', 'Z', '_', 'k' ]
  n <- chooseInt 0 6
  rest <- vectorOf n (pick 'a' [ 'b', 'X', '0', '7', '_', '-' ])
  keywordInstead <- chooseInt 0 9
  if keywordInstead == 0 then pick "from" [ "exactly", "within", "nothing", "carries", "note", "given" ]
  else pure (CodeUnits.fromCharArray (Array.cons first rest))

amount :: Gen Amount
amount = Amount <<< Int.toNumber <$> frequency
  ( Tuple 3.0 (chooseInt (-1000) 1000) :|
      [ Tuple 1.0 (chooseInt (-2000000000) 2000000000)
      , Tuple 1.0 (pure 0)
      ]
  ) >>= \(Amount a) -> do
  big <- chooseInt 0 4
  pure (Amount (if big == 0 then a * 1000000.0 else a))

quantities :: Gen (Array Quantity)
quantities = do
  n <- chooseInt 0 4
  names <- vectorOf n bareWord
  pure $ Array.mapWithIndex (\i name -> { name: QuantityName (name <> show i), unit: UnitName ("u" <> show i <> name), places: i `mod` 4 + (if i == 3 then 2 else 0), about: Nothing }) names
    # \qs -> qs

withAbout :: Array Quantity -> Gen (Array Quantity)
withAbout = traverse \q -> do
  about <- maybeOf text
  pure q { about = about }

measure :: Array Quantity -> Array SourceIdentifier -> Gen (Array Measure)
measure qs sources = case Array.uncons qs of
  Nothing -> pure []
  Just { head, tail } -> do
    n <- chooseInt 0 3
    vectorOf n do
      q <- pick head tail
      a <- amount
      source <- case Array.uncons sources of
        Nothing -> pure Nothing
        Just s -> maybeOf (pick s.head s.tail)
      pure { quantity: q.name, amount: a, source }

law :: Array Quantity -> Gen Law
law qs = case Array.uncons qs of
  Nothing -> pure ConservesNothing
  Just { head, tail } -> oneOf
    ( pure ConservesNothing :|
        [ do
            n <- chooseInt 0 2
            more <- vectorOf n (pick head tail)
            first <- pick head tail
            pure (ConservesExactly (NonEmptyArray.cons' first.name (more <#> _.name)))
        , do
            n <- chooseInt 0 2
            chosen <- vectorOf (n + 1) (pick head tail)
            ts <- traverse (\q -> amount <#> \a -> { quantity: q.name, tolerance: a }) chosen
            pure (fromMaybe ConservesNothing (ConservesWithin <$> NonEmptyArray.fromArray ts))
        ]
    )

time :: Gen Number
time = oneOf
  ( (Int.toNumber <$> chooseInt 0 100000) :|
      [ (\a b -> Int.toNumber a / Int.toNumber (max 1 b)) <$> chooseInt (-100000) 100000 <*> chooseInt 1 997
      , pick 1.0e21 [ 1.0e-7, 123456789.123, -0.5, 5.0e-324, 1.7976931348623157e308 ]
      ]
  )

member :: Int -> Array String -> Array String -> Gen Member
member depth stepIds itemIds = frequency
  ( Tuple 2.0 (MemberStep <<< StepIdentifier <$> idFrom stepIds) :|
      [ Tuple 1.0 (MemberItem <<< ItemIdentifier <$> idFrom itemIds)
      , Tuple (if depth >= 3 then 0.0 else 2.0) do
          gid <- text
          sameName <- chooseInt 0 1
          name <- if sameName == 0 then pure gid else text
          n <- chooseInt 0 3
          inner <- vectorOf n (member (depth + 1) stepIds itemIds)
          pure (Group (GroupIdentifier gid) name inner)
      ]
  )

idFrom :: Array String -> Gen String
idFrom ids = case Array.uncons ids of
  Nothing -> text
  Just { head, tail } -> frequency (Tuple 4.0 (pick head tail) :| [ Tuple 1.0 text ])

flowFile :: Gen FlowFile
flowFile = do
  title <- text
  qs <- quantities >>= withAbout
  sourceCount <- chooseInt 0 3
  sources <- vectorOf sourceCount do
    id <- bareWord
    citation <- text
    link <- maybeOf text
    accessed <- maybeOf text
    pure { id: SourceIdentifier id, citation, link, accessed }
  let sourceIds = sources <#> _.id
  theLaw <- law qs
  noteCount <- chooseInt 0 2
  notes <- vectorOf noteCount text
  itemCount <- chooseInt 0 6
  itemIds <- vectorOf itemCount text
  stepCount <- chooseInt 0 6
  stepIds <- vectorOf stepCount text
  items <- traverse
    ( \id -> do
        name <- maybeOf text
        count <- frequency (Tuple 3.0 (pure 1) :| [ Tuple 1.0 (chooseInt 0 40) ])
        provenance <- pick Made [ Given ]
        holds <- measure qs sourceIds
        supplies <- measure qs sourceIds
        keeps <- measure qs sourceIds
        note <- maybeOf text
        pure { id: ItemIdentifier id, name, count, provenance, holds, supplies, keeps, note }
    )
    itemIds
  wireCount <- chooseInt 0 10
  wires <- vectorOf wireCount do
    i <- idFrom itemIds
    s <- idFrom stepIds
    samePort <- chooseInt 0 2
    port <- if samePort > 0 then pure i else text
    direction <- chooseInt 0 1
    carries <- frequency (Tuple 2.0 (pure []) :| [ Tuple 1.0 (measure qs sourceIds) ])
    note <- maybeOf text
    let
      connection =
        if direction == 0 then Writes (StepIdentifier s) (PortIdentifier port) (ItemIdentifier i)
        else Reads (ItemIdentifier i) (StepIdentifier s) (PortIdentifier port)
    pure { connection, carries, note }
  steps <- traverse
    ( \raw -> do
        let id = StepIdentifier raw
        name <- maybeOf text
        inputs <- ports (derivedInputs wires id)
        outputs <- ports (derivedOutputs wires id)
        supplies <- measure qs sourceIds
        keeps <- measure qs sourceIds
        note <- maybeOf text
        pure { id, name, inputs, outputs, supplies, keeps, note }
    )
    stepIds
  groupingCount <- chooseInt 0 3
  groupings <- vectorOf groupingCount do
    name <- text
    n <- chooseInt 0 4
    forest <- vectorOf n (member 0 stepIds itemIds)
    pure { name, forest }
  run <- maybeOf do
    label <- maybeOf text
    n <- chooseInt 0 9
    ms <- vectorOf n do
      step <- StepIdentifier <$> idFrom stepIds
      mark <- maybeOf (pick (fromMaybe Ok (Array.head marks)) marks)
      start <- maybeOf time
      end <- maybeOf time
      pure { step, mark, start, end }
    pure { label, marks: ms }
  pure $ FlowFile
    { title
    , law: theLaw
    , notes
    , sources
    , quantities: qs
    , items
    , steps
    , wires
    , groupings
    , run
    }
  where
  ports derived = frequency
    ( Tuple 3.0 (pure derived) :|
        [ Tuple 1.0 (pure [])
        , Tuple 1.0 do
            n <- chooseInt 1 3
            map PortIdentifier <$> vectorOf n text
        ]
    )

-- | Which kinds of thing a file has in it, by name.
coverage :: FlowFile -> Set String
coverage file@(FlowFile f) = Set.fromFoldable $
  [ case f.law of
      ConservesWithin _ -> "law: within"
      ConservesExactly _ -> "law: exactly"
      ConservesNothing -> "law: nothing"
  ]
    <> (f.items >>= \it -> [ if it.provenance == Given then "item: given" else "item: made", if it.count == 1 then "item: count 1" else "item: count other" ]
          <> (if Array.null it.holds then [] else [ "item: holds" ]) <> (if Array.null it.supplies then [] else [ "item: supplies" ]) <> (if Array.null it.keeps then [] else [ "item: keeps" ])
          <> (if it.name == Nothing then [] else [ "item: named" ]))
    <> (f.steps >>= \st ->
          [ if st.inputs == derivedInputs f.wires st.id then "step: inputs derived" else if Array.null st.inputs then "step: inputs none" else "step: inputs written"
          , if st.outputs == derivedOutputs f.wires st.id then "step: outputs derived" else if Array.null st.outputs then "step: outputs none" else "step: outputs written"
          ] <> (if Array.null st.supplies then [] else [ "step: supplies" ]) <> (if Array.null st.keeps then [] else [ "step: keeps" ]))
    <> (f.wires >>= \w -> case w.connection of
          Writes _ (PortIdentifier p) (ItemIdentifier i) -> [ "wire: writes", if p == i then "wire: port is item" else "wire: port of its own" ] <> carries w.carries
          Reads (ItemIdentifier i) _ (PortIdentifier p) -> [ "wire: reads", if p == i then "wire: port is item" else "wire: port of its own" ] <> carries w.carries)
    <> (f.groupings >>= \g -> g.forest >>= members)
    <> (case f.run of
          Nothing -> [ "run: none" ]
          Just r -> [ "run: some" ] <> (r.marks >>= \m -> [ maybe' "mark: none" (\k -> "mark: " <> markWord k) m.mark ]))
    <> (f.quantities >>= \q -> [ "places: " <> show q.places ])
    <> (allMeasures file >>= \m -> [ if m.source == Nothing then "figure: no source" else "figure: cited", if m.amount < Amount 0.0 then "figure: negative" else "figure: not negative" ])
  where
  carries cs = if Array.null cs then [ "wire: carries its item's" ] else [ "wire: carries its own" ]
  members = case _ of
    MemberStep _ -> [ "member: step" ]
    MemberItem _ -> [ "member: item" ]
    Group (GroupIdentifier g) name inner -> [ if g == name then "member: group" else "member: group named" ] <> (inner >>= members)
  maybe' none some = case _ of
    Just a -> some a
    Nothing -> none

allMeasures :: FlowFile -> Array Measure
allMeasures file =
  let f = unFlowFile file
  in (f.items >>= \it -> it.holds <> it.supplies <> it.keeps) <> (f.steps >>= \st -> st.supplies <> st.keeps) <> (f.wires >>= _.carries)

-- | A well-made flow that conserves something: identifiers each once,
-- | every wire between elements that are there, each item written by one
-- | step at most, each grouping a partition. Its figures are small and
-- | made up, so most elements do not balance; the law's verdict does not
-- | matter here, only that no cut changes the totals.
wellMade :: Gen FlowFile
wellMade = do
  quantityCount <- chooseInt 1 2
  let qs = Array.range 0 (quantityCount - 1) <#> \i -> { name: QuantityName ("q" <> show i), unit: UnitName ("u" <> show i), places: i * 2, about: Nothing }
  theLaw <- law qs
  stepCount <- chooseInt 1 8
  itemCount <- chooseInt 0 10
  let
    stepIds = Array.range 0 (stepCount - 1) <#> \i -> "s" <> show i
    itemIds = if itemCount == 0 then [] else Array.range 0 (itemCount - 1) <#> \i -> "i" <> show i
  items <- traverse
    ( \id -> do
        provenance <- pick Made [ Given ]
        holds <- small qs
        supplies <- frequency (Tuple 3.0 (pure []) :| [ Tuple 1.0 (small qs) ])
        keeps <- frequency (Tuple 3.0 (pure []) :| [ Tuple 1.0 (small qs) ])
        pure { id: ItemIdentifier id, name: Nothing, count: 1, provenance, holds, supplies, keeps, note: Nothing }
    )
    itemIds
  wires <- Array.concat <$> traverse
    ( \i -> do
        written <- chooseInt 0 3
        writer <- if written == 0 then pure [] else Array.singleton <$> pick' stepIds
        readerCount <- chooseInt 0 2
        readers <- Array.nub <$> vectorOf readerCount (pick' stepIds)
        let item = ItemIdentifier i
        ws <- traverse (\s -> wireOf (Writes (StepIdentifier s) (PortIdentifier i) item)) writer
        rs <- traverse (\s -> wireOf (Reads item (StepIdentifier s) (PortIdentifier i))) readers
        pure (ws <> rs)
    )
    itemIds
  steps <- traverse
    ( \raw -> do
        let id = StepIdentifier raw
        supplies <- frequency (Tuple 2.0 (pure []) :| [ Tuple 1.0 (small qs) ])
        keeps <- frequency (Tuple 2.0 (pure []) :| [ Tuple 1.0 (small qs) ])
        pure { id, name: Nothing, inputs: derivedInputs wires id, outputs: derivedOutputs wires id, supplies, keeps, note: Nothing }
    )
    stepIds
  groupingCount <- chooseInt 1 2
  groupings <- vectorOf groupingCount do
    order <- shuffle ((MemberStep <<< StepIdentifier <$> stepIds) <> (MemberItem <<< ItemIdentifier <$> itemIds))
    forest <- partition 0 order
    pure { name: "grouping", forest: Array.mapWithIndex (\_ m -> m) forest }
  pure $ FlowFile { title: "well made", law: theLaw, notes: [], sources: [], quantities: qs, items, steps, wires, groupings: numberGroups groupings, run: Nothing }
  where
  pick' ids = case Array.uncons ids of
    Just { head, tail } -> pick head tail
    Nothing -> pure ""
  small qs = do
    n <- chooseInt 0 (Array.length qs)
    chosen <- shuffle qs
    traverse (\q -> chooseInt (-50) 500 <#> \a -> { quantity: q.name, amount: Amount (Int.toNumber a), source: Nothing }) (Array.take n chosen)
  wireOf connection = do
    own <- chooseInt 0 3
    carries <- if own == 0 then small' else pure []
    pure { connection, carries, note: Nothing }
    where
    small' = pure [ { quantity: QuantityName "q0", amount: Amount 7.0, source: Nothing } ]
  -- members cut into nested groups at random; group names filled in later
  partition depth members
    | Array.length members <= 1 || depth >= 3 = pure members
    | otherwise = do
        pieces <- chooseInt 1 3
        let size = max 1 (Array.length members / pieces)
        let chunks = chunksOf size members
        traverse
          ( \chunk -> do
              boxed <- chooseInt 0 2
              if boxed == 0 && Array.length chunk == 1 then pure chunk
              else Array.singleton <<< Group (GroupIdentifier "") "" <$> partition (depth + 1) chunk
          )
          chunks <#> Array.concat
  chunksOf n xs = if Array.null xs then [] else Array.cons (Array.take n xs) (chunksOf n (Array.drop n xs))
  numberGroups gs = Array.mapWithIndex (\gi g -> g { forest = (renumber (show gi) g.forest).forest }) gs
  renumber prefix forest = Array.foldl
    ( \acc m -> case m of
        Group _ _ inner ->
          let
            id = prefix <> "." <> show acc.next
            innerDone = renumber id inner
          in
            { next: acc.next + 1, forest: Array.snoc acc.forest (Group (GroupIdentifier id) id innerDone.forest) }
        other -> acc { forest = Array.snoc acc.forest other }
    )
    { next: 0, forest: [] }
    forest
