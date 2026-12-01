-- | The flow file: a `hylograph-flow` value written down, with what it is
-- | (a title, notes, sources), the quantities its wires carry and their
-- | units, the law it declares it keeps, one or more nested groupings, and
-- | optionally a run (marks and times per step).
-- |
-- | THE LAW IS IN THE FILE. A flow of energy, of mass or of money says which
-- | quantities it conserves and how closely; a build or a history says it
-- | conserves nothing. The check (`Hylograph.Flow.File.Law`) reads the
-- | declared law and never guesses one.
-- |
-- | WHERE A FIGURE IS. Every figure is a `Measure`: an amount of a declared
-- | quantity, with the source it was read from where that is not the file's.
-- | An item `holds` figures (a ribbon's width, a pot of loss, a posting); a
-- | step or an item `supplies` what enters the flow there from outside and
-- | `keeps` what comes to rest there; a wire `carries` figures of its own,
-- | and a wire that states none carries what its item holds. So a transfer
-- | from one step to another (an item with one writer and one reader) is
-- | one figure on one line, and changing it changes one line.
-- |
-- | The identifiers here are the source's own names and nothing else: a
-- | group's step or summary (`GroupStep`, `GroupItem`) is made by
-- | `collapse` and never written in a file, so these types cannot hold one.
module Hylograph.Flow.File
  ( FlowFile(..)
  , unFlowFile
  , QuantityName(..)
  , UnitName(..)
  , SourceIdentifier(..)
  , ItemIdentifier(..)
  , StepIdentifier(..)
  , PortIdentifier(..)
  , GroupIdentifier(..)
  , Quantity
  , Source
  , Measure
  , Law(..)
  , Tolerance
  , Provenance(..)
  , ItemDeclaration
  , StepDeclaration
  , Connection(..)
  , WireDeclaration
  , Member(..)
  , GroupingDeclaration
  , Mark(..)
  , markWord
  , marks
  , RunMark
  , Run
  , lawQuantities
  , quantityNamed
  , quantityOfUnit
  , connectionItem
  , connectionStep
  , connectionPort
  , carried
  , derivedInputs
  , derivedOutputs
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty (NonEmptyArray)
import Data.Array.NonEmpty as NonEmptyArray
import Data.Maybe (Maybe(..))
import Hylograph.Flow.File.Amount (Amount)

newtype QuantityName = QuantityName String

derive instance Eq QuantityName
derive instance Ord QuantityName
instance Show QuantityName where
  show (QuantityName q) = "(QuantityName " <> show q <> ")"

newtype UnitName = UnitName String

derive instance Eq UnitName
derive instance Ord UnitName
instance Show UnitName where
  show (UnitName u) = "(UnitName " <> show u <> ")"

newtype SourceIdentifier = SourceIdentifier String

derive instance Eq SourceIdentifier
derive instance Ord SourceIdentifier
instance Show SourceIdentifier where
  show (SourceIdentifier s) = "(SourceIdentifier " <> show s <> ")"

newtype ItemIdentifier = ItemIdentifier String

derive instance Eq ItemIdentifier
derive instance Ord ItemIdentifier
instance Show ItemIdentifier where
  show (ItemIdentifier s) = "(ItemIdentifier " <> show s <> ")"

newtype StepIdentifier = StepIdentifier String

derive instance Eq StepIdentifier
derive instance Ord StepIdentifier
instance Show StepIdentifier where
  show (StepIdentifier s) = "(StepIdentifier " <> show s <> ")"

newtype PortIdentifier = PortIdentifier String

derive instance Eq PortIdentifier
derive instance Ord PortIdentifier
instance Show PortIdentifier where
  show (PortIdentifier s) = "(PortIdentifier " <> show s <> ")"

newtype GroupIdentifier = GroupIdentifier String

derive instance Eq GroupIdentifier
derive instance Ord GroupIdentifier
instance Show GroupIdentifier where
  show (GroupIdentifier s) = "(GroupIdentifier " <> show s <> ")"

-- | A quantity the wires carry: its name (which the law uses), its unit
-- | (which every figure is written in), and how many places after the point
-- | its figures are given to. `about`: what it is, in words.
type Quantity = { name :: QuantityName, unit :: UnitName, places :: Int, about :: Maybe String }

-- | Where figures come from. A file's sources are its citations; a figure
-- | that names none is from the file's sources as a whole.
type Source = { id :: SourceIdentifier, citation :: String, link :: Maybe String, accessed :: Maybe String }

-- | One figure: so much of a quantity, and where it was read, if not from
-- | the file's sources as a whole.
type Measure = { quantity :: QuantityName, amount :: Amount, source :: Maybe SourceIdentifier }

-- | How closely a quantity is conserved, in its own smallest steps.
type Tolerance = { quantity :: QuantityName, tolerance :: Amount }

-- | The law a flow declares. At every step and every item, what enters
-- | (what is written to it, and what it supplies) equals what leaves (what
-- | is read from it, and what it keeps):
-- |
-- | - `ConservesWithin`: to within a tolerance, quantity by quantity (real
-- |   data, printed rounded: an energy chart, a car's mass);
-- | - `ConservesExactly`: with no tolerance, in whole steps of each
-- |   quantity (money in cents: a journal, a reinsurance event);
-- | - `ConservesNothing`: a dependency only; the law is that every item
-- |   read has a writer, or is given from outside (a build, a history).
-- |
-- | Closed: another algebra (with time, optimised, differentiated) is a new
-- | constructor, and the compiler finds every place that must say what it
-- | means.
data Law
  = ConservesWithin (NonEmptyArray Tolerance)
  | ConservesExactly (NonEmptyArray QuantityName)
  | ConservesNothing

derive instance Eq Law
instance Show Law where
  show = case _ of
    ConservesWithin ts -> "(ConservesWithin " <> show ts <> ")"
    ConservesExactly qs -> "(ConservesExactly " <> show qs <> ")"
    ConservesNothing -> "ConservesNothing"

-- | The quantities a law conserves.
lawQuantities :: Law -> Array QuantityName
lawQuantities = case _ of
  ConservesWithin ts -> NonEmptyArray.toArray ts <#> _.quantity
  ConservesExactly qs -> NonEmptyArray.toArray qs
  ConservesNothing -> []

-- | Whether an item is made by the flow or taken from outside it: a source
-- | file of a build, a commit's parent from before the history began.
-- | Under `ConservesNothing` a given item needs no writer.
data Provenance = Made | Given

derive instance Eq Provenance
instance Show Provenance where
  show = case _ of
    Made -> "Made"
    Given -> "Given"

-- | `name`: words for a reader, where the identifier is not enough.
-- | `count`: how many values it holds side by side (1 for most).
type ItemDeclaration =
  { id :: ItemIdentifier
  , name :: Maybe String
  , count :: Int
  , provenance :: Provenance
  , holds :: Array Measure
  , supplies :: Array Measure
  , keeps :: Array Measure
  , note :: Maybe String
  }

type StepDeclaration =
  { id :: StepIdentifier
  , name :: Maybe String
  , inputs :: Array PortIdentifier
  , outputs :: Array PortIdentifier
  , supplies :: Array Measure
  , keeps :: Array Measure
  , note :: Maybe String
  }

-- | A wire's two ends and the port at the step end, as `hylograph-flow`'s
-- | `WireId` has them.
data Connection
  = Reads ItemIdentifier StepIdentifier PortIdentifier
  | Writes StepIdentifier PortIdentifier ItemIdentifier

derive instance Eq Connection
derive instance Ord Connection
instance Show Connection where
  show = case _ of
    Reads i s p -> "(Reads " <> show i <> " " <> show s <> " " <> show p <> ")"
    Writes s p i -> "(Writes " <> show s <> " " <> show p <> " " <> show i <> ")"

connectionItem :: Connection -> ItemIdentifier
connectionItem = case _ of
  Reads i _ _ -> i
  Writes _ _ i -> i

connectionStep :: Connection -> StepIdentifier
connectionStep = case _ of
  Reads _ s _ -> s
  Writes s _ _ -> s

connectionPort :: Connection -> PortIdentifier
connectionPort = case _ of
  Reads _ _ p -> p
  Writes _ p _ -> p

-- | `carries`: figures of its own. Where it has none, it carries what its
-- | item holds (`carried`).
type WireDeclaration = { connection :: Connection, carries :: Array Measure, note :: Maybe String }

-- | One level of a nested grouping: a step, an item, or a named group.
data Member
  = MemberStep StepIdentifier
  | MemberItem ItemIdentifier
  | Group GroupIdentifier String (Array Member)

derive instance Eq Member
instance Show Member where
  show = case _ of
    MemberStep s -> "(MemberStep " <> show s <> ")"
    MemberItem i -> "(MemberItem " <> show i <> ")"
    Group g name inner -> "(Group " <> show g <> " " <> show name <> " " <> show inner <> ")"

-- | One way of opening the flow (one of the unfolding page's maps).
type GroupingDeclaration = { name :: String, forest :: Array Member }

-- | A step's mark in a run: the ranked table's marks, a build's and a
-- | Flight run's.
data Mark
  = Kept
  | RebuiltForSource
  | RebuiltForPrerequisite
  | Running
  | Ok
  | Failed
  | Skipped

derive instance Eq Mark
derive instance Ord Mark
instance Show Mark where
  show = markWord

-- | The word for a mark, as the text form writes it.
markWord :: Mark -> String
markWord = case _ of
  Kept -> "kept"
  RebuiltForSource -> "rebuilt-for-source"
  RebuiltForPrerequisite -> "rebuilt-for-prerequisite"
  Running -> "running"
  Ok -> "ok"
  Failed -> "failed"
  Skipped -> "skipped"

marks :: Array Mark
marks = [ Kept, RebuiltForSource, RebuiltForPrerequisite, Running, Ok, Failed, Skipped ]

-- | One step's line of a run: its mark, and when it started and ended, in
-- | milliseconds from the run's start.
type RunMark = { step :: StepIdentifier, mark :: Maybe Mark, start :: Maybe Number, end :: Maybe Number }

type Run = { label :: Maybe String, marks :: Array RunMark }

newtype FlowFile = FlowFile
  { title :: String
  , law :: Law
  , notes :: Array String
  , sources :: Array Source
  , quantities :: Array Quantity
  , items :: Array ItemDeclaration
  , steps :: Array StepDeclaration
  , wires :: Array WireDeclaration
  , groupings :: Array GroupingDeclaration
  , run :: Maybe Run
  }

derive instance Eq FlowFile
instance Show FlowFile where
  show (FlowFile f) = "(FlowFile " <> show f <> ")"

unFlowFile
  :: FlowFile
  -> { title :: String
     , law :: Law
     , notes :: Array String
     , sources :: Array Source
     , quantities :: Array Quantity
     , items :: Array ItemDeclaration
     , steps :: Array StepDeclaration
     , wires :: Array WireDeclaration
     , groupings :: Array GroupingDeclaration
     , run :: Maybe Run
     }
unFlowFile (FlowFile f) = f

quantityNamed :: FlowFile -> QuantityName -> Maybe Quantity
quantityNamed (FlowFile f) name = Array.find (\q -> q.name == name) f.quantities

quantityOfUnit :: FlowFile -> UnitName -> Maybe Quantity
quantityOfUnit (FlowFile f) unit = Array.find (\q -> q.unit == unit) f.quantities

-- | What a wire carries: its own figures, or, where it states none, what
-- | its item holds (nothing, where the item is not declared).
carried :: FlowFile -> WireDeclaration -> Array Measure
carried (FlowFile f) wire
  | not (Array.null wire.carries) = wire.carries
  | otherwise = case Array.find (\it -> it.id == connectionItem wire.connection) f.items of
      Just it -> it.holds
      Nothing -> []

-- | A step's inputs as its wires name them: the ports of the wires that
-- | read into it, each once, in wire order. A step whose declared inputs
-- | are these is written without them.
derivedInputs :: Array WireDeclaration -> StepIdentifier -> Array PortIdentifier
derivedInputs wires step = Array.nub $ wires # Array.mapMaybe \w -> case w.connection of
  Reads _ s p | s == step -> Just p
  _ -> Nothing

-- | A step's outputs as its wires name them, likewise.
derivedOutputs :: Array WireDeclaration -> StepIdentifier -> Array PortIdentifier
derivedOutputs wires step = Array.nub $ wires # Array.mapMaybe \w -> case w.connection of
  Writes s p _ | s == step -> Just p
  _ -> Nothing
