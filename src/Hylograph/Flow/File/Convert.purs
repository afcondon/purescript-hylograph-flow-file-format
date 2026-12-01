-- | A flow file to `hylograph-flow`'s `Flow` and back.
-- |
-- | `toFlow` gives the flow with each element's declaration as its payload,
-- | and each wire's declaration with what it carries (its own figures, or
-- | its item's: `carried`), so a renderer can size a ribbon without knowing
-- | the rule. `fromFlow` takes such a flow and the rest of a file (its
-- | `Header`) and gives the file back; it refuses an element made by
-- | `collapse` (a group's step, summary or ports), which no file can hold.
-- | `fromFlow (header f) (toFlow f) = Right f` for every file.
module Hylograph.Flow.File.Convert
  ( WirePayload
  , FileFlow
  , toFlow
  , Header
  , header
  , fromFlow
  , Misfit(..)
  , toGrouping
  , groupingsOf
  , itemId
  , stepId
  , portName
  , groupId
  , wireId
  ) where

import Prelude

import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.Traversable (traverse)
import Hylograph.Flow (Flow(..), GroupId(..), ItemId(..), PortName(..), StepId(..), WireId)
import Hylograph.Flow as Flow
import Hylograph.Flow.File (Connection(..), FlowFile(..), GroupIdentifier(..), GroupingDeclaration, ItemDeclaration, ItemIdentifier(..), Law, Measure, Member(..), PortIdentifier(..), Quantity, Run, Source, StepDeclaration, StepIdentifier(..), WireDeclaration, carried)
import Hylograph.Flow.Grouping (Grouping)
import Hylograph.Flow.Grouping as Grouping

-- | A wire's declaration, and what it carries (`Hylograph.Flow.File.carried`).
type WirePayload = { declaration :: WireDeclaration, carried :: Array Measure }

type FileFlow = Flow ItemDeclaration StepDeclaration WirePayload

itemId :: ItemIdentifier -> ItemId
itemId (ItemIdentifier i) = ItemId i

stepId :: StepIdentifier -> StepId
stepId (StepIdentifier s) = StepId s

portName :: PortIdentifier -> PortName
portName (PortIdentifier p) = PortName p

groupId :: GroupIdentifier -> GroupId
groupId (GroupIdentifier g) = GroupId g

wireId :: Connection -> WireId
wireId = case _ of
  Reads i s p -> Flow.Reads (itemId i) (stepId s) (portName p)
  Writes s p i -> Flow.Writes (stepId s) (portName p) (itemId i)

toFlow :: FlowFile -> FileFlow
toFlow file@(FlowFile f) = Flow
  { items: f.items <#> \it -> { id: itemId it.id, name: it.name, count: it.count, payload: it }
  , steps: f.steps <#> \st -> { id: stepId st.id, name: st.name, inputs: portName <$> st.inputs, outputs: portName <$> st.outputs, payload: st }
  , wires: f.wires <#> \w -> { id: wireId w.connection, payload: { declaration: w, carried: carried file w } }
  }

-- | Everything in a file but the flow.
type Header =
  { title :: String
  , law :: Law
  , notes :: Array String
  , sources :: Array Source
  , quantities :: Array Quantity
  , groupings :: Array GroupingDeclaration
  , run :: Maybe Run
  }

header :: FlowFile -> Header
header (FlowFile f) = { title: f.title, law: f.law, notes: f.notes, sources: f.sources, quantities: f.quantities, groupings: f.groupings, run: f.run }

-- | What a flow holds that no file can: an element made by `collapse`.
data Misfit
  = GroupItemInFlow GroupId
  | GroupStepInFlow GroupId
  | GroupPortInFlow PortName

derive instance Eq Misfit
instance Show Misfit where
  show = case _ of
    GroupItemInFlow g -> "(GroupItemInFlow " <> show g <> ")"
    GroupStepInFlow g -> "(GroupStepInFlow " <> show g <> ")"
    GroupPortInFlow p -> "(GroupPortInFlow " <> show p <> ")"

-- | A file from a flow of declarations. The flow's own identities, names,
-- | counts and ports stand; the payloads give the rest. A wire's payload
-- | gives its own figures (`carries`), never what it was found to carry.
fromFlow :: Header -> FileFlow -> Either Misfit FlowFile
fromFlow h (Flow f) = do
  items <- f.items # traverse \it -> do
    id <- fileItem it.id
    pure it.payload { id = id, name = it.name, count = it.count }
  steps <- f.steps # traverse \st -> do
    id <- fileStep st.id
    inputs <- traverse filePort st.inputs
    outputs <- traverse filePort st.outputs
    pure st.payload { id = id, name = st.name, inputs = inputs, outputs = outputs }
  wires <- f.wires # traverse \w -> do
    connection <- case w.id of
      Flow.Reads i s p -> Reads <$> fileItem i <*> fileStep s <*> filePort p
      Flow.Writes s p i -> Writes <$> fileStep s <*> filePort p <*> fileItem i
    pure w.payload.declaration { connection = connection }
  pure $ FlowFile
    { title: h.title
    , law: h.law
    , notes: h.notes
    , sources: h.sources
    , quantities: h.quantities
    , items
    , steps
    , wires
    , groupings: h.groupings
    , run: h.run
    }
  where
  fileItem = case _ of
    ItemId i -> Right (ItemIdentifier i)
    GroupItem g -> Left (GroupItemInFlow g)
  fileStep = case _ of
    StepId s -> Right (StepIdentifier s)
    GroupStep g -> Left (GroupStepInFlow g)
  filePort = case _ of
    PortName p -> Right (PortIdentifier p)
    other -> Left (GroupPortInFlow other)

-- | A grouping's members as `hylograph-flow`'s grouping, for `collapse`.
toGrouping :: Member -> Grouping
toGrouping = case _ of
  MemberStep s -> Grouping.Member (stepId s)
  MemberItem i -> Grouping.Holds (itemId i)
  Group g name inner -> Grouping.Group (groupId g) name (toGrouping <$> inner)

-- | Every grouping of a file, named, as `hylograph-flow`'s.
groupingsOf :: FlowFile -> Array { name :: String, grouping :: Array Grouping }
groupingsOf (FlowFile f) = f.groupings <#> \g -> { name: g.name, grouping: toGrouping <$> g.forest }
