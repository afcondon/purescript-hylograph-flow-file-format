-- | The flow file as JSON, by codec values (no class instances): for a
-- | program that would rather not parse the text. An amount is written as
-- | the whole number of its quantity's smallest steps (cents, grams), so a
-- | figure means the same in JSON without its quantity's places at hand.
-- | `decode (encode f) = Right f` for every file.
module Hylograph.Flow.File.Json
  ( flowFile
  , encode
  , decode
  , printJson
  , parseJson
  ) where

import Prelude

import Data.Argonaut.Core (Json, stringify)
import Data.Argonaut.Parser (jsonParser)
import Data.Bifunctor (lmap)
import Data.Codec as Codec
import Data.Codec.Argonaut (JsonCodec)
import Data.Codec.Argonaut as CA
import Data.Codec.Argonaut.Common as CAC
import Data.Codec.Argonaut.Record as CAR
import Data.Codec.Argonaut.Sum (taggedSum)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.Number as Number
import Data.Tuple (Tuple(..))
import Data.Array as Array
import Hylograph.Flow.File (Connection(..), FlowFile(..), GroupIdentifier(..), ItemIdentifier(..), Law(..), Mark, Member(..), PortIdentifier(..), Provenance(..), QuantityName(..), SourceIdentifier(..), StepIdentifier(..), UnitName(..), markWord, marks, unFlowFile)
import Hylograph.Flow.File.Amount (Amount(..))

amount :: JsonCodec Amount
amount = CA.prismaticCodec "Amount" (\n -> if Number.isFinite n && Number.floor n == n then Just (Amount n) else Nothing) (\(Amount a) -> a) CA.number

quantityName :: JsonCodec QuantityName
quantityName = CA.coercible "QuantityName" CA.string

unitName :: JsonCodec UnitName
unitName = CA.coercible "UnitName" CA.string

sourceIdentifier :: JsonCodec SourceIdentifier
sourceIdentifier = CA.coercible "SourceIdentifier" CA.string

itemIdentifier :: JsonCodec ItemIdentifier
itemIdentifier = CA.coercible "ItemIdentifier" CA.string

stepIdentifier :: JsonCodec StepIdentifier
stepIdentifier = CA.coercible "StepIdentifier" CA.string

portIdentifier :: JsonCodec PortIdentifier
portIdentifier = CA.coercible "PortIdentifier" CA.string

measure :: JsonCodec { quantity :: QuantityName, amount :: Amount, source :: Maybe SourceIdentifier }
measure = CAR.object "Measure" { quantity: quantityName, amount, source: CAR.optional sourceIdentifier }

law :: JsonCodec Law
law = taggedSum "Law" identity Just decoding encoding
  where
  tolerances = CAC.nonEmptyArray (CAR.object "Tolerance" { quantity: quantityName, tolerance: amount })
  decoding = case _ of
    "within" -> Right \j -> ConservesWithin <$> Codec.decode tolerances j
    "exactly" -> Right \j -> ConservesExactly <$> Codec.decode (CAC.nonEmptyArray quantityName) j
    "nothing" -> Left ConservesNothing
    other -> Right \_ -> Left (CA.UnexpectedValue (CA.encode CA.string other))
  encoding = case _ of
    ConservesWithin ts -> Tuple "within" (Just (Codec.encode tolerances ts))
    ConservesExactly qs -> Tuple "exactly" (Just (Codec.encode (CAC.nonEmptyArray quantityName) qs))
    ConservesNothing -> Tuple "nothing" Nothing

provenance :: JsonCodec Provenance
provenance = CA.prismaticCodec "Provenance" fromWord toWord CA.string
  where
  fromWord = case _ of
    "made" -> Just Made
    "given" -> Just Given
    _ -> Nothing
  toWord = case _ of
    Made -> "made"
    Given -> "given"

mark :: JsonCodec Mark
mark = CA.prismaticCodec "Mark" (\w -> Array.find (\m -> markWord m == w) marks) markWord CA.string

connection :: JsonCodec Connection
connection = taggedSum "Connection" identity Just decoding encoding
  where
  ends = CAR.object "Ends" { item: itemIdentifier, step: stepIdentifier, port: portIdentifier }
  decoding = case _ of
    "reads" -> Right \j -> (\e -> Reads e.item e.step e.port) <$> Codec.decode ends j
    "writes" -> Right \j -> (\e -> Writes e.step e.port e.item) <$> Codec.decode ends j
    other -> Right \_ -> Left (CA.UnexpectedValue (CA.encode CA.string other))
  encoding = case _ of
    Reads item step port -> Tuple "reads" (Just (Codec.encode ends { item, step, port }))
    Writes step port item -> Tuple "writes" (Just (Codec.encode ends { item, step, port }))

member :: JsonCodec Member
member = CA.fix \self ->
  let
    group = CAR.object "Group" { id: CA.coercible "GroupIdentifier" CA.string :: JsonCodec GroupIdentifier, name: CA.string, members: CA.array self }
    decoding = case _ of
      "step" -> Right \j -> MemberStep <$> Codec.decode stepIdentifier j
      "item" -> Right \j -> MemberItem <$> Codec.decode itemIdentifier j
      "group" -> Right \j -> (\g -> Group g.id g.name g.members) <$> Codec.decode group j
      other -> Right \_ -> Left (CA.UnexpectedValue (CA.encode CA.string other))
    encoding = case _ of
      MemberStep s -> Tuple "step" (Just (Codec.encode stepIdentifier s))
      MemberItem i -> Tuple "item" (Just (Codec.encode itemIdentifier i))
      Group id name members -> Tuple "group" (Just (Codec.encode group { id, name, members }))
  in
    taggedSum "Member" identity Just decoding encoding

flowFile :: JsonCodec FlowFile
flowFile = CA.prismaticCodec "FlowFile" (Just <<< FlowFile) unFlowFile $ CAR.object "FlowFile"
  { title: CA.string
  , law
  , notes: CA.array CA.string
  , sources: CA.array (CAR.object "Source" { id: sourceIdentifier, citation: CA.string, link: CAR.optional CA.string, accessed: CAR.optional CA.string })
  , quantities: CA.array (CAR.object "Quantity" { name: quantityName, unit: unitName, places: CA.int, about: CAR.optional CA.string })
  , items: CA.array
      ( CAR.object "Item"
          { id: itemIdentifier
          , name: CAR.optional CA.string
          , count: CA.int
          , provenance
          , holds: CA.array measure
          , supplies: CA.array measure
          , keeps: CA.array measure
          , note: CAR.optional CA.string
          }
      )
  , steps: CA.array
      ( CAR.object "Step"
          { id: stepIdentifier
          , name: CAR.optional CA.string
          , inputs: CA.array portIdentifier
          , outputs: CA.array portIdentifier
          , supplies: CA.array measure
          , keeps: CA.array measure
          , note: CAR.optional CA.string
          }
      )
  , wires: CA.array (CAR.object "Wire" { connection, carries: CA.array measure, note: CAR.optional CA.string })
  , groupings: CA.array (CAR.object "Grouping" { name: CA.string, forest: CA.array member })
  , run: CAR.optional
      ( CAR.object "Run"
          { label: CAR.optional CA.string
          , marks: CA.array (CAR.object "RunMark" { step: stepIdentifier, mark: CAR.optional mark, start: CAR.optional CA.number, end: CAR.optional CA.number })
          }
      )
  }

encode :: FlowFile -> Json
encode = Codec.encode flowFile

decode :: Json -> Either CA.JsonDecodeError FlowFile
decode = Codec.decode flowFile

printJson :: FlowFile -> String
printJson = stringify <<< encode

parseJson :: String -> Either String FlowFile
parseJson s = jsonParser s >>= (lmap CA.printJsonDecodeError <<< decode)
