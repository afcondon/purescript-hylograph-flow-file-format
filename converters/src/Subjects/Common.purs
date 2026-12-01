-- | What the converters share: reading and writing files, figures from
-- | model numbers, and a JSON value's fields.
module Subjects.Common
  ( readText
  , writeText
  , readJson
  , rounded
  , figure
  , field
  , string
  , number
  , boolean
  , array
  , optionalString
  , packageRoot
  , hasField
  ) where

import Prelude

import Data.Argonaut.Core (Json, toArray, toBoolean, toNumber, toObject, toString, isNull)
import Data.Argonaut.Parser (jsonParser)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.Number as Number
import Effect (Effect)
import Effect.Exception (throw)
import Foreign.Object as Object
import Hylograph.Flow.File (Measure, QuantityName)
import Hylograph.Flow.File.Amount (Amount(..))
import Node.Encoding (Encoding(..))
import Node.FS.Sync as FS

-- | Paths are from the package root (where `make` runs).
packageRoot :: String
packageRoot = "."

readText :: String -> Effect String
readText = FS.readTextFile UTF8

writeText :: String -> String -> Effect Unit
writeText = FS.writeTextFile UTF8

readJson :: String -> Effect Json
readJson path = do
  text <- readText path
  case jsonParser text of
    Right json -> pure json
    Left e -> throw (path <> ": " <> e)

-- | A model's number given to `places` places: the nearest step.
rounded :: Int -> Number -> Amount
rounded places x = Amount (Number.round (x * Number.pow 10.0 (toNumber' places)))
  where
  toNumber' n = if n <= 0 then 0.0 else 1.0 + toNumber' (n - 1)

figure :: QuantityName -> Amount -> Measure
figure quantity amount = { quantity, amount, source: Nothing }

field :: String -> Json -> Effect Json
field name json = case toObject json >>= Object.lookup name of
  Just v -> pure v
  Nothing -> throw ("no field " <> name)

string :: String -> Json -> Effect String
string name json = field name json >>= \v -> case toString v of
  Just s -> pure s
  Nothing -> throw (name <> " is not a string")

optionalString :: String -> Json -> Effect (Maybe String)
optionalString name json = case toObject json >>= Object.lookup name of
  Nothing -> pure Nothing
  Just v | isNull v -> pure Nothing
  Just v -> case toString v of
    Just s -> pure (Just s)
    Nothing -> throw (name <> " is not a string")

number :: String -> Json -> Effect Number
number name json = field name json >>= \v -> case toNumber v of
  Just n -> pure n
  Nothing -> throw (name <> " is not a number")

boolean :: String -> Json -> Effect Boolean
boolean name json = field name json >>= \v -> case toBoolean v of
  Just b -> pure b
  Nothing -> throw (name <> " is not a boolean")

array :: String -> Json -> Effect (Array Json)
array name json = field name json >>= \v -> case toArray v of
  Just a -> pure a
  Nothing -> throw (name <> " is not an array")

hasField :: String -> Json -> Boolean
hasField name json = case toObject json >>= Object.lookup name of
  Just _ -> true
  Nothing -> false
