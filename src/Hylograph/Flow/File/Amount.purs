-- | An amount of a quantity, held exactly: a whole number of the quantity's
-- | smallest step (a cent, where dollars are given to two places; a gram,
-- | where kilograms are given to three). Every sum is then integer
-- | arithmetic, so "conserves exactly" means a residual of nought and not
-- | "near nought", and a tolerance is a whole number of steps too.
-- |
-- | The integer is held in a `Number`, which is exact for every whole number
-- | of up to fifteen digits (below 2^53). The parser refuses more digits than
-- | that, so nothing read from a file is ever rounded.
module Hylograph.Flow.File.Amount
  ( Amount(..)
  , steps
  , zero
  , negate
  , absolute
  , greatestDigits
  , fromDecimal
  , Decimal
  , toDecimal
  , written
  ) where

import Prelude hiding (negate, zero)
import Prelude as Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.Number as Number
import Data.Number.Format (fixed, toStringWith)
import Data.String as String
import Data.String.CodeUnits as CodeUnits

-- | So many of the quantity's smallest steps (`10^-places` of its unit).
newtype Amount = Amount Number

derive instance Eq Amount
derive instance Ord Amount

instance Show Amount where
  show (Amount a) = "(Amount " <> toStringWith (fixed 0) a <> ")"

instance Semigroup Amount where
  append (Amount a) (Amount b) = Amount (a + b)

instance Monoid Amount where
  mempty = Amount 0.0

steps :: Amount -> Number
steps (Amount a) = a

zero :: Amount
zero = Amount 0.0

negate :: Amount -> Amount
negate (Amount a) = Amount (Prelude.negate a)

absolute :: Amount -> Amount
absolute (Amount a) = Amount (if a < 0.0 then Prelude.negate a else a)

-- | The most digits an amount may have, all places counted.
greatestDigits :: Int
greatestDigits = 15

-- | A number as written: its sign, the digits before the point, and those
-- | after it (either may be empty, not both).
type Decimal = { negative :: Boolean, whole :: String, fraction :: String }

-- | The amount a decimal stands for, given to `places` places: `Nothing`
-- | where it has more places than that, or more digits than an amount may
-- | have.
fromDecimal :: Int -> Decimal -> Maybe Amount
fromDecimal places d
  | String.length d.fraction > places = Nothing
  | otherwise =
      let
        digits = dropLeadingZeros (d.whole <> d.fraction <> power0 (places - String.length d.fraction))
      in
        if String.length digits > greatestDigits then Nothing
        else case Number.fromString (if digits == "" then "0" else digits) of
          Just n -> Just (Amount (if d.negative then Prelude.negate n else n))
          Nothing -> Nothing

-- | An amount as a decimal to `places` places: exactly that many digits
-- | after the point (none, and no point, for places of nought), at least one
-- | before it, a minus sign only where it is below nought.
toDecimal :: Int -> Amount -> Decimal
toDecimal places (Amount a) =
  let
    negative = a < 0.0
    digits = toStringWith (fixed 0) (if negative then Prelude.negate a else a)
    padded = power0 (places + 1 - String.length digits) <> digits
    split = String.length padded - places
  in
    { negative
    , whole: String.take split padded
    , fraction: String.drop split padded
    }

-- | The canonical text of an amount given to `places` places.
written :: Int -> Amount -> String
written places amount =
  let
    d = toDecimal places amount
  in
    (if d.negative then "-" else "") <> d.whole <> (if places == 0 then "" else "." <> d.fraction)

power0 :: Int -> String
power0 n = CodeUnits.fromCharArray (Array.replicate (max 0 n) '0')

dropLeadingZeros :: String -> String
dropLeadingZeros s = case CodeUnits.uncons s of
  Just { head: '0', tail } -> dropLeadingZeros tail
  _ -> s
