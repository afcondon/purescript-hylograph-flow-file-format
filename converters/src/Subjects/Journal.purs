-- | A plain-text accounting journal (hledger's format, as `hledger print`
-- | writes it) as a flow file.
-- |
-- | ACCOUNTS AND TRANSACTIONS ARE STEPS; POSTINGS ARE ITEMS. A posting of a
-- | positive amount is money the transaction sends to the account: the
-- | transaction writes the posting, the account reads it. A negative one is
-- | money the account sends to the transaction: the account writes it, the
-- | transaction reads it. A posting holds its amount, unsigned. So the
-- | journal's own rule, that a transaction's postings sum to nothing, is the
-- | law at the transaction's step; and an account keeps what it gained over
-- | the month (or supplies what it lost), which is its line in `hledger
-- | balance`.
-- |
-- | EACH COMMODITY IS A QUANTITY, conserved exactly in its own smallest
-- | step (USD in cents, fund units in thousandths). A posting priced in
-- | another commodity (`4.505 VBMPX @ 106.55 USD`) counts in its own
-- | commodity: the transaction is an exchange, which keeps the dollars that
-- | went in and supplies the units that came out, and says so in its note
-- | with the cost the price implies. Counting at cost would not be exact:
-- | hledger balances such a transaction only to the dollar's two places
-- | (4.505 at 106.55 is 480.00775, paid with 480.01), so the residual
-- | would be a fraction of a cent, and summed over a month, a cent.
-- |
-- | THE SUBSET READ. Transactions (`DATE [*|!] DESCRIPTION`), postings
-- | (`ACCOUNT  AMOUNT COMMODITY [@ PRICE COMMODITY | @@ TOTAL COMMODITY]`),
-- | `;` comments. Anything else is refused, not guessed.
module Subjects.Journal
  ( Posting
  , Written
  , Transaction
  , parseJournal
  , fromJournal
  , accountChanges
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Either (Either(..), note)
import Data.Foldable (foldl, maximum)
import Data.Int as Int
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Data.Tuple (Tuple(..))
import Hylograph.Flow.File (Connection(..), FlowFile(..), GroupIdentifier(..), ItemIdentifier(..), Law(..), Measure, Member(..), PortIdentifier(..), Provenance(..), QuantityName(..), SourceIdentifier(..), StepIdentifier(..), UnitName(..), derivedInputs, derivedOutputs)
import Hylograph.Flow.File.Amount (Amount(..), Decimal, fromDecimal)
import Hylograph.Flow.File.Amount as Amount

-- | An amount as written: its decimal and its commodity.
type Written = { decimal :: Decimal, commodity :: String }

type Posting =
  { account :: String
  , amount :: Written
  , price :: Maybe { each :: Boolean, amount :: Written }
  , comment :: Maybe String
  }

type Transaction = { line :: Int, date :: String, status :: String, description :: String, postings :: Array Posting }

-- | The transactions of a journal in the subset above, or the first line
-- | that is not.
parseJournal :: String -> Either String (Array Transaction)
parseJournal text = foldl step (Right []) numbered
  where
  numbered = Array.mapWithIndex (\i l -> { number: i + 1, text: l }) (String.split (String.Pattern "\n") text)
  step acc l = acc >>= \ts ->
    let
      trimmed = String.trim l.text
      indented = String.take 1 l.text == " " || String.take 1 l.text == "\t"
    in
      if trimmed == "" || String.take 1 trimmed == ";" then Right ts
      else if indented then case Array.unsnoc ts of
        Nothing -> Left ("line " <> show l.number <> ": a posting before any transaction")
        Just { init, last } -> do
          p <- posting l.number trimmed
          pure (Array.snoc init last { postings = Array.snoc last.postings p })
      else do
        t <- header l.number trimmed
        pure (Array.snoc ts t)

header :: Int -> String -> Either String Transaction
header number text = do
  let
    words = String.split (String.Pattern " ") text
    date = fromMaybe "" (Array.head words)
    rest = Array.drop 1 words
    status = case Array.head rest of
      Just "*" -> "*"
      Just "!" -> "!"
      _ -> ""
    description = String.trim (String.joinWith " " (if status == "" then rest else Array.drop 1 rest))
  unless (isDate date) (Left ("line " <> show number <> ": not a transaction's date: " <> date))
  pure { line: number, date, status, description, postings: [] }
  where
  isDate d = String.length d == 10 && Array.all (\c -> (c >= '0' && c <= '9') || c == '-') (CodeUnits.toCharArray d)

posting :: Int -> String -> Either String Posting
posting number text = do
  let
    withoutComment = String.trim (fromMaybe text (Array.head (String.split (String.Pattern ";") text)))
    comment = String.trim <$> (Array.index (String.split (String.Pattern ";") text) 1)
    -- the account ends at two spaces or a tab
    splitAt = String.indexOf (String.Pattern "  ") withoutComment
  i <- note ("line " <> show number <> ": a posting with no amount (two spaces after the account)") splitAt
  let
    account = String.trim (String.take i withoutComment)
    amountText = String.trim (String.drop i withoutComment)
  Tuple amountPart pricePart <- pure case String.indexOf (String.Pattern "@") amountText of
    Nothing -> Tuple amountText Nothing
    Just at -> Tuple (String.trim (String.take at amountText)) (Just (String.drop at amountText))
  amount <- written number amountPart
  price <- case pricePart of
    Nothing -> Right Nothing
    Just p -> case String.stripPrefix (String.Pattern "@@") p of
      Just total -> Just <<< { each: false, amount: _ } <$> written number (String.trim total)
      Nothing -> Just <<< { each: true, amount: _ } <$> written number (String.trim (String.drop 1 p))
  pure { account, amount, price, comment: if comment == Just "" then Nothing else comment }

written :: Int -> String -> Either String Written
written number text = case Array.filter (_ /= "") (String.split (String.Pattern " ") text) of
  [ n, commodity ] -> do
    d <- note ("line " <> show number <> ": not an amount: " <> n) (decimal n)
    pure { decimal: d, commodity }
  _ -> Left ("line " <> show number <> ": not `AMOUNT COMMODITY`: " <> text)
  where
  decimal s =
    let
      negative = String.take 1 s == "-"
      body = if negative then String.drop 1 s else s
      parts = String.split (String.Pattern ".") body
      digitsOnly t = Array.all (\c -> c >= '0' && c <= '9') (CodeUnits.toCharArray t)
    in
      case parts of
        [ whole ] | whole /= "" && digitsOnly whole -> Just { negative, whole, fraction: "" }
        [ whole, fraction ] | whole /= "" && digitsOnly whole && digitsOnly fraction -> Just { negative, whole, fraction: stripZeros fraction }
        _ -> Nothing
  stripZeros f = CodeUnits.fromCharArray (Array.reverse (Array.dropWhile (_ == '0') (Array.reverse (CodeUnits.toCharArray f))))

-- | How many places each commodity needs: the most any of its amounts has,
-- | trailing noughts dropped, and two at least.
placesOf :: Array Transaction -> Map String Int
placesOf ts = Map.fromFoldableWith max $ ts >>= \t -> t.postings <#> \p -> Tuple p.amount.commodity (max 2 (String.length p.amount.decimal.fraction))

-- | Each account's change over the journal, commodity by commodity, in
-- | each commodity's steps.
accountChanges :: Array Transaction -> Map (Tuple String String) Amount
accountChanges ts = Map.fromFoldableWith (<>) $ ts >>= \t -> t.postings <#> \p ->
  Tuple (Tuple p.account p.amount.commodity) (amountIn ts p.amount)

amountIn :: Array Transaction -> Written -> Amount
-- (`placesOf` gives every commodity places enough for each of its amounts,
-- so only an amount past 2^53 steps reads as nothing; the oracle against
-- hledger would show it)
amountIn ts w = fromMaybe (Amount 0.0) (fromDecimal (fromMaybe 2 (Map.lookup w.commodity (placesOf ts))) w.decimal)

-- | The flow file of a journal. `source`: its provenance, as a citation.
fromJournal :: { title :: String, citation :: String, link :: Maybe String, notes :: Array String } -> Array Transaction -> FlowFile
fromJournal said ts = FlowFile
  { title: said.title
  , law: ConservesExactly (fromMaybe (NonEmptyArray.singleton (QuantityName "USD")) (NonEmptyArray.fromArray (commodities <#> QuantityName)))
  , notes: said.notes <>
      [ "Accounts and transactions are steps; each posting is an item. A positive posting is written by its transaction and read by its account; a negative one, written by its account and read by its transaction. A posting holds its amount without its sign."
      , "Each commodity is a quantity conserved exactly. A posting priced in another commodity counts in its own: its transaction is an exchange, which keeps the commodity that went in and supplies the one that came out (its note gives the price and the cost it implies)."
      , "An account keeps what it gained over the month, or supplies what it lost: its line in `hledger balance`."
      ]
  , sources: [ { id: SourceIdentifier "journal", citation: said.citation, link: said.link, accessed: Nothing } ]
  , quantities: commodities <#> \c -> { name: QuantityName c, unit: UnitName c, places: fromMaybe 2 (Map.lookup c places), about: Nothing }
  , items
  , steps: transactionSteps <> accountSteps
  , wires
  , groupings: [ byAccount, byWeek ]
  , run: Nothing
  }
  where
  places = placesOf ts
  commodities = Array.fromFoldable (Map.keys places) # Array.sortWith \c -> Tuple (if c == "USD" then 0 else 1) c
  numberedTs = Array.mapWithIndex (\i t -> { index: i + 1, t }) ts
  transactionId n t = "#" <> pad2 n <> " " <> t.date
  pad2 n = if n < 10 then "0" <> show n else show n
  postingId n t k p = transactionId n t <> "." <> show k <> " " <> p.account
  quantityOf w = QuantityName w.commodity
  measureOf w = { quantity: quantityOf w, amount: Amount.absolute (amountIn ts w), source: Nothing } :: Measure
  positive w = not w.decimal.negative && amountIn ts w /= Amount 0.0
  postings = numberedTs >>= \{ index, t } -> Array.mapWithIndex (\k p -> { index, t, k: k + 1, p }) t.postings
  items = postings <#> \x ->
    { id: ItemIdentifier (postingId x.index x.t x.k x.p)
    , name: Nothing
    , count: 1
    , provenance: Made
    , holds: [ measureOf x.p.amount ]
    , supplies: []
    , keeps: []
    , note: priceNote x.p <> commentNote x.p
    }
  priceNote p = case p.price of
    Nothing -> Nothing
    Just price -> Just ("Priced at " <> (if price.each then "" else "a total of ") <> show' price.amount <> (if price.each then " each" else ""))
  commentNote p = map (\c -> "; the journal's comment: " <> c) p.comment
  show' w = (if w.decimal.negative then "-" else "") <> w.decimal.whole <> (if w.decimal.fraction == "" then "" else "." <> w.decimal.fraction) <> " " <> w.commodity
  wires = postings >>= \x ->
    let
      item = ItemIdentifier (postingId x.index x.t x.k x.p)
      port = PortIdentifier (postingId x.index x.t x.k x.p)
      transaction = StepIdentifier (transactionId x.index x.t)
      account = StepIdentifier x.p.account
    in
      if positive x.p.amount then
        [ { connection: Writes transaction port item, carries: [], note: Nothing }
        , { connection: Reads item account port, carries: [], note: Nothing }
        ]
      else
        [ { connection: Writes account port item, carries: [], note: Nothing }
        , { connection: Reads item transaction port, carries: [], note: Nothing }
        ]
  -- per transaction, per commodity, the sum of its postings in their own
  -- commodity: nought, except in an exchange
  netOf t = Map.fromFoldableWith (<>) (t.postings <#> \p -> Tuple p.amount.commodity (amountIn ts p.amount))
  transactionSteps = numberedTs <#> \{ index, t } ->
    let
      id = StepIdentifier (transactionId index t)
      net = Map.toUnfoldable (netOf t) :: Array (Tuple String Amount)
      exchanged = Array.filter (\(Tuple _ a) -> a /= Amount 0.0) net
    in
      { id
      , name: Just (t.description)
      , inputs: derivedInputs wires id
      , outputs: derivedOutputs wires id
      -- more of a commodity to the accounts than from them: the exchange supplies it
      , supplies: exchanged # Array.mapMaybe \(Tuple c a) -> if a > Amount 0.0 then Just { quantity: QuantityName c, amount: a, source: Nothing } else Nothing
      , keeps: exchanged # Array.mapMaybe \(Tuple c a) -> if a < Amount 0.0 then Just { quantity: QuantityName c, amount: Amount.negate a, source: Nothing } else Nothing
      , note: Just
          ( "Line " <> show t.line <> " of the journal, " <> t.date <> (if t.status == "*" then ", cleared" else if t.status == "!" then ", pending" else "")
              <> (if Array.null exchanged then "." else ". An exchange: " <> costNote t <> ".")
          )
      }
  costNote t = String.joinWith "; " $ t.postings # Array.mapMaybe \p -> p.price <#> \price ->
    show' p.amount <> " at " <> show' price.amount <> (if price.each then " each" else " in all")
  accounts = Array.nub (ts >>= \t -> t.postings <#> _.account) # Array.sort
  changes = accountChanges ts
  accountSteps = accounts <#> \a ->
    let
      id = StepIdentifier a
      mine = commodities # Array.mapMaybe \c -> Map.lookup (Tuple a c) changes <#> \amount -> { quantity: QuantityName c, amount, source: Nothing }
    in
      { id
      , name: Nothing
      , inputs: derivedInputs wires id
      , outputs: derivedOutputs wires id
      , supplies: mine # Array.mapMaybe \m -> if m.amount < Amount 0.0 then Just m { amount = Amount.negate m.amount } else Nothing
      , keeps: mine # Array.mapMaybe \m -> if m.amount > Amount 0.0 then Just m else Nothing
      , note: Nothing
      }

  -- the account tree: a group for every name that is the parent of another
  byAccount = { name: "by account", forest: tree "" }
  segments a = String.split (String.Pattern ":") a
  parentsOf a = let s = segments a in Array.range 1 (Array.length s - 1) <#> \n -> String.joinWith ":" (Array.take n s)
  groupNames = Array.nub (accounts >>= parentsOf) # Array.sort
  childrenOf parent = Array.filter (\name -> directlyUnder parent name) (groupNames <> accounts) # Array.nub
  directlyUnder parent name =
    let
      depth = if parent == "" then 1 else Array.length (segments parent) + 1
    in
      Array.length (segments name) == depth && (parent == "" || String.take (String.length parent + 1) name == parent <> ":")
  tree parent = childrenOf parent >>= \name ->
    (if Array.elem name accounts then [ MemberStep (StepIdentifier name) ] else [])
      <> (if Array.elem name groupNames then [ Group (GroupIdentifier name) (lastSegment name) (tree name) ] else [])
  lastSegment name = fromMaybe name (Array.last (segments name))

  -- the transactions by week of the month (days 1 to 7, 8 to 14, ...)
  byWeek = { name: "by week", forest: weeks }
  dayOf t = fromMaybe 1 (Int.fromString (String.drop 8 t.date))
  weekOf t = (dayOf t - 1) / 7 + 1
  lastWeek = fromMaybe 0 (maximum (ts <#> weekOf))
  weeks = Array.range 1 lastWeek # Array.mapMaybe \w ->
    case Array.filter (\x -> weekOf x.t == w) numberedTs of
      [] -> Nothing
      these ->
        let
          first = 7 * (w - 1) + 1
        in
          Just (Group (GroupIdentifier ("week " <> show w)) ("days " <> show first <> " to " <> show (first + 6)) (these <#> \x -> MemberStep (StepIdentifier (transactionId x.index x.t))))
