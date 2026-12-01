-- | The text form of a flow file (`.flow`): one canonical printing, and a
-- | parser that reads it back to the same value.
-- |
-- | ```
-- | flow-file 1
-- | flow "Two steps and a transfer"
-- | law conserves energy within 0.05 quads
-- |
-- | source chart "The chart, 2024" link "https://example.org/chart.png"
-- |
-- | quantity energy unit quads places 2
-- |
-- | item "Coal > Power" holds 7.01 quads
-- |
-- | step "Coal" supplies 7.87 quads
-- | step "Power" keeps 7.01 quads
-- |
-- | wire step "Coal" -> item "Coal > Power"
-- | wire item "Coal > Power" -> step "Power"
-- |
-- | grouping "by kind"
-- |   group "Fossil"
-- |     step "Coal"
-- | ```
-- |
-- | LINES. Every declaration is one line, a keyword and then clauses in a
-- | fixed order, each clause left out when it says nothing: a name, a count
-- | of 1, a wire's port where it is the item's identifier, a step's inputs
-- | and outputs where they are what its wires name (`derivedInputs`), a
-- | group's name where it is its identifier. Only a grouping's members and a
-- | run's marks are indented, two spaces a level. A figure is an amount and
-- | a unit, written to exactly the places its quantity declares
-- | (`7.01 quads`), and `from` a source where it has its own.
-- |
-- | THE VERSION. The first line names the format and its version,
-- | `flow-file 1`, so a file says which grammar it was written in and a
-- | later parser can tell an old file from a new one. This parser reads
-- | version 1 and refuses any other, and a file without the line, at that
-- | line.
-- |
-- | THE ORDER. The version, the title and then the law, so the law is the second thing a
-- | reader meets; then notes, sources, quantities, items, steps, wires,
-- | groupings and the run, a blank line between kinds. The parser takes the
-- | declarations of each kind in the order written, whatever the kinds'
-- | order; the printer puts them back in this one. So `parse (print f) = f`
-- | for every file, and a file the printer wrote is a fixed point of
-- | `print <<< parse`.
module Hylograph.Flow.File.Text
  ( print
  , parse
  , ParseFailure
  , formatVersion
  , lawText
  , lawInWords
  , amountText
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Either (Either(..), note)
import Data.Foldable (foldl)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Number as Number
import Data.Number.Format as NumberFormat
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Data.Traversable (traverse)
import Hylograph.Flow.File (Connection(..), FlowFile(..), GroupIdentifier(..), ItemDeclaration, ItemIdentifier(..), Law(..), Mark, Measure, Member(..), PortIdentifier(..), Provenance(..), Quantity, QuantityName(..), RunMark, Source, SourceIdentifier(..), StepDeclaration, StepIdentifier(..), UnitName(..), WireDeclaration, derivedInputs, derivedOutputs, markWord, marks)
import Hylograph.Flow.File.Amount (Amount, Decimal, fromDecimal, written)
import Hylograph.Flow.File.Amount as Amount
import Parsing (Parser, fail, runParser, parseErrorMessage, parseErrorPosition, Position(..))
import Parsing.Combinators (lookAhead, optionMaybe, sepBy1, try)
import Parsing.String (char, eof, satisfy, satisfyCodePoint, string)

-- ---------------------------------------------------------------------------
-- Printing
-- ---------------------------------------------------------------------------

print :: FlowFile -> String
print file@(FlowFile f) = String.joinWith "\n" (Array.intercalate [ "" ] (Array.filter (not <<< Array.null) sections)) <> "\n"
  where
  sections =
    [ [ "flow-file " <> show formatVersion, "flow " <> quoted f.title, "law " <> printLaw file f.law ]
    , f.notes <#> \n -> "note " <> quoted n
    , f.sources <#> printSource
    , f.quantities <#> printQuantity
    , f.items <#> printItem file
    , f.steps <#> printStep file f.wires
    , f.wires <#> printWire file
    ]
      <> (f.groupings <#> printGrouping)
      <> [ maybe' [] printRun f.run ]

maybe' :: forall a b. b -> (a -> b) -> Maybe a -> b
maybe' none some = case _ of
  Just a -> some a
  Nothing -> none

clauses :: Array (Maybe String) -> String
clauses = String.joinWith " " <<< Array.catMaybes

quoted :: String -> String
quoted s = "\"" <> String.joinWith "" (CodeUnits.toCharArray s <#> escape) <> "\""
  where
  escape = case _ of
    '"' -> "\\\""
    '\\' -> "\\\\"
    '\n' -> "\\n"
    '\t' -> "\\t"
    '\r' -> "\\r"
    c -> CodeUnits.singleton c

unitOf :: FlowFile -> QuantityName -> { unit :: String, places :: Int }
unitOf (FlowFile f) name = case Array.find (\q -> q.name == name) f.quantities of
  Just q -> { unit: unUnit q.unit, places: q.places }
  -- a figure of an undeclared quantity: written by its name, to no places,
  -- which no parse accepts (`Hylograph.Flow.File.Law.problems` says so)
  Nothing -> { unit: unQuantity name, places: 0 }

unUnit :: UnitName -> String
unUnit (UnitName u) = u

unQuantity :: QuantityName -> String
unQuantity (QuantityName q) = q

printAmount :: FlowFile -> QuantityName -> Amount -> String
printAmount file quantity amount = let u = unitOf file quantity in written u.places amount <> " " <> u.unit

printMeasure :: FlowFile -> Measure -> String
printMeasure file m = printAmount file m.quantity m.amount <> case m.source of
  Just (SourceIdentifier s) -> " from " <> s
  Nothing -> ""

measures :: FlowFile -> String -> Array Measure -> Maybe String
measures file label ms
  | Array.null ms = Nothing
  | otherwise = Just (label <> " " <> String.joinWith ", " (ms <#> printMeasure file))

printLaw :: FlowFile -> Law -> String
printLaw file = case _ of
  ConservesNothing -> "conserves nothing"
  ConservesExactly qs -> "conserves " <> String.joinWith ", " (NonEmptyArray.toArray qs <#> unQuantity) <> " exactly"
  ConservesWithin ts -> "conserves " <> String.joinWith ", "
    (NonEmptyArray.toArray ts <#> \t -> unQuantity t.quantity <> " within " <> printAmount file t.quantity t.tolerance)

-- | The law as the file writes it: `conserves energy within 0.05 quads`.
lawText :: FlowFile -> String
lawText file@(FlowFile f) = printLaw file f.law

-- | What the law means, in a sentence for a reader who does not know the
-- | format: "At every step and every item, the energy that enters (in
-- | quads) equals the energy that leaves, or comes to rest there, to within
-- | 0.05 quads."
lawInWords :: FlowFile -> String
lawInWords file@(FlowFile f) = case f.law of
  ConservesNothing ->
    "Nothing is conserved: the flow says what each step reads and writes, and the law is that everything read has a writer or is given from outside."
  ConservesExactly qs ->
    "At every step and every item, " <> both (NonEmptyArray.toArray qs <#> \q -> balance q) <> ", exactly, to the "
      <> String.joinWith " and the " (NonEmptyArray.toArray qs <#> \q -> "smallest step of the " <> unQuantity q <> " (" <> printAmount file q (Amount.Amount 1.0) <> ")")
      <> "."
  ConservesWithin ts ->
    "At every step and every item, " <> both (NonEmptyArray.toArray ts <#> \t -> balance t.quantity <> ", to within " <> printAmount file t.quantity t.tolerance) <> "."
  where
  balance q = "the " <> unQuantity q <> " that enters (in " <> (unitOf file q).unit <> ") equals the " <> unQuantity q <> " that leaves or comes to rest there"
  both = case _ of
    [ one ] -> one
    many -> String.joinWith "; and " many

-- | An amount of a quantity in its unit, to the places the file declares:
-- | `7.01 quads`.
amountText :: FlowFile -> QuantityName -> Amount -> String
amountText = printAmount

printSource :: Source -> String
printSource s = clauses
  [ Just ("source " <> unSource s.id)
  , Just (quoted s.citation)
  , s.link <#> \l -> "link " <> quoted l
  , s.accessed <#> \a -> "accessed " <> quoted a
  ]
  where
  unSource (SourceIdentifier i) = i

printQuantity :: Quantity -> String
printQuantity q = clauses
  [ Just ("quantity " <> unQuantity q.name)
  , Just ("unit " <> unUnit q.unit)
  , Just ("places " <> show q.places)
  , q.about <#> \a -> "about " <> quoted a
  ]

named :: Maybe String -> Maybe String
named = map \n -> "named " <> quoted n

noted :: Maybe String -> Maybe String
noted = map \n -> "note " <> quoted n

printItem :: FlowFile -> ItemDeclaration -> String
printItem file it = clauses
  [ Just ("item " <> quoted (unItem it.id))
  , named it.name
  , if it.count == 1 then Nothing else Just ("count " <> show it.count)
  , case it.provenance of
      Given -> Just "given"
      Made -> Nothing
  , measures file "holds" it.holds
  , measures file "supplies" it.supplies
  , measures file "keeps" it.keeps
  , noted it.note
  ]

ports :: String -> Array PortIdentifier -> Array PortIdentifier -> Maybe String
ports label declared derived
  | declared == derived = Nothing
  | Array.null declared = Just (label <> " none")
  | otherwise = Just (label <> " " <> String.joinWith ", " (declared <#> quoted <<< unPort))

printStep :: FlowFile -> Array WireDeclaration -> StepDeclaration -> String
printStep file wires st = clauses
  [ Just ("step " <> quoted (unStep st.id))
  , named st.name
  , ports "inputs" st.inputs (derivedInputs wires st.id)
  , ports "outputs" st.outputs (derivedOutputs wires st.id)
  , measures file "supplies" st.supplies
  , measures file "keeps" st.keeps
  , noted st.note
  ]

printWire :: FlowFile -> WireDeclaration -> String
printWire file w = clauses
  [ Just ("wire " <> ends)
  , measures file "carries" w.carries
  , noted w.note
  ]
  where
  port i p = if unPort p == unItem i then "" else " port " <> quoted (unPort p)
  ends = case w.connection of
    Writes s p i -> "step " <> quoted (unStep s) <> port i p <> " -> item " <> quoted (unItem i)
    Reads i s p -> "item " <> quoted (unItem i) <> " -> step " <> quoted (unStep s) <> port i p

printGrouping :: { name :: String, forest :: Array Member } -> Array String
printGrouping g = [ "grouping " <> quoted g.name ] <> Array.concatMap (member 1) g.forest
  where
  indent depth = String.joinWith "" (Array.replicate depth "  ")
  member depth = case _ of
    MemberStep s -> [ indent depth <> "step " <> quoted (unStep s) ]
    MemberItem i -> [ indent depth <> "item " <> quoted (unItem i) ]
    Group (GroupIdentifier gid) name inner ->
      [ indent depth <> "group " <> quoted gid <> (if name == gid then "" else " named " <> quoted name) ]
        <> Array.concatMap (member (depth + 1)) inner

printRun :: { label :: Maybe String, marks :: Array RunMark } -> Array String
printRun r = [ clauses [ Just "run", r.label <#> quoted ] ] <> (r.marks <#> printMark)
  where
  printMark m = "  " <> clauses
    [ Just ("mark " <> quoted (unStep m.step))
    , m.mark <#> markWord
    , m.start <#> \t -> "from " <> NumberFormat.toString t
    , m.end <#> \t -> "to " <> NumberFormat.toString t
    ]

unItem :: ItemIdentifier -> String
unItem (ItemIdentifier i) = i

unStep :: StepIdentifier -> String
unStep (StepIdentifier s) = s

unPort :: PortIdentifier -> String
unPort (PortIdentifier p) = p

-- ---------------------------------------------------------------------------
-- Parsing
-- ---------------------------------------------------------------------------

-- | Where and why a text is not a flow file: the line (from 1), the column
-- | (from 1, 0 where the fault is the line as a whole or the file), and the
-- | reason.
type ParseFailure = { line :: Int, column :: Int, message :: String }

-- | A figure as written, before its unit is looked up.
type RawMeasure = { decimal :: Decimal, unit :: String, source :: Maybe String }

data RawLaw
  = RawNothing
  | RawExactly (Array String)
  | RawWithin (Array { quantity :: String, decimal :: Decimal, unit :: String })

type RawItem =
  { id :: String
  , name :: Maybe String
  , count :: Maybe Int
  , given :: Boolean
  , holds :: Array RawMeasure
  , supplies :: Array RawMeasure
  , keeps :: Array RawMeasure
  , note :: Maybe String
  }

type RawStep =
  { id :: String
  , name :: Maybe String
  , inputs :: Maybe (Array String)
  , outputs :: Maybe (Array String)
  , supplies :: Array RawMeasure
  , keeps :: Array RawMeasure
  , note :: Maybe String
  }

data RawEnds
  = RawWrites String (Maybe String) String
  | RawReads String String (Maybe String)

type RawWire = { ends :: RawEnds, carries :: Array RawMeasure, note :: Maybe String }

data RawMember
  = RawMemberStep String
  | RawMemberItem String
  | RawGroup String (Maybe String)

data Line
  = TitleLine String
  | LawLine RawLaw
  | NoteLine String
  | SourceLine Source
  | QuantityLine { name :: String, unit :: String, places :: Int, about :: Maybe String }
  | ItemLine RawItem
  | StepLine RawStep
  | WireLine RawWire
  | GroupingLine String
  | RunLine (Maybe String)
  | MemberLine RawMember
  | MarkLine RunMark

type Numbered = { number :: Int, indent :: Int, line :: Line }

parse :: String -> Either ParseFailure FlowFile
parse text = do
  declarations <- versioned (Array.filter (\l -> String.trim l.content /= "") lines)
  numbered <- traverse readLine declarations
  assemble numbered
  where
  lines = Array.mapWithIndex (\i content -> { number: i + 1, content: stripReturn content }) (String.split (String.Pattern "\n") text)
  stripReturn s = fromMaybe s (String.stripSuffix (String.Pattern "\r") s)

-- | The version of the format this module prints and reads: the first line
-- | of every file is `flow-file 1`.
formatVersion :: Int
formatVersion = 1

-- | The lines after the version line, where it is the first and names this
-- | version.
versioned :: Array { number :: Int, content :: String } -> Either ParseFailure (Array { number :: Int, content :: String })
versioned given = case Array.uncons given of
  Nothing -> Left { line: 1, column: 1, message: "an empty file: a flow file begins with flow-file " <> show formatVersion }
  Just { head, tail } -> case String.stripPrefix (String.Pattern "flow-file ") (String.trim head.content) of
    Nothing -> Left { line: head.number, column: 1, message: "a flow file begins with its version: flow-file " <> show formatVersion }
    Just written
      | String.trim written == show formatVersion -> Right tail
      | otherwise -> Left { line: head.number, column: 11, message: "version " <> String.trim written <> " of the flow file; this reads version " <> show formatVersion }

readLine :: { number :: Int, content :: String } -> Either ParseFailure Numbered
readLine l =
  let
    body = dropSpaces l.content
    spaces = String.length l.content - String.length body
  in
    case runParser body (lineParser spaces <* eof) of
      Right line -> Right { number: l.number, indent: spaces, line }
      Left e -> case parseErrorPosition e of
        Position p -> Left { line: l.number, column: p.column + spaces, message: parseErrorMessage e }
  where
  dropSpaces s = CodeUnits.fromCharArray (Array.dropWhile (_ == ' ') (CodeUnits.toCharArray s))

lineParser :: Int -> Parser String Line
lineParser indent
  | indent == 0 = topLevel
  | otherwise = nested

topLevel :: Parser String Line
topLevel =
  (keyword "flow" *> (TitleLine <$> stringLiteral))
    <|> (keyword "law" *> (LawLine <$> lawParser))
    <|> (keyword "note" *> (NoteLine <$> stringLiteral))
    <|> (keyword "source" *> (SourceLine <$> sourceParser))
    <|> (keyword "quantity" *> (QuantityLine <$> quantityParser))
    <|> (keyword "item" *> (ItemLine <$> itemParser))
    <|> (keyword "step" *> (StepLine <$> stepParser))
    <|> (keyword "wire" *> (WireLine <$> wireParser))
    <|> (keyword "grouping" *> (GroupingLine <$> stringLiteral))
    <|> (try (string "run") *> (RunLine <$> optionMaybe (gap *> stringLiteral)))
    <|> fail "expected a declaration: flow, law, note, source, quantity, item, step, wire, grouping or run"

nested :: Parser String Line
nested =
  (keyword "group" *> (MemberLine <$> (RawGroup <$> stringLiteral <*> optionMaybe (clause "named" stringLiteral))))
    <|> (keyword "step" *> (MemberLine <<< RawMemberStep <$> stringLiteral))
    <|> (keyword "item" *> (MemberLine <<< RawMemberItem <$> stringLiteral))
    <|> (keyword "mark" *> (MarkLine <$> markParser))
    <|> fail "expected a member (group, step or item) or a run's mark"

-- | A keyword and the gap after it.
keyword :: String -> Parser String Unit
keyword text = try (string text *> gap)

-- | One or more spaces.
gap :: Parser String Unit
gap = void (Array.some (char ' '))

-- | An optional clause: a gap, its keyword, a gap, its value.
clause :: forall a. String -> Parser String a -> Parser String a
clause text value = try (gap *> string text *> gap) *> value

flag :: String -> Parser String Boolean
flag text = isJust <$> optionMaybe (try (gap *> string text *> notWordChar))

notWordChar :: Parser String Unit
notWordChar = (eof <|> void (lookAhead (char ' ')))

stringLiteral :: Parser String String
stringLiteral = do
  _ <- char '"'
  pieces <- Array.many (escaped <|> plain)
  _ <- char '"'
  pure (String.joinWith "" pieces)
  where
  -- by code point, so a character outside the BMP is read whole
  plain = String.singleton <$> satisfyCodePoint (\c -> c /= String.codePointFromChar '"' && c /= String.codePointFromChar '\\')
  escaped = char '\\' *> do
    c <- satisfy (const true)
    case c of
      'n' -> pure "\n"
      't' -> pure "\t"
      'r' -> pure "\r"
      '"' -> pure "\""
      '\\' -> pure "\\"
      _ -> fail ("unknown escape \\" <> CodeUnits.singleton c)

word :: Parser String String
word = do
  first <- satisfy isWordStart
  rest <- Array.many (satisfy isWordChar)
  pure (CodeUnits.fromCharArray (Array.cons first rest))
  where
  isWordStart c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c == '_'
  isWordChar c = isWordStart c || (c >= '0' && c <= '9') || c == '-'

digits :: Parser String String
digits = CodeUnits.fromCharArray <$> Array.some (satisfy \c -> c >= '0' && c <= '9')

natural :: Parser String Int
natural = do
  ds <- digits
  case Int.fromString ds of
    Just n -> pure n
    Nothing -> fail "a whole number too large"

decimal :: Parser String Decimal
decimal = do
  negative <- isJust <$> optionMaybe (char '-')
  whole <- digits
  fraction <- fromMaybe "" <$> optionMaybe (char '.' *> digits)
  pure { negative, whole, fraction }

-- | A time: whatever a JavaScript number prints as, read back by it.
time :: Parser String Number
time = do
  chars <- Array.some (satisfy \c -> (c >= '0' && c <= '9') || c == '.' || c == 'e' || c == 'E' || c == '+' || c == '-')
  let s = CodeUnits.fromCharArray chars
  case Number.fromString s of
    Just n | Number.isFinite n && String.length s > 0 -> pure n
    _ -> fail ("not a time: " <> s)

measureParser :: Parser String RawMeasure
measureParser = do
  d <- decimal
  gap
  unit <- word
  source <- optionMaybe (clause "from" word)
  pure { decimal: d, unit, source }

measureList :: String -> Parser String (Array RawMeasure)
measureList name = fromMaybe [] <$> optionMaybe (clause name (Array.fromFoldable <$> sepBy1 measureParser (try (string "," *> gap))))

lawParser :: Parser String RawLaw
lawParser = keyword "conserves" *> (nothing <|> within <|> exactly)
  where
  nothing = try (string "nothing" <* eof) $> RawNothing
  within = try do
    ts <- sepBy1 tolerance (try (string "," *> gap))
    pure (RawWithin (Array.fromFoldable ts))
  tolerance = try do
    quantity <- word
    _ <- gap *> string "within" *> gap
    d <- decimal
    gap
    unit <- word
    pure { quantity, decimal: d, unit }
  exactly = do
    qs <- sepBy1 word (try (string "," *> gap))
    _ <- gap *> string "exactly"
    pure (RawExactly (Array.fromFoldable qs))

sourceParser :: Parser String Source
sourceParser = do
  id <- word
  gap
  citation <- stringLiteral
  link <- optionMaybe (clause "link" stringLiteral)
  accessed <- optionMaybe (clause "accessed" stringLiteral)
  pure { id: SourceIdentifier id, citation, link, accessed }

quantityParser :: Parser String { name :: String, unit :: String, places :: Int, about :: Maybe String }
quantityParser = do
  name <- word
  unit <- clause "unit" word
  places <- clause "places" natural
  about <- optionMaybe (clause "about" stringLiteral)
  pure { name, unit, places, about }

itemParser :: Parser String RawItem
itemParser = do
  id <- stringLiteral
  name <- optionMaybe (clause "named" stringLiteral)
  count <- optionMaybe (clause "count" natural)
  given <- flag "given"
  holds <- measureList "holds"
  supplies <- measureList "supplies"
  keeps <- measureList "keeps"
  note <- optionMaybe (clause "note" stringLiteral)
  pure { id, name, count, given, holds, supplies, keeps, note }

portList :: String -> Parser String (Maybe (Array String))
portList name = optionMaybe (clause name (none <|> some))
  where
  none = try (string "none") $> []
  some = Array.fromFoldable <$> sepBy1 stringLiteral (try (string "," *> gap))

stepParser :: Parser String RawStep
stepParser = do
  id <- stringLiteral
  name <- optionMaybe (clause "named" stringLiteral)
  inputs <- portList "inputs"
  outputs <- portList "outputs"
  supplies <- measureList "supplies"
  keeps <- measureList "keeps"
  note <- optionMaybe (clause "note" stringLiteral)
  pure { id, name, inputs, outputs, supplies, keeps, note }

wireParser :: Parser String RawWire
wireParser = do
  ends <- writes <|> reads
  carries <- measureList "carries"
  note <- optionMaybe (clause "note" stringLiteral)
  pure { ends, carries, note }
  where
  arrow = gap *> string "->" *> gap
  writes = do
    keyword "step"
    s <- stringLiteral
    p <- optionMaybe (clause "port" stringLiteral)
    arrow
    keyword "item"
    i <- stringLiteral
    pure (RawWrites s p i)
  reads = do
    keyword "item"
    i <- stringLiteral
    arrow
    keyword "step"
    s <- stringLiteral
    p <- optionMaybe (clause "port" stringLiteral)
    pure (RawReads i s p)

markParser :: Parser String RunMark
markParser = do
  step <- stringLiteral
  mark <- optionMaybe (try (gap *> markWordParser))
  start <- optionMaybe (clause "from" time)
  end <- optionMaybe (clause "to" time)
  pure { step: StepIdentifier step, mark, start, end }

markWordParser :: Parser String Mark
markWordParser = do
  w <- word
  case Array.find (\m -> markWord m == w) marks of
    Just m -> pure m
    Nothing -> fail ("not a mark: " <> w)

-- ---------------------------------------------------------------------------
-- Assembling the lines into a file
-- ---------------------------------------------------------------------------

failAt :: forall a. Int -> String -> Either ParseFailure a
failAt line message = Left { line, column: 0, message }

type Gathered =
  { titles :: Array { number :: Int, title :: String }
  , laws :: Array { number :: Int, law :: RawLaw }
  , notes :: Array String
  , sources :: Array Source
  , quantities :: Array { number :: Int, name :: String, unit :: String, places :: Int, about :: Maybe String }
  , items :: Array { number :: Int, item :: RawItem }
  , steps :: Array { number :: Int, step :: RawStep }
  , wires :: Array { number :: Int, wire :: RawWire }
  , groupings :: Array { number :: Int, name :: String, body :: Array Numbered }
  , runs :: Array { number :: Int, label :: Maybe String, body :: Array Numbered }
  }

assemble :: Array Numbered -> Either ParseFailure FlowFile
assemble numbered = do
  gathered <- gather numbered
  title <- case gathered.titles of
    [ t ] -> Right t.title
    [] -> failAt 1 "no `flow` line (the title)"
    more -> failAt (fromMaybe 1 (_.number <$> Array.index more 1)) "a second `flow` line"
  rawLaw <- case gathered.laws of
    [ l ] -> Right l
    [] -> failAt 1 "no `law` line"
    more -> failAt (fromMaybe 1 (_.number <$> Array.index more 1)) "a second `law` line"
  quantities <- traverse quantity gathered.quantities
  let
    duplicateUnit = Array.find (\q -> Array.length (Array.filter (\r -> r.unit == q.unit) gathered.quantities) > 1) gathered.quantities
  case duplicateUnit of
    Just q -> failAt q.number ("the unit " <> q.unit <> " is declared for two quantities; a figure's unit must name one")
    Nothing -> pure unit
  let
    byUnit u = Array.find (\q -> q.unit == UnitName u) quantities
    byName n = Array.find (\q -> q.name == QuantityName n) quantities
    measure number raw = case byUnit raw.unit of
      Nothing -> failAt number ("no quantity is declared with the unit " <> raw.unit)
      Just q -> case fromDecimal q.places raw.decimal of
        Nothing -> failAt number ("the figure in " <> raw.unit <> " has more than " <> show q.places <> " places, or too many digits")
        Just amount -> Right { quantity: q.name, amount, source: SourceIdentifier <$> raw.source }
    measureAll number = traverse (measure number)
  law <- case rawLaw.law of
    RawNothing -> Right ConservesNothing
    RawExactly names -> do
      qs <- traverse (\n -> note' rawLaw.number ("the law names " <> n <> ", which is not a declared quantity") (_.name <$> byName n)) names
      note' rawLaw.number "the law names no quantity" (ConservesExactly <$> NonEmptyArray.fromArray qs)
    RawWithin ts -> do
      resolved <- ts # traverse \t -> do
        q <- note' rawLaw.number ("the law names " <> t.quantity <> ", which is not a declared quantity") (byName t.quantity)
        when (q.unit /= UnitName t.unit) (failAt rawLaw.number ("the tolerance of " <> t.quantity <> " is in " <> t.unit <> ", not its unit"))
        tolerance <- note' rawLaw.number ("the tolerance of " <> t.quantity <> " has too many places or digits") (fromDecimal q.places t.decimal)
        pure { quantity: q.name, tolerance }
      note' rawLaw.number "the law names no quantity" (ConservesWithin <$> NonEmptyArray.fromArray resolved)
  items <- gathered.items # traverse \{ number, item } -> do
    holds <- measureAll number item.holds
    supplies <- measureAll number item.supplies
    keeps <- measureAll number item.keeps
    pure
      { id: ItemIdentifier item.id
      , name: item.name
      , count: fromMaybe 1 item.count
      , provenance: if item.given then Given else Made
      , holds
      , supplies
      , keeps
      , note: item.note
      }
  wires <- gathered.wires # traverse \{ number, wire } -> do
    carries <- measureAll number wire.carries
    pure
      { connection: case wire.ends of
          RawWrites s p i -> Writes (StepIdentifier s) (PortIdentifier (fromMaybe i p)) (ItemIdentifier i)
          RawReads i s p -> Reads (ItemIdentifier i) (StepIdentifier s) (PortIdentifier (fromMaybe i p))
      , carries
      , note: wire.note
      }
  steps <- gathered.steps # traverse \{ number, step } -> do
    supplies <- measureAll number step.supplies
    keeps <- measureAll number step.keeps
    let id = StepIdentifier step.id
    pure
      { id
      , name: step.name
      , inputs: maybe' (derivedInputs wires id) (map PortIdentifier) step.inputs
      , outputs: maybe' (derivedOutputs wires id) (map PortIdentifier) step.outputs
      , supplies
      , keeps
      , note: step.note
      }
  groupings <- gathered.groupings # traverse \g -> do
    forest <- forestOf 2 g.body
    pure { name: g.name, forest }
  run <- case gathered.runs of
    [] -> Right Nothing
    [ r ] -> do
      ms <- r.body # traverse \l -> case l.line of
        MarkLine m | l.indent == 2 -> Right m
        _ -> failAt l.number "a run holds only `mark` lines, indented two spaces"
      pure (Just { label: r.label, marks: ms })
    more -> failAt (fromMaybe 1 (_.number <$> Array.index more 1)) "a second `run`"
  pure $ FlowFile
    { title
    , law
    , notes: gathered.notes
    , sources: gathered.sources
    , quantities
    , items
    , steps
    , wires
    , groupings
    , run
    }
  where
  note' :: forall a. Int -> String -> Maybe a -> Either ParseFailure a
  note' number message = note { line: number, column: 0, message }
  quantity q = Right { name: QuantityName q.name, unit: UnitName q.unit, places: q.places, about: q.about }

gather :: Array Numbered -> Either ParseFailure Gathered
gather lines = _.gathered <$> foldl step (Right { gathered: empty, block: NoBlock }) lines
  where
  empty = { titles: [], laws: [], notes: [], sources: [], quantities: [], items: [], steps: [], wires: [], groupings: [], runs: [] }
  step acc l = acc >>= \{ gathered: g, block } ->
    let
      top g' = Right { gathered: g', block: NoBlock }
    in
      case l.line of
        TitleLine title -> top g { titles = Array.snoc g.titles { number: l.number, title } }
        LawLine law -> top g { laws = Array.snoc g.laws { number: l.number, law } }
        NoteLine n -> top g { notes = Array.snoc g.notes n }
        SourceLine s -> top g { sources = Array.snoc g.sources s }
        QuantityLine q -> top g { quantities = Array.snoc g.quantities { number: l.number, name: q.name, unit: q.unit, places: q.places, about: q.about } }
        ItemLine item -> top g { items = Array.snoc g.items { number: l.number, item } }
        StepLine s -> top g { steps = Array.snoc g.steps { number: l.number, step: s } }
        WireLine wire -> top g { wires = Array.snoc g.wires { number: l.number, wire } }
        GroupingLine name -> Right { gathered: g { groupings = Array.snoc g.groupings { number: l.number, name, body: [] } }, block: InGrouping }
        RunLine label -> Right { gathered: g { runs = Array.snoc g.runs { number: l.number, label, body: [] } }, block: InRun }
        MemberLine _ -> into block g
        MarkLine _ -> into block g
    where
    into block g = case block of
      NoBlock -> failAt l.number "an indented line must follow a `grouping` or a `run`"
      InGrouping -> Right { gathered: g { groupings = appendLast g.groupings }, block }
      InRun -> Right { gathered: g { runs = appendLast g.runs }, block }
    appendLast :: forall r. Array { body :: Array Numbered | r } -> Array { body :: Array Numbered | r }
    appendLast blocks = fromMaybe blocks (Array.modifyAt (Array.length blocks - 1) (\x -> x { body = Array.snoc x.body l }) blocks)

data Block = NoBlock | InGrouping | InRun

-- | The members at one depth (in spaces), each group with the lines under
-- | it, deeper by two.
forestOf :: Int -> Array Numbered -> Either ParseFailure (Array Member)
forestOf depth lines = case Array.uncons lines of
  Nothing -> Right []
  Just { head, tail } ->
    if head.indent /= depth then failAt head.number ("expected indentation of " <> show depth <> " spaces")
    else
      let
        under = Array.takeWhile (\l -> l.indent > depth) tail
        rest = Array.dropWhile (\l -> l.indent > depth) tail
      in
        do
          here <- case head.line of
            MemberLine (RawMemberStep s) | Array.null under -> Right (MemberStep (StepIdentifier s))
            MemberLine (RawMemberItem i) | Array.null under -> Right (MemberItem (ItemIdentifier i))
            MemberLine (RawGroup gid name) -> do
              inner <- forestOf (depth + 2) under
              pure (Group (GroupIdentifier gid) (fromMaybe gid name) inner)
            MemberLine _ -> failAt head.number "only a group has members under it"
            _ -> failAt head.number "a grouping holds only group, step and item lines"
          more <- forestOf depth rest
          pure (Array.cons here more)
