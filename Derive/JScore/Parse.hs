-- Copyright 2024 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt
module Derive.JScore.Parse (
    Element
    , parseScore
    , parseText
    , unparse
    , pOrderList
) where
import qualified Data.List as List
import qualified Data.Text as Text

import qualified Util.Lists as Lists
import qualified Util.P as P
import qualified Util.ParseM as ParseM

import qualified Derive.JScore.T as T
import qualified Derive.TScore.Parse as Parse
import           Derive.TScore.Parse (Element, Parser)
import qualified Derive.TScore.T as TScore.T

import           Global


type Error = Text

parseScore :: Text -> Either Error T.ParsedScore
parseScore = parseText

parseText :: Element a => Text -> Either Error a
parseText = first txt . Parse.parseText (Parse.parse Parse.defaultConfig)

unparse :: Parse.Element a => a -> Text
unparse = Parse.unparse Parse.defaultConfig

instance Parse.Element T.ParsedScore where
    parse config = Parse.pWhitespace
        *> (T.Score <$> P.many (Parse.parse config))
    unparse config (T.Score toplevels) =
        Text.unlines $ map (Parse.unparse config) toplevels

instance Parse.Element (T.Toplevel T.ParsedBlock) where
    parse config = Parse.lexeme $
        T.ToplevelOrder <$> Parse.parse config
        <|> T.ToplevelBalungan <$> Parse.parse config
        <|> T.ToplevelMeta <$> Parse.parse config
        <|> T.BlockDefinition <$> Parse.parse config
    unparse config = \case
        T.ToplevelMeta a -> Parse.unparse config a
        T.ToplevelBalungan a -> Parse.unparse config a
        T.BlockDefinition a -> Parse.unparse config a
        T.ToplevelOrder a -> Parse.unparse config a

instance Parse.Element T.Meta where
    parse _ = do
        TScore.T.Directive _pos key mbVal <- Parse.pDirective True
        val <- maybe (fail $ "directive with no val: " <> untxt key) pure mbVal
        case key of
            "form" -> parseEnum key T.Form T.formEnum val
            "instrument" -> parseEnum key T.Instrument T.instrumentEnum val
            "irama" -> parseEnum key T.Irama T.iramaEnum val
            "laras" -> parseEnum key T.Laras T.larasEnum val
            "piece" -> pure $ T.Piece val
            "section" -> pure $ T.Section val
            "source" -> pure $ T.Source val
            _ -> fail $ "unknown meta: " <> untxt key <> " = " <> untxt val
    unparse _ = \case
        T.Form a -> un "form" (T.formEnum a)
        T.Instrument a -> un "instrument" (T.instrumentEnum a)
        T.Irama a -> un "irama" (T.iramaEnum a)
        T.Laras a -> un "laras" (T.larasEnum a)
        T.Piece a -> un "piece" a
        T.Section a -> un "section" a
        T.Source a -> un "source" a
        where un key val = mconcat ["%", key, " = ", val]

parseEnum :: (Bounded a, Enum a, MonadFail m) => Text -> (a -> val)
    -> (a -> Text) -> Text -> m val
parseEnum key make unparse val =
    either (fail . untxt . (unknown<>)) (pure . make) $ T.parseEnum unparse val
    where unknown = "unknown " <> key <> ": "

-- | 1234 name [ tracks ]
instance Parse.Element T.ParsedBlock where
    parse config = do
        blockPos <- Parse.getPos
        blockGatra <- Parse.lexeme $ Parse.parse config
        -- I want to be able to parse gantung-5 seleh-3, but I can't parse
        -- numbers and use normal whitespace because then "1234\n1234\n"
        -- is ambiguous either a name or another Gatra.  So don't allow
        -- a newline.  It's a bit unsatisfying because it makes newlines
        -- matter.  Alternately, I could do an alternate "inferred tracks"
        -- notation, like say "1234 names *"
        -- As a special hack, support 1/2 as a modifier, since it's common.
        blockNames <- P.many $ lexemeS (pName <|> "1/2")
        blockTransition <- P.optional $ lexemeS (Parse.parse config)
        blockTracks <- P.optional $ Parse.parse config
        pure $ T.Block
            { blockGatra, blockNames, blockTransition, blockTracks, blockPos
            , blockFinal = Nothing, blockChord = Nothing
            }
    unparse config block = Text.unwords $ concat
        [ [Parse.unparse config blockGatra]
        , blockNames
        , maybe [] ((:[]) . Parse.unparse config) blockTransition
        , maybe [] ((:[]) . Parse.unparse config) blockTracks
        ]
        where
        T.Block { blockGatra, blockNames, blockTransition, blockTracks } = block

instance Parse.Element (T.Balungan T.ParsedPitch) where
    parse config = do
        Parse.keyword "balungan"
        fmap T.Balungan $
            Parse.lexeme "[" *> P.some section <* Parse.lexeme "]"
        where
        section = (,)
            <$> Parse.lexeme (">" *> Parse.pWord)
            <*> (P.some (Parse.lexeme (Parse.parse config)))
    unparse config (T.Balungan sections) = Text.unwords $
        "balungan" : "[" : concatMap section sections ++ ["]"]
        where
        section (name, gatras) =
            ">" <> name : map (Parse.unparse config) gatras

pName :: Parser Text
pName = Text.cons
    <$> P.satisfy (\c -> 'a' <= c && c <= 'z')
    <*> P.takeWhile1
        (\c -> 'a' <= c && c <= 'z' || '0' <= c && c <= '9' || c == '-')

instance Parse.Element (T.Transition, T.Section) where
    parse _ = (,)
        <$> ("<-" *> pure T.From <|> "->" *> pure T.To)
        <*> pName
    unparse _ (trans, section) = case trans of
        T.From -> "<-" <> section
        T.To -> "->" <> section

instance Parse.Element T.Tracks where
    parse config =
        fmap T.Tracks $ Parse.lexeme "[" *> tracks <* Parse.lexeme "]"
        where tracks = P.some (Parse.parse config)
    unparse config (T.Tracks tracks) =
        -- mconcat instead of unwords, and no space on "]", because the last
        -- note's HasSpace should put one on.
        "[ " <> mconcat (map (Parse.unparse config) tracks) <> "]"

instance Parse.Element (T.Track T.ParsedToken) where
    parse config = do
        trackPos <- Parse.getPos
        Parse.keyword ">"
        trackTokens <- P.many $ Parse.parse config
        pure $ T.Track { trackTokens, trackPos }
    unparse config (T.Track { trackTokens }) =
        -- Text.unwords $ ">" : map (Parse.unparse config) trackTokens
        -- Rely on HasSpace to preserving spacing between notes.
        mconcat $ "> " : map (Parse.unparse config) trackTokens

pHasSpace :: Parser T.HasSpace
pHasSpace = Parse.pWhitespace_ >>= pure . \case
    True -> T.HasSpace
    False -> T.NoSpace

instance Parse.Element T.ParsedToken where
    parse config =
        Parse.lexeme (T.TBarline <$> Parse.getPos <* P.char '|')
        <|> T.TRest <$> Parse.getPos <*> Parse.parse config
        <|> T.TNote <$> Parse.getPos <*> Parse.parse config
    unparse _ (T.TBarline _) = "| "
    unparse config (T.TNote _ note) = Parse.unparse config note
    unparse config (T.TRest _ rest) = Parse.unparse config rest

instance Parse.Element T.Rest where
    parse _ = do
        restSustain <- P.char '.' *> pure True <|> P.char '_' *> pure False
        -- Parse.lexeme is omitted from the calling parser to support this.
        restSpace <- pHasSpace
        pure $ T.Rest { restSustain, restSpace }
    unparse _ (T.Rest { restSustain, restSpace }) =
        (if restSustain then "." else "_") <> case restSpace of
            T.NoSpace -> ""
            T.HasSpace -> " "

instance Parse.Element (T.Note T.ParsedPitch T.HasSpace) where
    parse config = do
        notePitch <- Parse.parse config
        noteSlash <- P.option False (P.char '/' *> pure True)
        noteCarat <- P.option False (P.char '^' *> pure True)
        -- Parse.lexeme is omitted from the calling parser to support this.
        noteDuration <- pHasSpace
        pure $ T.Note { notePitch, noteSlash, noteCarat, noteDuration }
    unparse config n = mconcat
        [ Parse.unparse config n.notePitch
        , T.noteSymbols n
        , case n.noteDuration of
            T.NoSpace -> ""
            T.HasSpace -> " "
        ]

instance Parse.Element T.PitchClass where
    parse _ = maybe (fail "pitch must be 1-7") pure . T.charPc
        =<< P.satisfy (\c -> '1' <= c && c <= '9')
    unparse _ p = Text.singleton (T.pcChar p)

instance Parse.Element T.ParsedPitch where
    parse config = do
        octHint <- Text.foldl' (\n c -> n + if c == ',' then -1 else 1) 0 <$>
            P.takeWhile (`elem` (",'" :: String))
        p <- Parse.parse config
        pure $ T.ParsedPitch octHint p
    unparse config (T.ParsedPitch octHint pc) =
        octs <> Parse.unparse config pc
        where
        octs = case compare octHint 0 of
            EQ -> ""
            LT -> Text.replicate (- octHint) ","
            GT -> Text.replicate octHint "'"

instance Parse.Element (T.Gatra T.ParsedPitch) where
    parse config = T.Gatra <$> Parse.getPos <*> p <*> p <*> p <*> p
        where p = Parse.parse config
    unparse config = mconcatMap (Parse.unparse config) . T.gatraNotes

instance Parse.Element (T.BNote T.ParsedPitch) where
    parse config = T.BNote
        <$> (P.char '.' *> pure Nothing <|> Just <$> Parse.parse config)
        <*> P.optional (Parse.parse config)
    unparse config (T.BNote mbPitch annot) =
        maybe "." (Parse.unparse config) mbPitch
        <> maybe "" (Parse.unparse config) annot

instance Parse.Element T.BalunganAnnotation where
    parse _ = P.char ')' *> pure T.Gong <|> P.char '^' *> pure T.Kenong
    unparse _ = \case
        T.Gong -> ")"
        T.Kenong -> "^"

-- * Order

-- | Same as Toplevel.Order
type Order = [(T.Section, T.Irama, Maybe (Int, Int))]

instance Parse.Element Order where
    parse _ = do
        Parse.keyword "order"
        P.between (Parse.keyword "[") (Parse.keyword "]") pOrderList
    unparse _ order =
        mconcat $ "order [ " : List.intersperse ", " (map un order) ++ [" ]"]
        where
        un (section, irama, mbRange) = Text.unwords $
            section : T.iramaEnum irama
            : maybe [] (\(a, b) -> [showt a <> "-" <> showt b]) mbRange

pOrderList :: Parser Order
pOrderList = carry =<< P.sepBy1 entry (Parse.lexeme ",")
    where
    entry = do
        section <- Parse.lexeme pName
        mbIrama <- P.optional $ Parse.lexeme pName
        mbIrama <- traverse (parseEnum "irama" id T.iramaEnum) mbIrama
        mbRange <- P.optional $ Parse.lexeme $
            (,) <$> ParseM.pNat <* "-" <*> ParseM.pNat
        pure (section, mbIrama, mbRange)
    carry = fmap snd . Lists.mapAccumLM carry1 Nothing
    carry1 prevIrama (section, mbIrama, mbRange) = do
        irama <- maybe (fail "no irama") pure $ mbIrama <|> prevIrama
        pure (Just irama, (section, irama, mbRange))

-- * util

-- | Lexeme but no comments or newlines.
lexemeS :: Parser a -> Parser a
lexemeS = (<* pSimpleSpace)

pSimpleSpace :: Parser ()
pSimpleSpace = P.skipWhile (\c -> c == ' ' || c == '\t')
