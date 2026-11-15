-- Copyright 2018 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

{-# LANGUAGE CPP #-}
{-# LANGUAGE GADTs #-}
-- | Convert realized 'S.Flat' output to text for the terminal.
module Solkattu.Format.Terminal (
    renderAll, printInstrument, printKonnakol, printBol
    , Config(..), defaultConfig
    , konnakolConfig, bolConfig
    , formatInstrument
#ifdef TESTING
    , module Solkattu.Format.Terminal
#endif
) where
import qualified Data.Either as Either
import qualified Data.List as List
import qualified Data.Map as Map
import qualified Data.Text as Text
import qualified Data.Text.IO as Text.IO

import qualified Util.Lists as Lists
import qualified Util.Num as Num
import qualified Util.Styled as Styled
import qualified Util.Texts as Texts

import qualified Solkattu.Format.Format as Format
import qualified Solkattu.Korvai as Korvai
import qualified Solkattu.Realize as Realize
import qualified Solkattu.S as S
import qualified Solkattu.Solkattu as Solkattu
import qualified Solkattu.Tags as Tags
import qualified Solkattu.Tala as Tala
import qualified Solkattu.Talas as Talas

import           Global


type Error = Text

data Config = Config
    { _abstraction :: Format.Abstraction
    -- | If True, format so down beat falls at the end of the line.
    , _arrivalBeats :: Bool
    -- | Omit half of each section.  The assumption is it's the kali half,
    -- and identical to the first half except partially kali.
    , _omitKaliHalf :: Bool
    -- | Normally 'format' tries to figure out a with for each stroke according
    -- to what will fit on the screen.  But it assumes notation is always at
    -- most one character per time unit.  This hardcodes the width for e.g.
    -- konnakol, where a sollu like `thom` can be 4 characters wide.
    , _overrideStrokeWidth :: Maybe Int
    -- | Show the ruler on multiples of this line as a reminder.  The ruler is
    -- always shown if it changes.  It should be a multiple of 2 to avoid
    -- getting the second half of a talam in case it's split in half.
    , _rulerEach :: Int
    -- | Show complete tags for every section, otherwise abbreviate.
    , _showSectionTags :: Bool
    , _terminalWidth :: Int
    -- | If true, try to fit multiple avartanams on one line.
    , _unwrapAvartanams :: Bool
    } deriving (Eq, Show)

defaultConfig :: Config
defaultConfig = Config
    { _abstraction = Format.defaultAbstraction
    , _arrivalBeats = False
    , _omitKaliHalf = False
    , _overrideStrokeWidth = Nothing
    , _rulerEach = 4
    , _showSectionTags = False
    , _terminalWidth = 78
    , _unwrapAvartanams = True
    }

konnakolConfig :: Config
konnakolConfig = defaultConfig
    { _terminalWidth = 100
    , _overrideStrokeWidth = Just 3
    }

bolConfig :: Config
bolConfig = defaultConfig
    { _terminalWidth = 100
    -- 3 means dha and taa will fit, but it leads to excessively wide display.
    -- In practice dha often has a rest afterwards anyway.
    , _overrideStrokeWidth = Just 2
    }

-- * write

-- | Render all instrument realizations.
renderAll :: Format.Abstraction -> Korvai.Score -> [Text]
renderAll abstraction score = concatMap write1 $ Format.scoreInstruments score
    where
    write1 (Korvai.GInstrument inst) =
        Korvai.instrumentName inst <> ":"
        : fst (formatScore (config { _abstraction = abstraction }) inst Just
            score)
        where
        config = case inst of
            Korvai.IKonnakol -> konnakolConfig
            Korvai.IBol -> bolConfig
            _ -> defaultConfig

-- * format

printInstrument
    :: (Solkattu.Notation stroke, Solkattu.Abbreviations stroke, Ord stroke)
    => Korvai.Instrument stroke -> Config -> Korvai.Korvai
    -> IO ()
printInstrument instrument config =
    mapM_ Text.IO.putStrLn . fst . formatInstrument config instrument Just

printKonnakol :: Config -> Korvai.Korvai -> IO ()
printKonnakol config =
    mapM_ Text.IO.putStrLn . fst
    . formatInstrument config Korvai.IKonnakol Just

printBol :: Config -> Korvai.Korvai -> IO ()
printBol config =
    mapM_ Text.IO.putStrLn . fst . formatInstrument config Korvai.IBol Just

formatScore
    :: (Solkattu.Notation stroke1, Solkattu.Notation stroke2, Ord stroke1,
        Solkattu.Abbreviations stroke2)
    => Config
    -> Korvai.Instrument stroke1
    -> (Realize.Stroke stroke1 -> Maybe (Realize.Stroke stroke2))
    -> Korvai.Score -> ([Text], Bool)
    -- ^ (lines, hadError)
formatScore config instrument postproc = \case
    Korvai.Single korvai -> formatK korvai
    Korvai.Tani _ parts -> (concat lines, or errors)
        where (lines, errors) = unzip $ map format parts
    where
    format (Korvai.Comment cmt) = ([cmt], False)
    format (Korvai.K korvai) = formatK korvai
    formatK = formatInstrument config instrument postproc

formatInstrument
    :: (Solkattu.Notation stroke1, Solkattu.Notation stroke2, Ord stroke1,
        Solkattu.Abbreviations stroke2)
    => Config
    -> Korvai.Instrument stroke1
    -> (Realize.Stroke stroke1 -> Maybe (Realize.Stroke stroke2))
    -- ^ postproc used to split wadon/lanang
    -> Korvai.Korvai
    -> ([Text], Bool) -- ^ (lines, hadError)
formatInstrument config instrument postproc korvai =
    formatResults config (Korvai.korvaiTala korvai) $
        zip (sectionTags korvai) $
        map (fmap (first (Korvai.mapStrokeRest postproc))) $
        Format.convertGroups $
        Korvai.realize instrument korvai

sectionTags :: Korvai.Korvai -> [Tags.Tags]
sectionTags = map Korvai.sectionTags . Korvai.genericSections

formatResults :: (Solkattu.Abbreviations stroke, Solkattu.Notation stroke)
    => Config -> Talas.Tala
    -> [ ( Tags.Tags
         , Either Error ([Format.Flat stroke], [Realize.Warning])
         )
       ]
    -> ([Text], Bool) -- ^ (lines, hadError)
formatResults config tala results =
    ( concat . snd . List.mapAccumL show1 (Nothing, 0) . zip [0..] $ results
    , any (Either.isLeft . snd) results
    )
    where
    show1 _ (_section, (_, Left err)) =
        ((Nothing, 0), [Text.replicate leader " " <> "ERROR:\n" <> err])
    show1 prevRuler (sectionNum, (tags, Right (notes, warnings))) =
        ( nextRuler
        , formatSection config sectionNum tags lines
            ++ map (showWarning strokeWidth) warnings
        )
        where
        (strokeWidth, (nextRuler, lines)) = format
            (if hasKali tags then config else config { _omitKaliHalf = False })
            prevRuler tala notes
    -- Tags.ending means a tihai, there's no kali half for that!
    -- It would be smarter for kali2 to record its presence and only drop the
    -- kali half in that case, but I'd need something like metadata anywhere.
    hasKali tags = not (Tags.hasType Tags.ending tags)
    showWarning _ (Realize.Warning Nothing msg) = msg
    showWarning strokeWidth (Realize.Warning (Just i) msg) =
        Text.replicate (leader + strokeWidth * i) " " <> "^ " <> msg
        -- TODO the ^ only lines up if there is only one line.  Otherwise
        -- I have to divMod i by strokes per line, and use that to insert
        -- in the formatted output
    -- If I want to normalize speed across all sections, then this is the place
    -- to get it.  I originally tried this, but from looking at the results I
    -- think I like when the notation can get more compact.
    -- toSpeed = maximum $ 0 : map S.maxSpeed (mapMaybe notesOf results)
    -- notesOf (_, Right (notes, _)) = Just notes
    -- notesOf _ = Nothing

formatSection :: Config -> Int -> Tags.Tags -> [(LineType, Styled.Styled)]
    -> [Text]
formatSection config sectionNum tags lines
    -- Use an empty section with commentS to describe what to play.
    | null lines = (:[]) $ sectionNumber False
        <> maybe "empty" Text.unwords
            (Map.lookup Tags.comment (Tags.untags tags))
    | otherwise =
        (if Text.null rightColumn then id
            else Lists.mapLast (<> "   " <> rightColumn))
        . snd . List.mapAccumL (addHeader tags) False
        -- Only strip the end, leading space is alignment, e.g. from
        -- 'arrivalBeats'.
        . map (second (Text.stripEnd . Styled.toText))
        $ lines
    where
    rightColumn = Texts.join2 " " tagsText $
        if _omitKaliHalf config && hasKali then "->k" else ""
    tagsText
        | _showSectionTags config = Format.showAllTags tags
        | otherwise = Format.showTags tags
    addHeader tags showedNumber (AvartanamStart, line) =
        ( True
        , (if not showedNumber then sectionNumber (isEnding tags)
            else Text.justifyRight leader ' ' "> ") <> line
        )
    addHeader _ showedNumber (_, line) =
        (showedNumber, Text.replicate leader " " <> line)
    sectionNumber isEnding =
        Styled.toText $ Styled.bg (Styled.bright color) $
        Text.justifyLeft leader ' ' (showt sectionNum <> ":")
        where
        -- Highlight endings specially, seems to be a useful landmark.
        color = if isEnding then Styled.cyan else Styled.yellow
    isEnding = (== Just [Tags.ending]) . Map.lookup Tags.type_ . Tags.untags
    hasKali = not (Tags.hasType Tags.ending tags)

leader :: Int
leader = 4

-- * implementation

-- | Keep state about the last ruler across calls to 'format', so I can
-- suppress unneeded ones.  (prevRuler, lineNumber)
type PrevRuler = (Maybe Format.Ruler, Int)

type Line = [(S.State, Symbol)]

data LineType = Ruler | AvartanamStart | AvartanamContinue
    deriving (Eq, Show)

-- | Format the notes according to the tala.
--
-- The line breaking for rulers is a bit weird in that if the line is broken,
-- I only emit the first part of the ruler.  Otherwise I'd have to have
-- a multiple line ruler too, which might be too much clutter.  I'll have to
-- see how it works out in practice.
format :: forall stroke.
    (Solkattu.Abbreviations stroke, Solkattu.Notation stroke)
    => Config -> PrevRuler -> Talas.Tala -> [Format.Flat stroke]
    -> (Int, (PrevRuler, [(LineType, Styled.Styled)]))
format config prevRuler tala notes =
    (strokeWidth,) $
    second (concatMap formatAvartanam) $
    second (if _arrivalBeats config then arrivalBeats else id) $
    Format.pairWithRuler (_rulerEach config) prevRuler tala strokeWidth $
    (if _unwrapAvartanams config then unwrapAvartanams width else id) $
    (if _omitKaliHalf config then takeHalf else id) $
        avartanamLines
    where
    formatAvartanam = concatMap formatRulerLine
    avartanamLines :: [[Line]] -- [avartanam] [[line]] [[[sym]]]
    (avartanamLines, strokeWidth) = case _overrideStrokeWidth config of
        Just n -> (fmt n, n)
        -- Try with strokeWidth 1.  If it takes <= half the width, then we have
        -- room to expand to strokeWidth 2.  Without this, notation can be
        -- unnecessarily cramped.
        Nothing -> case fmt 1 of
            [line] : _ | lineWidth line <= width `div` 2 -> (fmt 2, 2)
            result -> (result, 1)
        where
        fmt strokeWidth =
            formatLines (_abstraction config) strokeWidth width tala $
            (if strokeWidth == 1 && willBreakRuler width tala notes
                then abbreviateSequences (Solkattu.abbreviations @stroke)
                else id) $
            notes
            -- strokeWidth=1 doesn't mean letters are adjacent!  Because
            -- there can be rests in there.  Why though?  Maybe because
            -- normalizeSpeed never gets negative tempo, but stuff breaks
            -- when I allow that.
    width = _terminalWidth config

formatRulerLine :: (Maybe Format.Ruler, [(S.State, Symbol)])
    -> [(LineType, Styled.Styled)]
formatRulerLine (mbRuler, line) = concat
    [ case mbRuler of
        Nothing -> []
        Just ruler -> [(Ruler, formatRuler ruler)]
    , [ ( if isFirst then AvartanamStart else AvartanamContinue
        , formatLine (map snd line)
        )
      ]
    ]
    where
    isFirst = maybe True ((==0) . S.stateMatraPosition . fst)
        (Lists.head line)

formatLine :: [Symbol] -> Styled.Styled
formatLine = mconcat . map formatSymbol

-- | Move the symbol at the start of each line to the end of the previous
-- line, leaving a space in its place.  This is so a line ends on the beat it
-- arrives at, rather than starting with it.  The first line has no previous
-- line, so it keeps its start.
--
-- It doesn't work for _isOverlappingSymbol and doubleRest.  TODO A way to
-- implement would be to save the original pre-truncated Symbol in makeSymbol,
-- so it isn't changed by 'overlapSymbols' and 'spellRests'.
--
-- This works across avartanams, but each call to 'format' is a separate
-- section, so the first line of each section is unchanged.  TODO for that I'd
-- probably have to delay formatting up to the sections level, which sounds
-- like a giant hassle.
arrivalBeats :: [[(a, Line)]] -> [[(a, Line)]]
arrivalBeats avartanams =
    regroup (map length avartanams) $ go $ concat avartanams
    where
    go ((a1, line1) : (a2, line2) : lines)
        | Just (arrival, rest) <- takeArrival line2 =
            (a1, line1 ++ [arrival]) : go ((a2, rest) : lines)
    go (line : lines) = line : go lines
    go [] = []
    regroup (n : ns) xs = pre : regroup ns post
        where (pre, post) = splitAt n xs
    regroup [] _ = []

-- | Split off the first symbol if it can be moved, and replace it with space.
-- A symbol which overlaps onto the following ones can't be moved without
-- breaking it.
takeArrival :: Line -> Maybe ((S.State, Symbol), Line)
takeArrival = \case
    first@(state, sym) : rest
        | not (isBlank sym)
        , not (any (_isOverlappingSymbol . snd) (take 1 rest)) ->
            Just (first, (state, blank sym) : rest)
    _ -> Nothing
    where
    isBlank = Text.all (`elem` [' ', Realize.doubleRest]) . _text
    blank sym = sym
        { _text = Text.replicate (symWidth sym) " "
        , _emphasize = False
        }


-- | If two avartanams will fit on one line, unwrap them.
-- This is for fast chapu talams where each avartanam is short.
-- Since this happens after possibly expanding to 2x, lines will expand for
-- space before unwrapping.
unwrapAvartanams :: Int -> [[Line]] -> [[Line]]
unwrapAvartanams width = go
    where
    go ([line1] : [line2] : lines)
        | lineWidth line1 <= width `div` 2 = [line1 ++ line2] : go lines
    go lines = lines

-- | At strokeWidth = 1, each normalize speed note corresponds to one column.
-- Return true if one avartanam won't fit in terminalWidth.
--
-- Only apply abbreviations if willBreakRuler.  Otherwise, something would fit
-- with strokeWidth = 1, but abbreviation makes it half terminal width, so it
-- expands, now ruler is broken where it otherwise wouldn't be.
--
-- Of course I could do the complete render and see if Format.breakLine
-- happens, this is hopefully a cheaper imitation of that.
willBreakRuler :: Int -> Talas.Tala -> [Format.Flat stroke] -> Bool
willBreakRuler terminalWidth tala notes = length avartanam > terminalWidth
    where
    maxSpeed = S.maxSpeed notes
    flat = S.flattenedNotes $
        S.normalizeSpeed maxSpeed (Talas.aksharas tala) notes
    avartanam = case flat of
        [] -> []
        (state, _) : _ ->
            takeWhile ((== S.stateAvartanam state) . S.stateAvartanam . fst)
                flat

-- | Replace sequences with abbreviations.  This should only happen if it
-- would avoid splitting the ruler.  This is actually surprisingly complicated
-- to express.
abbreviateSequences :: ([stroke] -> Maybe ([stroke], Int))
    -> [Format.Flat stroke] -> [Format.Flat stroke]
abbreviateSequences abbreviations notes
    -- Only abbreviate if doing so made maxSpeed reduce.  In other words,
    -- if everything at that speed was able to be abbreviated.  Otherwise,
    -- normalizeSpeed will expand it anyway and we didn't gain from
    -- abbreviation.  TODO this is hardcoded to 2:1 abbreviation, won't work if
    -- I ever have a different ratio.
    | S.maxSpeed abbreviatedNotes == maxSpeed - 1 = abbreviatedNotes
    | otherwise = notes
    where
    abbreviatedNotes = go notes
    -- This is the same sort of transformation as Realize.
    go [] = []
    go (note : notes) = case collect (note : notes) of
        Nothing -> note : go notes
        Just (strokes, emphasis, tempo) -> case abbreviations strokes of
            Nothing -> note : go notes
            Just (abbr, consumed) ->
                map make abbr ++ go (drop (consumed - 1) notes)
            where
            -- The abbreviated strokes get the attributes of the first of the
            -- sequence.
            make = S.FNote (sd tempo) . Realize.Note . Realize.Stroke emphasis
    collect notes = case fst $ Lists.spanWhile strokeOf notes of
        (t0, (em0, s0)) : xs | S._speed t0 == maxSpeed ->
            Just (s0 : map (snd . snd) (takeWhile ((== t0) . fst) xs), em0, t0)
        _ -> Nothing
    sd t = t { S._speed = S._speed t - 1 }
    strokeOf (S.FNote tempo (Realize.Note (Realize.Stroke em s))) =
        Just (tempo, (em, s))
    strokeOf _ = Nothing
    maxSpeed = S.maxSpeed notes

-- If a single avartanam, split it in half.  If multiple avartanams, take half
-- of them.
takeHalf :: [[a]] -> [[a]]
takeHalf = \case
    -- TODO Leave just one line alone.  It should probably split it in half,
    -- but I don't actually have that situation.
    [[line]] -> [[line]]
    [lines] -> [take (length lines `div` 2) lines]
    avartanams -> take (length avartanams `div` 2) avartanams

lineWidth :: Line -> Int
lineWidth = Num.sum . map (symWidth . snd)

formatRuler :: Format.Ruler -> Styled.Styled
formatRuler =
    Styled.bg (Styled.bright Styled.white)
        . mconcat . snd . List.mapAccumL render 0
    where
    render debt (mark, spaces) =
        ( max 0 (-append) -- debt is how many spaces I'm behind
        , mark <> Text.replicate append " "
        )
        where
        append = spaces - Text.length mark - debt

-- | Break into [avartanam], where avartanam = [line].
formatLines :: Solkattu.Notation stroke => Format.Abstraction -> Int -> Int
    -> Talas.Tala -> [Format.Flat stroke] -> [[[(S.State, Symbol)]]]
formatLines abstraction strokeWidth width tala notes =
    map (map (Format.mapSnd (spellRests strokeWidth)))
        . Format.formatFinalAvartanam isRest _isOverlappingSymbol
        . map (Format.breakLine symWidth width)
        . Format.breakAvartanams
        . overlapSymbols strokeWidth
        . concatMap (makeSymbols strokeWidth tala angas)
        . Format.makeGroupsAbstract abstraction
        . Format.normalizeSpeed maxSpeed (Talas.aksharas tala)
        $ notes
    where
    angas = Talas.angaSet tala
    maxSpeed = S.maxSpeed notes

-- | Replace two rests starting on an even note, with a Realize.doubleRest.
-- This is an elementary form of rhythmic spelling.
--
-- But if strokeWidth=1, then replace odd _ with ' ', to avoid clutter.
spellRests :: Int -> [Symbol] -> [Symbol]
spellRests strokeWidth
    | strokeWidth == 1 = map thin . zip [0..]
    | otherwise = map set . zip [0..] . Lists.zipNeighbors
    where
    thin (col, sym)
        | isRest sym && odd col = sym { _text = " " }
        | otherwise = sym
    set (col, (prev, sym, next))
        | not (isRest sym) = sym
        | even col && maybe False isRest next = sym
            { _text = Texts.justifyLeft (symWidth sym) ' ' double }
        | odd col && maybe False isRest prev = sym
            { _text = Text.replicate (symWidth sym) " " }
        | otherwise = sym
    double = Text.singleton Realize.doubleRest

-- This should be (== Space Rest), but I have to 'makeSymbols' first to break
-- lines.
isRest :: Symbol -> Bool
isRest = (=="_") . Text.strip . _text

-- | Restrict each Symbol to strokeWidth, so they don't mess up alignment.
-- Trimmed off tail is propagated to the next Symbol, which it can replace if
-- it's _isSustain.
overlapSymbols :: Int -> [(a, Symbol)] -> [(a, Symbol)]
overlapSymbols strokeWidth =
    snd . mapAccumLSnd combine ("", Nothing) . markFinalSnd
    where
    combine (overlap, overlapSym) (sym, isFinal)
        | _isSustain sym = if Text.null overlap
            then (("", Nothing), sym)
            else let (pre, post) = split overlap
                in ((post, overlapSym), replace pre overlapSym sym)
        | otherwise =
            let (pre, post) = split (_text sym)
            in ((post, Just sym), sym { _text = pre })
        where
        -- Special-case final stroke to not trim.  This is a corner case
        -- where the final stroke is wide.
        split t
            | isFinal = (t, "")
            | otherwise = Texts.splitAt strokeWidth t
    replace prefix mbOverlapSym sym = case mbOverlapSym of
        Nothing -> sym { _text = newText }
        Just overlapSym -> sym
            { _text = newText
            , _highlight = _highlight overlapSym
            , _emphasize = _emphasize overlapSym
            , _isOverlappingSymbol = True
            }
        where
        newText = prefix
            <> snd (Texts.splitAt (Texts.length prefix) (_text sym))

-- | Map strakes to Text, all of which are strokeWidth wide.  Groups are given
-- their background color.
makeSymbols :: Solkattu.Notation stroke => Int -> Talas.Tala -> Set Tala.Akshara
    -> Format.NormalizedFlat stroke -> [(S.State, Symbol)]
makeSymbols strokeWidth tala angas = go
    where
    go (S.FNote _ (state, note)) =
        (:[]) $ (state,) $ makeSymbol state $ case note of
            S.Attack a ->
                ( False
                , style
                , Texts.justifyLeft strokeWidth (Solkattu.extension a) notation
                )
                where (style, notation) = Solkattu.notation a
            S.Sustain a ->
                ( True
                , mempty
                , Text.replicate strokeWidth
                    (Text.singleton (Solkattu.extension a))
                )
            S.Rest -> (True, mempty, Texts.justifyLeft strokeWidth ' ' "_")
    go (S.FGroup _ group children) = modify (concatMap go children)
        where
        modify = case Solkattu._type group of
            Solkattu.GGroup -> groupc
            Solkattu.GReductionT -> groupc
            Solkattu.GFiller -> setHighlights2 (gray 0.85)
            Solkattu.GPattern -> patternc
            Solkattu.GExplicitPattern -> patternc
            Solkattu.GSarva -> setHighlights2 (Styled.rgb 0.5 0.65 0.5)
            -- This shouldn't be here, so make it red.
            Solkattu.GCheckDuration {} -> setHighlights2 (Styled.rgb 0.75 0 0)
    groupc = setHighlights (Styled.rgb 0.5 0.75 0.5) (gray 0.75)
    patternc = setHighlights
        (Styled.rgb 0.55 0.55 0.7) (Styled.rgb 0.65 0.65 0.8)
    gray n = Styled.rgb n n n
    setHighlights2 color = setHighlights color color
    setHighlights startColor color =
        Lists.mapLast (second (set Format.EndHighlight color))
        . Lists.mapHeadTail
            (second (set Format.StartHighlight startColor))
            (second (set Format.Highlight color))
        where
        set h color sym = case _highlight sym of
            Nothing -> sym { _highlight = Just (h, color) }
            -- Don't set highlight if it's already set.  This means the
            -- innermost group's highlight will show, which seems to be most
            -- useful in practice.
            Just _ -> sym
    makeSymbol state (isSustain, style, text) = Symbol
        { _text = text
        , _style = style
        , _isSustain = isSustain
        , _emphasize = shouldEmphasize tala angas state
        , _highlight = Nothing
        , _isOverlappingSymbol = False
        }

-- | Chapu talams are generally fast, so only emphasize the angas.  Other talas
-- are slower, and without such a strong beat, so emphasize every akshara.
shouldEmphasize :: Talas.Tala -> Set Tala.Akshara -> S.State -> Bool
shouldEmphasize tala angas state
    | isChapu = Format.onAnga angas state
    | otherwise = Format.onAkshara state
    where
    isChapu = case tala of
        Talas.Carnatic tala -> case Tala._angas tala of
            Tala.Wave _ : _ -> True
            Tala.Clap _ : _ -> True
            _ -> False
        Talas.Hindustani _ -> False -- TODO there are fast tals also

-- ** formatting

data Symbol = Symbol
    { _text :: Text
    , _style :: Styled.Style
    -- | If this was from a S.Sustain, which comes from S.hasSustain.  This
    -- differentiates a stroke followed by rests from a sequence that continues
    -- over a time range.
    , _isSustain :: Bool
    , _emphasize :: Bool
    , _highlight :: Maybe (Format.Highlight, Styled.Color)
    -- | True if this is the non-first part of a Symbol split via
    -- overlapSymbols.  This is so that Format.formatFinalAvartanam can
    -- consider it a single symbol.
    , _isOverlappingSymbol :: Bool
    } deriving (Eq, Show)

instance Pretty Symbol where
    pretty (Symbol text _style _isSustain emphasize highlight _) =
        text <> (if emphasize then "(b)" else "")
        <> case highlight of
            Nothing -> ""
            Just (Format.StartHighlight, _) -> "+"
            Just (Format.Highlight, _) -> "-"
            Just (Format.EndHighlight, _) -> "|"

formatSymbol :: Symbol -> Styled.Styled
formatSymbol (Symbol text style _isSustain emph highlight _) =
    (case highlight of
        Nothing -> id
        Just (Format.StartHighlight, color) -> Styled.bg color
        Just (_, color) -> Styled.bg color
    ) $
    Styled.styled style $ (if emph then emphasize else Styled.plain) text
    where
    emphasize = emphasisStyle
    -- emphasize word
    --     -- A bold _ looks similar to a non-bold one, so put a bar to make it
    --     -- more obvious.
    --     -- TODO or not, do I really need it?  Also, buggy when >2 length
    --     | "_ " `Text.isPrefixOf` word = emphasize "_|"
    --     | "‗ " `Text.isPrefixOf` word = emphasize "‗|"
    --     | otherwise = emphasisStyle word

emphasisStyle :: Text -> Styled.Styled
emphasisStyle = Styled.fg red . Styled.bold
    where red = Styled.rgb (0xa1 / 0xff) (0x13 / 0xff) 0
    -- I'm used to this dark red since it's what iterm used for bold.

symWidth :: Symbol -> Int
symWidth = Texts.length . _text

-- * util

-- | mapAccumL except apply only to the snd element.
-- I think lenses are the way to lift mapAccumL into second.
mapAccumLSnd :: (state -> a -> (state, b)) -> state -> [(x, a)]
    -> (state, [(x, b)])
mapAccumLSnd f state = List.mapAccumL f2 state
    where
    f2 state (x, a) = (state2, (x, b))
        where (state2, b) = f state a

markFinalSnd :: [(x, a)] -> [(x, (a, Bool))]
markFinalSnd = \case
    [] -> []
    [(x, a)] -> [(x, (a, True))]
    (x, a) : xs -> (x, (a, False)) : markFinalSnd xs
