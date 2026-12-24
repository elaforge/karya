-- Copyright 2023 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt
module Derive.JScore.T (
    module Derive.JScore.T
    , module Derive.TScore.T
) where
import qualified Data.Map as Map
import qualified Data.Text as Text

import qualified Util.Lists as Lists
import           Derive.TScore.T
    (Error(..), Pos(..), Time(..), err, fakePos, findPos, showError, showErrors)

import           Global


-- * pitch

-- | Pitch with octave hint, before inferring the octave.  Positive means
-- pitches go up, negative is down.
data ParsedPitch = ParsedPitch Int PitchClass
    deriving (Eq, Ord, Show)

instance Pretty ParsedPitch where
    pretty (ParsedPitch oct pc) = sym <> pretty pc
        -- This is effectively Parse.unparse, I could unify with an orphan.
        where
        sym | oct > 0 = Text.replicate oct "'"
            | oct < 0 = Text.replicate (abs oct) ","
            | otherwise = ""

data Pitch = Pitch { pitchOctave :: Octave, pitchPc :: PitchClass }
    deriving (Eq, Ord, Show)

-- | This is the instrument relative octave.  Add the instrument's base octave
-- for absolute octave.
type Octave = Int

data PitchClass = P1 | P2 | P3 | P4 | P5 | P6 | P7
    deriving (Eq, Ord, Show, Bounded, Enum)

pcChar :: PitchClass -> Char
pcChar = \case
    P1 -> '1'; P2 -> '2'; P3 -> '3'; P4 -> '4'; P5 -> '5'; P6 -> '6'; P7 -> '7'

charPc :: Char -> Maybe PitchClass
charPc = \case
    '1' -> Just P1
    '2' -> Just P2
    '3' -> Just P3
    '4' -> Just P4
    '5' -> Just P5
    '6' -> Just P6
    '7' -> Just P7
    _ -> Nothing

instance Pretty Pitch where pretty = prettyPitch
instance Pretty PitchClass where pretty = Text.singleton . pcChar

addOct :: Octave -> Pitch -> Pitch
addOct oct = modifyOct (+oct)

modifyOct :: (Octave -> Octave) -> Pitch -> Pitch
modifyOct f (Pitch oct pc) = Pitch (f oct) pc

addPc :: Laras -> Int -> Pitch -> Pitch
addPc laras steps = (!! abs steps) . iterate step
    where
    up = steps >= 0
    step pitch = addPcAbs (stepAt pitch) pitch
    stepAt pitch =
        head $ drop (fromEnum (pitchPc pitch)) (cycle transpositions)
    -- Yet another awkward diatonic transposition function.  This time I do it
    -- manual and hard coded, since there are so few pathet.  Why is this so
    -- hard?
    transpositions = case (laras, up) of
        --                       1  2  3  4  5  6  7
        (PelogBarang, True)  -> [1, 1, 2, 1, 1, 1, 2]
        (PelogBarang, False) -> [-1, -2, -1, -1, -2, -1, -1]
        --                       1  2  3  4  5  6  7
        (_, True)            -> [1, 1, 2, 1, 1, 2, 1]
        (_, False)           -> [-2, -1, -1, -1, -2, -1, -1]

addPcAbs :: Int -> Pitch -> Pitch
addPcAbs steps (Pitch octave pc) = Pitch (octave + oct) pc2
    where (oct, pc2) = toEnumBounded $ fromEnum pc + steps

pitchDiff :: Pitch -> Pitch -> Int
pitchDiff (Pitch oct1 pc1) (Pitch oct2 pc2) =
    perOct * (oct1 - oct2) + (fromEnum pc1 - fromEnum pc2)
    where
    perOct = fromEnum (maxBound :: PitchClass) + 1

-- | A gatra is 4 balungan notes.
data Gatra pitch =
    Gatra Pos (BNote pitch) (BNote pitch) (BNote pitch) (BNote pitch)
    deriving (Eq, Show, Functor, Foldable, Traversable)

instance Pretty (Gatra Pitch) where
    pretty = mconcatMap pretty . gatraNotes
instance Pretty (BNote Pitch) where
    pretty = prettyBalunganNote
instance Pretty (BNote ParsedPitch) where
    pretty (BNote mp annot) = maybe "." pretty mp <> case annot of
        Nothing -> ""
        Just Gong -> ")"
        Just Kenong -> "^"

-- | The notes, each of which is 1 beat.
gatraNotes :: Gatra pitch -> [BNote pitch]
gatraNotes (Gatra _ n1 n2 n3 n4) = [n1, n2, n3, n4]

data BNote pitch = BNote (Maybe pitch) (Maybe BalunganAnnotation)
    deriving (Eq, Show, Functor, Foldable, Traversable)

data BalunganAnnotation = Gong | Kenong
    deriving (Eq, Show)

seleh :: Gatra Pitch -> Maybe PitchClass
seleh = msum . map pcOf . reverse . gatraNotes
    where
    pcOf (BNote (Just (Pitch _ pc)) _) = Just pc
    pcOf _ = Nothing

prettyBalunganNote :: BNote Pitch -> Text
prettyBalunganNote (BNote (Just (Pitch oct pc)) (Just Gong))
    -- The hardcoded circled digit looks better than the combining enclosing
    -- circle.
    | oct == 0 = Text.singleton $ toEnum (circledDigitOne + fromEnum pc)
    where circledDigitOne = 0x2460
prettyBalunganNote (BNote pitch annot) = mconcat
    [ maybe "." prettyPitch pitch
    , case annot of
        Nothing -> ""
        Just Gong -> Text.singleton '\x20dd' -- COMBINING ENCLOSING CIRCLE
        Just Kenong -> Text.singleton '\x0302' -- COMBINING CIRCUMFLEX ACCENT
    ]

prettyPitch :: Pitch -> Text
prettyPitch (Pitch oct pc) = Text.cons (pcChar pc) dots
    where
    dots = case oct of
        0 -> ""
        1 -> "\x0307" -- COMBINING DOT ABOVE
        -1 -> "\x0323" -- COMBINING DOT BELOW
        2 -> "\x0308" -- COMBINING DIAERESIS
        -2 -> "\x0324" -- COMBINING DIAERESIS BELOW
        -- If these show up, it's a notation error, no instrument has this
        -- range.
        3 -> "\x00b3" -- superscript
        4 -> "\x2074" -- superscript
        -3 -> "\x2083" -- subscript
        -4 -> "\x2084" -- subscript
        _ -> "(" <> showt oct <> ")"

-- * score

newtype Score block = Score [(Pos, Toplevel block)]
    deriving (Eq, Show, Functor, Foldable, Traversable)

type ParsedScore = Score ParsedBlock

data Toplevel block
    = ToplevelMeta Meta
    | ToplevelBalungan (Balungan ParsedPitch)
    | ToplevelOrder Order
    | BlockDefinition block
    deriving (Eq, Show, Functor, Foldable, Traversable)

type Order = [(Section, Irama, Maybe (Int, Int))]

data Meta
    = Source Text | Piece Text | Form Form
    | Section Section | Laras Laras
    | Irama Irama | Instrument Instrument
    deriving (Eq, Show)

type Section = Text

-- | Actually laras + pathet.
data Laras
    = SlendroNem | SlendroSanga | SlendroManyura
    | PelogNem | PelogLima | PelogBarang
    deriving (Eq, Show, Bounded, Enum)

instance Pretty Laras where pretty = larasEnum

larasEnum :: Laras -> Text
larasEnum = \case
    PelogNem -> "pelog-nem"
    PelogLima -> "pelog-lima"
    PelogBarang -> "pelog-barang"
    SlendroNem -> "slendro-nem"
    SlendroSanga -> "slendro-sanga"
    SlendroManyura -> "slendro-manyura"

-- | Along with Instrument, affects expected number of notes per barline.
data Irama = Lancar | Tanggung | Dadi | Wiled | Rangkep
    deriving (Eq, Ord, Enum, Bounded, Show)

instance Pretty Irama where pretty = iramaEnum

iramaEnum :: Irama -> Text
iramaEnum = \case
    Lancar -> "lancar"      -- 0
    Tanggung -> "tanggung"  -- 1
    Dadi -> "dadi"          -- 2
    Wiled -> "wiled"        -- 3
    Rangkep -> "rangkep"    -- 4

parseIrama :: Text -> Either Text Irama
parseIrama = parseEnum iramaEnum

parseEnum :: (Bounded a, Enum a) => (a -> Text) -> Text -> Either Text a
parseEnum unparse val =
    maybe (Left unknown) Right $ Map.lookup val m
    where
    unknown = "unknown " <> val <> ", expected: "
        <> Text.intercalate ", " (Map.keys m)
    m = Map.fromList $ Lists.keyOn unparse [minBound ..]

data Instrument = Gambang | GenderBarung | GenderPanerus | Siter
    deriving (Eq, Ord, Show, Bounded, Enum)

instrumentEnum :: Instrument -> Text
instrumentEnum = \case
    Gambang -> "gambang"
    GenderBarung -> "gender-barung"
    GenderPanerus -> "gender-panerus"
    Siter -> "siter"

-- | Score level instrument allocation name.  TODO I should have a standard
-- ky with instruments section that declares all of these.
instrumentName :: Instrument -> Text
instrumentName = \case
    Gambang -> "gam"
    GenderBarung -> "gb"
    GenderPanerus -> "gp"
    Siter -> "si"

instance Pretty Instrument where pretty = instrumentEnum

data Form = Gendhing | Ketawang | Ladrang | Lancaran
    deriving (Show, Eq, Ord, Enum, Bounded)

formEnum :: Form -> Text
formEnum = Text.toLower . showt

newtype Balungan pitch = Balungan [(Section, [Gatra pitch])]
    deriving (Eq, Show, Functor)

type ParsedBlock = Block ParsedPitch (Maybe Tracks)

data Block pitch tracks = Block
    { blockGatra :: Gatra pitch
    -- | Names have multiple words, which will be expanded according to the
    -- conventional abbreviations.
    , blockNames :: [Name]
    , blockTransition :: Maybe (Transition, Section)
    -- | Inferred from the notes if possible.  Gatra has a seleh, but the
    -- pattern seleh may be different!  This is just the final note of the left
    -- hand.
    , blockFinal :: Maybe Pitch
    , blockChord :: Maybe Chord
    , blockTracks :: tracks
    , blockPos :: Pos
    } deriving (Eq, Show, Functor)

type Name = Text

data Transition = From | To
    deriving (Eq, Show)

data Chord = Kempyung | Gembyang
    deriving (Eq, Show)

instance Pretty Chord where pretty = Text.toLower . showt

instance Pretty tracks => Pretty (Block Pitch tracks) where
    pretty b = "Block " <> Text.intercalate "-" (blockNames b)
        <> " " <> pretty (blockGatra b)
        <> " " <> pretty (blockTracks b)

newtype Tracks = Tracks [Track ParsedToken]
    deriving (Eq, Show)

data Track token = Track
    { trackTokens :: [token]
    , trackPos :: Pos
    } deriving (Eq, Show)

data Token pos note rest = TBarline pos | TNote pos note | TRest pos rest
    deriving (Eq, Ord, Show)

instance (Pretty note, Pretty rest) => Pretty (Token pos note rest) where
    pretty = \case
        TBarline {} -> "|"
        TNote _ note -> pretty note
        TRest _ rest -> pretty rest

tokenNote :: Token pos note rest -> Maybe note
tokenNote = \case
    TNote _ note -> Just note
    _ -> Nothing

tokenPos :: Token pos note rest -> pos
tokenPos = \case
    TBarline pos -> pos
    TNote pos _ -> pos
    TRest pos _ -> pos

setTokenPos :: a -> Token pos note rest -> Token a note rest
setTokenPos a = \case
    TBarline _ -> TBarline a
    TNote _ n -> TNote a n
    TRest _ r -> TRest a r

type ParsedToken = Token Pos (Note ParsedPitch HasSpace) Rest

mapNote :: (n1 -> n2) -> Token pos n1 rest -> Token pos n2 rest
mapNote f = \case
    TBarline pos -> TBarline pos
    TNote pos note -> TNote pos (f note)
    TRest pos rest -> TRest pos rest

mapPitch :: (a -> b) -> [Token pos (Note a dur) rest]
    -> [Token pos (Note b dur) rest]
mapPitch f = map $ mapNote (\n -> n { notePitch = f (notePitch n) })

data Note pitch dur = Note
    { notePitch :: pitch
    , noteSlash :: Bool -- ^ Has instrument-specific effects, mostly mute.
    , noteCarat :: Bool -- ^ Carat flag, just gambang RH inference for now.
    , noteDuration :: dur
    } deriving (Eq, Ord, Show)

instance (Pretty pitch, Pretty dur) => Pretty (Note pitch dur) where
    pretty n = mconcat
        [ "Note ", pretty n.notePitch
        , noteSymbols n
        , " ", pretty n.noteDuration
        ]

noteSymbols :: Note pitch dur -> Text
noteSymbols n = mconcat
    [ if n.noteSlash then "/" else ""
    , if n.noteCarat then "^" else ""
    ]

-- | Keep track if there was whitespace after notes and rests.
-- I can use this to infer durations.
data HasSpace = HasSpace | NoSpace deriving (Eq, Ord, Show)

instance Pretty HasSpace where
    pretty HasSpace = "_"
    pretty NoSpace = "X"

data Rest = Rest
    { restSustain :: Bool
    , restSpace :: HasSpace
    } deriving (Eq, Ord, Show)

instance Pretty Rest where
    pretty r = if restSustain r then "." else "_"

-- * util

toEnumBounded :: forall a. (Bounded a, Enum a) => Int -> (Int, a)
toEnumBounded n = (i, toEnum r)
    where (i, r) = n `divMod` (fromEnum (maxBound :: a) + 1)
