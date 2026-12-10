-- Copyright 2023 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt
module Derive.JScore.T (
    module Derive.JScore.T
    , module Derive.TScore.T
) where
import qualified Data.Text as Text

import           Derive.TScore.T
    (Error(..), Pos(..), Time(..), err, fakePos, findPos, showError, showErrors)

import           Global


-- * pitch

-- | Pitch with octave hint, before inferring the octave.  Positive means
-- pitches go up, negative is down.
data ParsedPitch = ParsedPitch Int PitchClass
    deriving (Eq, Ord, Show)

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

-- TODO use the formatPitch one with dots?
instance Pretty Pitch where
    pretty (Pitch oct pc) = showt oct <> pretty pc
instance Pretty PitchClass where pretty = txt . drop 1 . show

addOct :: Octave -> Pitch -> Pitch
addOct oct (Pitch o pc) = Pitch (oct+o) pc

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

-- | A gatra is 4 balungan notes.  Gatra2 is a half gatra, which instruments
-- with 'Derive.JScore.Check.instrumentMultiplier' of 2 write in 'Wiled' and
-- 'Rangkep'.  It's written as a full gatra with . for the 1st and 3rd notes,
-- and only has the 2nd and 4th.
data Gatra pitch
    = Gatra (Balungan pitch) (Balungan pitch) (Balungan pitch) (Balungan pitch)
    | Gatra2 (Balungan pitch) (Balungan pitch)
    deriving (Eq, Show, Functor, Foldable, Traversable)

instance Pretty pitch => Pretty (Gatra pitch) where
    pretty = Text.intercalate "," . map pretty . gatraWritten
instance Pretty pitch => Pretty (Balungan pitch) where
    pretty (Balungan mp annot) = maybe "." pretty mp <> case annot of
        Nothing -> ""
        Just Gong -> ")"
        Just Kenong -> "^"

-- | The notes, each of which is 1 beat.
gatraNotes :: Gatra pitch -> [Balungan pitch]
gatraNotes = \case
    Gatra n1 n2 n3 n4 -> [n1, n2, n3, n4]
    Gatra2 n2 n4 -> [n2, n4]

-- | The notes as written, which puts back Gatra2's rests.
gatraWritten :: Gatra pitch -> [Balungan pitch]
gatraWritten = \case
    Gatra2 n2 n4 -> [rest, n2, rest, n4]
    gatra -> gatraNotes gatra
    where rest = Balungan Nothing Nothing

data Balungan pitch = Balungan (Maybe pitch) (Maybe BalunganAnnotation)
    deriving (Eq, Show, Functor, Foldable, Traversable)

data BalunganAnnotation = Gong | Kenong
    deriving (Eq, Show)

seleh :: Gatra Pitch -> Maybe PitchClass
seleh = msum . map pcOf . reverse . gatraNotes
    where
    pcOf (Balungan (Just (Pitch _ pc)) _) = Just pc
    pcOf _ = Nothing

-- * score

newtype Score block = Score [(Pos, Toplevel block)]
    deriving (Eq, Show, Functor, Foldable, Traversable)

type ParsedScore = Score ParsedBlock

data Toplevel block
    = ToplevelMeta Meta
    | ToplevelBalungan (BalunganS ParsedPitch)
    | BlockDefinition block
    deriving (Eq, Show, Functor, Foldable, Traversable)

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

larasEnum :: Laras -> Text
larasEnum = \case
    PelogNem -> "pelog-nem"
    PelogLima -> "pelog-lima"
    PelogBarang -> "pelog-barang"
    SlendroNem -> "slendro-nem"
    SlendroSanga -> "slendro-sanga"
    SlendroManyura -> "slendro-manyura"

-- | Along with Instrument, affects expected number of notes per barline.
--
-- Wiled and rangkep are split by how many bars instruments with
-- 'Derive.JScore.Check.instrumentMultiplier' of 2 write for a gatra.
-- Wiled4 and Rangkep8 have the same density as the irama below, and
-- Wiled and Rangkep are written as half gatras.  This doesn't affect
-- instruments with multiplier 1.
data Irama
    = Lancar | Tanggung | Dadi
    -- Theoretically, Wiled is laku 8, twice dadi.  In practice though,
    -- Pangkur's wiled plays like dadi, and its rangkep like wiled.
    -- I could just change their irama, but the patterns are wiled and rangkep,
    -- just relationship with gatra is like dadi.
    | Wiled4 | Wiled
    | Rangkep8 | Rangkep
    deriving (Eq, Ord, Enum, Bounded, Show)

instance Pretty Irama where pretty = showt

iramaEnum :: Irama -> Text
iramaEnum = \case
    Lancar -> "lancar"
    Tanggung -> "tanggung"
    Dadi -> "dadi"
    Wiled4 -> "wiled4"
    Wiled -> "wiled"
    Rangkep8 -> "rangkep8"
    Rangkep -> "rangkep"

data Instrument = Gambang | GenderBarung | GenderPanerus | Siter
    deriving (Eq, Ord, Show, Bounded, Enum)

instrumentEnum :: Instrument -> Text
instrumentEnum = \case
    Gambang -> "gambang"
    GenderBarung -> "gender-barung"
    GenderPanerus -> "gender-panerus"
    Siter -> "siter"

instance Pretty Instrument where pretty = showt

data Form = Gendhing | Ketawang | Ladrang | Lancaran
    deriving (Show, Eq, Ord, Enum, Bounded)

formEnum :: Form -> Text
formEnum = Text.toLower . showt

-- TODO rename Balungan to BalunganPitch and this to Balungan?
newtype BalunganS pitch = BalunganS [(Section, [Gatra pitch])]
    deriving (Eq, Show)

type ParsedBlock = Block ParsedPitch (Maybe Tracks)

data Block pitch tracks = Block
    { blockGatra :: Gatra pitch
    -- | Names have multiple words, which will be expanded according to the
    -- conventional abbreviations.
    , blockNames :: [Name]
    -- | Inferred from the notes if possible.  Gatra has a seleh, but the
    -- pattern seleh may be different!  This is just the final note of the left
    -- hand.
    , blockSeleh :: Maybe Pitch
    , blockChord :: Maybe Chord
    , blockTracks :: tracks
    , blockPos :: Pos
    } deriving (Eq, Show, Functor)

type Name = Text

data Chord = Kempyung | Gembyang
    deriving (Eq, Show)

showChord :: Chord -> Text
showChord = Text.toLower . showt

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
    -- | The generated event should have 0 duration.
    , noteZeroDuration :: Bool
    , noteDuration :: dur
    } deriving (Eq, Ord, Show)

instance (Pretty pitch, Pretty dur) => Pretty (Note pitch dur) where
    pretty (Note pitch zeroDur dur) = mconcat
        [ "Note ", pretty pitch, if zeroDur then "/" else ""
        , " " <> pretty dur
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
