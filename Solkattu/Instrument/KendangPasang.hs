-- Copyright 2020 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt
{-# LANGUAGE RecordWildCards, DeriveFunctor #-}
module Solkattu.Instrument.KendangPasang (
    Stroke(..)
    , toWadon, toLanang
    , toWadonM, toLanangM
    , Strokes(..)
    , legend
    , parseString
    , notes
    , defaultPatterns
    , nakatiku
) where
import qualified Data.Map as Map

import qualified Util.Lists as Lists
import qualified Derive.Expr as Expr
import qualified Derive.Symbols as Symbols
import qualified Solkattu.Instrument.KendangTunggal as T
import qualified Solkattu.Instrument.Mridangam as Mridangam
import qualified Solkattu.Realize as Realize
import qualified Solkattu.S as S
import qualified Solkattu.Solkattu as Solkattu

import           Global


{-
    Tilley's notation:
    D dag, d D - soft then loud dag
    T tut, t T - double tut, less common
    o e - kom peng, tong teng
    K P - ka pak
    U - pung
    C - cung, rh harmonic

    r l - rh and lh light strokes.  But these are tunggal!
    Maybe they have to be entirely inferred for pasangan notation?

    - modify Format for end-weight?
    - Can infer a kom/peng on the corresponding D T.
    - But I could also have a "other part" notation for exceptions, e.g.
      looks like there are kom + peng

    - Should I make even tunggal strokes all unique?
    This way there is no confusion between dag/tut.  But the tunggal ones are
    what physically happens, all the notation would change depending on which
    you play tunggal on.  Also need many more strokes.
    But, there's no support for "ka" as rh stroke.
-}

data Stroke
    = Plak
    | Ka | Pak
    | Ta -- counting stroke
    | Kom | Peng
    | Kum | Pung | PungL
    | De -- ^ soft de
    | Dag -- ^ strong de + tong
    | Tut -- ^ de on lanang
    -- | Dag | Dug
    -- | Tak | Tek
    deriving (Show, Eq, Ord, Enum, Bounded)

toTunggal :: Stroke -> (Maybe T.Stroke, Maybe T.Stroke)
toTunggal = \case
    Plak -> (Nothing, Just T.Plak)
    Ka   -> (Just T.Pak, Nothing)
    Pak  -> (Nothing, Just T.Pak)
    Ta   -> (Just T.Ta, Nothing) -- TODO could be either, or Ta or Ka
    Kom  -> (Just T.Pang, Nothing)
    Peng -> (Nothing, Just T.Pang)
    Kum  -> (Just T.Tut, Nothing)
    Pung -> (Nothing, Just T.Tut)
    PungL -> (Nothing, Just T.Pung)
    De -> (Just T.De, Nothing)
    Dag   -> (Just T.De, Just T.Pang)
    Tut  -> (Nothing, Just T.De)

toWadon :: Realize.Stroke Stroke -> Realize.Stroke T.Stroke
toWadon stroke = maybe filler set $ fst $ toTunggal $ Realize._stroke stroke
    where set s = stroke { Realize._stroke = s }

toLanang :: Realize.Stroke Stroke -> Realize.Stroke T.Stroke
toLanang stroke = maybe filler set $ snd $ toTunggal $ Realize._stroke stroke
    where set s = stroke { Realize._stroke = s }

filler :: Realize.Stroke T.Stroke
filler = Realize.Stroke Realize.Light T.Ka

-- | Mridangam for two mridangams.
toMridangam2 :: Stroke -> (Maybe Mridangam.Stroke, Maybe Mridangam.Stroke)
toMridangam2 = \case
    Plak -> (Nothing, Just pk)
    Ka   -> (Just k, Nothing)
    Pak  -> (Nothing, Just k)
    Ta   -> (Just k, Nothing) -- TODO
    Kom  -> (Just n, Nothing)
    Peng -> (Nothing, Just n)
    -- TODO kumpung doesn't really seem to map to din.  Instead it seems like
    -- kampang should sometimes be dn or nd
    -- Maybe there isn't a good kumpung on mridangam, but I don't exactly see
    -- that being used anyway.
    Kum  -> (Just d, Nothing)
    Pung -> (Nothing, Just d)
    PungL -> (Nothing, Just i)
    Dag   -> (Just od, Just n)
    De -> (Just o, Nothing)
    Tut  -> (Nothing, Just o)
    where
    pk = Mridangam.Both (Mridangam.Tha Mridangam.Palm) Mridangam.Ki
    Mridangam.Strokes {..} = Mridangam.strokes

-- | Mridangam when paired with kendang.
toMridangam1 :: Stroke -> (Maybe Mridangam.Stroke, Maybe Mridangam.Stroke)
toMridangam1 = \case
    Plak -> (Just pk, Just pk)
    Ka   -> (Just p, Just p)
    Pak  -> (Just k, Just k)
    Ta   -> (Just k, Nothing) -- TODO
    Kom  -> (Just d, Just d)
    Peng -> (Just n, Just n)
    Kum  -> (Just d, Nothing)
    Pung -> (Nothing, Just d)
    PungL -> (Nothing, Just i)
    Dag   -> (Just od, Just n)
    De -> (Just o, Nothing)
    Tut  -> (Nothing, Just o)
    where
    pk = Mridangam.Both (Mridangam.Tha Mridangam.Palm) Mridangam.Ki
    Mridangam.Strokes {..} = Mridangam.strokes

toWadonM :: Realize.Stroke Stroke -> Maybe (Realize.Stroke Mridangam.Stroke)
toWadonM stroke =
    Just $ maybe fillerM set $ fst $ toMridangam1 $ Realize._stroke stroke
    where set s = stroke { Realize._stroke = s }

toLanangM :: Realize.Stroke Stroke -> Maybe (Realize.Stroke Mridangam.Stroke)
toLanangM stroke =
    Just $ maybe fillerM set $ snd $ toMridangam1 $ Realize._stroke stroke
    where set s = stroke { Realize._stroke = s }

fillerM :: Realize.Stroke Mridangam.Stroke
fillerM = Realize.Stroke Realize.Light (Mridangam.k Mridangam.strokes)

-- * strokes

instance Solkattu.Notation Stroke where
    notation = Solkattu.textNotation . \case
        -- Alternate notation that uses caps for lanang, but is a bit too
        -- annoying to type.
        -- Plak -> "PL"
        -- Ka -> "k"
        -- Pak -> "P"
        -- Kom -> "t"
        -- Peng -> "T"
        -- Kum -> "u"
        -- Pung -> "U"
        -- PungL -> "Y"
        -- De -> "o"
        -- Dag -> "d"
        -- Tut -> "i"
        Plak -> "P"
        Ka -> "k"
        Pak -> "p"
        Ta  -> "."
        Kom -> "t"
        Peng -> "l"
        Kum -> "u"
        Pung -> "y"
        -- I like Ø from ToExpr, but it's hard to type, and tut is no longer o
        PungL -> "Y"
        De -> "o"
        Dag -> "d"
        Tut -> "i" -- o is too similar looking to a
        -- Dag -> "<"
        -- Dug -> ">"
        -- Tak -> "["
        -- Tek -> "]"

instance Pretty Stroke where pretty = Solkattu.notationText

_printLegend :: IO ()
_printLegend = Solkattu.printTables legend

legend :: [Solkattu.Table]
legend = map make rows
    where
    make strokes = (map showt strokes, [map Solkattu.notationText strokes])
    rows =
        [ [Plak, Ka, Pak, Kom, Peng, Kum, Pung, PungL]
        , [De, Dag, Tut]
        ]

-- | These have to match with "Cmd.Instrument.KendangBali".
-- TODO harmonize the two notations?
instance Expr.ToExpr Stroke where
    toExpr = \case
        Plak -> "PL"
        Ka -> "k"
        Pak -> "P"
        Ta -> "."
        Kom -> "t"
        Peng -> "T"
        Kum -> "u"
        Pung -> "U"
        PungL -> "Ø"
        Dag -> "+"
        De -> "-"
        Tut -> "o"

instance Expr.ToExpr (Realize.Stroke Stroke) where
    toExpr (Realize.Stroke emphasis stroke) = case emphasis of
        Realize.Normal -> Expr.toExpr stroke
        Realize.Light -> case stroke of
            Pak -> "^"
            Ka -> "."
            Dag -> "-"
            _ -> Expr.with Symbols.weak stroke
        Realize.Heavy -> Expr.with Symbols.accent stroke

instance Solkattu.Abbreviations Stroke where abbreviations = const Nothing

data Strokes a = Strokes
    { pk :: a
    , k :: a, p :: a -- ka pak
    , t :: a, l :: a -- kam pang
    , u :: a, y :: a -- kum pung
    , yy :: a -- PungL
    , o :: a, d :: a, i :: a -- de dag tut
    } deriving (Show, Functor)

strokes :: Strokes Stroke
strokes = Strokes
    { pk = Plak
    , k = Ka
    , p = Pak
    , t = Kom
    , l = Peng
    , u = Kum
    , y = Pung
    , yy = PungL
    , o = De
    , d = Dag
    , i = Tut
    }

parseString :: String -> Either Text [Maybe (Realize.Stroke Stroke)]
parseString = Solkattu.parseString "kendang" notations

notations :: Map Char (Realize.Stroke Stroke)
notations = Map.fromList $ Lists.mapMaybeFst isChar $
    Lists.keyOn Solkattu.notationText (map Realize.stroke [minBound ..])
    where
    isChar t = case untxt t of
        [c] -> Just c
        _ -> Nothing

notes :: Strokes (S.Sequence g (Solkattu.Note (Realize.Stroke Stroke)))
notes = Realize.strokeToSequence <$> strokes

type SequenceR = S.Sequence () (Realize.Note Stroke)

rnotes :: Strokes SequenceR
rnotes = S.singleton . S.Note . Realize.Note . Realize.stroke <$> strokes

-- * Patterns

__ :: SequenceR
__ = S.singleton Realize.rest

defaultPatterns :: Realize.PatternMap Stroke
defaultPatterns = Solkattu.check $ patterns
    [ (5, i.k.p.l.o)
    , (6, i.k.__.p.l.o)
    , (7, i.__.k.__.p.l.o)
    , (8, i.k.__.p.__.l.__.o)
    , (9, i.__.k.__.p.__.l.__.o)
    ]
    where
    Strokes {..} = rnotes
    (.) = (<>)

patterns :: [(S.Matra, SequenceR)]
    -> Either Realize.Error (Realize.PatternMap Stroke)
patterns = Realize.patternMap . map (first Solkattu.pattern)

nakatiku :: S.Sequence g (Solkattu.Note (Realize.Stroke Stroke))
nakatiku = t.y.yy.k.p.o.i.k
    where
    Strokes {..} = notes
    (.) = (<>)
