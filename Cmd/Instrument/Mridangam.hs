-- Copyright 2018 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

{-# LANGUAGE OverloadedRecordDot #-}
-- | Instrument definitions for mridangam.  These are shared between multiple
-- mridangam definitions.
module Cmd.Instrument.Mridangam (
    code
    , stops
    , allStrokes
    , ki, ta, nam, din, dim, chapu, muru, arai
    , kin, tan
    , tha, thom
    , palm, fingers, fingertips
    -- * used by pakhawaj
    , makeBoth, makeCode
) where
import           Prelude hiding (min, tan)
import qualified Data.Set as Set
import qualified Data.Text as Text

import qualified Cmd.Instrument.CUtil as CUtil
import qualified Cmd.Instrument.Drums as Drums
import qualified Cmd.Instrument.ImInst as ImInst

import qualified Derive.Attrs as Attrs
import qualified Derive.Call.Make as Make
import qualified Derive.Call.Module as Module
import qualified Derive.Derive as Derive
import qualified Derive.Expr as Expr
import qualified Derive.Instrument.DUtil as DUtil
import qualified Derive.PSignal as PSignal

import qualified Perform.Pitch as Pitch
import qualified Solkattu.Instrument.Mridangam as Mridangam
import           Solkattu.Instrument.Mridangam
    (Stroke(..), Tha(..), Thom(..), Thoppi(..), Valantalai(..))
import qualified Solkattu.Realize as Realize

import           Global


code :: CUtil.Thru -> Pitch.NoteNumber
    -> Maybe (Derive.TransformerF Derive.Note) -> ImInst.Code
code thru naturalNn transform =
    makeCode thru pitchedStrokes naturalNn transform allStrokes bothCalls

-- | (symbol, dispatchTo, bindToKey)
type BothStroke = (Expr.Symbol, [Expr.Symbol], Maybe Char)

-- TODO this is Expr.ToExpr, which is different from Solkattu.notationText,
-- but is defined to be the same.  I should probably make them actually the
-- same, except... then I can't change it without updating all scores.
toSym :: Expr.ToExpr a => a -> Expr.Symbol
toSym = Expr.Symbol . Expr.showValExpr . Expr.toExpr

-- | Strokes which have a pitch, which should change with the sruti.
pitchedStrokes :: [Attrs.Attributes]
pitchedStrokes =
    [ nam, din
    , kin, tan, min
    , chapu
    , dim
    ]

{-
    dyn=1 is too much for tha.  But maybe the variation should be built in to
    samples.  So if you say dyn=.75, then do accent for loud ones at 1.
    I guess the dyn here would have to be relative to global dyn.
    Since I use valantalaiAttrs, I don't have one for light or strong accent.
    But, I only use Symbols.accent and Symbols.weak now.  So I can have a Light
    Normal Heavy annotation instead of Dyn.  Is it better?
    Getting away from the ad-hoc symbols is better, maybe I could even render
    `^ | x` as a lighter `x` eventually.  Or put a numebr in the dyn column,
    which is more orthogonal, but less readable.

    Having an arbitrary symbol for (stroke + dyn) is not orthogonal, there's
    nothing saying they have to be consistent.  Dyn is another dimension not
    really in solkattu.
-}

allStrokes :: [Drums.Stroke]
bothCalls :: [BothStroke]
(allStrokes, bothCalls) =
    ( mapMaybe (makeSingle . first Just) keys
        ++ mapMaybe (makeSingle . (Nothing,))
            (filter (`Set.notMember` mappedStrokes) (map n mridangamStrokes))
    , concatMap (makeBoth . first Just) keys
        ++ concatMap (makeBoth . (Nothing,))
            (filter (`Set.notMember` mappedStrokes) (map n mridangamStrokes))
    )
    where
    -- problem is extraCalls of flam.
    -- But I want to just use notationText for everything.
    -- Except now the extras are the od etc.
    makeBoth (mbChar, stroke) = case categorize stroke of
        Right ((t, v), False) -> -- TODO support Flam
            ( toSym $ Both t v -- if flam then Flam t v else Both t v
            , [toSym t, toSym v]
            , mbChar
            ) : case Mridangam.extraCalls t v of
                Nothing -> []
                Just sym -> [(Expr.Symbol sym, [toSym t, toSym v], Nothing)]
        _ -> []
    -- There are two ways for light strokes.  One is 'Realize.Light', which
    -- will emit a `^ | s` call.  The other is _dynamic, which makes the
    -- call inherently soft.  It's only suitable if it has a unique sym.
    makeSingle (mbChar, rStroke) = case categorize rStroke of
        Left rStroke -> Just $ Drums.Stroke
            { _name = toSym $ either (fmap Thoppi) (fmap Valantalai) rStroke
            , _attributes = either thoppiAttrs valantalaiAttrs stroke
            , _char = mbChar
            , _dynamic = if stroke `elem` soft then 0.8 else 1
            , _group = strokeGroup stroke
            }
            where stroke = bimap (._stroke) (._stroke) rStroke
        _ -> Nothing

    -- TODO these are inherently soft, but I can't use Realize.Light because
    -- I don't want `^ | ,` everywhere.
    soft = map Right [Kin, Tan]
    n = Realize.Stroke Realize.Normal
    lt = Realize.Stroke Realize.Light
    mappedStrokes = Set.fromList $ map snd keys
    keys :: [(Char, Realize.Stroke Stroke)]
    keys = concat
        [ map (second (fmap Thoppi))
            -- This reflects my bias to palm tha, but maybe it should write
            -- just tha attr, and leave palm or fingers separately configured?
            [ ('a', lt $ Tha Palm)
            , ('z', n $ Tha Palm)
            -- TODO these also take p so they conflict
            -- , ('Z', n $ Tha Fingers)
            -- , ('X', n $ Tha Fingertips)
            , ('s', lt $ Thom Open)
            , ('x', n $ Thom Open)
            , ('c', n $ Thom Low)
            , ('v', n $ Thom Up)
            ]
            -- TODO when I have samples, have 'o 0' to 'o 1' for arbitrary
            -- pitches.
        , map (second (n . Valantalai))
            [ ('1', Mi)
            , ('q', Ki)
            , ('w', Ta)
            , ('3', Tan)
            , ('e', Nam)
            , ('4', Kin)
            , ('r', Din)
            -- This reflects my bias towards MuruChapu, but like palm vs
            -- fingers tha, maybe it should be left ambiguous?
            , ('5', MuruChapu)
            , ('t', AraiChapu)
            , ('y', Dim)
            , (',', Tra)
            ]
        , [('.', n $ Flam (Tha Palm) Ki)]
        , map (second (n . uncurry Both))
            [ ('g', (Thom Open, Nam))
            , ('b', (Thom Open, Din))
            , ('h', (Thom Open, Ki))
            , ('n', (Thom Open, Ta))
            , ('j', (Tha Palm, Ki))
            , ('m', (Tha Palm, Ta))
            ]
        ]

-- Stroke is not divided by single or both, so have to awkwardly juggle it.
categorize :: Realize.Stroke Stroke
    -> Either
        (Either (Realize.Stroke Thoppi) (Realize.Stroke Valantalai))
        ((Thoppi, Valantalai), Bool)
categorize (Realize.Stroke emph s) = case s of
    Thoppi a -> Left $ Left (make a)
    Valantalai a -> Left $ Right (make a)
    Both t v -> Right $ ((t, v), False)
    Flam t v -> Right $ ((t, v), True)
    where make = Realize.Stroke emph

mridangamStrokes :: [Stroke]
mridangamStrokes = concat
    [ map Valantalai rhs
    , map Thoppi lhs
    , [Both lh rh | rh <- rhs, lh <- lhs]
    , [ Flam (Tha Palm) Ki
      , Flam (Thom Low) Ki
      ]
    ]
    where
    rhs = [minBound :: Valantalai ..]
    lhs =
        [ Tha Palm, Tha Fingertips
        , Thom Open, Thom Up
        , Gum
        ]

-- This is a hack to keep the string constants internal, though hardly a big
-- deal if they aren't.
stops :: Drums.Stops
strokeGroup :: Either Thoppi Valantalai -> Drums.Group
(stops, strokeGroup) = (stops, either tGroup vGroup)
    where
    tGroup = \case
        Tha {} -> tClosed
        Thom {} -> tOpen
        Gum -> tOpen
    vGroup = \case
        Ki -> vClosed
        Ta -> vClosed
        Tra -> vClosed
        Mi -> vClosed
        Min -> vMeetu
        Nam -> vMeetu
        Din -> vMeetu
        AraiChapu -> vOpen
        MuruChapu -> vOpen
        Dim -> vOpen
        Kin -> vMeetu
        Tan -> vMeetu
        Dhe -> vClosed
        Re -> vClosed
    tClosed = "t-closed"
    tOpen = "t-open"
    vClosed = "v-closed"
    vMeetu = "v-meetu"
    vOpen = "v-open"
    stops =
        [ (tClosed, [tOpen])
        , (vClosed, [vMeetu, vOpen])
        , (vMeetu, [vOpen])
        ]

valantalaiAttrs :: Valantalai-> Attrs.Attributes
valantalaiAttrs = \case
    Ki -> ki
    Ta -> ta
    Tra -> tra
    Mi -> mi
    Min -> min
    Nam -> nam
    Din -> din
    AraiChapu -> arai <> chapu
    MuruChapu -> muru <> chapu
    Dim -> dim
    Kin -> kin
    Tan -> tan
    Dhe -> dhe
    Re -> re

thoppiAttrs :: Thoppi -> Attrs.Attributes
thoppiAttrs = \case
    Tha t -> tha <> case t of
        Palm -> mempty -- could be palm, but let's consider it the default
        Fingers -> fingers
        Fingertips -> fingertips
    Thom t -> case t of
        Open-> thom
        Low -> thom <> Attrs.low
        Up -> thom <> Attrs.up
    Gum -> gum

-- valantalai
ki = Attrs.attr "ki"
ta = Attrs.attr "ta"
tra = Attrs.attr "tra"
mi = Attrs.attr "mi"
min = Attrs.attr "min"
nam = Attrs.attr "nam"
din = Attrs.attr "din"
dim = Attrs.attr "dim"
chapu = Attrs.attr "chapu"
muru = Attrs.attr "muru"
arai = Attrs.attr "arai"
kin = Attrs.attr "kin"
tan = Attrs.attr "tan"
dhe = Attrs.attr "dhe"
re = Attrs.attr "re"

-- thoppi
tha = Attrs.attr "tha"
thom = Attrs.attr "thom"
gum = Attrs.attr "gum"

-- tha variations
palm = Attrs.attr "palm"
fingers = Attrs.attr "fingers" -- played with flat fingers, not palm
fingertips = Attrs.attr "fingertips"


-- * two-handed pitched drums

-- | Make code for a pitched two-handed drum.  This isn't mridangam-specific.
makeCode :: CUtil.Thru -> [Attrs.Attributes] -> Pitch.NoteNumber
    -> Maybe (Derive.TransformerF Derive.Note) -> [Drums.Stroke]
    -> [BothStroke] -> ImInst.Code
makeCode thru pitchedStrokes naturalNn transform strokes both = mconcat
    [ ImInst.noteGenerators generators
    , ImInst.valCalls vals
    , ImInst.cmd (CUtil.insertCall thru charToCall)
    ]
    where
    add t = map (second (Make.modifyGenerator_ "" t))
    generators = maybe id add transform $ concat
        [ CUtil.drumCalls (zip strokes (map config strokes))
        , DUtil.multipleCalls [(call, subcalls) | (call, subcalls, _) <- both]
        ]
    config = CUtil.pitchedStrokes pitchedStrokes naturalNn
        . Drums._attributes
    vals =
        [ ("natural", Make.constantVal Module.instrument "natural"
            doc (PSignal.nnPitch naturalNn))
        ]
        where doc = "Emit the drum's recorded pitch. Use like `#=(natural)`."
    charToCall = concat
        [ [(c, _name) | Drums.Stroke { _char = Just c, _name } <- strokes]
        , [(char, call) | (call, _, Just char) <- both]
        ]

-- | Create calls for all simultaneous left and right hand combinations, and
-- key bindings for a few common ones.
makeBoth :: [Drums.Stroke] -> [Drums.Stroke]
    -> [(Expr.Symbol, [Expr.Symbol])] -- ^ special names for pairs
    -> [(Expr.Symbol, Char)] -> [BothStroke]
makeBoth left right specialNames keys =
    [ (call, subcalls, lookup call keys)
    | (call, subcalls) <- specialNames ++ pairs
    ]
    where
    pairs =
        [ (Expr.Symbol $ u lcall <> u rcall, [lcall, rcall])
        | lcall <- map Drums._name left
        , rcall <- map Drums._name right
        , Text.length (u lcall) == 1 && Text.length (u rcall) == 1
        ]
    u = Expr.unsym
