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
    , ki, ta, tra, mi, min, nam, din, dim, chapu, muru, arai
    , kin, tan, dhe, re
    , tha, thom, gum
    , palm, fingers, fingertips
    -- * used by pakhawaj
    , Binding(..), makeBoth, makeCode
) where
import           Prelude hiding (min, tan)
import qualified Data.Either as Either
import qualified Data.Set as Set
import qualified Data.Text as Text

import qualified Util.Lists as Lists
import qualified Cmd.Instrument.CUtil as CUtil
import qualified Cmd.Instrument.Drums as Drums
import qualified Cmd.Instrument.ImInst as ImInst

import qualified Derive.Attrs as Attrs
import qualified Derive.Call.Make as Make
import qualified Derive.Call.Module as Module
import qualified Derive.Derive as Derive
import qualified Derive.DeriveT as DeriveT
import qualified Derive.Eval as Eval
import qualified Derive.Expr as Expr
import qualified Derive.Instrument.DUtil as DUtil
import qualified Derive.PSignal as PSignal

import qualified Perform.Pitch as Pitch
import qualified Solkattu.Instrument.Mridangam as Mridangam
import           Solkattu.Instrument.Mridangam
    (Stroke(..), Tha(..), Thom(..), Thoppi(..), Valantalai(..))
import qualified Solkattu.Realize as Realize
import qualified Solkattu.Solkattu as Solkattu

import           Global


code :: CUtil.Thru -> Pitch.NoteNumber
    -> Maybe (Derive.TransformerF Derive.Note) -> ImInst.Code
code thru naturalNn transform =
    makeCode thru pitchedAttrs naturalNn transform allStrokes bindings

-- | Calls and key bindings beyond the single strokes in 'Drums.Stroke'.
-- Unlike a Drums.Stroke, these don't add attributes or stop groups.
data Binding
    -- | Define a call that dispatches to several others, like @ok@ for
    -- thom+ki, and optionally bind a key to it.
    = MultipleCall (Maybe Char) Bool Expr.Symbol [Expr.Symbol]
    -- | Bind a key to insert an expression, without defining a new call.
    -- This is for things like @^ | p@, which are an existing call with a
    -- transformer.
    | InsertExpr Char DeriveT.Expr
    deriving (Show)

instance Pretty Binding where pretty = showt

bindingChar :: Binding -> Maybe Char
bindingChar = \case
    MultipleCall mbChar _ _ _ -> mbChar
    InsertExpr c _ -> Just c

-- | Strokes which have a pitch, which should change with the sruti.
pitchedAttrs :: [Attrs.Attributes]
pitchedAttrs =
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
bindings :: [Binding]
(allStrokes, bindings) = Either.partitionEithers $ check $ concatMap make $
    map (first Just) keys
    ++ map (Nothing,)
        (filter (`Set.notMember` mappedStrokes) (map n mridangamStrokes))
    where
    check xs
        | null dups = xs
        | otherwise = error $ untxt (Text.intercalate "; " dups)
        where
        dups = Drums.checkStrokes (Either.lefts xs)
            ++ Drums.checkDups "char"
                (Lists.keyOnJust (either Drums._char bindingChar) xs)
    make :: (Maybe Char, Realize.Stroke Stroke) -> [Either Drums.Stroke Binding]
    make (mbChar, rStroke) = case Expr.toExpr rStroke of
        -- A plain symbol gets its own call, and maybe a key.
        Expr.Call sym [] :| [] -> case rStroke._stroke of
            Thoppi t -> [Left $ single sym (Left t)]
            Valantalai v -> [Left $ single sym (Right v)]
            Both t v -> map Right $ multiple sym False t v
            Flam t v -> map Right $ multiple sym True t v
        -- Otherwise it's a transformer applied to an existing call, like `^ |
        -- p`.  There's no new call to define, so it's only useful if there's a
        -- key to bind.
        expr | Just c <- mbChar ->
            [Right $ InsertExpr c (Eval.convertMinival expr)]
        _ -> []
        where
        -- This is a single stroke that represents flam.
        -- If it toExpr makes it into a fl call, then it'll wind up in
        -- InsertExpr above.
        multiple sym flam t v =
            MultipleCall mbChar flam sym subcalls : if flam then [] else
                [ MultipleCall Nothing flam extra subcalls
                | Just extra <- [Mridangam.extraCalls t v]
                ]
            where subcalls = [strokeSym t, strokeSym v]
        single sym tv = Drums.Stroke
            { _name = sym
            , _attributes = either thoppiAttrs valantalaiAttrs tv
            , _char = mbChar
            , _dynamic = if tv `elem` soft then 0.8 else 1
            , _group = strokeGroup tv
            }

    -- There are two ways for light strokes.  One is 'Realize.Light', which
    -- will emit a `^ | s` call.  The other is _dynamic, which makes the
    -- call inherently soft.  It's only suitable if it has a unique sym.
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

-- | This should be ToExpr because technically that's the only one
-- that promises to give a valid symbol.  However, it also doesn't statically
-- give a single Symbol even though I know it does for single strokes.
-- And in practice they're defined the same.
strokeSym :: Solkattu.Notation a => a -> Expr.Symbol
strokeSym = Expr.Symbol . Solkattu.notationText

mridangamStrokes :: [Stroke]
mridangamStrokes = concat
    [ map Valantalai rhs
    , map Thoppi lhs
    , [Both lh rh | rh <- rhs, lh <- lhs]
    , [ Flam (Tha Palm) Ki
      , Flam (Thom Open) Ki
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
    -> [Binding] -> ImInst.Code
makeCode thru pitchedAttrs naturalNn transform strokes bindings = mconcat
    [ ImInst.noteGenerators generators
    , ImInst.valCalls vals
    , ImInst.cmd (CUtil.insertExprs thru charToExpr)
    ]
    where
    add t = map (second (Make.modifyGenerator_ "" t))
    generators = maybe id add transform $ concat
        [ CUtil.drumCalls (zip strokes (map config strokes))
        , [ ( call
            , (if flam then DUtil.flamCall else DUtil.multipleCall) subcalls
            )
          | MultipleCall _ flam call subcalls <- bindings
          ]
        ]
    config = CUtil.pitchedStrokes pitchedAttrs naturalNn . Drums._attributes
    vals =
        [ ("natural", Make.constantVal Module.instrument "natural"
            doc (PSignal.nnPitch naturalNn))
        ]
        where doc = "Emit the drum's recorded pitch. Use like `#=(natural)`."
    charToExpr = concat
        [ [ (c, Expr.generator0 _name)
          | Drums.Stroke { _char = Just c, _name } <- strokes
          ]
        , [ (c, Expr.generator0 call)
          | MultipleCall (Just c) _ call _ <- bindings
          ]
        , [(c, expr) | InsertExpr c expr <- bindings]
        ]

-- | Create calls for all simultaneous left and right hand combinations, and
-- key bindings for a few common ones.
makeBoth :: [Drums.Stroke] -> [Drums.Stroke]
    -> [(Expr.Symbol, [Expr.Symbol])] -- ^ special names for pairs
    -> [(Expr.Symbol, Char)] -> [Binding]
makeBoth left right specialNames keys =
    [ MultipleCall (lookup call keys) False call subcalls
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
