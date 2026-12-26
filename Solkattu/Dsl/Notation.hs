-- Copyright 2017 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

{-# LANGUAGE CPP #-}
{-# LANGUAGE NoOverloadedRecordDot #-}
-- TODO otherwise ghc >=8.4.1 complains about extra Semigroup
-- Remove when I can drop 8.0.2 compatibility.
{-# OPTIONS_GHC -Wno-redundant-constraints #-}
{- | Generic combinators for solkattu patterns.  Because these are expected to
    be called as part of the DSL, impure exceptions are allowed, via
    'Solkattu.throw'.

    This is meant to have just Sequence manipulation, without
    instrument-specific functions.
-}
module Solkattu.Dsl.Notation (
    SequenceT
    , __, __2, __3, __4, __5, __6, __7, __8, __9
    , __n, __D, __M
    , sarvaM, sarvaD, sarvaM_, sarvaD_
    , dropM, dropM_
    , takeM
    , splitM, splitM_
    , rdropM, rdropM_
    , rtakeM
    , spaceM
    -- * by Duration
    , restD, spaceD
    , dropD, rdropD, takeD, rtakeD
    -- * structures
    , sandi
    , tri, tri_nomid, tri123
    , trin, triAAB, triAABg
    , tri2
    -- * sequences
    , repeat, r2, r3, r4, r5, r6, r7, r8
    , join
    , inter
    , spread
    , cmap
    , for
    , prefixes, suffixes
    , circum, suffix, prefix
    , accumulate
    -- * reduction, expansion
    , reduce3, reduceBy
    , reduceTo, reduceToL, reduceToR
    , expand, expands
    , replaceStart, replaceEnd
    , (<==), (==>)
    -- * measurement
    , matrasOf
    , matrasOfI
    -- * generic notation
    , speed, su, sd, su2, sd2
    , nadai
    , stride
    -- * groups
    , group, g
    , pattern
    , reduction
    , named, namedT
    , checkD
    -- * tags
    , (^), mid
    -- * align
    , __sam
    , __a
    , sarvaSam, sarvaA, sarvaA_
    -- * complex transformation
    , in3
    , appendEach
    -- * merge
    , merge
#ifdef TESTING
    , splitM_either
#endif
) where
import           Prelude hiding ((^), repeat)
import qualified Data.List as List
import           GHC.Stack (HasCallStack)

import qualified Util.Lists as Lists
import qualified Util.Num as Num
import qualified Solkattu.Realize as Realize
import qualified Solkattu.S as S
import           Solkattu.S (Duration, FMatra)
import qualified Solkattu.Solkattu as Solkattu
import           Solkattu.Solkattu (throw)
import qualified Solkattu.Tala as Tala

import           Global


-- | This is the same as 'Solkattu.Korvai.SequenceT'.
type SequenceT sollu = S.Sequence Solkattu.Group (Solkattu.Note sollu)

-- * rests

class Rest a where __ :: a
instance Rest (SequenceT sollu) where
    __ = S.singleton $ S.Note __
instance Rest (Realize.SNote sollu) where
    __ = Realize.rest
instance Rest (Solkattu.Note sollu) where
    __ = Solkattu.Space Solkattu.Rest

-- | These are meant to suffix a sollu.  Since the sollu is considered part of
-- the duration, the number is one higher than the number of rests.  E.g.
-- @din.__3@ is a 3 count, and equivalent to @din.__.__@.  '__M' is the version
-- that doesn't do this.
__2, __3, __4, __5, __6, __7, __8, __9 :: SequenceT sollu
__2 = __
__3 = __n 3
__4 = __n 4
__5 = __n 5
__6 = __n 6
__7 = __n 7
__8 = __n 8
__9 = __n 9

__n :: S.Matra -> SequenceT sollu
__n n = repeat (n-1) __

__D :: HasCallStack => Duration -> SequenceT sollu
__D dur = __M (dToM2 (S._nadai S.defaultTempo) dur)
    -- TODO this is wrong, I have to pick a nadai so I pick the default, but
    -- of course it could be wrong.

__M :: S.Matra -> SequenceT sollu
__M matras = repeat matras __

sarvaM :: HasCallStack => SequenceT sollu -> S.Matra -> SequenceT sollu
sarvaM sollus matras =
    S.singleton $ S.Group (Solkattu.GMeta meta) (S.toList sollus)
    where
    meta = (Solkattu.meta Solkattu.GSarva) { Solkattu._matras = Just matras }

sarvaD :: HasCallStack => SequenceT sollu -> Duration -> SequenceT sollu
sarvaD sollus dur = sarvaM sollus (dToM2 (S._nadai S.defaultTempo) dur)

sarvaM_ :: HasCallStack => S.Matra -> SequenceT sollu
sarvaM_ = sarvaM mempty

sarvaD_ :: HasCallStack => Duration -> SequenceT sollu
sarvaD_ = sarvaD mempty

-- * by FMatra

dropM, dropM_ :: (HasCallStack, Pretty sollu) =>
    FMatra -> SequenceT sollu -> SequenceT sollu
dropM matras = snd . splitM matras
dropM_ matras = snd . splitM_ matras

takeM :: (HasCallStack, Pretty sollu) => FMatra -> SequenceT sollu
    -> SequenceT sollu
takeM matras = fst . splitM matras

-- | Like 'splitM_', but mark the sequences as groups.  This way they remember
-- the sollus which were dropped, and realize using the complete sequence, not
-- the fragment.
--
-- TODO the class constraints are unnecessary, but if I want to verify eagerly
-- I'll need them back.
splitM :: (HasCallStack, Pretty sollu) => FMatra -> SequenceT sollu
    -> (SequenceT sollu, SequenceT sollu)
splitM matras seq =
    ( reduction matras Solkattu.After seq
    , reduction matras Solkattu.Before seq
    )

-- | Split the sequence at the given FMatra.  Unlike 'splitM', this directly
-- splits the sequence, it doesn't create a group.
splitM_ :: (HasCallStack, Pretty sollu) => FMatra -> SequenceT sollu
    -> (SequenceT sollu, SequenceT sollu)
splitM_ matras = Solkattu.check . splitM_either matras

splitM_either :: Pretty sollu => FMatra -> SequenceT sollu
    -> Either Text (SequenceT sollu, SequenceT sollu)
splitM_either matras =
    fmap (bimap toSequence toSequence . snd) . go S.defaultTempo matras
        . S.toList
    where
    toSequence = S.fromList . S.simplify
    -- Return (matrasLeft, (pre, post)).  matrasLeft is so that a recursive
    -- split in a S.TempoChange or S.Group can report how many matras it
    -- consumed.
    go _ _ [] = Right (0, ([], []))
    go tempo matras (n:ns)
        | matras <= 0 = Right (0, ([], n:ns))
        | noteMatras <= matras =
            second (first (n:)) <$> go tempo (matras - noteMatras) ns
        | otherwise = case n of
            S.TempoChange change children ->
                group (S.TempoChange change) (S.changeTempo change tempo)
                    matras children ns
            S.Group (Solkattu.GReduction r) children -> do
                -- The group is destroyed if it gets split.
                (pre, post) <- splitM_either (Solkattu._split r)
                    (S.fromList children)
                case Solkattu._side r of
                    Solkattu.Before -> go tempo matras (S.toList post ++ ns)
                    Solkattu.After -> go tempo matras (S.toList pre ++ ns)
            S.Group (Solkattu.GMeta
                        meta@(Solkattu.Meta (Just sMatras) _ Solkattu.GSarva))
                    children
                | Just imatras <- Num.asIntegral matras -> pure
                    (0, ([make imatras], make (sMatras - imatras) : ns))
                | otherwise ->
                    Left $ "can't split sarva of non-integral matras: "
                        <> pretty matras
                    where
                    make m = S.Group
                        (Solkattu.GMeta (meta { Solkattu._matras = Just m }))
                        children
            S.Group (Solkattu.GMeta (Solkattu.Meta Nothing Nothing gtype))
                    children ->
                group makeGroup tempo matras children ns
                where
                makeGroup = S.Group $ Solkattu.GMeta $
                    Solkattu.Meta Nothing Nothing gtype
            S.Note (Solkattu.Space space) -> do
                pre <- spaces tempo space matras
                post <- spaces tempo space (noteMatras - matras)
                pure (0, (pre, post <> ns))
            _ -> Left $ "can't split a note: " <> pretty matras
                <> " of " <> pretty noteMatras <> ": " <> pretty n
        where
        noteMatras = Solkattu.matrasOf tempo (S.singleton n)
    group makeGroup tempo matras children remaining = do
        (left, (pre, post)) <- go tempo matras children
        if left <= 0
            then Right (0, (make pre, make post ++ remaining))
            else second (first (make children ++)) <$> go tempo left remaining
        where
        make [] = []
        make ns = [makeGroup ns]

    spaces tempo space matras = do
        speeds <- S.decomposeM matras
        pure $ S.toList $ mconcatMap make speeds
        where
        make s = speed (s - S._speed tempo) $
            S.singleton $ S.Note (Solkattu.Space space)

rdropM, rdropM_ :: (HasCallStack, Pretty sollu) =>
    FMatra -> SequenceT sollu -> SequenceT sollu
rdropM matras seq = takeM (matrasOf seq - matras) seq
rdropM_ matras seq = fst $ splitM_ (matrasOf seq - matras) seq

rtakeM :: (HasCallStack, Pretty sollu) => FMatra -> SequenceT sollu
    -> SequenceT sollu
rtakeM dur seq = dropM (matrasOf seq - dur) seq

spaceM :: HasCallStack => Solkattu.Space -> FMatra -> SequenceT sollu
spaceM space matras = mconcatMap make $ Solkattu.check $ S.decomposeM matras
    where make s = speed s $ S.singleton $ S.Note (Solkattu.Space space)

-- * by Duration

restD :: HasCallStack => Duration -> SequenceT sollu
restD = spaceD Solkattu.Rest S.defaultTempo

spaceD :: HasCallStack => Solkattu.Space -> S.Tempo -> Duration
    -> SequenceT sollu
spaceD space tempo dur =
    mconcatMap make $ Solkattu.check $ S.decompose s0_matras
    where
    make s = speed (s - S._speed tempo) $
        S.singleton $ S.Note (Solkattu.Space space)
    -- Cancel out the nadai.  So d is now in s0 matras.
    s0_matras = dur * fromIntegral (S._nadai tempo)

-- | Duration-using variants of the matra functions.  These are only valid
-- at the top level, in 'S.defaultTempo'.  TODO require Tempo arg?
dropD, rdropD, takeD, rtakeD :: (HasCallStack, Pretty sollu) =>
    Duration -> SequenceT sollu -> SequenceT sollu
dropD = dropM . dToM
rdropD = rdropM . dToM
takeD = takeM . dToM
rtakeD = rtakeM . dToM

-- * structures

-- | Drop sollus in common with the end of seq1 and the beginning of seq2.
-- So for instance @"tadinginnathomtaka" `sandi` "takadinnathom"
-- would yield @"tadinginnathomtakadinnathom"@
-- Drop from seq2 rather than seq1.  In theory it doesn't matter since they
-- are the same, but if the dropped sequence is a group in seq2 e.g.
-- "dintaka" `sandi` (g "taka".thom), it should stay a group.
sandi :: (HasCallStack, Eq sollu, Pretty sollu) => SequenceT sollu
    -> SequenceT sollu -> SequenceT sollu
sandi seq1 seq2 = case List.find overlaps [len, len-1 .. 1] of
    Nothing -> throw $ "no overlap between " <> pretty seq1
        <> " and " <> pretty seq2
    Just n -> seq1 <> dropM_ (dToM (Num.sum (map fst (take n notes2)))) seq2
    where
    overlaps n = drop (length notes1 - n) notes1 == take n notes2
    len = min (length notes1) (length notes2)
    notes1 = sandiNotes seq1
    notes2 = sandiNotes seq2

infixl 5 `sandi`

-- | Notes with their durations, for 'sandi' to compare.  Reductions are
-- applied, and sarva groups are kept whole, since their notes don't have the
-- group's duration.
sandiNotes :: Pretty sollu => SequenceT sollu
    -> [(Duration, Either (Solkattu.Note sollu)
        (S.Flat Solkattu.Group (Solkattu.Note sollu)))]
sandiNotes = go . S.flatten . reduce . S.toList
    where
    go = concatMap $ \case
        S.FNote tempo n -> [(S.noteDuration tempo n, Left n)]
        flat@(S.FGroup _ (Solkattu.GMeta (Solkattu.Meta (Just _) _ _)) _) ->
            [(Solkattu.flatDuration flat, Right flat)]
        S.FGroup _ _ children -> go children
    reduce = concatMap $ \case
        S.Group (Solkattu.GReduction r) children ->
            S.toList $ pick r $
                splitM_ (Solkattu._split r) (S.fromList (reduce children))
        S.Group g children -> [S.Group g (reduce children)]
        S.TempoChange change children ->
            [S.TempoChange change (reduce children)]
        n -> [n]
    pick r = case Solkattu._side r of
        Solkattu.Before -> snd
        Solkattu.After -> fst

-- | Repeat thrice, with the given separator.  The _nomid variant doesn't
-- add the 'mid' tag, which is useful for nested calls.
tri, tri_nomid :: SequenceT sollu -> SequenceT sollu -> SequenceT sollu
tri sep a = a <> sep <> a <> trySetTag mid sep <> a
tri_nomid sep a = a <> sep <> a <> sep <> a

tri123 :: SequenceT sollu -> SequenceT sollu -> SequenceT sollu
tri123 sep a = a <> sep <> a<>a <> sep <> a<>a<>a

-- | Three different patterns with the same separator.
trin :: SequenceT sollu -> SequenceT sollu -> SequenceT sollu
    -> SequenceT sollu -> SequenceT sollu
trin sep a b c = a <> sep <> b <> trySetTag mid sep <> c

-- | Tirmanams with a variant final repeat.
triAAB :: SequenceT sollu -> SequenceT sollu -> SequenceT sollu
    -> SequenceT sollu
triAAB sep ab c = ab <> sep <> ab <> trySetTag mid sep <> c

triAABg :: SequenceT sollu -> SequenceT sollu -> SequenceT sollu
    -> SequenceT sollu
triAABg sep ab c = group ab <> sep <> group ab <> trySetTag mid sep <> group c

-- | 'tri' with variable separators.
tri2 :: SequenceT sollu -> SequenceT sollu -> SequenceT sollu
    -> SequenceT sollu
tri2 sep1 sep2 a = a <> sep1 <> a <> sep2 <> a

-- * sequences

-- | replicate + mconcat.
repeat :: Monoid a => Int -> a -> a
repeat n p = mconcat (replicate n p)

r2, r3, r4, r5, r6, r7, r8 :: Monoid a => a -> a
r2 = repeat 2
r3 = repeat 3
r4 = repeat 4
r5 = repeat 5
r6 = repeat 6
r7 = repeat 7
r8 = repeat 8

join :: SequenceT sollu -> [SequenceT sollu] -> SequenceT sollu
join sep = S.fromList . List.intercalate (S.toList sep) . map S.toList

-- | Intersperse between each stroke.  TODO won't look inside a group
inter :: SequenceT sollu -> SequenceT sollu -> SequenceT sollu
inter sep = go . S.toList
    where
    go [] = mempty
    go (x:xs) = S.singleton x <> sep <> go xs

spread :: S.Matra -> SequenceT sollu -> SequenceT sollu
spread n = inter (__n n)

cmap :: Monoid b => (a -> b) -> [a] -> b
cmap = mconcatMap

for :: [a] -> (a -> b) -> [b]
for = flip map

-- | Multiple prefixes on a single suffix.
prefixes :: (Semigroup a, Monoid a) => [a] -> a -> a
prefixes prefs suffix = mconcatMap (<>suffix) prefs

suffixes :: (Semigroup a, Monoid a) => a -> [a] -> a
suffixes prefix sufs = mconcatMap (prefix<>) sufs

circum :: (Semigroup a, Monoid a) => a -> [a] -> a -> a
circum prefix mids suffix = mconcatMap (\m -> prefix <> m <> suffix) mids

suffix :: (Semigroup a, Monoid a) => [a] -> a -> a
suffix seqs suf = mconcat $ map (<>suf) seqs

prefix :: (Semigroup a, Monoid a) => a -> [a] -> a
prefix pref seqs = mconcat $ map (pref<>) seqs

-- | Succesively accumulate suffixes.
accumulate :: Monoid a => [a] -> [a]
accumulate = map mconcat . drop 1 . List.inits

-- * combinators

-- | Reduce three times, with a separator.
reduce3 :: Pretty sollu => FMatra -> SequenceT sollu -> SequenceT sollu
    -> SequenceT sollu
reduce3 dur sep = join sep . take 3 . reduceToL dur dur

reduceBy :: Pretty sollu => [FMatra] -> SequenceT sollu -> SequenceT sollu
    -> SequenceT sollu
reduceBy durs sep seq = join sep [dropM d seq | d <- durs]

-- | 'reduceToL', except mconcat the result.
reduceTo :: (HasCallStack, Pretty sollu) => FMatra -> FMatra
    -> SequenceT sollu -> SequenceT sollu
reduceTo to by = mconcat . reduceToL to by

-- | Reduce by a duration until a final duration.
reduceToL :: (HasCallStack, Pretty sollu) => FMatra -> FMatra
    -> SequenceT sollu -> [SequenceT sollu]
reduceToL to by seq = [dropM m seq | m <- Lists.range 0 (matras - to) by]
    where matras = matrasOf seq

-- | Like 'reduceToL', but drop from the end instead of the front.
reduceToR :: (HasCallStack, Pretty sollu) => FMatra -> FMatra
    -> SequenceT sollu -> [SequenceT sollu]
reduceToR to by seq = [takeM m seq | m <- Lists.range matras to (-by)]
    where matras = matrasOf seq

-- | Start fully reduced, and expand n times by the given duration.
expand :: (HasCallStack, Pretty sollu) => Int -> FMatra
    -> SequenceT sollu -> SequenceT sollu
expand times dur = mconcat . expands times dur

expands :: (HasCallStack, Pretty sollu) => Int -> FMatra
    -> SequenceT sollu -> [SequenceT sollu]
expands times dur = reverse . take times . reduceToL dur dur

-- | Unlike most other functions that drop from a sequence, this one doesn't
-- make a group.  Since these are used to construct a new sequence, it seems
-- more confusing than helpful.
--
-- As with (<==) and (==>), this is higher precedence than (.), so paretheses
-- are needed: @(a.b) `replaceStart` xyz@.
replaceStart, replaceEnd :: (HasCallStack, Pretty sollu) => SequenceT sollu
    -> SequenceT sollu -> SequenceT sollu
replaceStart prefix seq = prefix <> dropM_ (matrasOf prefix) seq
replaceEnd seq suffix = rdropM_ (matrasOf suffix) seq <> suffix

-- | Operators to embed a sequence at the beginning or end of sarvalaghu.
--
-- The precedence is such that sequences must be parenthesized:
-- @(a.b) <== 8@.  If it's lower than (.), then @a.b <== 4 . c.d <== 4@ is
-- still wrong.  Since sometimes I want (.) to be tighter and sometimes looser,
-- I go for always looser and require parentheses, just like function calls.
-- But by being at 8, at least I can be below (^) and (§).
(<==) :: Pretty sollu => SequenceT sollu -> Duration -> SequenceT sollu
seq <== dur = seq `replaceStart` sarvaD_ dur
(==>) :: Pretty sollu => Duration -> SequenceT sollu -> SequenceT sollu
dur ==> seq = sarvaD_ dur `replaceEnd` seq
infixl 8 <==
infixl 8 ==>

-- * measurement

matrasOf :: SequenceT sollu -> FMatra
matrasOf = Solkattu.matrasOf S.defaultTempo

-- | Like 'matrasOf', but throw an error if it's not integral.
matrasOfI :: HasCallStack => SequenceT sollu -> S.Matra
matrasOfI seq
    | frac == 0 = matras
    | otherwise = throw $ "non-integral matras: " <> pretty fmatras
    where
    (matras, frac) = properFraction fmatras
    fmatras = matrasOf seq

dToM :: Duration -> FMatra
dToM d = realToFrac $ d / S.matraDuration S.defaultTempo

dToM2 :: HasCallStack => S.Nadai -> Duration -> S.Matra
dToM2 nadai dur
    | frac == 0 = matra
    | otherwise = throw $ "duration not divisible by nadai: " <> pretty dur
    where
    (matra, frac) = properFraction $ dur * fromIntegral nadai

-- * generic notation

-- | Set relative speed.
speed :: S.Speed -> S.Sequence g sollu -> S.Sequence g sollu
speed change seq
    | S.null seq || change == 0 = seq
    | otherwise = S.singleton $
        S.TempoChange (S.ChangeSpeed change) (S.toList seq)

-- | Mnemonic: speed up, slow down.
su, sd :: S.Sequence g sollu -> S.Sequence g sollu
su = speed 1
sd = speed (-1)

su2, sd2 :: S.Sequence g sollu -> S.Sequence g sollu
su2 = speed 2
sd2 = speed (-2)

nadai :: S.Matra -> S.Sequence g sollu -> S.Sequence g sollu
nadai n seq
    | S.null seq = mempty
    | otherwise = S.singleton $ S.TempoChange (S.Nadai n) (S.toList seq)

stride :: S.Stride -> S.Sequence g sollu -> S.Sequence g sollu
stride n seq
    | S.null seq = mempty
    | otherwise = S.singleton $ S.TempoChange (S.Stride n) (S.toList seq)

-- * groups

-- | Mark a theme group.
group :: SequenceT sollu -> SequenceT sollu
group = _groupWith (Solkattu.meta Solkattu.GGroup)

g :: SequenceT sollu -> SequenceT sollu
g = group

-- | Mark a pattern group.  These are like patterns, except with a specific
-- realization.
pattern :: SequenceT sollu -> SequenceT sollu
pattern = _groupWith (Solkattu.meta Solkattu.GExplicitPattern)

reduction :: FMatra -> Solkattu.Side -> SequenceT sollu -> SequenceT sollu
reduction split side sols = case S.toList sols of
    -- If it's a "plain" group, replace the group.  This means
    -- dropM 1 (g xyz) won't be a nested group and won't confuse technique
    -- postprocess.
    -- TODO maybe _groupWith should do this to make it universal
    -- TODO also I could combine reductions so dropM 1 . dropM 2 = dropM 3.
    -- But I won't unless I have a reason to want that.
    [S.Group g sols]
        | g == Solkattu.GMeta (Solkattu.meta Solkattu.GGroup) ->
            S.singleton $ S.Group group sols
    sols -> S.singleton $ S.Group group sols
    where
    group = Solkattu.GReduction $ Solkattu.Reduction
        { _split = split
        , _side = side
        }

-- | Make a named group.
named :: Text -> SequenceT sollu -> SequenceT sollu
named = namedT Solkattu.GGroup

namedT :: Solkattu.GroupType -> Text -> SequenceT sollu -> SequenceT sollu
namedT gtype name =
    _groupWith $ (Solkattu.meta gtype) { Solkattu._name = Just name }

checkD :: S.Duration -> SequenceT sollu -> SequenceT sollu
checkD dur = _groupWith $ Solkattu.meta (Solkattu.GCheckDuration dur)

_groupWith :: Solkattu.Meta -> SequenceT sollu -> SequenceT sollu
_groupWith meta = S.singleton . S.Group (Solkattu.GMeta meta) . S.toList

-- ** tags

-- | Infix operator to 'Solkattu.Tag' all of the sollus it applies to.
(^) :: Solkattu.Tag -> SequenceT sollu -> SequenceT sollu
(^) = setTag
infix 9 ^

-- | 'Solkattu.Middle'.
mid :: Solkattu.Tag
mid = Solkattu.Middle

setTag :: Solkattu.Tag -> SequenceT sollu -> SequenceT sollu
setTag tag = fmap $ Solkattu.modifyNote $
    \note -> note { Solkattu._tag = Just tag }

-- | Set if not already set.
trySetTag :: Solkattu.Tag -> SequenceT sollu -> SequenceT sollu
trySetTag tag = fmap $ Solkattu.modifyNote $
    \note -> if Solkattu._tag note == Nothing
        then note { Solkattu._tag = Just tag }
        else note

-- * align

-- | Align to the end of the avartanam, with rests.
--
-- This should only be used at the top level, since it gets the timing wrong
-- under a tempo change.
__sam :: (HasCallStack, Pretty sollu) =>
    Tala.Tala -> SequenceT sollu -> SequenceT sollu
__sam tala seq = __a (nextSam tala seq) seq

nextSam :: Tala.Tala -> SequenceT sollu -> S.Duration
nextSam tala seq = fromIntegral $ Num.roundUp aksharas dur
    where
    dur = Solkattu.durationOf S.defaultTempo seq
    aksharas = Tala.talaAksharas tala

-- | Align to the end of the given number of aksharams.
__a :: (HasCallStack, Pretty sollu) =>
    S.Duration -> SequenceT sollu -> SequenceT sollu
__a dur seq = replaceEnd (restD dur) seq

sarvaSam :: (HasCallStack, Pretty sollu) =>
    Tala.Tala -> SequenceT sollu -> SequenceT sollu
sarvaSam tala seq = sarvaA_ (nextSam tala seq) seq

sarvaA :: (HasCallStack, Pretty sollu) =>
    SequenceT sollu -> S.Duration -> SequenceT sollu -> SequenceT sollu
sarvaA sarva dur seq = replaceEnd (sarvaD sarva dur) seq

sarvaA_ :: (HasCallStack, Pretty sollu) =>
    S.Duration -> SequenceT sollu -> SequenceT sollu
sarvaA_ = sarvaA mempty

-- * complex transformation

-- | ktknkook -> kt_kn_ko_ok
in3 :: SequenceT sollu -> SequenceT sollu
in3 = appendEach 2 __

-- | Append a sequence after a number of syllables.  This works across groups,
-- but not tempo changes.
appendEach :: Int -> SequenceT sollu -> SequenceT sollu -> SequenceT sollu
appendEach per sep = mapGroup add (per-1)
    where
    add at n
        | at <= 0 = (per-1, S.Note n : S.toList sep)
        | otherwise = (at-1, [S.Note n])

-- | Apply a stateful transformation within groups.  Since the transformation
-- is allowed to add or remove notes, this will throw if there is a TempoChange
-- in there, since now we are changing an unknown amount of time.
mapGroup :: forall state g a. (state -> a -> (state, [S.Note g a])) -> state
    -> S.Sequence g a -> S.Sequence g a
mapGroup f state = S.fromList . go state . S.toList
    where
    go state = \case
        [S.TempoChange change ns] -> [S.TempoChange change (go state ns)]
        [S.Group g ns] -> [S.Group g (go state ns)]
        seq -> snd $ transform state seq
    transform state seq = case byGroup seq of
        Nothing -> throw "can't transform multiple tempo changes"
        Just groups -> second concat $ List.mapAccumL transform1 state groups
    transform1 :: state -> Either (g, [S.Note g a]) [a] -> (state, [S.Note g a])
    transform1 state (Right ns) = concat <$> List.mapAccumL f state ns
    transform1 state (Left (g, ns)) =
        (:[]) . S.Group g <$> transform state ns

-- | Return groups, or runs of Notes.  Nothing if there's a TempoChange in
-- there.
byGroup :: [S.Note g a] -> Maybe [Either (g, [S.Note g a]) [a]]
byGroup [] = Just []
byGroup (n : ns) = case n of
    S.Group g ns -> (Left (g, ns) :) <$> byGroup ns
    S.TempoChange {} -> Nothing
    S.Note n -> (Right (n:notes) :) <$> byGroup rest
        where (notes, rest) = Lists.spanWhile noteOf ns
    where
    noteOf (S.Note n) = Just n
    noteOf _ = Nothing

-- * merge

type SNote sollu = S.Note Solkattu.Group (Solkattu.Note sollu)

-- | This is the implementation for the (&) operator.
merge :: forall stroke. (HasCallStack, Pretty stroke)
    => (stroke -> stroke -> stroke) -> [SNote stroke] -> [SNote stroke]
    -> [SNote stroke]
merge _ [] [] = []
merge both as bs = case (as, bs) of
    ([S.Note (Solkattu.Note a)], bs) -> single True (Solkattu._sollu a) bs
    (as, [S.Note (Solkattu.Note b)]) -> single False (Solkattu._sollu b) as
    _ -> S.toList $ speed maxSpeed $ S.fromList $ map merge1 pairs
    where
    -- As a special case, if I'm merging a single stroke with a sequence,
    -- retain the structure of the sequence.  This way it won't destroy a
    -- group to modify the first stroke.
    single :: Bool -> stroke -> [SNote stroke] -> [SNote stroke]
    single _ stroke [] = [makeNote1 stroke]
    single onLeft stroke (a:as) = (:as) $ case a of
        S.Note (Solkattu.Note n) -> makeNote1 $
            -- Make sure 'both' gets args in the same order as as and bs.
            if onLeft then both stroke (Solkattu._sollu n)
                else both (Solkattu._sollu n) stroke
        S.Note (Solkattu.Space _) -> makeNote1 stroke
        S.Note n -> throw $ "can't merge with " <> pretty n
        S.TempoChange change subs ->
            S.TempoChange change (single onLeft stroke subs)
        S.Group g subs -> S.Group g (single onLeft stroke subs)

    -- At this point TempoChanges and Groups should have been flattened away.
    merge1 (Lists.First a) = a
    merge1 (Lists.Second b) = b
    merge1 (Lists.Both a b)
        | isRest a = b
        | isRest b = a
        | otherwise = makeNote1 $ both (toStroke1 a) (toStroke1 b)
    isRest (S.Note (Solkattu.Space Solkattu.Rest)) = True
    isRest _ = False
    pairs = Lists.zipPadded (flatten as) (flatten bs)
    flatten :: HasCallStack => [SNote stroke] -> [SNote stroke]
    flatten = Solkattu.check
        . (traverse (traverse unstroke) <=< S.flattenSpeed maxSpeed)
        . stripGroups
    maxSpeed = max (S.maxSpeed (S.flatten as)) (S.maxSpeed (S.flatten bs))

toStroke1 :: (HasCallStack, Pretty a, Pretty g) => S.Note g (Solkattu.Note a)
    -> a
toStroke1 (S.Note (Solkattu.Note note)) = Solkattu._sollu note
toStroke1 note = throw $ "expected sollu, but got " <> pretty note

-- | 'S.flattenSpeed' gives me 'S.Stroke's, so turn them back into notes and
-- rests.  It's an error to see 'S.Sustain', because that means I'm trying to
-- merge sustained notation, e.g. patterns.
unstroke :: Pretty a => S.Stroke (Solkattu.Note a)
    -> Either Text (Solkattu.Note a)
unstroke = \case
    S.Attack a -> Right a
    S.Rest -> Right $ Solkattu.Space Solkattu.Rest
    S.Sustain space@(Solkattu.Space _) -> Right space
    S.Sustain a -> Left $ "can't merge with pattern: " <> pretty a

stripGroups :: [S.Note g a] -> [S.Note x a]
stripGroups = concatMap strip
    where
    strip = \case
        S.Note a -> [S.Note a]
        S.TempoChange change subs ->
            [S.TempoChange change (concatMap strip subs)]
        S.Group _ subs -> concatMap strip subs

makeNote1 :: stroke -> S.Note g (Solkattu.Note stroke)
makeNote1 stroke = S.Note $ Solkattu.Note $ Solkattu.note stroke
