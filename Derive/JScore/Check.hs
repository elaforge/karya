-- Copyright 2023 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt
{-# LANGUAGE CPP #-}
module Derive.JScore.Check (
    Block
    , CheckM
    , Bias(..)
    , instrumentBias
    , iramaLaku
    , instrumentMultiplier
    -- * db
    , forDb
    -- * format
    , forFormat
    -- * integrate
    , Event
    , forIntegrate
    , resolveTokens
    -- * misc
    , scoreBalungan
    , convertBalungan
    , firstLaras
    , standardNames
    , specialNames
    , bukoName
    , playOrder
    -- * Meta
    , Meta(..)
    , collectMetas
    , makeMeta
#ifdef TESTING
    , module Derive.JScore.Check
#endif
) where
import qualified Data.Char as Char
import qualified Data.List as List
import qualified Data.Map as Map
import qualified Data.Maybe as Maybe
import qualified Data.Set as Set
import qualified Data.Text as Text

import qualified Util.Lists as Lists
import qualified Util.Logger as Logger
import qualified Derive.JScore.T as T
import qualified Derive.JScore.Transform as Transform

import           Global


type Block = T.Block T.Pitch [[Token]]
type Token = T.Token T.Pos (T.Note T.Pitch ()) T.Rest

type CheckM a = Logger.Logger T.Error a

warn :: T.Pos -> Text -> CheckM ()
warn pos msg = Logger.log (T.err pos msg)

-- | How notes are written.  This only affects parsing and formatting, the
-- result is always end biased, see 'resolveDurations'.
data Bias = BiasStart | BiasEnd
    deriving (Show, Eq)

-- | This actually corresponds to parts which are written with every beat
-- and which ones use overbars.  Or could say that the basic speed for
-- GenderBarung < Wiled is 4 per bar, while the rest are 8.
-- TODO maybe there's a more direct way?
instrumentBias :: T.Instrument -> T.Irama -> Bias
instrumentBias inst irama
    | inst == T.GenderBarung && irama < T.Wiled = BiasStart
    | otherwise = BiasEnd

metaBias :: Meta -> Bias
metaBias meta = instrumentBias (mInstrument meta) (mIrama meta)

-- * db

forDb :: T.ParsedScore -> CheckM [Either T.Meta (Meta, Block)]
forDb score = do
    metaBlocks <- mapMaybeM toplevel (collectMetas score)
    pure metaBlocks
    where
    toplevel (_, Left meta) = pure $ Just $ Left meta
    toplevel (pos, Right (Left err, _)) = do
        warn pos $ "skipping block with incomplete meta: " <> err
        pure Nothing
    toplevel (pos, Right (Right meta, block)) = do
        block <- resolveBlock meta block
        block <- checkBlock pos meta block
        pure $ Just $ Right (meta, block)

-- * format

-- | This takes the parsed score to a somewhat more normalized version.  So not
-- the same as converting to tracklang, because I don't need actual times and
-- durations.  Also I have to 'normalizeHands' to make sure they are at the
-- same "zoom", but it's only since I don't want to convert from times back to
-- notes.
--
-- The 'T.ToplevelMeta's are kept, since 'Derive.JScore.Format' and
-- 'Derive.JScore.Db' use them.  If converted to a laras, only the first laras
-- meta is kept, since they are all the same.
forFormat :: Maybe T.Laras -> T.ParsedScore -> CheckM (T.Score Block)
forFormat toLaras score = do
    checkConversions toLaras score
    checkBalungan score
    metaBlocks <- mapMaybeM toplevel (collectMetas score)
    -- The balungan is formatted separately, see 'scoreBalungan', so this is
    -- just for the checks.
    _ <- extractBalunganM (convertBalungan toLaras (scoreBalungan score))
        [ (meta, block)
        | (Just meta, (_, T.BlockDefinition block)) <- metaBlocks
        ]
    -- Put back the balungan, which collectMetas omits, in its place.
    let T.Score tops = score
    pure $ T.Score $ maybe id replaceLaras toLaras $
        Lists.sortOn (\(T.Pos p, _) -> p) $ map snd metaBlocks
            ++ take 1
                [ (pos, T.ToplevelBalungan b)
                | (pos, T.ToplevelBalungan b) <- tops
                ]
    where
    -- Similar to forIntegrate, except retain ToplevelMeta.
    toplevel (pos, Left meta) =
        pure $ Just (Nothing, (pos, T.ToplevelMeta meta))
    toplevel (pos, (Right (Left err, _))) = do
        warn pos $ "skipping block with incomplete meta: " <> err
        pure Nothing
    toplevel (pos, Right (Right meta, block)) = do
        (meta, block) <- convertBlock toLaras meta <$>
            resolveBlock meta block
        block <- checkBlock pos meta block
        pure $ Just (Just meta, (pos, T.BlockDefinition block))
    -- Replace first laras, drop the rest.
    replaceLaras laras = go False
        where
        go seen = \case
            [] -> []
            (pos, T.ToplevelMeta (T.Laras _)) : tops
                | seen -> go seen tops
                | otherwise ->
                    (pos, T.ToplevelMeta (T.Laras laras)) : go True tops
            top : tops -> top : go seen tops

-- * integrate

type Event = (T.Time, T.Note T.Pitch T.Time)

-- | Check and resolve the blocks.  If a laras is given, convert all parts to
-- it.
forIntegrate :: Maybe T.Laras -> T.ParsedScore
    -> CheckM
        ( [(Meta, T.Block T.Pitch [[Event]])]
        , Maybe [(Maybe T.Section, [T.Gatra T.Pitch])]
        )
forIntegrate toLaras score = do
    checkConversions toLaras score
    checkBalungan score
    metaBlocks <- mapMaybeM toplevel (collectMetas score)
    mbBalungan <- extractBalunganM
        (convertBalungan toLaras (scoreBalungan score)) metaBlocks
    pure (metaBlocks, mbBalungan)
    where
    toplevel (_, Left _) = pure Nothing
    toplevel (pos, Right (Left err, _)) = do
        warn pos $ "skipping block with incomplete meta: " <> err
        pure Nothing
    toplevel (pos, Right (Right meta, block)) = do
        (meta, block) <- convertBlock toLaras meta <$> resolveBlock meta block
        block <- checkBlock pos meta block
        let blockTracks = resolveTokens meta block.blockTracks
        pure $ Just (meta, block { T.blockTracks })

-- | The laras to convert a score to by default.
firstLaras :: T.Score a -> Maybe T.Laras
firstLaras (T.Score tops) =
    Lists.head [laras | (_, T.ToplevelMeta (T.Laras laras)) <- tops]

-- | Warn about laras that can't be converted, see 'convertFrom'.
checkConversions :: Maybe T.Laras -> T.Score a -> CheckM ()
checkConversions Nothing _ = pure ()
checkConversions (Just to) (T.Score tops) = sequence_
    [ warn pos $ "no conversion from " <> T.larasEnum from <> " to "
        <> T.larasEnum to
    | (pos, T.ToplevelMeta (T.Laras from)) <- tops
    , Maybe.isNothing (Transform.convertLaras from to)
    ]

-- | Convert to the given laras, if possible, otherwise leave it alone, and
-- 'checkConversions' will have warned.  Return the resulting laras.
convertFrom :: Maybe T.Laras -> T.Laras -> (T.Laras, T.Pitch -> T.Pitch)
convertFrom Nothing from = (from, id)
convertFrom (Just to) from =
    maybe (from, id) (to,) (Transform.convertLaras from to)

convertBlock :: Maybe T.Laras -> Meta -> Block -> (Meta, Block)
convertBlock toLaras meta block =
    ( meta { mLaras }
    , block
        { T.blockGatra = transform <$> block.blockGatra
        , T.blockTracks = map (T.mapPitch transform) block.blockTracks
        }
    )
    where (mLaras, transform) = convertFrom toLaras meta.mLaras

-- | Resolve the block's pitches, and check them against the laras they're
-- written in.
resolveBlock :: Meta -> T.ParsedBlock -> CheckM Block
resolveBlock meta block = do
    blockTracks <- checkTracks meta.mInstrument (metaBias meta)
        =<< unwrapTracks (parsedTracks block)
    checkPitch meta.mInstrument meta.mLaras blockTracks
    let blockGatra = snd $ resolveGatraPitch noPrevPitch (T.blockGatra block)
    -- TODO balungan can indeed have notes outside the laras, as accidentals.
    -- But the score could also have a mistake.  Let's leave this off for now,
    -- and if there are future mistakes, think of a way to distiguish between
    -- mistakes and purposeful accidentals.
    -- checkGatraPitch meta.mLaras blockGatra
    pure $ block { T.blockGatra, T.blockTracks }
    where
    parsedTracks = maybe [] (\(T.Tracks tracks) -> tracks) . T.blockTracks

-- | Check the resolved block, after conversion to its final laras.
checkBlock :: T.Pos -> Meta -> Block -> CheckM Block
checkBlock pos meta block = do
    checkRange meta.mInstrument block.blockTracks
    block <- normalizeBlockName meta pos block
    checkLength meta pos block
    pure block

-- | A block should have as many bars as its gatra.  A buko is an exception,
-- it has an arbitrary length.
checkLength :: Meta -> T.Pos -> T.Block pitch [[T.Token pos note rest]]
    -> CheckM ()
checkLength meta pos block
    | block.blockNames == [bukoName] = pure ()
    | all (== expected) bars = pure ()
    | otherwise = warn pos $ Text.unwords
        [ "expected", showt expected, "bars for"
        , T.instrumentEnum meta.mInstrument, "in", T.iramaEnum meta.mIrama
        , "but got " <> showt bars
        ]
    where
    bars = map ((+1) . Lists.count isBarline) block.blockTracks
    isBarline (T.TBarline {}) = True
    isBarline _ = False
    expected = iramaBars meta.mIrama

checkTracks :: T.Instrument -> Bias -> [[T.ParsedToken]] -> CheckM [[Token]]
checkTracks instrument bias = \case
    [] -> pure []
    [track] -> inferHand instrument <$> checkTokens bias track
    [rights, lefts] -> do
        lefts <- checkTokens bias lefts
        rights <- checkTokens bias rights
        (lefts, rights) <- normalizeHands bias lefts rights
        checkHands lefts rights
        pure [rights, lefts]
    tracks -> do
        case filter (not . null) (drop 2 tracks ++ reverse (take 2 tracks)) of
            (t : _) : _ -> warn (T.tokenPos t) ">2 tracks"
            _ -> Logger.log $
                T.Error Nothing ">2 tracks but empty so no location"
        mapM (checkTokens bias) tracks

inferHand :: T.Instrument -> [Token] -> [[Token]]
inferHand instrument tokens = case instrument of
    T.Gambang -> inferGambangRh tokens
    _ -> [tokens]

-- create rh part up an octave from lh
-- If there is a / note, put it on the rh part and omit the next rh note.
inferGambangRh :: [Token] -> [[Token]]
inferGambangRh = toList . unzip . snd . List.mapAccumL infer False
    where
    toList (a, b) = [a, b]
    infer prevGontrol = \case
        T.TNote pos note ->
            ( note.noteZeroDuration
            , ( if prevGontrol
                then T.TRest pos (T.Rest True T.NoSpace)
                else T.TNote pos $ note
                    { T.notePitch = T.addOct 1 note.notePitch
                    }
              , T.TNote pos $ note { T.noteZeroDuration = False }
              )
            )
        t@(T.TBarline {}) -> (prevGontrol, (t, t))
        t -> (False, (t, t))

-- | Resolve tokens down to a middle level where durations are still implicit.
-- This is so I can format it as a high level score.  The final step is done by
-- 'resolveTokens' to lower level absolute durations.
checkTokens :: Bias -> [T.ParsedToken]
    -> CheckM [T.Token T.Pos (T.Note T.Pitch ()) T.Rest]
checkTokens bias = normalizeBarlines bias . resolvePitch

-- | Resolve notes down to absolute pitches and durations.
resolveTokens :: Meta -> [[T.Token pos (T.Note T.Pitch dur) T.Rest]]
    -> [[Event]]
resolveTokens meta =
    dampHands . map (adjust . resolveDurations inst (metaBias meta))
    where
    adjust = map (second addOct . stretchEvent stretch)
    addOct n = n { T.notePitch = T.addOct oct n.notePitch }
    -- 1 bar is normalized to 1t.  iramaBars is how many of them per gatra.
    -- Then *4 so 1 gatra is 4t.
    stretch = 4 * recip (fromIntegral (iramaBars meta.mIrama))
    oct = instrumentOctave inst
    -- 'checkTracks' puts the right hand first.
    dampHands = case inst of
        T.GenderBarung -> \case
            [rights, lefts] ->
                [ dampNeighbor below lefts rights
                , dampNeighbor above rights lefts
                ]
            tracks -> tracks
        _ -> id
    above p n = p <= n && n <= T.addPc meta.mLaras 1 p
    below p n = T.addPc meta.mLaras (-1) p <= n && n <= p
    inst = meta.mInstrument

{- | A note is damped when the next note in the other hand starts, if that
    note's pitch is in range.  For the left hand, the range is from the same
    pitch up to one step above, and for the right hand down to one step below.
    The step is by 'T.addPc', but the range includes pitches outside the
    pathet.
-}
dampNeighbor :: (T.Pitch -> T.Pitch -> Bool) -> [Event] -> [Event] -> [Event]
dampNeighbor inRange others = map damp
    where
    damp (start, note) = case dropWhile ((<= start) . fst) others of
        (ostart, onote) : _
            | ostart < start + T.noteDuration note
            , inRange (T.notePitch note) (T.notePitch onote) ->
                (start, note { T.noteDuration = ostart - start })
        _ -> (start, note)

stretchEvent :: T.Time -> Event -> Event
stretchEvent stretch (start, note) =
    ( stretch * start
    , note { T.noteDuration = stretch * T.noteDuration note }
    )

-- ** balungan

type Error = Text

-- | An error with the positions involved.
type ErrorPos = (Error, [T.Pos])

type Sections = [(Maybe T.Section, [T.Gatra T.Pitch])]

-- | 'extractBalungan' in CheckM.
extractBalunganM :: Sections -> [(Meta, T.Block T.Pitch tracks)]
    -> CheckM (Maybe Sections)
extractBalunganM balungan metaBlocks =
    case extractBalungan balungan metaBlocks of
        -- TODO mismatch between error types, T.Error could take multiple pos
        Left (msg, pos : poss) -> do
            warn pos msg
            mapM_ (\p -> warn p "") poss
            pure Nothing
        Left (msg, []) -> do
            Logger.log $ T.Error Nothing msg
            pure Nothing
        Right balungan -> pure $ Just balungan

{- | Check that the balungan agrees between each instrument, and the
    balungan, if there is one.  Return the balungan as written in the parts,
    which may play a section more than once, so it lines up with them.

    Use the explicit balungan if there is one, otherwise extract it from the
    longest instrumental part.

    Each instrument must have the same sections in the same order, with the
    same gatras, though it may stop early.  A section can be played in
    several irama, see 'sectionPasses', and each irama is written from the
    beginning of the section.  Since the parts play together, they must all go
    through the sections the same way as the longest one.  Bukos are skipped,
    since not every instrument has one.
-}
extractBalungan :: Sections -> [(Meta, T.Block T.Pitch tracks)]
    -> Either ErrorPos Sections
extractBalungan balungan metaBlocks = do
    (buko, balungan) <- pure $ span ((== Just bukoName) . fst) balungan
    let parts = filter (not . null) (map partSections byInst)
    balungan <- pure $ if
        | not (null balungan) -> balungan
        -- If it wasn't given, infer it from the most complete instrument.
        | otherwise -> fromMaybe [] $
            Lists.maximumOn (length . concatMap snd)
                (map (map (second longestGroup)) parts)
    mapM_ (compareSections balungan) parts
    parts <- pure $ map (map (\(section, groups) ->
            (section, sectionPasses (sectionLength balungan section) groups)))
        parts
    let longest = fromMaybe [] $
            Lists.maximumOn (length . concatMap (concat . snd)) parts
    mapM_ (compareParts longest) parts
    Right $ buko ++ expandedBalungan balungan longest
    where
    byInst = map snd $ Lists.keyedGroupStable (mInstrument . fst) metaBlocks
    -- Each section, with a group of gatras for each irama.
    partSections = map (second (map snd . Lists.groupAdjacentFst))
        . Lists.groupAdjacentFst . map extract
        . dropWhile ((bukoName `elem`) . (.blockNames) . snd)
    extract (meta, block) = (meta.mSection, (meta.mIrama, block.blockGatra))
    longestGroup = fromMaybe [] . Lists.maximumOn length
    -- Each pass through a section, and padded out if the instrument ends
    -- early.
    expandedBalungan balungan part = case Lists.unsnoc (sectionGroups part) of
        Nothing -> balungan
        Just (groups, (section, gatras)) -> concat
            [ groups
            , [(section, gatras ++ drop (length gatras) rest)]
            , drop (length part) balungan
            ]
            where rest = maybe [] (snd . fst) $ Lists.last (zip balungan part)

{- | Each pass through a section of the given length, given the groups of a
    section for each irama, each written from the beginning of the section.

    When the irama changes, the section continues where it was in the new
    irama.  That skips the beginning of the new irama, so once the section is
    done, it's played again from the beginning.  If the previous irama
    already covered the whole of the new one, there's nothing to continue, so
    the new one starts from the beginning.
-}
sectionPasses :: Int -> [[a]] -> [[a]]
sectionPasses len = go []
    where
    go pass = \case
        [] -> [pass | not (null pass)]
        group : rest
            | null pass -> go group rest
            | length pass >= length group -> pass : go group rest
            | length continued == len -> continued : go group rest
            | otherwise -> go continued rest
            where continued = pass ++ drop (length pass) group

sectionLength :: Sections -> Maybe T.Section -> Int
sectionLength balungan section =
    maximum $ 0 : [length gatras | (s, gatras) <- balungan, s == section]

-- | Put an instrument's blocks in the order they're played, see
-- 'sectionPasses'.
playOrder :: Sections -> [(Meta, T.Block pitch tracks)]
    -> [(Meta, T.Block pitch tracks)]
playOrder balungan blocks =
    bukos ++ concatMap play (Lists.keyedGroupAdjacent (mSection . fst) rest)
    where
    (bukos, rest) = span ((bukoName `elem`) . (.blockNames) . snd) blocks
    play (section, blocks) = concat $
        sectionPasses (sectionLength balungan section)
            (Lists.groupAdjacent (mIrama . fst) blocks)

-- | Flatten a part's sections, each with its groups or passes.
sectionGroups :: [(Maybe T.Section, [[T.Gatra T.Pitch]])] -> Sections
sectionGroups part =
    [(section, group) | (section, groups) <- part, group <- groups]

-- | There should be only one balungan.  'scoreBalungan' ignores the rest.
checkBalungan :: T.Score a -> CheckM ()
checkBalungan (T.Score tops) = sequence_
    [ warn pos "only one balungan allowed, this one is ignored"
    | (pos, T.ToplevelBalungan {}) <- drop 1 (filter (isBalungan . snd) tops)
    ]
    where
    isBalungan (T.ToplevelBalungan {}) = True
    isBalungan _ = False

scoreBalungan :: T.Score block -> (Maybe T.Laras, Sections)
scoreBalungan (T.Score toplevels) = go Nothing toplevels
    where
    go laras = \case
        [] -> (laras, [])
        (_, T.ToplevelMeta (T.Laras laras)) : tops -> go (Just laras) tops
        (_, T.ToplevelBalungan (T.Balungan sections)) : _ ->
            (laras, map resolveSection sections)
            where
            -- Octaves carry across gatras, as in a track, but each section
            -- starts fresh.
            resolveSection (section, gatras) =
                ( Just section
                , snd $ List.mapAccumL resolveGatraPitch noPrevPitch gatras
                )
        _ : tops -> go laras tops

-- | Convert 'scoreBalungan', like 'convertBlock'.
convertBalungan :: Maybe T.Laras -> (Maybe T.Laras, Sections) -> Sections
convertBalungan toLaras (laras, sections) =
    map (second (map (fmap transform))) sections
    where transform = maybe id (snd . convertFrom toLaras) laras

-- | Sections and gatras must be the same as the balungan, but it may stop
-- early.  Each group in a section is in a different irama, and starts the
-- section over.  All but the last group may also stop early.
compareSections :: Sections -> [(Maybe T.Section, [[T.Gatra T.Pitch]])]
    -> Either ErrorPos ()
compareSections balungan part =
    mapM_ check $ zip (Lists.zipPadded balungan part) [1 :: Int ..]
    where
    lastSection = length part -- final section can be incomplete
    check = \case
        (Lists.Both (s1, gs1) (s2, groups), n)
            | s1 /= s2 -> Left
                ( showSection s2 <> " should be " <> showSection s1
                , firstPos (concat groups) ++ firstPos gs1
                )
            | otherwise -> sequence_
                [ mapM_ (checkGatra canStop s1) (Lists.zipPadded gs1 gs2)
                | (gs2, isLast) <- zip groups (map (== length groups) [1..])
                , let canStop = n == lastSection || not isLast
                ]
        -- The part stopped early.
        (Lists.First _, _) -> Right ()
        (Lists.Second (s, groups), _) ->
            Left ("extra section " <> showSection s, firstPos (concat groups))
    checkGatra canStop section = \case
        Lists.Both g1 g2
            | T.gatraNotes g1 /= T.gatraNotes g2 -> Left
                ( "inconsistent gatra in " <> showSection section
                    <> ": " <> pretty g1 <> " vs " <> pretty g2
                , [posOf g1, posOf g2]
                )
            | otherwise -> Right ()
        Lists.First g
            | canStop -> Right ()
            | otherwise -> Left
                ( showSection section <> " is missing gatra " <> pretty g
                , [posOf g]
                )
        Lists.Second g -> Left
            ( showSection section <> " has extra gatra " <> pretty g
            , [posOf g]
            )

-- | Parts play together, so they have to go through the sections the same
-- way, though they may stop early.
compareParts :: [(Maybe T.Section, [[T.Gatra T.Pitch]])]
    -> [(Maybe T.Section, [[T.Gatra T.Pitch]])] -> Either ErrorPos ()
compareParts longest part =
    case filter differs (zip3 isLast passes (sectionGroups longest)) of
        (_, (s1, gs1), (s2, gs2)) : _ -> Left
            ( "doesn't line up with other parts: " <> describe s1 gs1
                <> " vs " <> describe s2 gs2
            , firstPos gs1 ++ firstPos gs2
            )
        [] -> Right ()
    where
    passes = sectionGroups part
    isLast = map (== length passes) [1..]
    differs (lastPass, (s1, gs1), (s2, gs2))
        | lastPass = s1 /= s2 || length gs1 > length gs2
        | otherwise = s1 /= s2 || length gs1 /= length gs2
    describe section gatras =
        showSection section <> " with " <> showt (length gatras) <> " gatras"

firstPos :: [T.Gatra pitch] -> [T.Pos]
firstPos = take 1 . map posOf

showSection :: Maybe T.Section -> Text
showSection = fromMaybe "(no section)"

posOf :: T.Gatra pitch -> T.Pos
posOf (T.Gatra p _ _ _ _) = p

-- ** util

-- | How many bars are conventionally written for 1 gatra in the given irama.
iramaBars :: T.Irama -> Int
iramaBars = \case
    T.Lancar -> 1
    T.Tanggung -> 2
    T.Dadi -> 4
    T.Wiled -> 4
    T.Rangkep -> 8

-- | Laku is how many notes per balungan.
-- A gatra with 4 notes thus has 4*laku notes.
iramaLaku :: T.Irama -> Int
iramaLaku = \case
    T.Lancar -> 1
    T.Tanggung -> 2
    T.Dadi -> 4
    T.Wiled -> 8
    T.Rangkep -> 16

-- | Some instruments move at double speed.
instrumentMultiplier :: T.Instrument -> Int
instrumentMultiplier = \case
    T.Gambang -> 2
    T.GenderBarung -> 1
    T.GenderPanerus -> 2
    T.Siter -> 2

-- | Absolute octave of the center where T.Octave = 0.
instrumentOctave :: T.Instrument -> T.Octave
instrumentOctave = \case
    T.Gambang -> 3 -- ?
    T.GenderBarung -> 3
    T.GenderPanerus -> 4
    T.Siter -> 4

-- * Meta

data Meta = Meta
    { mLaras :: T.Laras
    , mIrama :: T.Irama
    , mInstrument :: T.Instrument
    , mSection :: Maybe T.Section
    } deriving (Show, Eq)

instance Pretty Meta where
    pretty (Meta laras irama instrument section) =
        "Meta:" <> Text.intercalate ","
            [showt laras, showt irama, showt instrument, fromMaybe "" section]

collectMetas :: T.Score a -> [(T.Pos, Either T.Meta (Either Text Meta, a))]
collectMetas (T.Score tops) = go [] tops
    where
    go metas = \case
        [] -> []
        (pos, T.ToplevelMeta meta) : toplevels ->
            (pos, Left meta) : go (meta : metas) toplevels
        (_, T.ToplevelBalungan {}) : toplevels -> go metas toplevels
        (pos, T.BlockDefinition block) : toplevels ->
            (pos, Right (makeMeta metas, block)) : go metas toplevels

makeMeta :: [T.Meta] -> Either Text Meta
makeMeta metas = do
    mLaras <- justErr "no laras" $ Lists.head [a | T.Laras a <- metas]
    mIrama <- justErr "no irama" $ Lists.head [a | T.Irama a <- metas]
    mInstrument <- justErr "no instrument" $
        Lists.head [a | T.Instrument a <- metas]
    let mSection = Lists.head [a | T.Section a <- metas]
    pure $ Meta { mLaras, mIrama, mInstrument, mSection }

-- *

-- | We only have max 2 hands, so >2 tracks are the hands wrapped onto more
-- lines.  Unwrap them into a single line per hand.  The barlines of each
-- line have to line up across the hands.
unwrapTracks :: [T.Track T.ParsedToken] -> CheckM [[T.ParsedToken]]
unwrapTracks tracks
    | length tracks > 2 && even (length tracks) = do
        let lines = Lists.chunked 2 tracks
        mapM_ checkBarlines lines
        -- Add a barline to unwrapped sections, because I don't end tracks
        -- with a final barline.
        pure $ map (List.intercalate [T.TBarline T.fakePos] . map T.trackTokens)
            (List.transpose lines)
    | otherwise = do
        checkBarlines tracks
        pure $ map T.trackTokens tracks

checkBarlines :: [T.Track T.ParsedToken] -> CheckM ()
checkBarlines [] = pure ()
checkBarlines (track0 : tracks) = mapM_ check tracks
    where
    check track = whenJust (misaligned track) $ \pos ->
        warn pos "barlines don't line up"
    -- Position of the first barline that doesn't line up with track0's, or
    -- track0's barline that has no match.
    misaligned track = Lists.head
        [ pos
        | pair <- Lists.zipPadded (barlines track0) (barlines track)
        , pos <- case pair of
            Lists.Both (col0, _) (col, pos) -> [pos | col /= col0]
            Lists.First (_, pos) -> [pos]
            Lists.Second (_, pos) -> [pos]
        ]
    -- Columns relative to the track's >.
    barlines track =
        [ (pos - start, T.Pos pos)
        | T.TBarline (T.Pos pos) <- T.trackTokens track
        ]
        where T.Pos start = T.trackPos track

-- * normalize names

-- | Un-abbreviate standard cengkok names.
normalizeBlockName :: Meta -> T.Pos
    -> T.Block pitch [[T.Token pos (T.Note T.Pitch dur) rest]]
    -> CheckM (T.Block pitch [[T.Token pos (T.Note T.Pitch dur) rest]])
normalizeBlockName meta pos block = do
    (blockNames, blockChord) <- checkChord =<< case block.blockNames of
        [] -> pure []
        name : names -> case normalizeName name of
            Just name -> pure $ name : names
            Nothing -> do
                warn pos $ "unknown name: " <> name
                pure $ name : names
    pure $ block { T.blockNames, T.blockFinal, T.blockChord }
    where
    shouldInfer = block.blockNames /= [bukoName]
    (mbInferred, blockFinal)
        | shouldInfer = inferChord meta.mLaras block.blockTracks
        | otherwise = (Nothing, Nothing)
    -- TODO I just look in names for chord, not for seleh, but seleh might
    -- go there too?
    checkChord names
        | not shouldInfer || null chords = pure (names, mbInferred)
        | [chord] <- chords = do
            -- If a chord is given, it should match what was inferred.
            when (not (null block.blockTracks) && Just chord /= mbInferred) $
                warn pos $ "explicit " <> showt chord <> ", but inferred "
                    <> maybe "none" showt mbInferred
            pure (rest, Just chord)
        | otherwise = do
            warn pos $ "multiple chords: " <> Text.unwords (map showt chords)
            pure (rest, mbInferred)
        where
        (chords, rest) = Lists.partitionOn (`Map.lookup` chordNames) names

-- TODO maybe a bit wrong for panerus and siter, which might end like:
-- .53
-- 12.
-- which sounds like 3.  But they do also nominally have chords, but maybe it's
-- simply ending on the kempyung note of the seleh?  It should be whatever I
-- want to search on.
inferChord :: T.Laras -> [[T.Token pos (T.Note T.Pitch dur) rest]]
    -> (Maybe T.Chord, Maybe T.Pitch)
inferChord laras tracks = case map finalPitch tracks of
    [Just high, Just low] -> (chord low high, Just low)
    _ -> (Nothing, Nothing)
    where
    chord low high
        | high.pitchPc == low.pitchPc
            && high.pitchOctave == low.pitchOctave + 1 = Just T.Gembyang
        | T.addPc laras 3 low == high = Just T.Kempyung
        | otherwise = Nothing

finalPitch :: [T.Token pos (T.Note pitch dur) rest] -> Maybe pitch
finalPitch =
    msum . map pitchOf . take 3 . filter (not . isBarline) . reverse
    -- Only consider a few final notes, sometimes a final chord is offset,
    -- but not by much.
    where
    isBarline (T.TBarline {}) = True
    isBarline _ = False
    pitchOf (T.TNote _ note) = Just $ T.notePitch note
    pitchOf _ = Nothing

normalizeName :: T.Name -> Maybe T.Name
normalizeName = check . get fromAbbr . get alternateNames
    where
    check name = if isValidName name then Just name else Nothing
    fromAbbr = Map.fromList
        [(abbr, name) | (name, Just abbr) <- Map.toList standardNames]
    get m k = Map.findWithDefault k k m

-- | Names like gantung-3 are also valid.
isValidName :: Text -> Bool
isValidName name =
    Map.member name standardNames
        || Set.member name specialNames
        || Text.all Char.isDigit post && Set.member (Text.dropEnd 1 pre) names
    where
    names = Map.keysSet standardNames <> specialNames
    (pre, post) = Text.breakOnEnd "-" name

chordNames :: Map T.Name T.Chord
chordNames = Map.fromList
    [ ("kempyung", T.Kempyung), ("kp", T.Kempyung)
    , ("gembyang", T.Gembyang), ("gb", T.Gembyang)
    ]

-- Normalize alternate spellings.
alternateNames :: Map T.Name T.Name
alternateNames = Map.fromList
    [ ("buka", "buko")
    , ("jarit-kawung", "jarik-kawung")
    , ("nduduk", "duduk")
    , ("nggantung", "gantung")
    , ("putut", "puthut")
    ]

standardNames :: Map T.Name (Maybe T.Name)
standardNames = Map.fromList $ map (second Just)
    [ ("ayu-kuning", "ak")

    , ("debyang-debyung", "dd")
    , ("dualolo", "dll")
    -- , ("gelut", "g")
    , ("jarik-kawung", "jk")
    , ("kacaryan", "kc")
    , ("kutuk-kuning", "kk")
    -- For gender barung I can infer kempyung, but not other instruments.
    , ("kutuk-kuning-kempyung", "kkp")
    -- , ("puthut", "p") -- 2 gatra pattern puthut gelut
    , ("puthut-semedi", "ps")
    , ("tumurun", "tm")
    ] ++ map (, Nothing)
    [ "buko"
    , "gantung" -- general gantung with pitch
    , "seleh" -- generic seleh pitch
    , "mati" -- cengkok mati, can't be reused outside context

    , "duduk"
    , "ela-elo"
    , "rambatan"
    , "puthut", "gelut" -- 2 gatra pattern

    -- The Balungan article on gender panerus thinks these are 2 gatra
    -- patterns.
    , "ayu", "kuning"
    , "debyang", "debyung"
    , "duduk-a", "duduk-b"
    , "kacaryan-a", "kacaryan-b"
    , "rujak", "rujakan"
    -- TODO is this a 2 gatra or a 1 gatra?
    -- I think it's a 2, just written different ways
    , "ora", "butuh"
    , "ora-butuh"
    , "ora-butuh-a", "ora-butuh-b"
    ]

-- | Let these remain undefined.
-- TODO mbalung could copy from balungan, missing could omit the event.
specialNames :: Set T.Name
specialNames = Set.fromList ["mbalung", "missing"]

bukoName :: T.Name
bukoName = "buko"

-- * resolvePitch

resolvePitch
    :: [T.Token pos (T.Note T.ParsedPitch dur) rest]
    -> [T.Token pos (T.Note T.Pitch dur) rest]
resolvePitch = snd . List.mapAccumL resolve (0, Nothing)
    where
    resolve prev = \case
        T.TBarline pos -> (prev, T.TBarline pos)
        T.TRest pos rest -> (prev, T.TRest pos rest)
        T.TNote pos note ->
            ( (oct, Just pc)
            , T.TNote pos $ note { T.notePitch = pitch }
            )
            where
            pitch@(T.Pitch oct pc) = inferOctave prev (T.notePitch note)

-- | The previous pitch, for 'inferOctave'.
type PrevPitch = (T.Octave, Maybe T.PitchClass)

noPrevPitch :: PrevPitch
noPrevPitch = (0, Nothing)

-- | Infer octaves starting from the previous pitch, and return the last one,
-- so a following gatra can continue from it.
resolveGatraPitch :: PrevPitch -> T.Gatra T.ParsedPitch
    -> (PrevPitch, T.Gatra T.Pitch)
resolveGatraPitch = List.mapAccumL resolve
    where
    resolve prev p = ((oct, Just pc), pitch)
        where pitch@(T.Pitch oct pc) = inferOctave prev p

-- Initial prevOct is based on the instrument.
-- Similar to Check.inferOctave, but uses simpler 'Pitch' instead of
-- 'Perform.Pitch.Pitch'.
inferOctave :: (T.Octave, Maybe T.PitchClass) -> T.ParsedPitch -> T.Pitch
inferOctave (prevOct, Nothing) (T.ParsedPitch relOct pc) =
    T.Pitch (prevOct + relOct) pc
inferOctave (prevOct, Just prevPc) (T.ParsedPitch relOct pc) =
    case compare relOct 0 of
        -- If distances are equal, favor downward motion.  But since PitchClass
        -- has an odd number, this never happens.  If I omit P4, it could
        -- though, but then I should also omit P1 or P7.
        EQ
            | prevPc == pc -> T.Pitch prevOct pc
            | otherwise -> Lists.minOn (abs . T.pitchDiff prev) above below
        GT -> T.addOct (relOct-1) above
        LT -> T.addOct (relOct+1) below
    where
    prev = T.Pitch prevOct prevPc
    -- If I'm moving up, then I don't need to increment the octave to be above.
    above = T.Pitch (if pc > prevPc then prevOct else prevOct+1) pc
    below = T.Pitch (if pc < prevPc then prevOct else prevOct-1) pc

-- * resolveDurations

{- | Put absolute T.Time on starts and durations.  Normalized such that
    one bar is 1.

    The result is always end biased: a beat is at the end of its span, so
    there's nothing at 0, and the last beat of the bar is at its end.  Bias
    only affects which slots are on the beat.  For BiasEnd it's the last slot
    of the beat, so each note is at the end of its slot.  For BiasStart it's
    the first slot, so each note is a whole beat after the start of its slot,
    and a final note on an off-beat goes past the end of the bar.

    Like 'Derive.JScore.Format.formatTokens', bars with 8 or more slots have
    2 slots per beat, otherwise every slot is a beat.

    A note lasts until the next note or non-sustaining rest, or through the
    final sustaining rests.  Otherwise, the final note has 0 duration.
-}
resolveDurations :: Eq pitch => T.Instrument -> Bias
    -> [T.Token pos (T.Note pitch dur) T.Rest]
    -> [(T.Time, T.Note pitch T.Time)]
resolveDurations instrument bias =
    mapMaybe setDuration . Lists.zipNexts . concat . snd
        . List.mapAccumL resolveBar 0 . Lists.split isBarline
    where
    resolveBar start bar = (if null slots then start else start + 1, onsets)
        where
        onsets = zipWith
            (\i slot -> (start + fromIntegral i * dur + shift, slot))
            [0 :: Int ..] slots
        slots = mapMaybe slotOf bar
        dur = T.Time (1 / fromIntegral (length slots))
        shift = case bias of
            BiasStart | length slots >= 8 -> 2 * dur
            _ -> dur
    slotOf = \case
        T.TBarline {} -> Nothing
        T.TRest _ rest -> Just (Left rest)
        T.TNote _ note -> Just (Right note)
    isBarline (T.TBarline {}) = True
    isBarline _ = False
    setDuration ((_, Left _), _) = Nothing
    setDuration ((start, Right note), nexts) =
        Just (start, note { T.noteDuration = end - start })
        where
        end = case List.find (stops repeated) nexts of
            Just (t, _) -> t
            -- No note stops, either the end of the block, or 0 dur.
            -- But if BiasStart, and there is only one rest remaining,
            -- that's the "hangover" that logically doesn't exist.
            Nothing -> maybe start fst $ case nexts of
                [(_, Left rest)] | rest.restSustain && bias == BiasStart ->
                    Nothing
                _ -> Lists.last nexts
        repeated = instrument == T.GenderBarung
            && Lists.head [T.notePitch n | (_, Right n) <- nexts]
                == Just (T.notePitch note)
    -- True if this note stops the current one.
    stops _ (_, Right _) = True
    stops repeated (_, Left rest) = repeated || not rest.restSustain

-- | Verify bar durations, infer rests if necessary.  After this, all bars
-- should be a power of 2.
normalizeBarlines :: Bias -> [T.Token T.Pos (T.Note pitch T.HasSpace) T.Rest]
    -> CheckM [T.Token T.Pos (T.Note pitch ()) T.Rest]
normalizeBarlines bias = mapBars $ \case
    [] -> pure []
    bar@(t : _)
        | powerOf2 (length bar) -> pure $ map strip bar
        | powerOf2 (length inferred) -> pure $ map strip inferred
        | otherwise -> do
            warn (T.tokenPos t) $
                "bar not a power of 2: " <> showt (length bar)
                <> ", with inferred rests: " <> showt (length inferred)
            pure $ map strip bar
        where
        inferred = inferRests bias bar
        strip = T.mapNote (\n -> n { T.noteDuration = () })

-- | Transform a bar of tokens as a group.  The T.Tokens given to the function
-- will not contain T.TBarline.  I could put it in the type, but it seems too
-- much bother.
mapBars :: Monad m => ([T.Token pos n1 r1] -> m [T.Token pos n2 r2])
    -> [T.Token pos n1 r1] -> m [T.Token pos n2 r2]
mapBars f tokens = concat . add <$> mapM f (pre : map snd posts)
    where
    add [] = []
    add (t:ts) = t : zipWith (:) bars ts
    bars = map (T.TBarline . fst) posts
    (pre, posts) = Lists.splitWith isBarline tokens
    isBarline (T.TBarline pos) = Just pos
    isBarline _ = Nothing

powerOf2 :: Int -> Bool
powerOf2 n = snd (properFraction (logBase 2 (fromIntegral n))) == 0

-- | If there aren't enough notes in the bar, infer a rest for each odd
-- group of notes separated by space, where the bar's edges count as space.
-- The space is an off-beat rest, so it goes on the side of the group that
-- has the off-beats: after it for BiasStart, before it for BiasEnd.  E.g.
-- @.6.56 1@ is @.6.56.1.@, and @ .21612.@ is @..21612.@.  This is the
-- inverse of 'Derive.JScore.Format.formatTokens', which writes off-beat
-- rests as spaces.
inferRests :: Bias -> [T.Token T.Pos (T.Note pitch T.HasSpace) T.Rest]
    -> [T.Token T.Pos (T.Note pitch T.HasSpace) T.Rest]
inferRests bias = concatMap infer . Lists.splitAfter hasSpace
    where
    infer tokens
        | even (length tokens) = tokens
        | otherwise = case bias of
            BiasStart -> tokens ++ [extraRest]
            BiasEnd -> extraRest : tokens
    extraRest = T.TRest T.fakePos $ T.Rest True T.HasSpace
    hasSpace = \case
        T.TBarline {} -> True
        T.TNote _ note -> T.noteDuration note == T.HasSpace
        T.TRest _ rest -> T.restSpace rest == T.HasSpace

-- | Make the left and right hands line up slot for slot.  Each hand
-- divides a bar evenly, so a hand may be written at a lower resolution, e.g.
-- @1235@ against @.5.3.2.1@.  This pads the sparser hand with sustaining
-- rests so both have the same number of slots per bar, which lets the format
-- output align and lets 'checkHands' compare simultaneous notes.  Padding
-- goes after each note for BiasStart, and before it for BiasEnd, so notes
-- stay on their beats.
--
-- Bars are split on barlines and paired with zipPadded, and an unpaired bar
-- is a warning.
normalizeHands :: Bias
    -> [T.Token T.Pos note T.Rest] -> [T.Token T.Pos note T.Rest]
    -> CheckM ([T.Token T.Pos note T.Rest], [T.Token T.Pos note T.Rest])
normalizeHands bias lefts rights =
    fmap (bimap joinBars joinBars . unzip) $ mapM normalize $
    Lists.zipPadded (splitBars lefts) (splitBars rights)
    where
    normalize = \case
        Lists.First (pos, lefts) -> do
            warn pos "left hand with no right hand"
            pure ((pos, lefts), (pos, []))
        Lists.Second (pos, rights) -> do
            warn pos "right hand with no left hand"
            pure ((pos, []), (pos, rights))
        Lists.Both (pos0, lefts) (pos1, rights) ->
            case (log2 (length lefts), log2 (length rights)) of
                (Nothing, _) -> do
                    warn pos0 "not power of 2"
                    pure ((pos0, lefts), (pos1, rights))
                (_, Nothing) -> do
                    warn pos1 "not power of 2"
                    pure ((pos0, lefts), (pos1, rights))
                (Just d1, Just d2)
                    | delta >= 0 ->
                        pure ((pos0, lefts), (pos1, expand pos1 delta rights))
                    | otherwise ->
                        pure ((pos0, expand pos0 delta lefts), (pos1, rights))
                    where delta = d1 - d2
    expand pos delta = case bias of
        BiasEnd -> concatMap (\n -> rests ++ [n])
        BiasStart -> concatMap (: rests)
        where
        -- A 2^delta ratio needs 2^delta - 1 rests per note.
        rests = replicate (2 ^ abs delta - 1) (rest pos)
    rest pos = T.TRest pos (T.Rest True T.NoSpace)

log2 :: Int -> Maybe Int
log2 n
    | frac == 0 = Just i
    | otherwise = Nothing
    where (i, frac) = properFraction $ logBase 2 (fromIntegral n)

splitBars :: [T.Token pos note rest] -> [(pos, [T.Token pos note rest])]
splitBars [] = []
splitBars tokens@(t0 : _) = (T.tokenPos t0, group0) : groups
    where
    (group0, groups) = Lists.splitWith isBarline tokens
    isBarline (T.TBarline pos) = Just pos
    isBarline _ = Nothing

joinBars :: [(pos, [T.Token pos note rest])] -> [T.Token pos note rest]
joinBars [] = []
joinBars ((_, g0) : gs) = concat $ g0 : map join gs
    where join (pos, tokens) = T.TBarline pos : tokens

-- * check pitches

instrumentRange :: T.Instrument -> (T.Pitch, T.Pitch)
instrumentRange = \case
    T.Gambang -> (T.Pitch (-2) T.P6 , T.Pitch 2 T.P5)
    T.GenderBarung -> (T.Pitch (-2) T.P6, T.Pitch 1 T.P3)
    T.GenderPanerus -> (T.Pitch (-2) T.P6, T.Pitch 1 T.P3)
    T.Siter -> (T.Pitch (-2) T.P2, T.Pitch 1 T.P3)

has1 :: T.Laras -> Bool
has1 = (/= T.PelogBarang)

has4 :: T.Instrument -> Bool
has4 = \case
    _ -> False -- if I have slenthem or saron or something I'll have True

has7 :: T.Laras -> Bool
has7 = (== T.PelogBarang)

checkRange :: T.Instrument -> [[T.Token T.Pos (T.Note T.Pitch dur) rest]]
    -> CheckM ()
checkRange inst = mapM_ (mapM_ check)
    where
    check = \case
        T.TNote pos note ->
            unless (low <= p && p <= high) $
                warn pos $ "out of range for " <> showt inst
                    <> ": " <> pretty p
            where p = T.notePitch note
        _ -> pure ()
    (low, high) = instrumentRange inst

checkPitch :: T.Instrument -> T.Laras
    -> [[T.Token T.Pos (T.Note T.Pitch dur) rest]] -> CheckM ()
checkPitch inst laras = mapM_ (mapM_ check)
    where
    check = \case
        T.TNote pos note -> do
            when (not (has4 inst) && pc == T.P4) $
                warn pos $ pretty inst <> " doesn't have 4"
            whenJust (larasError laras pc) (warn pos)
            where pc = T.pitchPc $ T.notePitch note
        _ -> pure ()

checkGatraPitch :: T.Laras -> T.Gatra T.Pitch -> CheckM ()
checkGatraPitch laras gatra@(T.Gatra pos _ _ _ _) =
    mapM_ (warn pos) $ Lists.unique $ mapMaybe (larasError laras)
        [pc | T.BNote (Just (T.Pitch _ pc)) _ <- T.gatraNotes gatra]

larasError :: T.Laras -> T.PitchClass -> Maybe Text
larasError laras pc
    | not (has1 laras) && pc == T.P1 = Just $ pretty laras <> " doesn't have 1"
    | not (has7 laras) && pc == T.P7 = Just $ pretty laras <> " doesn't have 7"
    | otherwise = Nothing

checkHands :: [Token] -> [Token] -> CheckM ()
checkHands lefts rights = mapM_ check $ Lists.zipPadded lefts rights
    where
    check = \case
        Lists.Both (T.TNote pos left) (T.TNote _ right)
            | pl >= pr ->
                warn pos $ "left hand >= right: " <> pretty pl <> " >= "
                    <> pretty pr
            | otherwise -> pure ()
            where
            pl = T.notePitch left
            pr = T.notePitch right
        _ -> pure ()
