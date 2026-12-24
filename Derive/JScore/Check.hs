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
    , firstLaras
    , standardNames
    , specialNames
    , bukoName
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
-- durations.
--
-- The 'T.ToplevelMeta's are kept, since 'Derive.JScore.Format' and
-- 'Derive.JScore.Db' use them.  If converted to a laras, only the first laras
-- meta is kept, since they are all the same.
forFormat :: Maybe T.Laras -> T.ParsedScore
    -> CheckM (Maybe (T.Balungan T.Pitch), T.Score Block)
forFormat toLaras score = do
    checkConversions toLaras score
    metaBlocks <- mapMaybeM toplevel (collectMetas score)
    -- The balungan is formatted separately, see 'scoreBalungan', so this is
    -- just for the checks.
    mbBalungan  <- getBalunganM toLaras
        [(meta, b) | (Just meta, (_, T.BlockDefinition b)) <- metaBlocks]
        score
    pure
        ( mbBalungan
        , T.Score $ maybe id replaceLaras toLaras $
            Lists.sortOn (\(T.Pos p, _) -> p) $ map snd metaBlocks
        )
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
        , Maybe (T.Balungan T.Pitch)
        )
forIntegrate toLaras score = do
    checkConversions toLaras score
    metaBlocks <- mapMaybeM toplevel (collectMetas score)
    mbBalungan <- getBalunganM toLaras metaBlocks score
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

getBalunganM :: Maybe T.Laras -> [(Meta, T.Block T.Pitch tracks)]
    -> T.Score a -> CheckM (Maybe (T.Balungan T.Pitch))
getBalunganM toLaras metaBlocks score = do
    (mbBalungan, mbBalunganLaras) <- getBalungan score
    mbBalungan <- pure $ resolveBalungan <$> mbBalungan
    mbBalungan <- pure $ case (mbBalunganLaras, toLaras) of
        (Just fromLaras, Just toLaras) ->
            convert fromLaras toLaras <$> mbBalungan
        _ -> mbBalungan
    whenJust mbBalungan $ \balungan ->
        mapM_ convertErrs $ checkBalungans balungan metaBlocks
    pure mbBalungan
    where
    convert fromLaras toLaras =
        maybe id fmap (Transform.convertLaras fromLaras toLaras)
    -- TODO mismatch between error types, T.Error could take multiple pos
    convertErrs (msg, pos : poss) = do
        warn pos msg
        mapM_ (\p -> warn p "") poss
    convertErrs (msg, []) = Logger.log $ T.Error Nothing msg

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
    blockTracks <- checkTracks meta =<< unwrapTracks (parsedTracks block)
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

checkTracks :: Meta -> [[T.ParsedToken]] -> CheckM [[Token]]
checkTracks meta = \case
    [] -> pure []
    [track] -> inferHand meta <$> checkTokens bias track
    [rights, lefts] -> do
        lefts <- checkTokens bias lefts
        rights <- checkTokens bias rights
        checkHands lefts rights
        pure [rights, lefts]
    tracks -> do
        case filter (not . null) (drop 2 tracks ++ reverse (take 2 tracks)) of
            (t : _) : _ -> warn (T.tokenPos t) ">2 tracks"
            _ -> Logger.log $
                T.Error Nothing ">2 tracks but empty so no location"
        mapM (checkTokens bias) tracks
    where bias = metaBias meta

inferHand :: Meta -> [Token] -> [[Token]]
inferHand meta tokens = case meta.mInstrument of
    T.Gambang -> inferGambangRh meta.mLaras tokens
    _ -> [tokens]

-- create rh part up an octave from lh
-- If there is a / note, put it on the rh part and omit the next rh note.
-- If there is a * note, then RH is +2 pc higher.
inferGambangRh :: T.Laras -> [Token] -> [[Token]]
inferGambangRh laras = toList . unzip . snd . List.mapAccumL infer False
    where
    toList (a, b) = [a, b]
    infer prevGontrol = \case
        T.TNote pos note ->
            ( note.noteSlash
            , ( if prevGontrol
                then T.TRest pos (T.Rest True T.NoSpace)
                else T.TNote pos $ note { T.notePitch = rhPitch note }
              , T.TNote pos $ note { T.noteSlash = False }
              )
            )
        t@(T.TBarline {}) -> (prevGontrol, (t, t))
        t -> (False, (t, t))
    rhPitch note = (if note.noteCarat then T.addPc laras 2 else id) $
        T.addOct 1 note.notePitch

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
type Gatra = T.Gatra T.Pitch

-- | Check all parts against balungan.
checkBalungans :: T.Balungan T.Pitch -> [(Meta, T.Block T.Pitch tracks)]
    -> [ErrorPos]
checkBalungans (T.Balungan balungan) metaBlocks =
    -- Buko is allowed to differ, parts shouldn't have buko balungan anyway.
    checkBalunganSections $ filter ((/= bukoName) . fst) $
        balungan ++ concatMap snd extracted
    where
    extracted = extractBalungan $
        filter (Maybe.isNothing . (.blockTransition) . snd) metaBlocks
        -- Transition replace part of the balungan, so skip them.

checkBalunganSections :: [(T.Section, [Gatra])] -> [ErrorPos]
checkBalunganSections = concatMap checkSection . Lists.groupFst
    where
    checkSection (section, gatras) =
        concatMap (check (section <> ": ")) $ Lists.rotate2 gatras
    check section (Nothing : gs) =
        [(section <> "extra gatras", map posOf (Maybe.catMaybes gs))]
    check section (Just g0 : gs) = map mkError unequal
        where
        unequal = filter ((/= T.gatraNotes g0) . T.gatraNotes) $
            Maybe.catMaybes gs
        mkError g1 =
            ( section <> pretty g0 <> " /= " <> pretty g1
            , [posOf g0, posOf g1]
            )
    check _ [] = []

-- | Get the balungan parts implied by written blocks.
extractBalungan :: [(Meta, T.Block T.Pitch tracks)]
    -> [((T.Instrument, T.Irama), [(T.Section, [Gatra])])]
extractBalungan = map (fmap Lists.groupFst) . Lists.groupFst . map extract
    where
    extract (meta, block) =
        ( (meta.mInstrument, meta.mIrama)
        , (section, block.blockGatra)
        )
        where
        section
            | block.blockNames == [bukoName] = bukoName
            | otherwise = meta.mSection

getBalungan :: T.Score a
    -> CheckM (Maybe (T.Balungan T.ParsedPitch), Maybe T.Laras)
getBalungan (T.Score tops) = do
    mapM_ extra (drop 1 balungans)
    pure $ case Lists.head balungans of
        Nothing -> (Nothing, Nothing)
        Just (_, (b, mbLaras)) -> (Just b, mbLaras)
    where
    extra (pos, _) = warn pos "only one balungan allowed, this one is ignored"
    balungans = Maybe.catMaybes $ snd $ List.mapAccumL collect Nothing tops
    collect mbLaras = \case
        (_, T.ToplevelMeta (T.Laras laras)) -> (Just laras, Nothing)
        (pos, T.ToplevelBalungan a) -> (mbLaras, Just (pos, (a, mbLaras)))
        _ -> (mbLaras, Nothing)

resolveBalungan :: T.Balungan T.ParsedPitch -> T.Balungan T.Pitch
resolveBalungan (T.Balungan sections) =
    T.Balungan $ map resolveSection sections
    where
    -- Octaves carry across gatras, as in a track, but each section
    -- starts fresh.
    resolveSection (section, gatras) =
        ( section
        , snd $ List.mapAccumL resolveGatraPitch noPrevPitch gatras
        )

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

-- | Laku is how many notes per balungan note.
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
    , mSection :: T.Section
    } deriving (Show, Eq)

instance Pretty Meta where
    pretty (Meta laras irama instrument section) =
        "Meta:" <> Text.intercalate ","
            [showt laras, showt irama, showt instrument, section]

collectMetas :: T.Score a -> [(T.Pos, Either T.Meta (Either Text Meta, a))]
collectMetas (T.Score tops) = go [] tops
    where
    go metas = \case
        [] -> []
        (pos, T.ToplevelMeta meta) : toplevels ->
            (pos, Left meta) : go (meta : metas) toplevels
        (_, T.ToplevelBalungan {}) : toplevels -> go metas toplevels
        (_, T.ToplevelOrder {}) : toplevels -> go metas toplevels
        (pos, T.BlockDefinition block) : toplevels ->
            (pos, Right (makeMeta metas, block)) : go metas toplevels

makeMeta :: [T.Meta] -> Either Text Meta
makeMeta metas = do
    mLaras <- justErr "no laras" $ Lists.head [a | T.Laras a <- metas]
    mIrama <- justErr "no irama" $ Lists.head [a | T.Irama a <- metas]
    mInstrument <- justErr "no instrument" $
        Lists.head [a | T.Instrument a <- metas]
    -- Implicitly start in the buko pseudo-section.
    let mSection = fromMaybe bukoName $ Lists.head [a | T.Section a <- metas]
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

-- Gender panerus has implied kempyung and gembyang, e.g. .56 / 32. could be 26,
-- and .61 / 32., could be 11 gembyang.  But its final notes don't seem to have
-- such a strong connection to seleh as gender barung.  Ultimately it doesn't
-- matter unless I want to search on it.
inferChord :: T.Laras -> [[T.Token pos (T.Note T.Pitch dur) rest]]
    -> (Maybe T.Chord, Maybe T.Pitch)
inferChord laras tracks = case finalPitches tracks of
    [high, low] -> (chord low high, Just low)
    [p] -> (Nothing, Just p)
    _ -> (Nothing, Nothing)
    where
    chord low high
        | high.pitchPc == low.pitchPc
            && high.pitchOctave == low.pitchOctave + 1 = Just T.Gembyang
        | T.addPc laras 3 low == high = Just T.Kempyung
        | otherwise = Nothing

finalPitches :: [[T.Token pos (T.Note pitch dur) rest]] -> [pitch]
finalPitches = go . Lists.rotate . map reverse
    where
    go (ts : tss) = case mapMaybe pitchOf ts of
        [] -> go tss
        ps -> ps
    go [] = []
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
    -> (PrevPitch, Gatra)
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
    only affects which slots are on the beat.  'normalizeBarlines' makes every
    bar 8 slots, so there are 2 slots per beat.  For BiasEnd the beat is the
    last slot, so each note is at the end of its slot.  For BiasStart it's
    the first slot, so each note is a whole beat after the start of its slot,
    and the last slot of the block goes past the end of the bar.

    A note lasts until the next note or non-sustaining rest, or through the
    final sustaining rests to the end of the block.  For BiasStart, the end
    of the block is where the next bar's first slot would be.

    The note on the last beat has 0 duration.  For BiasEnd that's the final
    token.  For BiasStart it's either of the last beat's 2 slots, so the
    final token, or the one before if the final token is a rest.

    For gender barung, a note followed by the same pitch is damped halfway to
    it.
-}
resolveDurations :: Eq pitch => T.Instrument -> Bias
    -> [T.Token pos (T.Note pitch dur) T.Rest]
    -> [(T.Time, T.Note pitch T.Time)]
resolveDurations instrument bias tokens =
    mapMaybe setDuration $ Lists.zipNexts $ concat bars
    where
    ((_, blockEnd), bars) = List.mapAccumL resolveBar (0, 0) $
        Lists.split isBarline tokens
    resolveBar (start, end) bar
        | null slots = ((start, end), [])
        | otherwise = ((start + 1, start + 1 + endShift), onsets)
        where
        onsets = zipWith
            (\i slot -> (start + fromIntegral i * dur + shift, slot))
            [0 :: Int ..] slots
        slots = mapMaybe slotOf bar
        dur = T.Time (1 / fromIntegral (length slots))
        (shift, endShift) = case bias of
            BiasStart -> (2 * dur, 2 * dur)
            BiasEnd -> (dur, 0)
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
        end = case List.find stops nexts of
            Just (t, Right next) | repeated next -> (start + t) / 2
            Just (t, _) -> t
            Nothing -> case nexts of
                [] -> start
                -- On the last beat.
                [_] | bias == BiasStart -> start
                _ -> blockEnd
        repeated next = instrument == T.GenderBarung
            && T.notePitch next == T.notePitch note
    -- True if this note stops the current one.
    stops (_, Right _) = True
    stops (_, Left rest) = not rest.restSustain

-- | Verify bar durations, infer rests if necessary.  After this, all bars
-- should have 8 notes.
normalizeBarlines :: Bias -> [T.Token T.Pos (T.Note pitch T.HasSpace) T.Rest]
    -> CheckM [T.Token T.Pos (T.Note pitch ()) T.Rest]
normalizeBarlines bias = mapBars $ \case
    [] -> pure []
    bar@(t : _) -> case expand bar <|> expand inferred of
        Just ts -> pure ts
        Nothing -> do
            warn (T.tokenPos t) $
                "bar should have 4 or 8 slots: " <> showt (length bar)
                <> ", with inferred rests: " <> showt (length inferred)
            pure $ map strip bar
        where inferred = inferRests bias bar
    where
    expand ts = map strip <$> case length ts of
        8 -> Just ts
        4 -> Just $ addRests bias ts
        _ -> Nothing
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

-- | If there aren't enough notes in the bar, infer a rest for each odd
-- group of notes separated by space, where the bar's edges count as space.
-- The space is an off-beat rest, so it goes on the side of the group that
-- has the off-beats: after it for BiasStart, before it for BiasEnd.  E.g.
-- @.6.56 1@ is @.6.56.1.@, and @ .21612.@ is @..21612.@.  This is the
-- inverse of 'Derive.JScore.Format.formatTokens', which writes off-beat
-- rests as spaces.
inferRests :: Bias
    -> [T.Token T.Pos (T.Note pitch T.HasSpace) T.Rest]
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

-- | Double the slots in a bar by adding a sustaining rest to each one.  It
-- goes after for BiasStart, and before for BiasEnd, so notes stay on their
-- beats.
addRests :: Bias -> [T.Token T.Pos note T.Rest] -> [T.Token T.Pos note T.Rest]
addRests bias = concatMap $ \t -> case bias of
    BiasStart -> [t, extraRest]
    BiasEnd -> [extraRest, t]
    where extraRest = T.TRest T.fakePos $ T.Rest True T.NoSpace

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

checkGatraPitch :: T.Laras -> Gatra -> CheckM ()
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
