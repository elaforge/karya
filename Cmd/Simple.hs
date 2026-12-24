-- Copyright 2013 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

{- | Simple Events are supposed to be easy to read, and easy to serialize to
    text and load back again.  Functions here convert them to and from text
    form, stashing converted simple blocks in the clipboard.
-}
module Cmd.Simple (module Cmd.Simple) where
import qualified Data.List as List
import qualified Data.Map as Map
import qualified Data.Text as Text
import qualified Data.Tree as Tree

import qualified Util.Lists as Lists
import qualified Util.Pretty as Pretty
import qualified Util.Test.ApproxEq as ApproxEq
import qualified Util.Texts as Texts
import qualified App.Config as Config
import qualified Cmd.Cmd as Cmd
import qualified Cmd.Selection as Selection
import qualified Derive.Score as Score
import qualified Derive.ScoreT as ScoreT
import qualified Derive.Stack as Stack

import qualified Instrument.InstT as InstT
import qualified Midi.Midi as Midi
import qualified Perform.Midi.MSignal as MSignal
import qualified Perform.Midi.Patch as Patch
import qualified Perform.Midi.Types as Midi.Types
import qualified Perform.Pitch as Pitch
import qualified Perform.RealTime as RealTime
import qualified Perform.Signal as Signal

import qualified Ui.Block as Block
import qualified Ui.Event as Event
import qualified Ui.Events as Events
import qualified Ui.Id as Id
import qualified Ui.ScoreTime as ScoreTime
import qualified Ui.Skeleton as Skeleton
import qualified Ui.Track as Track
import qualified Ui.TrackTree as TrackTree
import qualified Ui.Ui as Ui
import qualified Ui.UiConfig as UiConfig

import           Global
import           Types


-- | Dump a score, or part of a score, to paste into a test.
-- (globalTransform, allocations, blocks)
type State = (Text, Allocations, [Block])

-- | (idName, title, tracks, skeleton)
type Block = (Text, Text, [Maybe Track], [Skeleton.Edge])

-- | (idName, title, events)
type Track = (Text, Text, [Event])

-- | (start, duration, text)
type Event = (Double, Double, Text)

-- | (start, duration, text, initialNn)
type ScoreEvent = (Double, Double, String, Maybe Pitch.NoteNumber)

-- | (inst, start, duration, initialNn)
type PerfEvent = (String, Double, Double, Pitch.NoteNumber)

-- | (instrument, (qualified, [(device, chan)]))
--
-- [] chans means it's UiConfig.Dummy.
--
-- This doesn't include 'Patch.configSettings', so it's assumed they're the
-- same as 'Patch.patchDefaults'.
type Allocations = [(Instrument, (Qualified, Allocation))]
type Instrument = Text
type Qualified = Text
type WriteDevice = Text

data Allocation = Midi [(WriteDevice, Midi.Channel)] | Dummy | Im | Sc
    deriving (Eq, Show)

instance Pretty Allocation where
    format = \case
        Midi allocs -> Pretty.constructor "Midi" [Pretty.format allocs]
        Dummy -> "Dummy"
        Im -> "Im"
        Sc -> "Sc"

fromScore :: ScoreTime -> Double
fromScore = ScoreTime.toDouble

fromReal :: RealTime -> Double
fromReal = RealTime.toSeconds

event :: Event.Event -> Event
event e =
    (fromScore (Event.start e), fromScore (Event.duration e), Event.text e)

scoreEvent :: Score.Event -> ScoreEvent
scoreEvent evt =
    ( fromReal (Score.eventStart evt)
    , fromReal (Score.eventDuration evt)
    , untxt $ Score.eventText evt
    , Score.initialNn evt
    )

perfEvent :: Midi.Types.Event -> PerfEvent
perfEvent evt =
    ( untxt $ ScoreT.instrumentName $ Midi.Types.patchName $
        Midi.Types.eventPatch evt
    , fromReal start
    , fromReal (Midi.Types.eventDuration evt)
    , Pitch.nn (MSignal.at start (Midi.Types.eventPitch evt))
    )
    where start = Midi.Types.eventStart evt

-- * state

dumpState :: Ui.M m => m State
dumpState = do
    state <- Ui.get
    blocks <- mapM dumpBlock (Map.keys (Ui.stateBlocks state))
    pure
        ( Ui.config#UiConfig.ky #$ state
        , dumpAllocations $ Ui.config#UiConfig.allocations #$ state
        , blocks
        )

loadState :: Ui.M m => State -> m Ui.State
loadState (ky, allocs, blocks) =
    Ui.execRethrow "convert state" Ui.empty $ do
        mapM_ makeBlock blocks
        Ui.modify $ (Ui.config#UiConfig.ky #= ky)
            . (Ui.config#UiConfig.allocations #= allocations allocs)

-- * block

dumpBlock :: Ui.M m => BlockId -> m Block
dumpBlock blockId = do
    block <- Ui.getBlock blockId
    tracks <- mapM dumpTracklike (Block.blockTracklikeIds block)
    tree <- TrackTree.trackTreeOf blockId
    pure (Id.identText blockId, Block.blockTitle block, tracks,
        toSkel tree)
    where
    toSkel = concatMap go
        where
        go (Tree.Node track subs) =
            [(num track, num (Tree.rootLabel sub)) | sub <- subs]
            ++ toSkel subs
    num = Ui.trackTracknum

-- TODO Event uses Double for the sake of built-in types, but a TrackTime is
-- better when we don't care about that.  I originally intended it as a
-- copy-pastable format, but I never wound up using it that way.
type EventT = (TrackTime, TrackTime, Text)

{- | Format blocks horizontally.  Each track is a row of the track title
    followed by a column for each multiple of the given duration.  An event
    is drawn in the column where it starts, as "|" if it has zero duration,
    otherwise as an arrow to the column where it ends: "|-->", or "⊢" if it
    only has one character, or "<--|" for negative durations.  Text, truncated
    to the width, replaces as much of that as necessary, and is followed by a
    space.  Events not on a multiple of the duration are omitted.

    A negative arrow starts in the column of an earlier event, which wins the
    overlap, so the arrow is clipped.

    A note track with no text followed by a "*" pitch track is merged, see
    'mergePitchTracks'.
-}
horizontalFormat :: Int -> TrackTime -> (Text, [(Text, [EventT])]) -> [Text]
horizontalFormat width dur (title, tracks) =
    title : horizontalTracks width dur tracks

horizontalTracks :: Int -> TrackTime -> [(Text, [EventT])] -> [Text]
horizontalTracks width dur tracks0 =
    [ Text.stripEnd $ render $ (0, title) : map draw cells
    | (title, cells) <- rows
    ]
    where
    tracks = mergePitchTracks tracks0
    rows = map (second (stepCells width dur)) tracks

    -- Columns with text are wide enough for it and a space, others have just
    -- the one character.  Negative events draw their text to the left, so
    -- they don't widen their column.
    widths = Map.fromListWith max
        [ (col, Texts.length text + 1)
        | (_, cells) <- rows, (col, end, text) <- cells
        , end >= col, not (Text.null text)
        ]
    titleWidth = maximum (0 : map (Texts.length . fst) tracks)
    maxCol = maximum $
        0 : [max col end | (_, cells) <- rows, (col, end, _) <- cells]
    offsets = Map.fromList $ zip [0 .. maxCol] $ scanl (+) (titleWidth + 1)
        [Map.findWithDefault 1 col widths | col <- [0..]]
    offset col = Map.findWithDefault 0 col offsets

    draw (col, end, text) = case compare end col of
        EQ -> (offset col, if Text.null text then "|" else text)
        GT -> (offset col, overlay text $ if len <= 1 then "⊢" else
                "|" <> Text.replicate (len - 2) "-" <> ">")
            where len = offset end - offset col
        -- The end column is earlier, so len is at least 2.
        LT -> (offset end, overlayEnd text $
                "<" <> Text.replicate (len - 2) "-" <> "|")
            where len = offset col - offset end + 1
    overlay text a = text <> Text.drop (Texts.length text) a
    overlayEnd text a
        | tlen >= alen = Text.take alen text
        | otherwise = Text.take (alen - tlen) a <> text
        where
        tlen = Texts.length text
        alen = Texts.length a

{- | Like 'horizontalFormat', but each track is a column under its title,
    and each row is a multiple of the duration.  An event is drawn in the
    row where it starts, as "-" if it has zero duration, otherwise as an
    arrow down to the row where it ends: "-", "|", ..., "v", or "⊤" if it only
    has one row, or "^", "|", ..., "-" for negative durations.  Text, truncated
    to the width, replaces the event's first row.  If events overlap, the
    earlier one wins.
-}
verticalFormat :: Int -> TrackTime -> (Text, [(Text, [EventT])]) -> [Text]
verticalFormat width dur (title, tracks) =
    title : verticalTracks width dur tracks

verticalTracks :: Int -> TrackTime -> [(Text, [EventT])] -> [Text]
verticalTracks width dur tracks0 = map (Text.stripEnd . render) $
    zip offsets (map fst tracks) :
    [ [ (offset, text)
      | (offset, column) <- zip offsets columns
      , Just text <- [Map.lookup row column]
      ]
    | row <- rows
    ]
    where
    tracks = mergePitchTracks tracks0
    -- Insert in order of start, so the earlier event wins.
    columns =
        [ Map.fromListWith (\_ old -> old) $
            concatMap draw (stepCells width dur events)
        | (_, events) <- tracks
        ]
    rows = case concatMap Map.keys columns of
        [] -> []
        keys -> [0 .. maximum keys]
    widths =
        [ maximum $ Texts.length title : map Texts.length (Map.elems column)
        | ((title, _), column) <- zip tracks columns
        ]
    offsets = scanl (+) 0 (map (+1) widths)
    draw (row, end, text) = case compare end row of
        EQ -> [(row, orMark "-")]
        GT | end == row + 1 -> [(row, orMark "⊤")]
           | otherwise -> (row, orMark "-")
                : [(r, "|") | r <- [row + 1 .. end - 2]] ++ [(end - 1, "v")]
        LT -> (row, orMark "-")
            : [(r, "|") | r <- [end + 1 .. row - 1]] ++ [(end, "^")]
        where orMark mark = if Text.null text then mark else text

-- | Events as (start step, end step, text).  Events not on a step are
-- omitted.  An event with a nonzero duration ends at least one step from its
-- start, but not before 0.
stepCells :: Int -> TrackTime -> [EventT] -> [(Int, Int, Text)]
stepCells width dur = mapMaybe cell
    where
    cell (start, d, text) = do
        col <- onStep start
        let end
                | d > 0 = max (col + 1) (steps (start + d))
                | d < 0 = max 0 $ min (col - 1) (steps (start + d))
                | otherwise = col
        pure (col, end, Text.take width text)
    onStep t
        | ApproxEq.eq 0.001 (fromIntegral n * dur) t = Just n
        | otherwise = Nothing
        where n = steps t
    steps t = round (t / dur) :: Int

-- | If a note track has no event text and is followed by a "*" pitch track,
-- the pitches become the text of the note events with the same start, and the
-- title gets a "*" to show it happened.  Pitches with no note are kept as
-- their own events.
mergePitchTracks :: [(Text, [EventT])] -> [(Text, [EventT])]
mergePitchTracks = \case
    (title, notes) : ("*", pitches) : tracks
        | ">" `Text.isPrefixOf` title
        , all (\(_, _, text) -> Text.null text) notes ->
            (title <> "*", merge notes pitches) : mergePitchTracks tracks
    track : tracks -> track : mergePitchTracks tracks
    [] -> []
    where
    merge ns [] = ns
    merge [] ps = ps
    merge (n@(nstart, ndur, _) : ns) (p@(pstart, _, ptext) : ps)
        | ApproxEq.eq 0.001 nstart pstart = (nstart, ndur, ptext) : merge ns ps
        | nstart < pstart = n : merge ns (p : ps)
        | otherwise = p : merge (n : ns) ps

-- | Put each (offset, text) at its offset, padded with spaces.  If one
-- overlaps the next, the next is clipped.
render :: [(Int, Text)] -> Text
render = mconcat . snd . List.mapAccumL put 0 . Lists.sortOn fst
    where
    put pos (offset, text)
        | pos <= offset = (offset + Texts.length text, pad <> text)
        | otherwise = (pos + Texts.length clipped, clipped)
        where
        pad = Text.replicate (offset - pos) " "
        clipped = Text.drop (pos - offset) text

loadBlock :: Cmd.M m => Block -> m Ui.State
loadBlock block = Ui.execRethrow "convert block" Ui.empty $
    makeBlock block

readBlock :: FilePath -> Cmd.CmdT IO Ui.State
readBlock fn = do
    simpleBlock <- liftIO (readIO =<< readFile fn :: IO Block)
    loadBlock simpleBlock

makeBlock :: Ui.M m => Block -> m BlockId
makeBlock (idName, title, tracks, skel) = do
    tracks <- mapM loadTracklike tracks
    blockId <- Ui.createBlock (Id.readId idName) title tracks
    Ui.setSkeleton blockId (Skeleton.make skel)
    pure blockId

dumpTracklike :: Ui.M m => Block.TracklikeId -> m (Maybe Track)
dumpTracklike =
    maybe (pure Nothing) (fmap Just . dumpTrack) . Block.trackIdOf

loadTracklike :: Ui.M m => Maybe Track -> m Block.Track
loadTracklike Nothing = pure $ Block.track (Block.RId Ui.noRuler) 0
loadTracklike (Just track) = loadTrack track

-- * track

dumpTrack :: Ui.M m => TrackId -> m Track
dumpTrack trackId = do
    track <- Ui.getTrack trackId
    pure (simplifyTrack trackId track)

simplifyTrack :: TrackId -> Track.Track -> Track
simplifyTrack trackId track =
    (Id.identText trackId, Track.trackTitle track, map event events)
    where events = Events.ascending (Track.trackEvents track)

loadTrack :: Ui.M m => Track -> m Block.Track
loadTrack (idName, title, events) = do
    trackId <- Ui.createTrack (Id.readId idName) $
        Track.track title (Events.fromList (map loadEvent events))
    pure $ Block.track (Block.TId trackId Ui.noRuler) Config.trackWidth

loadEvent :: Event -> Event.Event
loadEvent (start, dur, text) =
    Event.event (ScoreTime.fromDouble start) (ScoreTime.fromDouble dur) text

dumpSelection :: Cmd.CmdL [(TrackId, [Event])]
dumpSelection = map (second (map event)) <$> Selection.events

-- * allocations

dumpAllocations :: UiConfig.Allocations -> Allocations
dumpAllocations (UiConfig.Allocations allocs) = do
    (inst, alloc) <- Map.toList allocs
    let simpleAlloc = case UiConfig.allocBackend alloc of
            UiConfig.Midi config -> Midi $ addrsOf config
            UiConfig.Im -> Im
            UiConfig.Dummy {} -> Dummy
            UiConfig.Sc -> Sc
    let qualified = InstT.showQualified $ UiConfig.allocQualified alloc
    pure (ScoreT.instrumentName inst, (qualified, simpleAlloc))
    where
    addrsOf config =
        [ (Midi.writeDeviceText dev, chan)
        | (dev, chan) <- Patch.configAddrs config
        ]

allocations :: Allocations -> UiConfig.Allocations
allocations = UiConfig.Allocations . Map.fromList . map allocation

allocation :: (Instrument, (Qualified, Allocation))
    -> (ScoreT.Instrument, UiConfig.Allocation)
allocation (inst, (qual, simpleAlloc)) =
    (ScoreT.Instrument inst, UiConfig.allocation qualified backend)
    where
    qualified = InstT.parseQualified qual
    backend = case simpleAlloc of
        Dummy -> UiConfig.Dummy ""
        Im -> UiConfig.Im
        Sc -> UiConfig.Sc
        Midi addrs -> UiConfig.Midi $ Patch.config
            [ ((Midi.writeDevice dev, chan), Nothing)
            | (dev,chan) <- addrs
            ]


-- * ExactPerfEvent

-- | Like 'PerfEvent', but is meant to recreate a 'Midi.Types.Event' exactly.
type ExactPerfEvent =
    ( Text, RealTime, RealTime, [(Text, [(RealTime, Signal.Y)])]
    , [(RealTime, Signal.Y)], (Signal.Y, Signal.Y), Stack.Stack
    )

dumpExactPerfEvent :: Midi.Types.Event -> ExactPerfEvent
dumpExactPerfEvent (Midi.Types.Event start dur patch controls pitch svel evel
        stack) =
    ( ScoreT.instrumentName (Midi.Types.patchName patch)
    , start, dur
    , map (bimap ScoreT.controlName MSignal.toPairs) (Map.toList controls)
    , MSignal.toPairs pitch
    , (svel, evel)
    , stack
    )

loadExactPerfEvent :: (InstT.Qualified -> Maybe Midi.Types.Patch)
    -> ExactPerfEvent -> Maybe Midi.Types.Event
loadExactPerfEvent lookupPatch (inst, start, dur, controls, pitch,
        (svel, evel), stack) = do
    patch <- lookupPatch (InstT.parseQualified inst)
    pure $ Midi.Types.Event
        { eventPatch = patch
        , eventStart = start
        , eventDuration = dur
        , eventControls = controlMap controls
        , eventPitch = MSignal.fromPairs pitch
        , eventStartVelocity = svel
        , eventEndVelocity = evel
        , eventStack = stack
        }

controlMap :: [(Text, [(RealTime, Signal.Y)])]
    -> Map ScoreT.Control MSignal.Signal
controlMap kvs = Map.fromList
    [(ScoreT.Control k, MSignal.fromPairs vs) | (k, vs) <- kvs]
