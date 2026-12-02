-- Copyright 2013 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

{-# LANGUAGE CPP #-}
{- | Implement midi thru by mapping InputNotes to MIDI messages.

    See @doc/thru.md@ for an overview.

    It used to be just MIDI, but now it's generic Thru for im and OSC.
    And "preview" would be a better term than thru, which comes from historical
    MIDI terminology.

    This is effectively a recreation of the deriver and MIDI performer, but
    geared to producing a single note immediately rather than deriving and
    performing an entire score.  But since derivation and performance are both
    very complicated, it's doomed to be complicated and inaccurate.

    The rationale is that the performer is oriented around a stream of events
    when their durations are known, while this must derive a single key, and in
    real time.  However, it's also due to history (derivation used to be much
    simpler), and concerns about efficiency, so in the future I'll probably
    move towards reusing as much of the deriver and performer as possible.

    Note that actually much of the deriver is already reused, courtesy of
    'Perf.deriveAt'.  Also, 'Scale.scaleInputToNn' may have a shortcut
    implementation, but for complicated scales falls back on derivation.

    An implementation that fully reuses deriver and performer is in
    "Cmd.Instrument.CUtil".insertExpr.

    This is a very complicated thru and might be too slow.  It has to deal
    with:

    - Remap input pitch according to scale and control pitch bend range
    (done by NoteEntry) and instrument pb range.  This means keeping track of
    previous note id and pb val.

    - Remap addr based on addrs assign to instrument, assigning round-robin.
    This means keeping track of note ids assigned to addrs and serial numbers
    for each addr.

    It's different from the usual simple thru in that it attempts to assign
    control messages to a single note.  So if the instrument is multiplexed,
    control changes (including pitch bend) will go only to the last sounding
    key.  This also means that controls will not go through at all unless
    there is a note sounding.

    It should be possible to reduce latency by bypassing the responder loop and
    running this in its own thread.  It does mean the InputNote work is
    duplicated and synchronization of state, such as current instrument info,
    gets more complicated because it has to go through an mvar or something.

    I should find out what makes the responder so slow.  Profile it!

    - The sync afterwards: Some mechanism to find out if no Ui.State changes
    have happened and skip sync.

    - Marshalling the cmd list: cache the expensive parts.  The only changing
    bit is the focus cmds, so keep those until focus changes.

    - Duplicate NoteInput conversions.

    - Instrument is looked up on every msg just for pbRange, so cache that.
    Effectively, the short-circuit thread is another way to cache this.
-}
module Cmd.MidiThru (
    cmdThru, forInstrument, imEventsThru, midiEventsThru
    , convertInput
    -- * util
    , channelMessages
#ifdef TESTING
    , module Cmd.MidiThru
#endif
) where
import qualified Data.Either as Either
import qualified Data.Map as Map
import qualified Data.Set as Set

import qualified Vivid.OSC as OSC

import qualified Util.Lists as Lists
import qualified Util.Log as Log
import qualified Cmd.Cmd as Cmd
import qualified Cmd.EditUtil as EditUtil
import qualified Cmd.InputNote as InputNote
import           Cmd.InputNote (NoteId)
import qualified Cmd.Msg as Msg
import qualified Cmd.Perf as Perf
import qualified Cmd.Selection as Selection

import qualified Derive.Attrs as Attrs
import qualified Derive.Call as Call
import qualified Derive.Controls as Controls
import qualified Derive.Derive as Derive
import qualified Derive.DeriveT as DeriveT
import qualified Derive.EnvKey as EnvKey
import qualified Derive.Eval as Eval
import qualified Derive.Expr as Expr
import qualified Derive.Scale as Scale
import qualified Derive.Score as Score
import qualified Derive.ScoreT as ScoreT
import qualified Derive.Stream as Stream

import qualified Instrument.Common as Common
import qualified Midi.Midi as Midi
import qualified Perform.Midi.Control as Control
import qualified Perform.Midi.Patch as Patch
import           Perform.Midi.Patch (Addr)
import qualified Perform.Pitch as Pitch
import qualified Perform.Sc.Patch as Sc.Patch
import qualified Perform.Sc.Play as Sc.Play
import qualified Perform.Signal as Signal

import qualified Synth.Shared.Control as Shared.Control
import qualified Synth.Shared.Thru as Thru
import qualified Ui.Ui as Ui
import qualified Ui.UiConfig as UiConfig

import           Global
import           Types


-- | Send thru, addressing it to the given Instrument.
cmdThru :: Msg.Msg -> Cmd.CmdId Cmd.Status
cmdThru msg = do
    input <- case msg of
        Msg.InputNote input -> pure input
        _ -> Cmd.abort
    scoreInst <- Cmd.abortUnless =<< EditUtil.lookupInstrument
    attrs <- Cmd.getInstrumentAttributes scoreInst
    scale <- Perf.getScale =<< Selection.track
    mapM_ Cmd.writeThru =<< forInstrument scoreInst scale attrs input
    pure Cmd.Continue

type InputThru =
    Scale.Scale -> Attrs.Attributes -> InputNote.Input -> Cmd.CmdId [Cmd.Thru]

-- | im instruments with 'Cmd.instImThru' use 'imThru', and dummies use
-- 'dummyThru'.  MIDI and OSC convert the input directly.
forInstrument :: ScoreT.Instrument -> InputThru
forInstrument inst scale attrs input = do
    resolved <- Cmd.getInstrument inst
    case imThruOf resolved of
        Just _ -> maybe [] ((:[]) . Cmd.ImThru) <$>
            imThru inst scale attrs input
        Nothing -> case Cmd.instBackend resolved of
            Cmd.Dummy {} -> dummyThru inst scale attrs input
            Cmd.Im {} -> convertInput inst scale input >>= \case
                InputNote.NoteOn {} -> do
                    Log.warn $ "instrument has no thru: " <> pretty inst
                    pure []
                _ -> pure []
            _ -> backendThru inst attrs =<< convertInput inst scale input

-- | Derive a note for the input and pass it to 'imEventsThru'.  A NoteOff
-- can't be derived, so it becomes 'Thru.Stop'.
imThru :: ScoreT.Instrument -> Scale.Scale -> Attrs.Attributes
    -> InputNote.Input -> Cmd.CmdId (Maybe Thru.Message)
imThru inst scale attrs = \case
    -- im doesn't support multiple notes yet, so this drops the NoteId.
    InputNote.NoteOn _ pitch velocity -> do
        note <- EditUtil.inputToNote pitch
        imEventsThru =<< deriveNote (\pos -> withNote pos note)
            inst scale attrs velocity
    InputNote.NoteOff _ _ -> pure $ Just Thru.Stop
    _ -> pure Nothing

{- | A dummy instrument has no backend, but if it has
    'EnvKey.thruTransformer', that can realize the note to instruments that
    do.  Each realized note gets its own NoteId, and they are remembered in
    'Cmd.wdevThruNotes', since NoteOff and Control can't be derived.  A
    PitchChange derives again, and the new pitches go to the remembered notes
    in the same order.

    The note is derived with the symbolic pitch rather than a NoteNumber, so
    the realized instruments can have their own tuning, e.g. sangsih may be
    isep.

    This is a lot of faff but the central tension is between the ad-hoc special
    cased MIDI thru implementation vs the generalized derive-oriented way.
-}
dummyThru :: ScoreT.Instrument -> InputThru
dummyThru inst scale attrs input = case input of
    InputNote.NoteOn noteId pitch velocity -> do
        realized <- derive pitch velocity
        let notes =
                [ ((tinst, tattrs, InputNote.inputId $
                    InputNote.offsetNoteId i input), (nn, dyn))
                | (i, (tinst, tattrs, nn, dyn)) <- zip [0..] realized
                ]
        modifyThruNotes $ Map.insert noteId (map fst notes)
        mergeImPlays . concat <$> sequence
            [ backendThru tinst tattrs $ InputNote.NoteOn tnoteId nn dyn
            | ((tinst, tattrs, tnoteId), (nn, dyn)) <- notes
            ]
    InputNote.PitchChange noteId pitch -> do
        notes <- lookupNotes noteId
        realized <- derive pitch 1
        concat <$> sequence
            [ backendThru tinst tattrs $ InputNote.PitchChange tnoteId nn
            | ((tinst, tattrs, tnoteId), (inst, _, nn, _)) <- zip notes realized
            , inst == tinst
            ]
    InputNote.NoteOff noteId velocity -> do
        notes <- lookupNotes noteId
        modifyThruNotes $ Map.delete noteId
        concat <$> sequence
            [ backendThru tinst tattrs $ InputNote.NoteOff tnoteId velocity
            | (tinst, tattrs, tnoteId) <- notes
            ]
    InputNote.Control noteId control val -> do
        notes <- lookupNotes noteId
        concat <$> sequence
            [ backendThru tinst tattrs $ InputNote.Control tnoteId control val
            | (tinst, tattrs, tnoteId) <- notes
            ]
    where
    derive pitch velocity = do
        note <- EditUtil.inputToNote pitch
        events <- deriveNote (\pos -> withNote pos note . thruTransformer)
            inst scale attrs velocity
        pure
            [ ( Score.eventInstrument event, Score.eventAttributes event
              , nn, Score.initialDynamic event
              )
            | event <- events, Just nn <- [Score.initialNn event]
            ]
    lookupNotes noteId = Map.findWithDefault [] noteId . Cmd.wdevThruNotes
        <$> Cmd.getWdevState
    modifyThruNotes f = Cmd.modifyWdevState $ \state ->
        state { Cmd.wdevThruNotes = f (Cmd.wdevThruNotes state) }

-- | Set the pitch to a symbolic note, so the instrument's tuning applies.
withNote :: ScoreTime -> Pitch.Note -> Derive.NoteDeriver
    -> Derive.NoteDeriver
withNote pos note deriver = do
    pitch <- Call.evalNote pos note
    Call.withTransposedPitch pitch deriver

-- | Apply 'EnvKey.thruTransformer'.  If there is none, the note has nowhere
-- to go, so don't bother deriving it.
thruTransformer :: Derive.NoteDeriver -> Derive.NoteDeriver
thruTransformer deriver =
    Derive.lookupVal EnvKey.thruTransformer >>= \case
        Nothing -> pure Stream.empty
        Just transformer ->
            Eval.evalQuotedTransformers
                (Derive.dummyContext 0 1 EnvKey.thruTransformer) transformer
                deriver

-- | Thru for an instrument with a backend.  Since the input has already been
-- converted to a NoteNumber, it's for notes realized by 'dummyThru', or for
-- MIDI and OSC instruments, which can handle realtime input directly.
backendThru :: ScoreT.Instrument -> Attrs.Attributes -> InputNote.InputNn
    -> Cmd.CmdId [Cmd.Thru]
backendThru inst attrs input = do
    resolved <- Cmd.getInstrument inst
    let common = Cmd.instCommon resolved
    case Cmd.instImThru (Common.commonCode common) of
        Just thru -> case input of
            InputNote.NoteOn _ nn velocity ->
                fmap ((:[]) . Cmd.ImThru) $ Cmd.requireRight ("thru: " <>) $ do
                    thru [Thru.Note nn velocity attrs 0]
            InputNote.NoteOff {} -> pure [Cmd.ImThru Thru.Stop]
            _ -> pure []
        Nothing
            | Just (patch, config) <- Cmd.midiPatch resolved ->
                midiThru patch config inst attrs input
            | Just patch <- Cmd.scPatch resolved ->
                (:[]) . Cmd.OscThru <$>
                    inputToOsc patch (Common.commonFlags common) input
            | otherwise -> pure []

-- | Derive a default note call at the insertion point.  The transform should
-- set the pitch.
deriveNote :: (ScoreTime -> Derive.NoteDeriver -> Derive.NoteDeriver)
    -> ScoreT.Instrument -> Scale.Scale -> Attrs.Attributes -> Signal.Y
    -> Cmd.CmdId [Score.Event]
deriveNote transform inst scale attrs velocity = do
    (blockId, _, trackId, pos) <- Selection.getInsert
    (result, logs) <- Perf.deriveAt blockId trackId $
        Derive.withInstrument inst $ filterTransposers scale $
        Call.addAttributes attrs $
        Derive.withConstantControl Controls.dynamic velocity $
        transform pos $ Eval.evalOneAt False pos 1 (Expr.generator0 "")
    mapM_ Log.write logs
    stream <- Cmd.requireRight ("thru: " <>) result
    let (events, deriveLogs) = Stream.partition stream
    mapM_ Log.write deriveLogs
    pure events

{- | Make im thru for derived events, dispatching on each event's instrument.
    Events for instruments without 'Cmd.instImThru' are skipped.  All of the
    notes go in one 'Thru.Plays', since play_cache stops the previous notes
    on each one.
-}
imEventsThru :: Cmd.M m => [Score.Event] -> m (Maybe Thru.Message)
imEventsThru events = do
    resolved <- resolveInstruments events
    msgs <- Cmd.requireRight ("thru: " <>) $ sequence
        [ thru (map eventToNote events)
        | (Just inst, events) <- resolved, Just thru <- [imThruOf inst]
        ]
    pure $ case [play | Thru.Plays plays <- msgs, play <- plays] of
        [] -> Nothing
        plays -> Just $ Thru.Plays plays

{- | Make MIDI thru for derived events by performing them.  Events for
    instruments that aren't MIDI are skipped.

    If noteOn is False, this only emits NoteOffs.  This relies on the caller
    deriving the same events again on key up, so they perform to the same
    NoteOffs.
-}
midiEventsThru :: Cmd.M m => Bool -> [Score.Event] -> m [Cmd.Thru]
midiEventsThru noteOn events = do
    resolved <- resolveInstruments events
    (midiMsgs, logs) <- Perf.perform $ Lists.sortOn Score.eventStart
        [ event
        | (Just inst, events) <- resolved
        , Nothing <- [imThruOf inst]
        , Just _ <- [Cmd.midiPatch inst]
        , event <- events
        ]
    mapM_ Log.write logs
    pure
        [ Cmd.midiThru dev msg
        | Midi.WriteMessage dev _ msg <- midiMsgs
        , if noteOn then Midi.isNoteOn msg else isNoteOff msg
        ]
    where
    isNoteOff (Midi.ChannelMessage _ (Midi.NoteOff {})) = True
    isNoteOff _ = False

resolveInstruments :: Cmd.M m => [Score.Event]
    -> m [(Maybe Cmd.ResolvedInstrument, [Score.Event])]
resolveInstruments events =
    forM (Lists.keyedGroupSort Score.eventInstrument events) $
        \(inst, events) -> (, events) <$> Cmd.lookupInstrument inst

imThruOf :: Cmd.ResolvedInstrument -> Maybe Thru.ImThru
imThruOf = Cmd.instImThru . Common.commonCode . Cmd.instCommon

-- | play_cache stops the previous notes on each 'Thru.Plays', so notes that
-- should sound together have to be in the same message.
-- TODO I could relax this, see Thru.cc max_voices
mergeImPlays :: [Cmd.Thru] -> [Cmd.Thru]
mergeImPlays thrus = case plays of
    [] -> others
    _ -> Cmd.ImThru (Thru.Plays (concat plays)) : others
    where
    (plays, others) = Either.partitionEithers (map split thrus)
    split (Cmd.ImThru (Thru.Plays ps)) = Left ps
    split thru = Right thru

eventToNote :: Score.Event -> Thru.Note
eventToNote event = Thru.Note
    { _pitch = fromMaybe 0 (Score.initialNn event)
    , _velocity = Score.initialDynamic event
    , _attributes = Score.eventAttributes event
    , _startOffset = maybe 0 (floor . ScoreT.valOf) $
        Score.controlAt (Score.eventStart event)
            (Controls.fromShared Shared.Control.sampleStartOffset) event
    }

inputToOsc :: Cmd.M m => Sc.Patch.Patch -> Set Common.Flag
    -> InputNote.InputNn -> m [OSC.OSC]
inputToOsc patch flags = pure . \case
    InputNote.NoteOn noteId nn vel ->
        Sc.Play.noteOn patch triggered (unid noteId) nn vel
    InputNote.NoteOff noteId _ ->
        Sc.Play.noteOff triggered (unid noteId)
    InputNote.Control noteId control val ->
        Sc.Play.setControl patch (unid noteId) control val
    InputNote.PitchChange noteId nn ->
        Sc.Play.pitchChange patch (unid noteId) nn
    where
    triggered = Common.Triggered `Set.member` flags
    unid (InputNote.NoteId id) = id

-- | I used to keep track of the previous PitchBend to avoid sending extra ones.
-- But it turns out I don't actually know the state of the MIDI channel, so
-- now I always send PitchBend.  I'm not sure why I ever thought it could work.
-- I could still do this by tracking channel state at the Midi.Interface level.
-- I actually already do that a bit of tracking with noteTracker, but it's
-- simpler to just always send PitchBend, unless it becomes a problem.
midiThru :: Patch.Patch -> Patch.Config -> ScoreT.Instrument
    -> Attrs.Attributes -> InputNote.InputNn -> Cmd.CmdId [Cmd.Thru]
midiThru patch config inst attrs input = do
    let addrs = Patch.configAddrs config
    if null addrs then pure [] else do
        (inputNn, ks) <- Cmd.require
            (pretty inst <> " doesn't have " <> pretty input)
            =<< inputToNn inst (Patch.patchAttributeMap patch)
                (Patch.settings#Patch.scale #$ config) attrs input
        wdevState <- Cmd.getWdevState
        pbRange <- Cmd.require "no pb range" $
            Patch.settings#Patch.pitchBendRange #$ config
        maybe (pure []) (toMsgs ks) $
            inputToMidi pbRange wdevState addrs inputNn
    where
    toMsgs ks (thruMsgs, wdevState) = do
        Cmd.modifyWdevState (const wdevState)
        let ksMsgs = concatMap (keyswitchToMidi thruMsgs) ks
        pure $ map (uncurry Cmd.midiThru) $ ksMsgs ++ thruMsgs

-- | The keyswitch winds up being simultaneous with the note on.  Especially
-- stupid VSTs like kontakt will sometimes miss a keyswitch if it doesn't have
-- enough lead time.  There's not much I can do about that, but to avoid making
-- the keyswitch too short I hold it down along with the note.
keyswitchToMidi :: [(Midi.WriteDevice, Midi.Message)] -> Patch.Keyswitch
    -> [(Midi.WriteDevice, Midi.Message)]
keyswitchToMidi msgs ks = case msum (map noteMsg msgs) of
    Nothing -> []
    Just (addr, key, isNoteOn) -> map (withAddr addr) $
        if isNoteOn then [Patch.keyswitchOn key ks]
            else maybe [] (:[]) (Patch.keyswitchOff ks)
    where
    noteMsg (dev, Midi.ChannelMessage chan msg) = case msg of
        Midi.NoteOn key _ -> Just ((dev, chan), key, True)
        Midi.NoteOff key _ -> Just ((dev, chan), key, False)
        _ -> Nothing
    noteMsg _ = Nothing

-- | Realize the Input as a pitch in the given scale.
inputToNn :: Cmd.M m => ScoreT.Instrument -> Patch.AttributeMap
    -> Maybe Patch.Scale -> Attrs.Attributes -> InputNote.InputNn
    -> m (Maybe (InputNote.InputNn, [Patch.Keyswitch]))
inputToNn inst attrMap patchScale attrs = \case
    InputNote.NoteOn noteId nn vel -> justm (convert nn) $ \(nn, ks) ->
        pure $ Just (InputNote.NoteOn noteId nn vel, ks)
    InputNote.PitchChange noteId input -> justm (convert input) $ \(nn, _) ->
        pure $ Just (InputNote.PitchChange noteId nn, [])
    input@(InputNote.NoteOff {}) -> pure $ Just (input, ks)
        where
        ks = maybe [] (fst . snd) $ Common.lookupAttributes attrs attrMap
    input@(InputNote.Control {}) -> pure $ Just (input, [])
    where
    convert nn = do
        let (result, notFound) = convertPitch attrMap patchScale attrs nn
        when notFound $
            Log.warn $ "inst " <> pretty inst <> " doesn't have attrs "
                <> pretty attrs <> ", understood attrs are: "
                <> pretty (Common.mappedAttributes attrMap)
        pure result

-- | Convert a keyboard input into the NoteNumber desired by the scale.
convertInput :: Cmd.M m => ScoreT.Instrument -> Scale.Scale -> InputNote.Input
    -> m InputNote.InputNn
convertInput inst scale = \case
    InputNote.NoteOn noteId input vel -> do
        nn <- convert input
        pure $ InputNote.NoteOn noteId nn vel
    InputNote.PitchChange noteId input ->
        InputNote.PitchChange noteId <$> convert input
    InputNote.NoteOff noteId vel -> pure $ InputNote.NoteOff noteId vel
    InputNote.Control noteId control val ->
        pure $ InputNote.Control noteId control val
    where
    convert = convertInputPitch inst scale

convertInputPitch :: Cmd.M m => ScoreT.Instrument -> Scale.Scale
    -> Pitch.Input -> m Pitch.NoteNumber
convertInputPitch inst scale input = do
    (blockId, _, trackId, pos) <- Selection.getInsert
    -- I ignore _logs, any interesting errors should be in 'result'.
    (result, _logs) <- Perf.deriveAtExc blockId trackId $
        Derive.withInstrument inst $
        filterTransposers scale $
        Scale.scaleInputToNn scale pos input
    case result of
        Left (Derive.Error _ _ err) -> throw $ pretty err
        -- This just means the key isn't in the scale, it happens a lot so
        -- no need to shout about it.
        Right (Left DeriveT.InvalidInput) -> Cmd.abort
        Right (Left err) -> throw $ pretty err
        Right (Right nn) -> pure nn
    where
    throw = Cmd.throw . (("scale_input_to_nn for " <> pretty input <> ": ") <>)

-- | Remove transposers because otherwise the thru pitch doesn't match the
-- entered pitch and it's very confusing.  However, I retain 'Controls.octave'
-- and 'Controls.hz' because those are used to configure a scale, e.g. via
-- 'Patch.configControls', and the pitch is nominally the same.
filterTransposers :: Scale.Scale -> Derive.Deriver a
    -> Derive.Deriver a
filterTransposers scale = Derive.withControls transposers
    where
    transposers = zip
        (filter (`notElem` [Controls.octave, Controls.hz])
            (Set.toList (Scale.scaleTransposers scale)))
        (repeat (ScoreT.untyped mempty))

-- | This is a midi thru version of 'Perform.Midi.Convert.convertMidiPitch'.
-- It's different because it works with a scalar NoteNumber instead of
-- a Score.Event with a pitch signal, which makes it hard to share code.
convertPitch :: Patch.AttributeMap -> Maybe Patch.Scale -> Attrs.Attributes
    -> Pitch.NoteNumber -> (Maybe (Pitch.NoteNumber, [Patch.Keyswitch]), Bool)
    -- ^ The Bool is True if the attrs were non-empty but not found.
convertPitch attrMap patchScale attrs nn =
    case Common.lookupAttributes attrs attrMap of
        Nothing -> ((, []) <$> maybePitch, attrs /= mempty)
        Just (_, (keyswitches, maybeKeymap)) ->
            ( (, keyswitches) <$> maybe maybePitch setKeymap maybeKeymap
            , False
            )
    where
    maybePitch = applyPatchScale nn
    applyPatchScale = maybe Just Patch.convertScale patchScale
    setKeymap (Patch.UnpitchedKeymap key) = Just $ Midi.fromKey key
    setKeymap (Patch.PitchedKeymap pitched) =
        (+ Midi.fromKey (Patch.pitchedLow pitched
            - Patch.pitchedBaseNn pitched))
        <$> maybePitch

inputToMidi :: Control.PbRange -> Cmd.WriteDeviceState
    -> [Addr] -> InputNote.InputNn
    -> Maybe ([(Midi.WriteDevice, Midi.Message)], Cmd.WriteDeviceState)
inputToMidi pbRange wdevState addrs inputNn = case alloc addrs inputNn of
    (Nothing, _) -> Nothing
    (Just addr, newState) -> Just (map (withAddr addr) msgs, state)
        where
        (msgs, noteKey) = InputNote.toMidi pbRange
            (Cmd.wdevNoteKey wdevState) inputNn
        state = mergeState newState
            (wdevState { Cmd.wdevNoteKey = noteKey })
    where
    alloc = allocAddr (Cmd.wdevNoteAddr wdevState)
        (Cmd.wdevAddrSerial wdevState) (Cmd.wdevSerial wdevState)

mergeState :: Maybe (Map NoteId Addr, Map Addr Cmd.Serial)
    -> Cmd.WriteDeviceState -> Cmd.WriteDeviceState
mergeState newState old = case newState of
    Nothing -> old
    Just (noteAddr, addrSerial) -> old
        { Cmd.wdevNoteAddr = noteAddr
        , Cmd.wdevAddrSerial = addrSerial
        , Cmd.wdevSerial = Cmd.wdevSerial old + 1
        }

-- | If the noteId is already playing in an addr, return that one.  Otherwise,
-- if it's not NoteOn or NoteOff, abort.  If it is, pick a free addr, and if
-- there is no free one, pick the oldest one.  Update the wdev state and assign
-- the note id to the addr.
allocAddr :: Map NoteId Addr -> Map Addr Cmd.Serial -> Cmd.Serial
    -> [Addr] -- ^ Addrs allocated to this instrument.
    -> InputNote.InputNn
    -> (Maybe Addr, Maybe (Map NoteId Addr, Map Addr Cmd.Serial))
allocAddr noteAddr addrSerial serial addrs input
    | Just addr <- Map.lookup noteId noteAddr, addr `elem` addrs =
        case input of
            InputNote.NoteOff _ _ -> (Just addr, unassign addr)
            _ -> (Just addr, Nothing)
    | not (newNote input) = (Nothing, Nothing)
    | Just addr <- oldest = (Just addr, assign addr)
    | otherwise = (Nothing, Nothing) -- addrs must be null
    where
    noteId = InputNote.inputId input
    newNote (InputNote.NoteOn {}) = True
    newNote (InputNote.NoteOff {}) = True
    newNote _ = False
    assign addr = Just
        (Map.insert noteId addr noteAddr, Map.insert addr serial addrSerial)
    unassign addr = Just
        (Map.delete noteId noteAddr, Map.insert addr serial addrSerial)
    -- Always pick the channel with the oldest note, whether or not it's
    -- allocated.  Previously I would try to pick a free one, but reusing
    -- a free channel led to audible artifacts with long-ringing instruments.
    oldest = Lists.minimumOn (flip Map.lookup addrSerial) addrs

withAddr :: Addr -> Midi.ChannelMessage -> (Midi.WriteDevice, Midi.Message)
withAddr (wdev, chan) msg = (wdev, Midi.ChannelMessage chan msg)


-- * util

-- | Send ChannelMessages to the addrs (or just the lowest addr) of the current
-- instrument.  This bypasses all of the WriteDeviceState stuff so it won't
-- cooperate with addr allocation, but hopefully this won't cause problems for
-- simple uses like keymapped instruments.
channelMessages :: Cmd.M m => Maybe ScoreT.Instrument -- ^ use this inst, or
    -- the one on the selected track if Nothing.
    -> Bool -> [Midi.ChannelMessage] -> m ()
channelMessages maybeInst firstAddr msgs = do
    addrs <- getAddrs maybeInst
    let addrs2 = if firstAddr then take 1 addrs else addrs
    sequence_
        [ Cmd.midi wdev (Midi.ChannelMessage chan msg)
        | (wdev, chan) <- addrs2, msg <- msgs
        ]

getAddrs :: Cmd.M m => Maybe ScoreT.Instrument -> m [Addr]
getAddrs maybeInst = do
    inst <- maybe (Cmd.abortUnless =<< EditUtil.lookupInstrument)
        pure maybeInst
    alloc <- Ui.allocation inst <#> Ui.get
    pure $ case UiConfig.allocBackend <$> alloc of
        Just (UiConfig.Midi config) -> Patch.configAddrs config
        _ -> []
