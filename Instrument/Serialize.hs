-- Copyright 2013 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

{-# LANGUAGE StandaloneDeriving #-}
{- | Functions to save and load the midi db.

    Unlike in "Cmd.Serialize", I don't bother with versions here, because this
    is intended to be just a cache.
-}
module Instrument.Serialize (serialize, unserialize, InstrumentDb(..)) where
import qualified Data.Map as Map
import qualified Data.Time as Time

import qualified Util.Serialize as Serialize
import Util.Serialize (Serialize, get, put, getTag, putTag, badTag)
import Midi.Instances ()
import Cmd.Serialize ()
import qualified Perform.Midi.Patch as Patch
import qualified Instrument.Common as Common
import qualified Instrument.InstT as InstT
import Global


-- | Serialize instrument definitions to a file.
serialize :: FilePath -> InstrumentDb -> IO ()
serialize fn = void . Serialize.serialize instrumentDbMagic fn

-- | Unserialize instrument definitions.
unserialize :: FilePath -> IO (Either Serialize.UnserializeError InstrumentDb)
unserialize = Serialize.unserialize instrumentDbMagic

instrumentDbMagic :: Serialize.Magic InstrumentDb
instrumentDbMagic = Serialize.Magic 'i' 'n' 's' 't'

-- | Time serialized, patches.
data InstrumentDb = InstrumentDb
    Time.UTCTime (Map.Map InstT.Name (Patch.Patch, Common.Common ()))

-- * instances

instance Serialize InstrumentDb where
    put (InstrumentDb a b) = put a >> put b
    get = InstrumentDb <$> get <*> get

instance Serialize (Common.Common ()) where
    put (Common.Common a b c d e f) =
        put a >> put b >> put c >> put d >> put e >> put f
    get = Common.Common <$> get <*> get <*> get <*> get <*> get <*> get

instance Serialize Patch.Patch where
    put (Patch.Patch a b c d e f) = put a >> put b >> put c
        >> put d >> put e >> put f
    get = Patch.Patch <$> get <*> get <*> get <*> get <*> get <*> get

instance Serialize Patch.InitializePatch where
    put (Patch.InitializeMidi a) = putTag 0 >> put a
    put (Patch.InitializeMessage a) = putTag 1 >> put a
    put Patch.NoInitialization = putTag 2
    get = do
        tag <- getTag
        case tag of
            0 -> get >>= \a -> pure (Patch.InitializeMidi a)
            1 -> get >>= \a -> pure (Patch.InitializeMessage a)
            2 -> pure Patch.NoInitialization
            _ -> badTag "Patch.InitializePatch" tag

instance Serialize Patch.Keymap where
    put (Patch.UnpitchedKeymap a) = putTag 0 >> put a
    put (Patch.PitchedKeymap (Patch.Pitched a b c d)) =
        putTag 2 >> put a >> put b >> put c >> put d
    get = do
        tag <- getTag
        case tag of
            0 -> Patch.UnpitchedKeymap <$> get
            -- Before pitchedNaturalKey, default it to the bottom of the range.
            1 -> do
                (a, b, c) <- (,,) <$> get <*> get <*> get
                pure $ Patch.PitchedKeymap $ Patch.Pitched a b c 0
            2 -> fmap Patch.PitchedKeymap $
                Patch.Pitched <$> get <*> get <*> get <*> get
            _ -> badTag "Patch.Keymap" tag

instance Serialize Patch.Keyswitch where
    put (Patch.Keyswitch a) = putTag 0 >> put a
    put (Patch.ControlSwitch a b) = putTag 1 >> put a >> put b
    put (Patch.Aftertouch a) = putTag 2 >> put a
    get = do
        tag <- getTag
        case tag of
            0 -> Patch.Keyswitch <$> get
            1 -> Patch.ControlSwitch <$> get <*> get
            2 -> Patch.Aftertouch <$> get
            _ -> badTag "Patch.Keyswitch" tag

-- Define it here rather than in Patch, or else it doesn't see the Keyswitch
-- instance.
deriving instance Serialize Patch.ModeMap
