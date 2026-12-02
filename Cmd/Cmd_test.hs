-- Copyright 2026 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

module Cmd.Cmd_test where
import qualified Data.Map as Map

import qualified Cmd.Cmd as Cmd
import qualified Cmd.Instrument.MidiInst as MidiInst
import qualified Derive.DeriveTest as DeriveTest
import qualified Derive.REnv as REnv
import qualified Instrument.Common as Common
import qualified Ui.UiConfig as UiConfig
import qualified Ui.UiTest as UiTest

import           Global
import           Util.Test


test_resolve_instrument_environ :: Test
test_resolve_instrument_environ = do
    let db = UiTest.makeDb1 $
            MidiInst.environ "both" ("patch" :: Text) $
            MidiInst.environ "patch" ("patch" :: Text) $
            MidiInst.environ "unset" ("patch" :: Text) $
            MidiInst.namedPatch (-1, 1) "p" []
        UiConfig.Allocations allocs = DeriveTest.simpleAllocs [("i", "s/p")]
        setEnv alloc = alloc
            { UiConfig.allocConfig = (UiConfig.allocConfig alloc)
                { Common.configEnviron = REnv.fromList
                    [ ("both", REnv.toVal ("alloc" :: Text))
                    , ("alloc", REnv.toVal ("alloc" :: Text))
                    , ("unset", REnv.VNotGiven)
                    , ("unset-missing", REnv.VNotGiven)
                    ]
                }
            }
        resolve alloc = REnv.toMap . Common.configEnviron
            . Cmd.instCommonConfig <$> Cmd.resolveInstrument db alloc
        str = REnv.VStr
    -- The allocation overrides the patch, and keys from both are kept.
    -- VNotGiven deletes the patch's key, and is not left in the environ even
    -- if there was nothing to delete.
    equal (resolve . setEnv <$> Map.lookup "i" allocs) $ Just $ Right $
        Map.fromList
            [ ("alloc", str "alloc"), ("both", str "alloc")
            , ("patch", str "patch")
            ]
