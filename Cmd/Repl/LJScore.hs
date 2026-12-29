-- Copyright 2024 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

-- | Functions to integrate javanese text score.
module Cmd.Repl.LJScore (
    module Cmd.Repl.LJScore
    , module Derive.JScore.T
    , module Derive.JScore.JScore
) where
import qualified Data.Text as Text

import qualified Cmd.Cmd as Cmd
import qualified Cmd.Create as Create
import qualified Derive.JScore.JScore as JScore
import           Derive.JScore.JScore (Config(..), defaultConfig)
import qualified Derive.JScore.T as T
import           Derive.JScore.T (Laras(..))

import           Global


integrateFile :: Config -> FilePath -> Cmd.CmdL Text
integrateFile config fname = JScore.integrateFile config fname >>= \case
    Left errors -> pure $ Text.unlines errors
    Right (mbToplevel, newBlocks) -> do
        whenJust mbToplevel (void . Create.view)
        pure $ Text.unwords (map pretty (maybe id (:) mbToplevel newBlocks))

loadCengkok :: T.Laras -> FilePath -> Cmd.CmdL Int
loadCengkok laras fname =
    Cmd.requireRight id =<< JScore.loadCengkok laras fname

barang :: Config
barang = defaultConfig
    { configLaras = Just T.PelogBarang
    -- , configToplevelInstruments =
    --     [Toplevel.Balungan, Toplevel.Gong, Toplevel.Peking Toplevel.Solo]
    , configInstruments = [T.GenderBarung, T.GenderPanerus, T.Gambang, T.Siter]
    }
