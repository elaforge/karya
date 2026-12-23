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
import qualified Derive.JScore.Db as Db
import           Derive.JScore.Toplevel (Order)
import           Derive.JScore.JScore (Config(..), defaultConfig)
import qualified Derive.JScore.JScore as JScore
import qualified Derive.JScore.T as T
import           Derive.JScore.T (Laras(..))

import           Global


integrateFile :: Config -> FilePath -> Cmd.CmdL Text
integrateFile config fname = JScore.integrateFile config fname >>= \case
    Left errors -> pure $ Text.unlines errors
    Right (mbToplevel, newBlocks) -> do
        whenJust mbToplevel (void . Create.view)
        pure $ Text.unwords (map pretty (maybe id (:) mbToplevel newBlocks))

-- | Load a jscore file's blocks for the cengkok call in "Derive.C.Java.Java".
-- They are converted to the laras, and the ones that can't be are skipped.
-- Each block's 'Db.Tags' go in its 'Block.blockMeta', so the call can find
-- it.  Blocks previously loaded from the same file are replaced.  Block names
-- start with the file and line, so they are unique.
loadCengkok :: T.Laras -> FilePath -> Cmd.CmdL Text
loadCengkok laras fname = do
    entries <- Cmd.requireRight id =<< liftIO (Db.load fname)
    entries <- pure $ mapMaybe (Db.convertLaras laras) entries
    replaced <- JScore.integrateCengkok fname entries
    pure $ "replaced " <> showt replaced <> " cengkok blocks with "
        <> showt (length entries)

wilujeng :: Config
wilujeng = defaultConfig
    { configLaras = Just T.PelogBarang
    , configOrder = Just
        [ ("buko", T.Tanggung, Nothing)
        , ("ompak", T.Tanggung, Just (0, 3))
        , ("ompak", T.Dadi, Just (3, 8))
        , ("ngelik", T.Dadi, Nothing)
        , ("ompak", T.Dadi, Nothing)
        ]
    , configInstruments = [T.GenderBarung, T.GenderPanerus]
    }

orderPangkurNgrenas :: Order
orderPangkurNgrenas =
    [ ("ompak", T.Tanggung, Nothing)
    , ("ompak", T.Dadi, Nothing)
    , ("ngelik", T.Dadi, Nothing)
    , ("ompak", T.Dadi, Nothing)
    ]
