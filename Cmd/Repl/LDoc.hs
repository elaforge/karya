-- Copyright 2026 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

-- | Get documentation.
module Cmd.Repl.LDoc where
import qualified Data.Text.Lazy as Lazy
import qualified Data.Text as Text
import qualified Data.Text.IO as Text.IO

import qualified Util.Html as Html
import qualified Cmd.CallDoc as CallDoc
import qualified Cmd.Cmd as Cmd
import qualified Cmd.Selection as Selection

import qualified Derive.Derive as Derive

import           Global


get :: Cmd.CmdL Text
get = Lazy.toStrict . CallDoc.docText <$> track

equal :: CallDoc.SymbolName -> Cmd.CmdL Text
equal name = find (\sym _call -> sym == name)

like :: Text -> Cmd.CmdL Text
like pattern = find $ \sym (Derive.CallName call) ->
    pattern `Text.isInfixOf` sym || pattern `Text.isInfixOf` call

find :: (CallDoc.SymbolName -> Derive.CallName -> Bool) -> Cmd.CmdL Text
find matches  = Lazy.toStrict . CallDoc.docText
    . CallDoc.filterCalls matches <$> track

-- | Write HTML documentation for the selected track to
-- @build/derive_doc.html@.
htmlDoc :: Cmd.CmdL ()
htmlDoc = do
    get <- track
    appDir <- Cmd.gets (Cmd.configAppDir . Cmd.stateConfig)
    hstate <- liftIO $ Html.getHtmlState "haddock" appDir
    liftIO $ Text.IO.writeFile "build/derive_doc.html" $
        Html.unHtml $ CallDoc.docHtml hstate get

-- | Print a summary of bindings in scope, grouped by namespace and sorted by
-- shadow priority.  This is useful to see if your call is being shadowed.
--
-- If the same call shows up twice it may mean you imported the same module
-- twice.
bindingsEqual :: CallDoc.SymbolName -> Cmd.CmdL Text
bindingsEqual name = findBindings (==name)

findBindings :: (CallDoc.SymbolName -> Bool) -> Cmd.CmdL Text
findBindings matches = CallDoc.bindingsText
    . CallDoc.filterCalls (\sym _call -> matches sym) <$> track

track :: Cmd.CmdL CallDoc.Document
track = do
    (blockId, _, trackId, _) <- Selection.getInsert
    CallDoc.track blockId trackId
