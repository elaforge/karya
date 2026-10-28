-- Copyright 2013 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

{- | Simple command-line tool to connect to the sequencer and send a single
    cmd.  It's a cmdline version of "App.Repl".
-}
module App.Send where
import qualified Control.DeepSeq as DeepSeq
import qualified Data.Text as Text
import qualified Data.Text.IO as Text.IO
import qualified Data.Time as Time

import qualified GHC.IO.Encoding as Encoding
import qualified System.Console.GetOpt as GetOpt
import qualified System.Environment as Environment
import qualified System.Exit as Exit
import qualified System.Exit

import qualified Text.Printf as Printf

import qualified Util.Strings as Strings
import qualified App.ReplProtocol as ReplProtocol

import           Global


data Flag = Help | Timing | NoServerOk
    deriving (Eq, Show)

options :: [GetOpt.OptDescr Flag]
options =
    [ GetOpt.Option [] ["help"] (GetOpt.NoArg Help) "display usage"
    , GetOpt.Option [] ["timing"] (GetOpt.NoArg Timing)
        "show cmd completion time"
    , GetOpt.Option [] ["no-server-ok"] (GetOpt.NoArg NoServerOk)
        "not an error if I can't connect to the server"
    ]

main :: IO ()
main = ReplProtocol.initialize $ do
    Encoding.setLocaleEncoding Encoding.utf8
    args <- Environment.getArgs
    (flags, args) <- case GetOpt.getOpt GetOpt.Permute options args of
        (flags, args, []) -> pure (flags, args)
        (_, _, errs) -> usage $ "flag errors:\n" ++ unlines errs
    when (Help `elem` flags) (usage "usage:")
    when (null args) (usage "usage:")

    case map txt args of
        ["query-save"] ->
            ReplProtocol.querySaveFile ReplProtocol.defaultAddr >>= \case
                Nothing -> Exit.die "no socket to seq"
                Just Nothing -> Exit.die "no save file"
                Just (Just fname) -> putStrLn fname
        args -> mapM_ (run flags) =<< process args
    where
    process = substitute . map Text.strip . Text.splitOn ";" . Text.unwords
    usage msg = do
        putStrLn $ "ERROR: " ++ Strings.strip msg
        putStrLn "usage: send [ flags ] cmd ..."
        let doc = "Cmds are split on ;.  If a cmd has a %s in it, then read\
                \ from stdin, and replace the %s with stdin quoted as a string."
        putStr (GetOpt.usageInfo doc options)
        System.Exit.exitFailure

run :: [Flag] -> Text -> IO ()
run flags cmd
    | Timing `elem` flags = do
        Text.IO.putStrLn $ "send: " <> cmd
        (response, time) <- timed $ query cmd
        Printf.printf "%s - %.3f\n" (Text.unpack response) time
    | otherwise = do
        response <- query cmd
        unless (Text.null response) $
            Text.IO.putStrLn response
    where
    query = ReplProtocol.queryCmdSimple ReplProtocol.defaultAddr
        (NoServerOk `elem` flags)

substitute :: [Text] -> IO [Text]
substitute args
    | any ("%s" `Text.isInfixOf`) args = do
        content <- Text.IO.getContents
        pure $ map (Text.replace "%s" (showt content)) args
    | otherwise = pure args

timed :: DeepSeq.NFData a => IO a -> IO (a, Double)
timed action = do
    start <- now
    result <- action
    () <- pure $ DeepSeq.rnf result
    end <- now
    pure (result, realToFrac (end - start))

now :: IO Time.DiffTime
now = fmap Time.utctDayTime Time.getCurrentTime
