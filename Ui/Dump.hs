-- Copyright 2013 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

{- | Support for testing the GUI.

    There is a function 'Ui.BlockC.dump', which emits a sexpr-like set of
    key-value pairs representing its current state.  Tests can then check this
    dump for certain expected values.

    Example input: @key1 val1 key2 (subkey1 subval1)@

    Flattened output: @[("key1", "val1"), ("key2.subkey1", "subval1")]@
-}
module Ui.Dump where
import qualified Control.Applicative as Applicative
import qualified Data.Text as Text

import qualified Util.Lists as Lists
import qualified Util.P as P
import qualified Util.ParseM as ParseM

import           Global


type Dump = [(String, String)]

newtype Tree = Tree [(String, Val)] deriving (Show)
data Val = Val String | Sub Tree deriving (Show)

parse :: String -> Either Text Dump
parse = fmap flatten . ParseM.parse1 pTree . Text.pack

flatten :: Tree -> Dump
flatten (Tree pairs) = concatMap (go []) pairs
    where
    go prefix (key, Val val) = [(flattenKey (key:prefix), val)]
    go prefix (key, Sub (Tree subs)) = concatMap (go (key:prefix)) subs
    flattenKey = Lists.join "." . reverse

pTree :: ParseM.Parser Tree
pTree = Tree <$> Applicative.many pPair

pPair :: ParseM.Parser (String, Val)
pPair = (,) <$> lexeme pWord <*> lexeme (pSub <|> pVal)
    where lexeme p = p <* P.space

pSub :: ParseM.Parser Val
pSub = Sub <$> P.between (P.char '(') (P.char ')') pTree

pVal :: ParseM.Parser Val
pVal = Val <$> pWord

pWord :: ParseM.Parser String
pWord = Text.unpack <$> (pStr <|> P.takeWhile1 (`notElem` (" ()" :: [Char])))

pStr :: ParseM.Parser Text
pStr = P.between (P.char '"') (P.char '"')
        (mconcat <$> Applicative.many str)
    where
    str = do
        chunk <- P.takeWhile (\c -> c /= '"' && c /= '\\')
        quoted <- P.option "" (P.string "\\\"" <|> P.string "\\\\")
        let res = chunk <> Text.drop 1 quoted
        if Text.null res then Applicative.empty else pure res
