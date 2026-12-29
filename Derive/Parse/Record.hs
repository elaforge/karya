-- Copyright 2022 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

module Derive.Parse.Record where
import qualified Data.Char as Char
import qualified Data.Text as Text

import qualified Util.P as P
import qualified Util.ParseM as ParseM
import qualified Derive.DeriveT as DeriveT
import qualified Derive.Expr as Expr
import qualified Derive.Parse as Parse
import qualified Derive.ShowVal as ShowVal

import           Global


type Parser a = P.Parser a

data RVal = Record Record | Val DeriveT.Val
    deriving (Show)

type Record = [(Text, RVal)]

list :: [DeriveT.Val] -> RVal
list = Val . DeriveT.VList

pRval :: Parser RVal
pRval = Record <$> pRecord
    <|> Val . DeriveT.VList <$> pList
    <|> Val <$> pVal

pVal :: Parser DeriveT.Val
pVal = Parse.pVal Parse.UnquotedStrict

type Indent = Int

unRval :: RVal -> [Text]
unRval = \case
    Record rec -> unRecord rec
    Val (DeriveT.VList vals) ->
        ["[" <> Text.intercalate ", " (map unVal vals) <> "]"]
    Val a -> [unVal a]

-- | Like 'ShowVal.showVal', but that leaves strings unquoted if 'Parse.pVal'
-- can parse them with 'Parse.UnquotedLoose', while 'pVal' is more strict.
unVal :: DeriveT.Val -> Text
unVal = \case
    DeriveT.VStr (Expr.Str str)
        | Right (DeriveT.VStr (Expr.Str parsed)) <- ParseM.parse pVal str
        , parsed == str -> str
        | otherwise -> unSingleQuoteString str
    val -> ShowVal.showVal val

unRecord :: Record -> [Text]
unRecord = \case
    [] -> ["{}"]
    [(k, Val v)] ->
        [mconcat $ ["{", k, ": "] ++ unRval (Val v) ++ ["}"]]
    (k, v) : fields ->
        unField "{" (k, v) ++ concatMap (unField ",") fields ++ ["}"]
    where
    -- Some shenanigans to unwrap single val or single element records.
    -- It's probably inconsistent and broken, but only needs to work
    -- in one specific case.
    unField delim (k, v) = case v of
        Val v -> [mconcat $ key ++ [" "] ++ unRval (Val v)]
        Record [(k2, v2)] -> [mconcat $ key ++ [" "] ++ unRecord [(k2, v2)]]
        Record fields -> mconcat key : map (indent <>) (unRecord fields)
        where key = [delim, " ", k, ":"]
    indent = "    "

unSingleQuoteString :: Text -> Text
unSingleQuoteString t = "'" <> Text.replace "'" "''" t <> "'"

pRecord :: Parser Record
pRecord =
    between '{' '}' $ P.sepBy (lexeme pEntry) (lexeme (P.char ','))
    where
    pEntry = (,) <$> (lexeme pWord <* lexeme (P.char ':')) <*> pRval

pWord :: Parser Text
pWord = P.takeWhile1 $ \c -> any ($c)
    [ Char.isAsciiLower, Char.isAsciiUpper, Char.isDigit
    , (`elem` ("-_" :: [Char]))
    ]

pList :: Parser [DeriveT.Val]
pList = between '[' ']' $ P.sepBy (lexeme pVal) (lexeme (P.char ','))

-- * util

between :: Char -> Char -> Parser a -> Parser a
between pre post = P.between (lexeme (P.char pre)) (lexeme (P.char post))

lexeme :: Parser a -> Parser a
lexeme = (<* spaces)

-- | Unlike 'Parse.spaces', this skips any newline, even if the next line isn't
-- indented.
spaces :: Parser ()
spaces = Parse.emptyLines *> Parse.spacesToEol
