-- Copyright 2013 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

{-# LANGUAGE CPP #-}
-- | Tracklang parsers.  Many of the parsers in here should be inverses of
-- the 'ShowVal.ShowVal' class.
module Derive.Parse (
    commentRemove, comment
    , parseExpr
    , parseExprRaw -- exported for benchmark
    , parseVal, parseAttrs, parseNum, parseCall
    , lex1, lex, splitPipeline, joinPipeline
    , unparsedCall
    , UnquotedString(..)

    -- * parsers
    , Parser
    , lexeme, pPipe, pExpr, pPcontrolRef, pIdentifier, pSymbol
    -- * expand macros
    , expandMacros
    -- * for Parse.Ky
    , pVal
    , pUnparsedExpr, pNullCall, pSingleQuoteString
    , pEqualGeneric
    , emptyLines, spaces, spacesToEol, isWhitespace, isWordChar
#ifdef TESTING
    , module Derive.Parse
#endif
) where
import           Prelude hiding (lex)
import qualified Data.HashMap.Strict as HashMap
import qualified Data.IORef as IORef
import qualified Data.List as List
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Text as Text

import qualified System.IO.Unsafe as Unsafe

import qualified Util.Lists as Lists
import qualified Util.P as P
import           Util.P ((<?>))
import qualified Util.ParseM as ParseM

import qualified Derive.Attrs as Attrs
import qualified Derive.DeriveT as DeriveT
import qualified Derive.Expr as Expr
import qualified Derive.ScoreT as ScoreT
import qualified Derive.ShowVal as ShowVal
import qualified Derive.Symbols as Symbols

import qualified Perform.Signal as Signal
import qualified Ui.Id as Id

import           Global


type Parser a = ParseM.Parser a

-- | The comment for tracklang is --, but if an event starts with this comment,
-- the whole event is ignored.  A normal comment would mean the event exists,
-- but has no expression.
commentRemove :: Text
commentRemove = "--|"

comment :: Text
comment = "--"

{- | Hacky memo table for 'parseExpr'.  There are many small exprs, and
    most of them are the the same, so we can save a lot of parsing time,
    and probably memory too since they will be interned.

    It would be more elegant and probably faster to put the memo directly in
    the Ui.Event, but this would introduce a giant dependency loop from
    low level Ui.Event up to DeriveT.Val.  At the least, it would go
    Ui.Event -> Events.Events -> Ui.State -> Ui.M -> Cmd.M, which means either
    a type parameter would have to propagate that far, or a SOURCE import would
    include that much.
-}
{-# NOINLINE memoTable #-}
memoTable :: IORef.IORef (HashMap Text (Either Text DeriveT.Expr))
memoTable = Unsafe.unsafePerformIO (IORef.newIORef mempty)

parseExpr :: Text -> Either Text DeriveT.Expr
parseExpr str
    -- micro-optimize, but probably irrelevant
    | Text.null str = Right $ Expr.call0 "" :| []
    | otherwise = Unsafe.unsafePerformIO $ do
        -- readIORef must be in the same unsafePerformIO as lookup, so it
        -- depends on str, so ghc can't float it out.
        table <- IORef.readIORef memoTable
        case HashMap.lookup str table of
            Just expr -> pure expr
            Nothing -> do
                let expr = parseExprRaw str
                -- With concurrent access this can duplicate work, but since
                -- it's a cache that should be fine.  Also I don't do a strict
                -- modify, it probably makes no difference but the theory is to
                -- spend minimal time adding the entry, and the next call will
                -- force the thunk.
                IORef.modifyIORef memoTable (HashMap.insert str expr)
                pure expr

{-# SCC parseExprRaw #-}
parseExprRaw :: Text -> Either Text DeriveT.Expr
parseExprRaw = parse (pExpr True)

-- | Parse a single Val.
{-# SCC parseVal #-}
parseVal :: Text -> Either Text DeriveT.Val
parseVal = ParseM.parse1 (lexeme (pVal UnquotedLoose))

-- | Parse attributes in the form +a+b.
parseAttrs :: String -> Either Text Attrs.Attributes
parseAttrs = parse pAttributes . Text.pack

-- | Parse a number or hex code, without a type suffix.
parseNum :: Text -> Either Text Signal.Y
parseNum = ParseM.parse1 (lexeme (P.try pHex <|> pUntypedNum))

-- | Extract only the call part of the text.
parseCall :: Text -> Maybe Text
parseCall text = case parseExprRaw text of
    Right expr -> case NonEmpty.last expr of
        Expr.Call (Expr.Symbol call) _ -> Just call
    _ -> Nothing

parse :: Parser a -> Text -> Either Text a
parse p = ParseM.parse1 (spaces >> p)

-- * lex

-- | Lex out a single expression.  This isn't really a traditional lex, because
-- it will extract a whole parenthesized expression instead of a token.  Also,
-- this leaves on trailing whitespace, so you can concatenate the lexed out
-- words and get the original input back.
lex1 :: Text -> (Text, Text)
lex1 text = case parse ((,) <$> pLex1 <*> P.takeRest) text of
    Right ((), rest) ->
        (Text.take (Text.length text - Text.length rest) text, rest)
    Left _ -> (text, "")

-- | Like 'lex1', but get all of them.
lex :: Text -> [Text]
lex text
    | Text.null pre = []
    | Text.null post = [pre]
    | otherwise = pre : lex post
    where
    (pre, post) = lex1 text

-- | Take an expression and lex it into words, where each sublist corresponds
-- to one expression in the pipeline.  Like 'lex1', this corresponds to call
-- name and arguments, not tokens.  The final word could be a comment.
--
-- This preserves trailing spaces on the words, because track editors use that
-- to infer edits in progress.
splitPipeline :: Text -> [[Text]]
splitPipeline =
    Lists.mapTail (drop 1) . Lists.splitBefore ((=="|") . Text.strip) . lex

joinPipeline :: [[Text]] -> Text
joinPipeline =
    mconcat . List.intercalate [" | "] . map (Lists.mapLast Text.stripEnd)

-- | This returns () on success and the caller will see how many chars were
-- consumed.  The input may be incomplete, since it's being edited, so an
-- unclosed string or paren falls back to a plain word.
pLex1 :: Parser ()
pLex1 =
    (P.try str <|> P.try parens <|> void pEqualOperator <|> unparsed
            <|> pComment <|> word)
        *> P.skipWhile isWhitespace
    where
    str = void pSingleQuoteString
    parens = do
        void $ P.char '('
        void $ P.many $ parens <|> str <|> void (P.takeWhile1 contentChar)
        void $ P.char ')'
    word = P.skipWhile (\c -> c /= '(' && isWordChar c)
    contentChar c = c /= '(' && c /= ')' && c /= '\''
    unparsed = P.string (Expr.unsym unparsedCall)
        *> P.skipWhile (\c -> c /= '|' && c /= ')')
    pComment = P.string comment *> P.skipWhile (const True)

-- * expand macros

-- | Map the identifiers after a \"\@\" through the given function.  Used
-- to implement ID macros for the REPL.
--
-- A macro looks like \@valid-id-chars.
expandMacros :: (Text -> Text) -> Text -> Either Text Text
expandMacros replacement text
    | not $ "@" `Text.isInfixOf` text = Right text
    | otherwise = ParseM.parse1 (pMacros replacement) text

pMacros :: (Text -> Text) -> Parser Text
pMacros replace = do
    chunks <- P.some $ pMacro replace <|> pChunk
        <|> (("\""<>) . (<>"\"") <$> pHsString)
    pure $ mconcat chunks
    where
    pChunk = P.takeWhile1 (\c -> c /= '"' && c /= '@')

pMacro :: (Text -> Text) -> Parser Text
pMacro replacement = do
    void $ P.char '@'
    replacement <$> (unbackslash <$> bareString)
    where
    -- Strip escaped quotes, because 'show' will turn it back into haskell
    -- and re-add them.  This will mess up all the other zillion backslash
    -- features in haskell strings, but I probably won't use those.  'pStr'
    -- would be simpler, but since it's for the REPL, I feel like haskell-ish
    -- strings will be less error-prone.
    unbackslash = txt . strip . untxt
        where
        strip ('\\':c:cs) = c : strip cs
        strip (c:cs) = c : strip cs
        strip [] = []
    bareString = P.takeWhile1 (\c -> Id.isIdChar c || c == '/')

pHsString :: Parser Text
pHsString = P.between (P.char '"') (P.char '"') $ mconcat <$> P.many chunk
    where
    chunk = (P.char '\\' >> Text.cons '\\' <$> P.takeP Nothing 1)
        <|> P.takeWhile1 (\c -> c /= '"' && c /= '\\')

-- * toplevel parsers

pExpr :: Bool -> Parser DeriveT.Expr
pExpr toplevel = (:|) <$> call <*> P.many (pPipe *> call)
    where
    -- This always matches, because pNullCall always matches.
    call = pToplevelCall toplevel

-- | A toplevel call has a few special syntactic forms, other than the plain
-- @call arg arg ...@ form parsed by 'pCall'.
pToplevelCall :: Bool -> Parser DeriveT.Call
pToplevelCall toplevel =
    pUnparsedExpr <|> P.try pEqual <|> pCall toplevel <|> pNullCall

-- | Parse a 'unparsedCall'.
pUnparsedExpr :: Parser DeriveT.Call
pUnparsedExpr = do
    void $ P.string $ Expr.unsym unparsedCall
    text <- P.takeWhile $ \c -> c /= '|' && c /= ')'
    let arg = Expr.Str $ Text.strip $ stripComment text
    pure $ Expr.Call unparsedCall [Expr.Literal $ DeriveT.VStr arg]
    where
    -- Normally comments are considered whitespace by 'spacesToEol'.  Normal
    -- tokenization is suppressed for 'unparsedCall' so that doesn't happen,
    -- but I still want to allow comments, for consistency.
    stripComment = fst . Text.breakOn comment

-- | This is a magic call name that suppresses normal parsing.  Instead, the
-- rest of the event expression is passed as a string.  The only characters
-- that can't be used are ) and |, so an unparsed call can still be included in
-- a sub expression.
unparsedCall :: Expr.Symbol
unparsedCall = "!"

pPipe :: Parser ()
pPipe = void $ lexeme (P.char '|')

pEqual :: Parser (Expr.Call DeriveT.Val)
pEqual = do
    (lhs, sym, rhs) <- pEqualGeneric (lexeme pTerm)
    pure $ Expr.Call Symbols.equal $
        literal lhs : rhs ++ maybe [] (:[]) (literal <$> sym)
    where literal = Expr.Literal . DeriveT.VStr

pEqualGeneric :: Parser a -> Parser (Expr.Str, Maybe Expr.Str, [a])
pEqualGeneric rhsTerm = do
    lhs <- (Expr.unstr <$> pStr) <|> (Expr.unsym <$> pSymbol True)
    spaces
    mbSym <- pEqualOperator
    spaces
    rhs <- P.some rhsTerm
    pure (Expr.Str lhs, Expr.Str . Text.singleton <$> mbSym, rhs)

pEqualOperator :: Parser (Maybe Char)
pEqualOperator =
    P.char '=' *> P.optional (P.satisfy (`elem` mergeSymbols))

-- | Valid symbols after =.  This should correspond to the keys in
-- Equal.symbolToMerge.  It could have more symbols, but then that syntax
-- becomes unavailable.  E.g. previously % was in the list, but then
-- @x=%control@ has to be written @x = %control@.
mergeSymbols :: [Char]
mergeSymbols = "-+*@"

pCall :: Bool -> Parser (Expr.Call DeriveT.Val)
pCall toplevel = Expr.Call
    <$> lexeme (pSymbol toplevel)
    <*> lexeme (P.option [] ((:) <$> pTerm <*> P.many term))
    where
    -- The try is because the space may be trailing space or a comment.
    term = P.try (spaces1 *> pTerm)

pNullCall :: Parser (Expr.Call a)
pNullCall = pure (Expr.Call "" []) <?> "null call"

-- | Any word in call position is considered a Str.  This means that
-- you can have calls like @4@ and @>@, which are useful names for notes or
-- ornaments.
pSymbol :: Bool -- ^ A call at the top level can allow a ).
    -> Parser Expr.Symbol
pSymbol toplevel = Expr.Symbol <$> pWord toplevel

pWord :: Bool -> Parser Text
pWord toplevel =
    P.takeWhile1 (if toplevel then isToplevelWordChar else isWordChar)

pTerm :: Parser (Expr.Term DeriveT.Val)
pTerm = Expr.Literal <$> pVal UnquotedLoose <|> Expr.ValCall <$> pSubCall
    <?> "term"

pSubCall :: Parser (Expr.Call DeriveT.Val)
pSubCall = P.between (P.char '(') (P.char ')') (pCall False)

pVal :: UnquotedString -> Parser DeriveT.Val
pVal unquoted =
    DeriveT.VAttributes <$> pAttributes
    -- The trys are because - and digits can start a hex, a number, or an
    -- unquoted string.
    <|> DeriveT.num <$> P.try pHex
    <|> DeriveT.VSignal . fmap Signal.constant <$> P.try pNum
    <|> DeriveT.VStr <$> pStr
    <|> DeriveT.VControlRef <$> pControlRef
    <|> DeriveT.VPControlRef <$> pPcontrolRef
    <|> DeriveT.VQuoted <$> pQuoted
    <|> (P.char '_' >> pure DeriveT.VNotGiven)
    <|> (P.char ';' >> pure DeriveT.VSeparator)
    <|> DeriveT.VStr <$> pUnquotedStr unquoted

pNum :: Parser (ScoreT.Typed Signal.Y)
pNum = do
    num <- pUntypedNum
    let suffix (typ, suf) = P.string suf >> pure typ
    typ <- P.choice $ map suffix codes
    pure $ ScoreT.Typed typ num
    where
    codes = zip ScoreT.allTypes $ map ScoreT.typeToCode ScoreT.allTypes

pUntypedNum :: Parser Signal.Y
pUntypedNum = P.try pRatio <|> ParseM.pFloat
    -- It may seem as if this should include pHex, but I don't want it
    -- for pNum, because none of the type codes make sense for a 0-1
    -- normalized value.

pRatio :: Parser Signal.Y
pRatio = do
    sign <- P.option '+' (P.satisfy (\c -> c == '+' || c == '-'))
    num <- ParseM.pNat
    void $ P.char '/'
    denom <- ParseM.pNat
    pure $ (if sign == '-' then -1 else 1)
        * fromIntegral num / fromIntegral denom

-- | Parse numbers of the form @`0x`00@ or @0x00@, with an optional @-@ prefix
-- for negation.
pHex :: Parser Signal.Y
pHex = do
    sign <- P.option 1 (P.char '-' >> pure (-1))
    void $ P.string ShowVal.hexPrefix <|> P.string "0x"
    let higit c = '0' <= c && c <= '9' || 'a' <= c && c <= 'f'
    c1 <- P.satisfy higit
    c2 <- P.satisfy higit
    pure $ fromIntegral (parseHex c1 c2) / 0xff * sign

parseHex :: Char -> Char -> Int
parseHex c1 c2 = higit c1 * 16 + higit c2
    where
    higit c
        | '0' <= c && c <= '9' = fromEnum c - fromEnum '0'
        | otherwise = fromEnum c - fromEnum 'a' + 10

-- | A string is anything between single quotes.  A single quote itself is
-- represented by two single quotes in a row.
pStr :: Parser Expr.Str
pStr = Expr.Str <$> pSingleQuoteString

pSingleQuoteString :: Parser Text
pSingleQuoteString = do
    chunks <- P.some $
        P.between (P.char '\'') (P.char '\'') (P.takeWhile (/='\''))
    pure $ Text.intercalate "'" chunks

-- There's no particular reason to restrict attrs to idents, but this will
-- force some standardization on the names.
pAttributes :: Parser Attrs.Attributes
pAttributes = P.char '+'
    *> (Attrs.attrs <$> P.sepBy (pIdentifier False "+") (P.char '+'))

pControlRef :: Parser DeriveT.ControlRef
pControlRef = do
    void $ P.char '%'
    control <- ScoreT.Control <$> P.option "" (pIdentifier False ",")
    deflt <- P.optional (P.char ',' >> pNum)
    pure $ DeriveT.Ref control (fmap Signal.constant <$> deflt)
    <?> "control"

-- | Unlike 'pControlRef', this doesn't parse a comma and a default value,
-- because pitches don't have literals.  Instead, use the @#@ val call.
pPcontrolRef :: Parser DeriveT.PControlRef
pPcontrolRef = DeriveT.Ref <$> pPcontrol <*> pure Nothing
    where
    pPcontrol = do
        void $ P.char '#'
        ScoreT.PControl <$> pIdentifier True ""
        <?> "pitch control"

pQuoted :: Parser DeriveT.Quoted
pQuoted =
    P.between (P.string "\"(") (P.char ')') (DeriveT.Quoted <$> pExpr False)

data UnquotedString = UnquotedStrict | UnquotedLoose deriving (Eq, Show)

-- | Symbols can have anything in them but they have to start with a letter.
-- This means special literals can start with wacky characters and not be
-- ambiguous.
--
-- This should be a superset of what 'pIdentifier' will accept, so if IDs use
-- 'pIdentifier' and 'Id.validSymbol', they will also be parseable without
-- quotes.
pUnquotedStr :: UnquotedString -> Parser Expr.Str
pUnquotedStr unquoted = do
    sym <- Text.cons
        <$> P.satisfy ShowVal.isUnquotedHead
        <*> P.takeWhile (case unquoted of
            UnquotedLoose -> isWordChar
            UnquotedStrict -> \c -> range 'a' 'z' c || range 'A' 'Z' c
                || range '0' '9' c || c == '-' || c == '.')
    -- If I have an unbalanced quote, it may parse as an unquoted string with
    -- a quote in it, which is confusing.  So let's outlaw that.
    when ("'" `Text.isInfixOf` sym) $
        fail $ "quote in unquoted string: " <> show sym
    pure $ Expr.Str sym
    where
    range x y c = x <= c && c <= y

-- | Identifiers are somewhat more strict than usual.  They must be lowercase,
-- and the only non-letter allowed is hyphen.  This means words must be
-- separated with hyphens, and leaves me free to give special meanings to
-- underscores or caps if I want.
--
-- @until@ gives additional chars that stop parsing, for idents that are
-- embedded in another lexeme.
pIdentifier :: Bool -> String -> Parser Text
pIdentifier nullOk until = do
    ident <- (if nullOk then P.takeWhile else P.takeWhile1)
        (\c -> not $ c `elem` until || c == ' ' || c == '\n' || c == '\t'
            || c == '|' || c == '=' || c == ')')
        -- Newlines and tabs are forbidden from track and block titles and
        -- events, but can occur in ky files.
    -- This forces identifiers to be separated with spaces, except with | and
    -- =.  Otherwise @sym>inst@ is parsed as a call @sym >inst@, which I don't
    -- want to support.
    unless ((nullOk && Text.null ident) || Id.validSymbol ident) $
        fail $ "invalid chars in identifier, expected "
            <> untxt Id.symbolDescription <> ": " <> show ident
    pure ident

-- | A word is as permissive as possible, and is terminated by whitespace.
-- That's because this determines how calls are allowed to be named, and for
-- expressiveness it's nice to use symbols.  For example, the slur call is just
-- @(@.
--
-- At the toplevel, any character is allowed except @=@, which lets me write
-- 'pEqual' expressions without spaces.  In sub calls, @)@ is not allowed,
-- because then I couldn't tell where the sub call expression ends, e.g. @())@.
-- However, @(()@ is fine, even though it looks weird.
--
-- I could get rid of the toplevel distinction by not allowing ) in calls
-- even at the toplevel, but I have @ly-(@ and @ly-)@ calls and I kind of like
-- how those look.  I guess it's a crummy justification, but no need to change
-- it unless toplevel gives more more trouble.
isToplevelWordChar :: Char -> Bool
isToplevelWordChar c = ShowVal.isUnquotedBody c
    && c /= ';' -- This is so the ; separator can appear anywhere.
    -- TODO remove it when I remove VSeparator

-- | Anything except whitespace, "=);"
isWordChar :: Char -> Bool
isWordChar c = isToplevelWordChar c && c /= ')'

lexeme :: Parser a -> Parser a
lexeme = (<* spaces)

-- | Skip spaces, including a newline as long as the next line, skipping empty
-- lines, is indented.
spaces :: Parser ()
spaces = do
    spacesToEol
    P.option () $ P.try $ do
        void $ P.char '\n'
        emptyLines
        -- The next non-empty line has to be indented.
        void $ P.satisfy isWhitespace
        P.skipWhile isWhitespace

-- | Like 'spaces', but require a space at the beginning.
spaces1 :: Parser ()
spaces1 = P.char ' ' *> spaces

-- | Skip lines with only whitespace or comments.
emptyLines :: Parser ()
emptyLines = P.skipMany $ P.try $ spacesToEol >> P.char '\n'

spacesToEol :: Parser ()
spacesToEol = do
    P.skipWhile isWhitespace
    start <- P.option "" (P.string comment)
    unless (Text.null start) $
        P.skipWhile (/= '\n')

isWhitespace :: Char -> Bool
isWhitespace c = c == ' ' || c == '\t'
