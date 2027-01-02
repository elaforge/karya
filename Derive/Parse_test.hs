-- Copyright 2013 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

module Derive.Parse_test where
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Text as Text
import qualified GHC.Stack as Stack

import qualified Derive.Attrs as Attrs
import qualified Derive.DeriveT as DeriveT
import           Derive.DeriveT (Ref(..), Val(..))
import qualified Derive.Expr as Expr
import           Derive.Expr (Call(..), Term(..))
import qualified Derive.Parse as Parse
import qualified Derive.ScoreT as ScoreT
import qualified Derive.ShowVal as ShowVal
import           Derive.TestInstances ()

import qualified Perform.Signal as Signal

import           Global
import           Util.Test


test_parse_expr :: Test
test_parse_expr = do
    let f = fmap NonEmpty.toList . Parse.parseExpr
        vsig = DeriveT.num
    equal (f "a | b") $ Right [Call "a" [], Call "b" []]
    equal (f "a | b | c") $ Right $ [Call "a" [], Call "b" [], Call "c" []]
    -- Any word in call position is a symbol.
    equal (f "4") $ Right [Call "4" []]
    equal (f "()") $ Right [Call "()" []]
    equal (f "4 4") $ Right [Call "4" [Literal (vsig 4)]]
    equal (f "4 (4)") $ Right [Call "4" [Expr.valCall "4" []]]
    -- So the only way to have a null call is a null expression.
    equal (f "") $ Right [Call "" []]

    equal (f "a") $ Right [Call "a" []]
    equal (f "a 42") $ Right [Call "a" [Literal (vsig 42)]]
    equal (f "a | ") $ Right [Call "a" [], Call "" []]

    equal (f "a | b = 4 | . sym %sig") $ Right
        [ Call "a" []
        , Call "=" (map Literal [VStr "b", vsig 4])
        , Call "." (map Literal [VStr "sym", VControlRef (Ref "sig" Nothing)])
        ]

    -- A toplevel symbol can have anything except =.
    equal (f "a|b\")") $ Right [Call "a|b\")" []]

    -- Subcalls, however, use a close paren to delimit.
    equal (f "a (b) c") $
        Right [Call "a" [Expr.valCall "b" [], Literal (VStr "c")]]
    equal (f "a (()") $
        Right [Call "a" [Expr.valCall "(" []]]
    -- Unbalanced parens.
    leftLike (f "a (b") "parse error"

    equal (f "") $ Right [Call "" []]
    equal (f "--") $ Right [Call "" []]
    equal (f "  a -- comment") $ Right [Call "a" []]
    equal (f "a 'b -- c'--d") $ Right [Call "a" [Literal (VStr "b -- c")]]

    equal (f "a ; b") $ Right
        [Call "a" [Literal VSeparator, Literal (VStr "b")]]

test_parse_expr_val_tokenization :: Test
test_parse_expr_val_tokenization = do
    let f = fmap NonEmpty.toList . Parse.parseExpr
    -- This is because of the spaces1 in pCall.  I want to force call
    -- arguments to be separated by spaces because otherwise "-1.1a" parses
    -- as two valid vals, which is confusing.
    -- TODO I wish for a better error than "expected eof" then
    leftLike (f "a -1.1a") "parse error"

test_show_val :: Test
test_show_val = do
    roundtrip "a b"
    roundtrip "a | b"
    roundtrip "a 4 | c 'd e' | f"
    roundtrip "a (b c)"
    roundtrip "a = b"
    roundtrip "a = 'hi there'"
    roundtrip "a =+ 4"
    roundtrip "a =+ 4 5"
    -- Only merge symbols go next to the =.
    roundtrip "a = 4 add"
    roundtrip "a = b c d"

roundtrip :: Stack.HasCallStack => Text -> Test
roundtrip t =
    rightEqual (Text.strip . ShowVal.showVal <$> Parse.parseExpr t) t

test_unparsed_call :: Test
test_unparsed_call = do
    let f = fmap NonEmpty.toList . Parse.parseExpr
        vsym = Literal . DeriveT.VStr
        nullCall = Call "" []
    equal (f "!<>\"('|") $ Right
        [Call Parse.unparsedCall [vsym "<>\"('"], nullCall]
    equal (f "hi \"(!blah)") $ Right
        [Call "hi" [Literal $ DeriveT.VQuoted $
            DeriveT.Quoted (Call "!" [vsym "blah"] :| [])]]
    -- ! takes precedence over =
    equal (f "!a=b") $ Right [Call "!" [vsym "a=b"]]
    -- But comments are still comments.
    equal (f "!'a' -- b") $ Right [Call "!" [vsym "'a'"]]

-- | Vals whose 'ShowVal.showVal' is the inverse of 'Parse.parseVal'.
invertibleVals :: [(Text, Maybe Val)]
invertibleVals =
    [ ("0", Just (DeriveT.num 0))
    , ("0.", Nothing)
    , (".2", Just (DeriveT.num 0.2))
    , ("1c", Just (DeriveT.constant ScoreT.Chromatic 1))
    , ("-1d", Just (DeriveT.constant ScoreT.Diatonic (-1)))
    , ("-.5d", Just (DeriveT.constant ScoreT.Diatonic (-0.5)))
    , ("42nn", Just (DeriveT.constant ScoreT.Nn 42))
    , ("1q", Nothing)

    , ("+", attrs [])
    , ("+a", attrs ["a"])
    , ("+a+b", attrs ["a", "b"])

    , ("sym", str "sym")
    , ("'-sym'", str "-sym")
    , ("'-'", str "-")
    , ("'-1'", str "-1")
    , ("'--x'", str "--x")
    , ("'a;b'", str "a;b")
    , ("'a)'", str "a)")
    , ("'space sym'", str "space sym")
    , ("'23'", str "23")
    , ("'quinn''s hat'", str "quinn's hat")
    , ("'it''s'", str "it's")
    , ("s!$_", str "s!$_")
    , ("'bad string", Nothing)
    , ("a'b", Nothing)

    , ("%", Just $ VControlRef $ Ref "" Nothing)
    , ("%sig", Just $ VControlRef $ Ref "sig" Nothing)
    , ("%sig,0", Just $ VControlRef $
        Ref "sig" (Just (ScoreT.untyped (Signal.constant 0))))
    , ("%sig,4s", Just $ VControlRef $ Ref "sig"
        (Just (ScoreT.Typed ScoreT.Real (Signal.constant 4))))
    , ("%sig,4q", Nothing)
    , ("%sig,", Nothing)

    , ("#", Just $ VPControlRef $ Ref "" Nothing)
    , ("#sig", Just $ VPControlRef $ Ref "sig" Nothing)

    , ("\"(a b)", Just $ VQuoted $ DeriveT.Quoted $
        Call (Expr.Symbol "a") [Literal (VStr "b")] :| [])
    , ("\"()", Just $ VQuoted $ DeriveT.Quoted $
        Call (Expr.Symbol "") [] :| [])
    , ("\"(a |)", Just $ VQuoted $ DeriveT.Quoted $
        Call "a" [] :| [Call "" []])

    , ("$bad", Nothing)
    , ("_", Just VNotGiven)
    , (";", Just VSeparator)
    ]
    where
    attrs = Just . VAttributes . Attrs.attrs
    str = Just . VStr

-- | Vals whose 'ShowVal.showVal' doesn't reproduce the parsed val.
noninvertibleVals :: [(Text, Maybe Val)]
noninvertibleVals =
    [ ("3/2", num ScoreT.Untyped 1.5)
    , ("-3/2", num ScoreT.Untyped (-1.5))
    , ("3/2d", num ScoreT.Diatonic 1.5)
    , ("0x00", num ScoreT.Untyped 0)
    , ("0xff", num ScoreT.Untyped 1)
    , ("-0xff", num ScoreT.Untyped (-1))
    , ("-sym", Just (VStr "-sym"))
    , ("-", Just (VStr "-"))
    ]
    where num typ = Just . DeriveT.constant typ

test_parse_val :: Test
test_parse_val = do
    let exprs = map ((,) True) invertibleVals
            ++ map ((,) False) noninvertibleVals
    forM_ exprs $ \(invertible, (expr, expected)) -> do
        let res = Parse.parseVal expr
        case (res, expected) of
            (Left err, Just expect) -> void $ failure $
                err <> ", expected " <> showt expect
            (Right val, Nothing) -> void $ failure $
                "shouldn't have parsed: " <> showt expr <> " -> " <> showt val
            (Right val, Just expect) -> do
                equal val expect
                when invertible $
                    void $ equal (ShowVal.showVal val) expr
            _ -> void $ success $ showt res <> " == " <> showt expected

test_parse_num :: Test
test_parse_num = do
    let f = Parse.parseNum
    equal (f "`0x`00") (Right 0)
    equal (f "`0x`ff") (Right 1)
    equal (f "-`0x`ff") (Right (-1))
    leftLike (f "`0x`000") "parse error"

test_p_equal :: Test
test_p_equal = do
    let eq a b = Right (Call "=" [Literal (VStr a), b])
        num = Literal . DeriveT.num
    let f = Parse.parse Parse.pEqual
    equal (f "a = b") (eq "a" (Literal (VStr "b")))
    equal (f "a=b") (eq "a" (Literal (VStr "b")))
    equal (f "a = 10") (eq "a" (num 10))
    equal (f "a = (b c)") (eq "a" (Expr.valCall "b" [VStr "c"]))
    equal (f "a] = 1") (eq "a]" (num 1))
    equal (f "a) = 1") (eq "a)" (num 1))
    equal (f ">a = 1") (eq ">a" (num 1))
    -- Quotes let you put '=' in the assignee.
    equal (f "'=>' = 1") (eq "=>" (num 1))
    equal (f ".-i = t") (eq ".-i" (Literal (VStr "t")))

    let eqSyms = Call "=" . map (Literal . VStr)
    equal (f "a = b c") $ Right (eqSyms ["a", "b", "c"])
    equal (f "i=+a") $ Right (eqSyms ["i", "a", "+"])
    equal (f "i =@ a b") $ Right (eqSyms ["i", "a", "b", "@"])

    leftLike (f "a = ()") "parse error"
    leftLike (f "a=") "unexpected end of input"

test_lex1 :: Test
test_lex1 = do
    let f = Parse.lex1
    equal (f "a b c") $ ("a ", "b c")
    equal (f "(a b) c") $ ("(a b) ", "c")
    equal (f "(a (b)) c") $ ("(a (b)) ", "c")
    equal (f "(a ')' (x) b) c") $ ("(a ')' (x) b) ", "c")
    equal (f "=y") ("=", "y")
    equal (f "y -- c") ("y ", "-- c")

    -- Incomplete parses get lexed.
    equal (f "1.") $ ("1.", "")
    equal (f "'hi") $ ("'hi", "")

test_lex :: Test
test_lex = do
    let f = Parse.lex
    equal (f "a b c") ["a ", "b ", "c"]
    equal (f "(a b) 'c d'") ["(a b) ", "'c d'"]
    equal (f "x = y") ["x ", "= ", "y"]
    equal (f "x=y") ["x", "=", "y"]
    equal (f "!a b") ["!a b"]

    equal (f "x = y -- c") ["x ", "= ", "y ", "-- c"]

test_split_pipeline :: Test
test_split_pipeline = do
    let f = Parse.splitPipeline
    equal (f "x | y") [["x "], ["y"]]
    equal (f "x=y") [["x", "=", "y"]]
    equal (f "x=y | y") [["x", "=", "y "], ["y"]]

test_split_pipeline_roundtrip :: Test
test_split_pipeline_roundtrip = do
    let f = Parse.joinPipeline . Parse.splitPipeline
    equal (f "x | y") "x | y"
    -- Spaces preserved in round-trip.
    equal (f "x=y | y") "x=y | y"
    equal (f "x = y | y") "x = y | y"
    equal (f "x | y -- c") "x | y -- c"

test_expand_macros :: Test
test_expand_macros = do
    let f = Parse.expandMacros (\s -> "(" <> s <> ")")
    equal (f "") (Right "")
    equal (f "hi") (Right "hi")
    leftLike (f "hi @") "parse error"
    equal (f "hi @a-b") (Right "hi (a-b)")
    equal (f "hi @a b") (Right "hi (a) b")
    equal (f "hi (Just @a/b)") (Right "hi (Just (a/b))")
    equal (f "hi [@b0, @b1]") (Right "hi [(b0), (b1)]")
    -- Doesn't substitute macros inside quotes.
    equal (f "hi \"@a\" there") (Right "hi \"@a\" there")
