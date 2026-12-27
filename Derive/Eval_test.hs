-- Copyright 2014 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

module Derive.Eval_test where
import qualified Cmd.Instrument.CUtil as CUtil
import qualified Cmd.Instrument.Drums as Drums
import qualified Derive.Args as Args
import qualified Derive.Attrs as Attrs
import qualified Derive.Call.CallTest as CallTest
import qualified Derive.Derive as Derive
import qualified Derive.DeriveTest as DeriveTest
import qualified Derive.Eval as Eval
import qualified Derive.Expr as Expr
import qualified Derive.Score as Score
import qualified Derive.Instrument.DUtil as DUtil
import qualified Derive.ShowVal as ShowVal
import qualified Derive.Sig as Sig
import qualified Derive.Stream as Stream

import qualified Ui.Id as Id
import qualified Ui.UiTest as UiTest

import           Util.Test


test_recursive_call :: Test
test_recursive_call = do
    let extract = DeriveTest.extract DeriveTest.eEvent
    let result = extract $ DeriveTest.deriveTracksSetup withRecur ""
            [(">", [(0, 1, "recur")])]
        withRecur = CallTest.withNoteGenerator "recur" recursive
    equal result ([], ["call stack too deep: recursive"])
    where
    recursive :: Derive.Generator Derive.Note
    recursive = Derive.generator "test-module" "recursive" mempty "doc" $
        Sig.call0 $ \args ->
            Eval.reapplyCall (Derive.passedCtx args) "recur" []

test_expr_result :: Test
test_expr_result = do
    let run title expr = DeriveTest.deriveTracksSetup with ""
            [(title, [(0, 1, expr)])]
        with = CallTest.withNoteGenerators
            [("split", split), ("recur", recursive)]
        events = DeriveTest.extract $ \e ->
            ( Score.eventStart e, Score.eventDuration e
            , DeriveTest.eAttributes e
            )
        integrated = map (\i -> (eParsed i, eventCount i)) . Derive.rIntegrated
        eventCount = length . Stream.eventsOf . Derive.integratedEvents
        eParsed = map (extract . Derive.collectedEvent)
            . Derive.integratedParsed
        extract e = (Derive.eventStart e, Derive.eventDuration e,
            ShowVal.showVal (Derive.eventExpr e))
    -- The expressions are evaluated in place of the call.
    equal (events (run ">" "split"))
        ([(0, 0.5, "+a"), (0.5, 0.5, "+a")], [])
    -- A track integrate gets the expressions, not the events they derived.
    equal (integrated (run "> | <" "split"))
        [([(0, 0.5, "+a"), (0.5, 0.5, "+a")], 0)]
    -- Under a transformer, the expressions aren't recorded, since they don't
    -- include the transformer.
    equal (integrated (run "> | <" "+b | split")) [([], 2)]
    equal (events (run ">" "recur"))
        ([], ["call stack too deep: recursive"])
    where
    split :: Derive.Generator Derive.Note
    split = Derive.generatorExpr "test-module" "split" mempty "doc" $
        Sig.call0 $ \args -> do
            let (start, end) = Args.range args
                mid = (start + end) / 2
            pure $ Stream.fromEvents
                [ Derive.ParsedEvent start (mid - start) attr
                , Derive.ParsedEvent mid (end - mid) attr
                ]
    attr = Expr.generator0 "+a"
    recursive :: Derive.Generator Derive.Note
    recursive = Derive.generatorExpr "test-module" "recursive" mempty "doc" $
        Sig.call0 $ \args -> pure $ Stream.fromEvent $
            Derive.ParsedEvent (Args.start args) (Args.duration args)
                (Expr.generator0 "recur")

test_reapply_generator :: Test
test_reapply_generator = do
    let run = DeriveTest.extract DeriveTest.eAttributes .
            DeriveTest.deriveTracksSetup with ""
        dyn = ("dyn", [(0, 0, "1")])
    equal (run [(">", [(0, 0, "a")]), dyn]) (["+a"], [])
    -- If Eval.reapplyGenerator isn't replacing the infoExpr, the inversion
    -- will wind up with 'ab' as the call again, and 'ab' will be called
    -- multiple times.
    equal (run [(">", [(0, 0, "ab")]), dyn]) (["+a", "+b"], [])
    where
    with = CallTest.withNoteGenerators $
        ("ab", DUtil.multipleCall ["a", "b"])
        : CUtil.drumCalls (map (,CUtil.callConfig)
            [ Drums.stroke 'a' "a" (Attrs.attr "a")
            , Drums.stroke 'b' "b" (Attrs.attr "b")
            ])

test_block_id_to_call :: Test
test_block_id_to_call = do
    let f ns parent child = Eval.blockIdToCall (Id.namespace ns)
            (Just (UiTest.bid parent)) (UiTest.bid child)
    equal (f "test" "foo" "bar") "bar"
    equal (f "test" "foo" "foo-bar") "-bar"
    equal (f "test" "foo-bar" "foo-bar-baz") "-baz"
    equal (f "test" "foo" "other/bar") "other/bar"
    -- A bare name is in the default namespace, not the parent's.
    equal (f "untitled" "foo" "bar") "test/bar"
    -- But a relative call is relative to the parent.
    equal (f "untitled" "foo" "foo-bar") "-bar"
