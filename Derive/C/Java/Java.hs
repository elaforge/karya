-- Copyright 2026 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

module Derive.C.Java.Java where
import qualified Data.Char as Char
import qualified Data.List as List
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map as Map
import qualified Data.Text as Text

import qualified Util.Lists as Lists
import qualified Derive.Args as Args
import qualified Derive.C.Prelude.Integrate as Integrate
import qualified Derive.Call as Call
import qualified Derive.Call.Module as Module
import qualified Derive.Call.Tags as Tags
import qualified Derive.Derive as Derive
import qualified Derive.EnvKey as EnvKey
import qualified Derive.Eval as Eval
import qualified Derive.Expr as Expr
import qualified Derive.JScore.Db as Db
import qualified Derive.JScore.T as T
import qualified Derive.Library as Library
import qualified Derive.Score as Score
import qualified Derive.ScoreT as ScoreT
import qualified Derive.ShowVal as ShowVal
import qualified Derive.Sig as Sig
import qualified Derive.Stack as Stack
import qualified Derive.Stream as Stream

import qualified Perform.Pitch as Pitch
import qualified Ui.Block as Block
import qualified Ui.ScoreTime as ScoreTime
import qualified Ui.Ui as Ui
import qualified Ui.UiConfig as UiConfig

import           Global

module_ :: Module.Module
module_ = "java"

library :: Library.Library
library = mconcat
    [ Library.generators
        [ ("cengkok", cCengkok)
        ]
    , Library.transformers
        [ ("make-cengkok", cMakeCengkok)
        ]
    ]

{- | Find a suitable cengkok for one gatra.

    This collects a group of tags, and uses them to search, as documented in
    'Db.searchTags':
    - instrument, irama, seleh, name: must match exactly

    - gatra and cengkokTags: narrow the search if given

    - laras: transforms cengkok, filters out ones that can't be.
    I think this has to be done when inserting the cengkok blocks,
    which means we make the laras decision then, not now.

    It will search blocks, where the tags are in Block.blockMeta.
    Assuming there are >=1 matches, the call will dispatch to a
    randomly chosen one of those blocks.

    This returns the block call as an expression, so integrating it will
    produce the block call.
-}
cCengkok :: Derive.Generator Derive.Note
cCengkok = Derive.generatorExpr module_ "cengkok" Tags.inst
    "Emit cengkok."
    $ Sig.call ((,,,,)
    <$> Sig.required "gatra"
        "Destination pitch as a number, or a whole gatra, e.g. 5321 or\
        \ '53.1'."
    <*> Sig.defaulted "name" (Nothing :: Maybe Text)
        "Cengkok names, space-separated."
    <*> Sig.requiredEnviron "irama" Sig.Unprefixed "irama as number"
    <*> Sig.requiredEnvironKey EnvKey.instrument "instrument"
    <*> cengkokTags
    ) $ \(gatra :: Either Text Int, mbName, irama, inst, tags) args -> do
        gatra <- pure $ either id showt gatra
        -- Parse the short T.instrumentName, which is what is actually used in
        -- tracklang.
        inst <- Derive.require ("no jscore instrument: " <> pretty inst) $
            List.find ((== ScoreT.instrumentName inst) . T.instrumentName)
                [minBound ..]
        irama <- pure $ round @Double @Int irama
        irama <- Derive.require ("irama should be 0 to 4: " <> showt irama) $
            Lists.at [minBound ..] irama
        let seleh = Text.takeEnd 1 (Text.filter (/= '.') gatra)
        when (Text.null seleh) $ Derive.throw $ "no seleh in " <> gatra
        let wanted = Map.fromList $
                [ ("instrument", T.instrumentEnum inst)
                , ("irama", T.iramaEnum irama)
                , ("seleh", seleh)
                ] ++ [("name", name) | Just name <- [mbName]]
                ++ [("gatra", gatra) | Text.length gatra > 1] ++ tags
        blocks <- Derive.getUiState Ui.stateBlocks
        let matches = Db.searchTags wanted
                [ (Block.blockMeta block, blockId)
                | (blockId, block) <- Map.toList blocks
                ]
        blockId <- case NonEmpty.nonEmpty matches of
            Nothing -> Derive.throw $ "no cengkok: " <> Db.formatTags wanted
            Just blockIds -> Call.pick blockIds <$> Call.random
        ns <- Derive.getUiState $ UiConfig.configNamespace . Ui.stateConfig
        pure $ Stream.fromEvent $ Derive.ParsedEvent
            { eventStart = Args.start args
            , eventDuration = Args.duration args
            , eventExpr = Expr.generator0 $
                Expr.Symbol $ Eval.blockIdToCall ns Nothing blockId
            }

-- chord=gembyang file=pangkur.jscore:234 final=1 form=ladrang
-- instrument=gender-barung irama=rangkep name=kuning
-- orig-laras=slendro-manyura piece=pangkur section=wiled seleh=1
-- source=joko-purwanto
cengkokTags :: Sig.Parser [(Text, Text)]
cengkokTags =
    fmap concat $ sequenceA $ map arg
        ["chord", "file", "final", "form", "orig-laras", "piece", "section"
        -- , "source"
        ]
    where
    arg name = fmap (make name) $
        Sig.environ name Sig.Prefixed (Nothing :: Maybe Text) "tag"
    make (Derive.ArgName name) mbVal = maybe [] ((:[]) . (name,)) mbVal

-- | Turn a balungan track into a 'cCengkok' call for each gatra.  The events
-- are placeholders that only make sense to a track integrate, which turns them
-- into a track of cengkok calls.
cMakeCengkok :: Derive.Transformer Derive.Note
cMakeCengkok = Derive.transformer module_ "make-cengkok" mempty
    "Replace a balungan with a `cengkok` call for each gatra.  This is only\
    \ for track integration, e.g. `>balungan | < | make-cengkok gb`.\
    \ The balungan notes are at the end of each 1t step, so a gatra starting\
    \ at t has notes at t+1 to t+4, and a step without a note is a rest.\
    \ A note at 0 ends no gatra, so it's ignored, as are notes not on a step."
    $ Sig.callt
    ( Sig.required "instrument" "Instrument for the cengkok calls."
    ) $ \inst _args deriver -> do
        Integrate.requireTrackIntegrate
        (notes, logs) <- Stream.partition <$> deriver
        notes <- flip mapMaybeM notes $ \note -> do
            -- ScoreTime.round removes the imprecision from unwarping.
            start <- ScoreTime.round <$>
                Derive.realToScore (Score.eventStart note)
            case properFraction start of
                (step, 0) -> do
                    pc <- Derive.require ("no pitch at " <> pretty start) $
                        pcOf =<< Score.initialNote note
                    pure $ Just ((step - 1) `div` 4, (step :: Int, (note, pc)))
                _ -> pure Nothing
        events <- mapM (uncurry (event inst)) $
            filter ((>=0) . fst) $ Lists.keyedGroupSort fst notes
        pure $ Stream.mergeLogs logs $ Stream.fromSortedEvents events
    where
    event inst gatra notes = do
        let gstart = gatra * 4
        start <- Derive.scoreToReal (fromIntegral gstart)
        end <- Derive.scoreToReal (fromIntegral (gstart + 4))
        let steps = Map.fromList (map snd notes)
            pcs = mconcat
                [ maybe "." (Text.singleton . snd) (Map.lookup step steps)
                | step <- [gstart + 1 .. gstart + 4]
                ]
            arg = if Text.all Char.isDigit pcs then pcs else ShowVal.showVal pcs
        pure $ Score.emptyEvent
            { Score.eventStart = start
            , Score.eventDuration = end - start
            , Score.eventInstrument = inst
            , Score.eventIntegrate = "cengkok " <> arg
            -- The first note's stack, so integration can match it with the
            -- previous integration.
            , Score.eventStack =
                maybe Stack.empty (Score.eventStack . fst . snd . snd)
                    (Lists.head notes)
            }
    pcOf = fmap fst . Text.uncons . Text.takeEnd 1 . Pitch.noteText
        >=> \c -> if Char.isDigit c then Just c else Nothing
