-- Copyright 2026 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

module Derive.C.Java.Java where
import qualified Data.List as List
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map as Map

import qualified Util.Lists as Lists

import qualified Derive.Args as Args
import qualified Derive.C.Prelude.Block as Prelude.Block
import qualified Derive.Call as Call
import qualified Derive.Call.Module as Module
import qualified Derive.Call.Tags as Tags
import qualified Derive.Derive as Derive
import qualified Derive.EnvKey as EnvKey
import qualified Derive.Eval as Eval
import qualified Derive.JScore.Db as Db
import qualified Derive.JScore.T as T
import qualified Derive.Library as Library
import qualified Derive.ScoreT as ScoreT
import qualified Derive.Sig as Sig

import qualified Ui.Block as Block
import qualified Ui.Ui as Ui

import           Global

module_ :: Module.Module
module_ = "java"

library :: Library.Library
library = mconcat
    [ Library.generators
        [ ("cengkok", cCengkok)
        ]
    ]

{- | Find a suitable cengkok for one gatra.

    This collects a group of tags, and uses them to search:
    - instrument, irama, seleh: must match exactly

    - laras: transforms cengkok, filters out ones that can't be.
    I think this has to be done when inserting the cengkok blocks,
    which means we make the laras decision then, not now.

    - cengkokTags: optional, narrow the search if given

    It will search blocks, where the tags are in Block.blockMeta.
    Assuming there are >=1 matches, the call will dispatch to a
    randomly chosen one of those blocks.

    TODO eventually it would be nice to get seleh or gatra from another track.
-}
cCengkok :: Derive.Generator Derive.Note
cCengkok = Derive.generator module_ "cengkok" Tags.inst
    "Emit cengkok."
    $ Sig.call ((,,,)
    <$> Sig.required "seleh" "destination pitch as a number"
    <*> Sig.required "irama" "irama as number"
    -- <*> Sig.requiredEnviron "laras"
    <*> Sig.requiredEnvironKey EnvKey.instrument "instrument"
    <*> cengkokTags
    ) $ \(seleh :: Int, irama, inst, tags) args -> do
        inst <- Derive.require ("no jscore instrument: " <> pretty inst) $
            List.find ((== ScoreT.instrumentName inst) . T.instrumentName)
                [minBound ..]
        -- inst <- Derive.requireRight ("no jscore instrument: " <>) $
        --     T.parseEnum T.instrumentEnum (ScoreT.instrumentName inst)
        irama <- pure $ round @Double @Int irama
        irama <- Derive.require ("irama should be 0 to 4: " <> showt irama) $
            Lists.at [minBound ..] irama
        let wanted = Map.fromList $
                [ ("instrument", T.instrumentEnum inst)
                , ("irama", T.iramaEnum irama)
                , ("seleh", showt seleh)
                ] ++ tags
        blocks <- Derive.getUiState Ui.stateBlocks
        let matches =
                [ blockId | (blockId, block) <- Map.toList blocks
                , Db.matchTags wanted (Block.blockMeta block)
                ]
        blockId <- case NonEmpty.nonEmpty matches of
            Nothing -> Derive.throw $ "no cengkok: " <> Db.formatTags wanted
            Just blockIds -> Call.pick blockIds <$> Call.random
        Eval.applyGenerator (Args.context args)
            (Prelude.Block.cBlock blockId) []

-- chord=gembyang file=pangkur.jscore:234 final=1 form=ladrang
-- instrument=gender-barung irama=rangkep name=kuning
-- orig-laras=slendro-manyura piece=pangkur section=wiled seleh=1
-- source=joko-purwanto
cengkokTags :: Sig.Parser [(Text, Text)]
cengkokTags =
    fmap concat $ sequenceA $ map arg
        ["chord", "file", "final", "form", "name", "orig-laras", "piece"
        , "section"
        -- , "source"
        ]
    where
    arg name = fmap (make name) $
        Sig.environ name Sig.Prefixed (Nothing :: Maybe Text) "tag"
    make (Derive.ArgName name) mbVal = maybe [] ((:[]) . (name,)) mbVal
