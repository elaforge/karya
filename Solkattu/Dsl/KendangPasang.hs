-- Copyright 2026 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt
{-# LANGUAGE NoOverloadedRecordDot #-}
{-# LANGUAGE RecordWildCards #-}
module Solkattu.Dsl.KendangPasang (
    module Solkattu.Dsl.KendangPasang
    , module Dsl.Solkattu
    , module Solkattu.Dsl.Generic
    , module Solkattu.Dsl.Interactive
) where
import           Prelude hiding ((.))
import qualified Data.String as String

import           Solkattu.Dsl.Interactive (diff, diffw)
import qualified Solkattu.Dsl.Solkattu as Dsl.Solkattu
import           Solkattu.Dsl.Solkattu (realizeScoreM)
import qualified Solkattu.Format.Terminal as Terminal
import qualified Solkattu.Instrument.KendangPasang as KendangPasang
import qualified Solkattu.Korvai as Korvai
import qualified Solkattu.Realize as Realize
import qualified Solkattu.Solkattu as Solkattu
import qualified Solkattu.Tala as Tala

import           Global
import           Solkattu.Dsl.Generic


type Sequence = SequenceT Stroke
type Stroke = Realize.Stroke KendangPasang.Stroke
type Section = Korvai.Section Sequence

instance String.IsString Sequence where
    fromString = Korvai.fromString KendangPasang.parseString

korvai :: Tala.Tala -> [Section] -> Korvai.Korvai
korvai tala = Korvai.instrumentKorvai Korvai.IKendangPasang tala
    KendangPasang.defaultPatterns

korvai1 :: Tala.Tala -> Section -> Korvai.Korvai
korvai1 tala section = korvai tala [section]

-- | Infer Section types, as init is development, last is ending.
korvaiS :: Tala.Tala -> [Sequence] -> Korvai.Korvai
korvaiS tala = korvai tala • Korvai.inferSections

-- | Sections don't have types, for simple collections.
korvaiV :: Tala.Tala -> [Sequence] -> Korvai.Korvai
korvaiV tala = korvai tala • map section

korvaiS1 :: Tala.Tala -> Sequence -> Korvai.Korvai
korvaiS1 tala sequence = korvaiS tala [sequence]

KendangPasang.Strokes {..} = KendangPasang.notes

-- * interactive utilities

config :: Terminal.Config -> Terminal.Config
config = arrival • concrete

realize, realizep :: Korvai.Korvai -> IO ()
realize = realizeConfig arrival
realizep = realizeConfig config

realizeConfig :: (Terminal.Config -> Terminal.Config) -> Korvai.Korvai -> IO ()
realizeConfig = Dsl.Solkattu._printInstrument Just Korvai.IKendangPasang

realizeM1 :: Korvai.Korvai -> IO ()
realizeM1 = Dsl.Solkattu._printInstrument
    KendangPasang.toMridangamTunggal Korvai.IKendangPasang config

realizeMW :: Bool -> Korvai.Korvai -> IO ()
realizeMW paired = Dsl.Solkattu._printInstrument
    (KendangPasang.toWadonM paired) Korvai.IKendangPasang config

realizeML :: Bool -> Korvai.Korvai -> IO ()
realizeML paired = Dsl.Solkattu._printInstrument
    (KendangPasang.toLanangM paired) Korvai.IKendangPasang config

-- * strokes

takatari :: Sequence
takatari = namedT Solkattu.GPattern "8n" KendangPasang.takatari

pp :: Sequence
pp = hv p
