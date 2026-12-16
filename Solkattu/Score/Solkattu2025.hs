-- Copyright 2024 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

{-# LANGUAGE NoMonomorphismRestriction #-}
{-# LANGUAGE NoOverloadedRecordDot #-}
{-# LANGUAGE RecordWildCards #-}
module Solkattu.Score.Solkattu2025 where
import           Prelude hiding ((.), (^), repeat)

import           Solkattu.Dsl.Solkattu


k_tatdit :: Korvai
k_tatdit = date 2025 7 14 $ korvaiV adi mridangam
    [ tri "dim___" "tat_dit_takadinna"
    , __D 2 . reduce3 2 "dim__" "tat_dit_takadinna"
    -- , tri123 "tat_dit_takadinna" "dit_takadinna" "takadinna"
    , reduceTo 5 2 "tat_dit_takadinna dim__"
    , reduceTo 7 2 "tat_dit_takadinna dim__"
        . r3 p5 . "_tatdin__"
        . r3 p6 . "_tat_din__"
        . r3 p7 . "_tat__".din
    , reduceTo 5 2 "tat_dit_takadinna dim__"
        -- . p5
        . r3 p5 . r3 "tatdin__"
        . r3 p6 . r3 "tat_din__"
        . r3 p7 . r3 "tat__din__" -- din -- minus 5?
    , reduceTo 5 2 theme2 . tri "dim___taka" "tadikita takadinna"
    ]
    where
    theme2 = "tat_dit_takadinnadin_tat_dim__"
    mridangam = makeMridangam
        [ (tat.dit, k.t)
        , (dim, od)
        , (tat.din, k.od)
        , (din.tat.dim, od.k.od)
        , ("tadikita", k.t.p.k)
        , (ta.ka, p.k)
        ]

yella :: Korvai
yella = date 2025 9 13 $ korvaiS adi mridangam
    [ mconcatMap g
      [ "ta_ga_ ta_kita takajonu ta_ga_"
      , "ta_gata_kita takajonu ta_ga_"
      , "ta_ta_kita takajonu ta_ga_"
      , "tata_kita takajonu ta_ga_"
      , "ta_kita takajonu ta_ga_"
      , "takita takajonu ta_ga_"
      , "taka takajonu ta_ga_"
      , "ta takajonu ta_ga_"
      , "takajonu ta_ga_"
      , "takita ta_ga_"
      , "takata_ga_"
      , "tata_ga_"
      ]
      . ta__dom_.p5.ktpk        -- 5 5 2
      . ta__dom_.p5.ktkttrkt    -- 5 5 4
      . tri (__.ktkttrkt ) (ta__dom_.p5) -- 5 4 (6) +
    ]
    -- 2nd time p5 is k t k kto
    -- 3rd time p5 is upktpkpto_
    where
    ta__dom_ = "ta__dom_"
    ktpk = su "kitataka"
    ktkttrkt = su "kita kita tarikita"
    mridangam = makeMridangam
        [ ("ta_ga_", "k___")
        , ("takajonu ta_ga_", "kookD___")
        , ("ta_kita", "k_tk")
        , ("taka", "kp")
        , ("ta", k)
        , (ktpk, "oknp")
        , (ktkttrkt, "ktktoknp")
        , (dom, od)
        , ("takitata_ga_", "ookD___")
        , ("takata_ga_", "pkD___")
        , ("tata_ga_", "kD___")
        ]
