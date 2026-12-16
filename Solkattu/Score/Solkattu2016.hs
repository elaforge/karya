-- Copyright 2017 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

{-# LANGUAGE NoMonomorphismRestriction #-}
{-# LANGUAGE NoOverloadedRecordDot #-}
{-# LANGUAGE RecordWildCards #-}
-- | Korvais from 2016.
module Solkattu.Score.Solkattu2016 where
import Prelude hiding ((.), (^), repeat)

import Solkattu.Dsl.Solkattu


c_16_09_28 :: Korvai
c_16_09_28 = date 2016 9 28 $ ganesh $
    similarTo "Solkattu2016" "c_16_12_06_sriram1" $
    korvaiS1 adi mridangam $ su $
        group tat_dit_ . tri __   (group nakataka) . __6
    . dropM 2 tat_dit_ . tri __ (dropM 2 nakataka) . __6
    . dropM 4 tat_dit_ . tri __ (dropM 4 nakataka) . __6

    . r3 (p6 . kp.p6 . kpnp.p6)

    -- TODO the old one kind of looks nicer though...
    -- tat.__.dit.__.kitakina . nakatiku . tri __ (na.ka.takadinna.dim) . __6
    --       .dit.__.kitakina . nakatiku . tri __       (takadinna.dim) . __6
    --              .kitakina . nakatiku . tri __            (taka.dim) . __6
    -- . r3 (p6 . kp.p6 . kpnp.p6)
    where
    tat_dit_ = tat.__.dit.__.kitakina . nakatiku
    nakataka = na.ka.takadinna.dim

    kitakina = ki.ta.ki.na.ta.ki.ta.ka
    mridangam = makeMridangam
        [ (tat.dit, p&k.p&t)
        , (kitakina, k.t.k.n.o.k.t&o.k)
        , (nakataka, n.p.k.o.o.k.od)
        ]

c_16_12_06_sriram1 :: Korvai
c_16_12_06_sriram1 = date 2016 12 6 $ source "sriram" $ korvaiS adi mridangam $
    map su $ map (purvangam.)
    [ tri (dim.__4) ta_takadin
    , tri (dim.__4) (su $ p6 . kp.p6 . kpnp.p6)
    -- All variations can get kp and kpnp in the karvai, and
    -- 345 345 345 can become 345 345 3333
    ]
    where
    purvangam =
        1^tat.__.1^dit.__ . su (kitakina.nakatiku . r3 (dinnaka.takadinna))
            . din.din.__.tat.tat.__.thom.__
                .1^dit.__ . su (kitakina.nakatiku . r3 dinnaka)
            . din.__.tat.__.thom.__
                          . su (kitakina.nakatiku . r3 takadinna)
            . din.tat.thom.__

    dinnaka = group $ din.na.ka.din.na.ka.ta.ka
    kitakina = group $ kita.ki.na.ta.kita.ka

    ta_takadin = expand 3 1 tat_dit
    tat_dit = tat.dit.ta . su taka . din
    mridangam = makeMridangam
        [ (1^tat, p&k)
        , (1^dit, p&t)
        , (kitakina, k.t.k.n.o.k.o&t.k)
        , (dinnaka, o.k.t.o.hv k.t.o.k)
        , (takadinna, n.o.o.k)
        , (din, o)
        , (tat, k)
        , (tat_dit, k.t.k.k.t.o)
        , (dim, u)
        , (mid^dim, i)
        , (thom, od)
        ]

c_16_12_06_sriram2 :: Korvai
c_16_12_06_sriram2 =
    date 2016 12 6 $ source "sriram" $ korvaiS1 adi mridangam $ nadai 7 $
      r2 takadinnanakita . f1       . din.__7
    . r2 takadinnanakita . f1.f2    . din.__7
    . r2 takadinnanakita . f1.f2.f3 . 2^din.__7
    . r3 (p5.tam.__ . p5.tam.__.tam.__ . p5)
    where
    takadinnanakita = group $ takadinna.na.kita
    f1 = group $ din.__.ta.din.__.tat.__
    f2 = group $ takita.din.__.tat.__
    f3 = group $ gu.gu.ta.din.__.tat.__
    mridangam = makeMridangam
        [ (na.kita, n.p.k)
        , (f1, od.__.k.d.__.k.__)
        , (f2, n.p.k.d.__.k.__)
        , (f3, o.o.k.d.__.k.__)
        , (din, od)
        , (2^din, p&u)
        , (tam, u)
        ]

c_16_12_06_janahan1 :: Korvai
c_16_12_06_janahan1 = date 2016 12 6 $ janahan $ korvaiS1 adi mridangam $ su $
    r3 (expand 3 2 theme) . trin __ (r3 p5) (r3 p6) (r3 p7)
    where
    theme = takadinna.takita.din.__.na
    mridangam = makeMridangam
        [ (theme, on.k.o&t.k.on.p.k.od.__.o)
        ]

c_16_12_06_janahan2 :: Korvai
c_16_12_06_janahan2 = date 2016 12 6 $ janahan $ korvaiS1 adi mridangam $ su $
    r3 theme . r3 (dropM 2 theme) . r3 (dropM 4 theme)
        . spread 2 tdgnt . p6
        . spread 2 tdgnt . p6 . kp.p6
        . spread 2 tdgnt . p6 . kp.p6 . kpnp.p6
    where
    theme = group $ tat.__.dit.__.takadinna
    mridangam = makeMridangam [(theme, k.__.t.__.k.o.o.k)]
