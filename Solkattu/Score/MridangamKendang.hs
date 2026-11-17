-- Copyright 2026 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt
{-# LANGUAGE NoMonomorphismRestriction #-}
module Solkattu.Score.MridangamKendang where
import           Prelude hiding (repeat, (.))

import           Solkattu.Dsl.Mridangam


sinom_pengawak :: Korvai
sinom_pengawak = korvaiV adi
    -- +     T-+   .   .P.TP.TP (.p.T)PTP+P-+   . T-+   .P.TP+TT-+  TPTP.TP
    [ od.__6 . "noD___p___.k.nd.nd".su ".k.n"."kndoko"
    . od.__6 . "noD___.k.ndonnoD__ndndpnk_"
    -- .TP+.P.TP+T-+   P.T-+   .P.TP T P + T+T-+   .P.TP+TT-+  TPTP.TP
    . ".ndo.k.ndonoD___k.noD___.k.nd_n_d_o_nonoD___.k.ndonnoD__ndnd.nk_"
    -- .TP+.P.TP+T-+   .P.TP.TP.P.TP T P + T+T-+   .P.TP+TT-+.-+TT+T+.P
    , ".ndo.k.ndonoD___.k.nd.nd.k.nd_n_k_o_nonoD___.k.ndonnoD.oDnnono.k"
    -- P.+ P + .T-+ P.TP.P-+P-+ ..+.+...P+ . + .T-+ P.TP+TT-+P+ ..+.+.T
    . "k.o_k_o_.noD_k.nd.koDkoD_..o.o..pkD_._D_.noD_k.ndonnoDkD_..o.o.nD"
    ]

{-
    .P.TP.TP.T.TP+  .TP+.+. +.-+ + .P+ + .+ TP-+ .TP.-+.+.TP...T-+
     .P.TT TP.TPTP+ P.TP+.+ T TT T ++ + +.T^.Ø ^ PØØØP + ØØ.P.øØ T

    ~                                               .P.-+ .+. +   T
                                                     .P.T + + T   +

    T + T + T +++ + +.P.+. + TT+.+.+ TP+.TP+.T-+ .P.P++ + .TT...P.+
    + T + T + TTT T TP.+  +  ++.+.+.+ TP+.TP Ø T ØØØP  + .TP.TP  + +
-}

sinom_pengecet :: Korvai
sinom_pengecet = korvaiV adi
    -- TODO: . for soft p, but I usually use it for soft k
    -- .P.TP.TP.T.TP+  .TP+.+. +.-+ + .P+ + .+ TP-+ .TP.-+.+.TP...T-+
    [ ".k.nd.nd.n.noD__kndo.o._o.oD_D_pkD_D_.D_nkoD_.nd.oD.D.ndpk.noD__"

    --                                                 .P.-+ .+. +   T
    , ".k.nd.nd.n.noD__kndo.o._o.oD_D_pkD_D_kD_nkoD_.ndpk_oD_.ok_D___n_"
    -- T + T + T +++ + +.P.+. + TT+.+.+ TP+.TP+.T-+ .P.P++ + .TT...P.+
    . "n_D_n_D_n_DDD_D_DkpkDk_D_nno.o.o.ndo.ndo.noD_pkpkoD.D_knnp.pk_o."
    -- , ".d.nd.nd.n.noD__" . ".ndokok_ok_D_D_pkD_D_kD_nkoD_" . "knd"
    --     . "pktoD_oDk_D___" . "n_n_D_n_D_n_DDD_D_DpkoDk_D_nnokoko"
    --     . "nko_pnkDknD_" . "pkpkpkkoD_" . "knnpppkoD_"
    ]

realizeA :: Korvai -> IO ()
realizeA = realizeM arrival
