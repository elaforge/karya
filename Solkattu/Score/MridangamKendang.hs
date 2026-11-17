-- Copyright 2026 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt
{-# LANGUAGE NoMonomorphismRestriction #-}
module Solkattu.Score.MridangamKendang where
import           Prelude hiding (repeat, (.))

import           Solkattu.Dsl.Mridangam


realizeA :: Korvai -> IO ()
realizeA = realizeM arrival

sinom_pengecet :: Korvai
sinom_pengecet = korvaiV adi $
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
