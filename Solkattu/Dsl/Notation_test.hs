-- Copyright 2017 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

{-# LANGUAGE NoOverloadedRecordDot #-}
{-# LANGUAGE RecordWildCards #-}
module Solkattu.Dsl.Notation_test where
import qualified Data.Tuple as Tuple

import qualified Util.Num as Num
import qualified Solkattu.Dsl.Solkattu as G
import           Solkattu.Dsl.Solkattu (di, din, gin, ka, ki, na, ta, taka)
import qualified Solkattu.Instrument.Mridangam as Mridangam
import qualified Solkattu.Korvai as Korvai
import qualified Solkattu.S as S
import qualified Solkattu.Solkattu as Solkattu
import qualified Solkattu.Tala as Tala

import           Global
import           Solkattu.Dsl.Notation
import           Util.Test


-- Many of the Notation functions are indirectly tested in Realize_test.

test_splitM :: Test
test_splitM = do
    equal (bimap e_pretty e_pretty $ splitM 1 taka)
        (["(1, After)(ta ka)"], ["(1, Before)(ta ka)"])

test_splitM_ :: Test
test_splitM_ = do
    let f matras = fmap (bimap extract extract) . splitM_either matras
        extract = map pretty . flattenGroups . S.toList
    equal (f 1 (su taka <> di)) $ Right (["s+1(ta ka)"], ["di"])
    equal (f 1 (su (ta <> di <> ki <> ta) <> di)) $
        Right (["s+1(ta di)"], ["s+1(ki ta)", "di"])
    leftLike (f 1 (sd ta <> ka)) "can't split"
    -- split rests
    equal (f 1 (sd __ <> ka)) $ Right (["__"], ["__", "ka"])
    equal (f 3 (sd (sd __) <> ka)) $ Right (["s-1(__)", "__"], ["__", "ka"])

test_splitM_sarva :: Test
test_splitM_sarva = do
    let f matras = fmap (bimap e_pretty e_pretty)
            . splitM_either @Solkattu.Sollu matras
    let sarva = sarvaM taka
    equal (f 3 (sarva 4)) $ Right (["==3(ta ka)"], ["==1(ta ka)"])
    equal (f 3 (sd (sarva 4))) $
        Right (["s-1(==3(ta ka))"], ["s-1(==1(ta ka))"])
    equal (f 4 (sarva 4)) $ Right (["==4(ta ka)"], [])
    equal (f 3 (sarvaM_ 4)) $ Right (["==3()"], ["==1()"])

test_takeDrop :: Test
test_takeDrop = do
    let tdgn = mconcat [ta, din, gin, na]
    equal (e_pretty $ dropM_ 0 (takeM 2 tdgn)) ["(2, After)(ta din gin na)"]
    equal (e_pretty $ dropM_ 1 (takeM 2 tdgn)) ["din"]
    equal (e_pretty $ dropM_ 2 (takeM 3 tdgn)) ["gin"]
    equal (e_pretty $ dropM_ 2 (takeM 2 tdgn)) []

test_sandi :: Test
test_sandi = do
    let f a b = e_pretty $ sandi @Solkattu.Sollu a b
    -- The longest overlap is dropped from the second sequence.
    equal (f (ta <> di <> ta <> ka) (ta <> ka <> din))
        ["ta", "di", "ta", "ka", "din"]
    -- "ta ka" also overlaps, but the longer "ta ka ta ka" wins.
    equal (f (ta <> ka <> ta <> ka) (ta <> ka <> ta <> ka <> din))
        ["ta", "ka", "ta", "ka", "din"]
    -- A dropped part of a reduction doesn't count.
    equal (f (dropM 1 (ta <> ka) <> di) (di <> na))
        ["(1, Before)(ta ka)", "di", "na"]
    -- Durations must match.
    throws (f (ta <> ka) (su (ta <> ka))) "no overlap"
    throws (f ta din) "no overlap"

test_spaceM :: Test
test_spaceM = do
    let f = Num.sum . map (S.noteFMatra S.defaultTempo) . S.toList
            . spaceM Solkattu.Rest
    equal (f 0) 0
    equal (f 1) 1
    equal (f 3) 3
    equal (f (3/4)) (3/4)
    throws (f (1/3)) "not a binary multiple"

test_replaceStart :: Test
test_replaceStart = do
    let f prefix = e_pretty . replaceStart prefix
    equal (f di (ta<>ki<>ta)) ["di", "ki", "ta"]
    equal (f di (su taka <> ki)) ["di", "ki"]
    -- split rests
    throws (f di (sd ta)) "can't split"

test_align :: Test
test_align = do
    let f dur = e_pretty . __a dur
    equal (f 1 ta) ["s-1(__)", "__", "ta"]

e_pretty = map pretty . S.toList

flattenGroups :: [S.Note g a] -> [S.Note () a]
flattenGroups = S.flattenGroups

realizeKorvai :: G.StrokeMap Mridangam.Stroke
    -> G.Sequence -> Either Text [(Text, S.Duration)]
realizeKorvai strokes = realize . makeKorvai strokes

makeKorvai :: G.StrokeMap Mridangam.Stroke -> G.Sequence -> G.Korvai
makeKorvai strokes seq = korvai
    where korvai = G.korvaiS1 Tala.adi (G.makeMridangam0 strokes) seq

realize :: G.Korvai -> Either Text [(Text, S.Duration)]
realize = extract . head . Korvai.realize Korvai.IMridangam
    where
    extract (Left err) = Left err
    extract (Right (strokes, _err)) = Right $ extractStrokes strokes
    extractStrokes = map (Tuple.swap . second pretty) . S.flattenedNotes
        . S.withDurations
