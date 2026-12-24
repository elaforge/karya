-- Copyright 2026 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt
module Derive.JScore.Transform (
    convertLaras
    , dropUntilSection
    , dropBalungan
    , filterInstruments
) where
import qualified Util.Lists as Lists
import qualified Derive.JScore.T as T


convertLaras :: T.Laras -> T.Laras -> Maybe (T.Pitch -> T.Pitch)
convertLaras a b = case (a, b) of
    _ | a == b -> Just id
    (T.PelogLima, T.PelogBarang) -> Just oneToSeven
    (T.PelogBarang, T.PelogLima) -> Just sevenToOne
    (T.SlendroManyura, T.PelogBarang) -> Just oneToSeven
    (T.PelogBarang, T.SlendroManyura) -> Just sevenToOne

    -- slendro-manyura -> pelog-barang -> pelog-lima
    (T.SlendroManyura, T.PelogLima) -> Just id
    (T.PelogLima, T.SlendroManyura) -> Just id

    -- TODO pelog-nem to lima by transposing down one, not sure.
    -- can I go lima to nem by going back up one?
    (T.PelogNem, T.PelogLima) -> Just $ T.addPc T.PelogLima (-1)
    -- TODO maybe?
    (T.SlendroManyura, T.SlendroSanga) -> Just $ T.addPc T.SlendroSanga (-1)
    (T.SlendroSanga, T.PelogNem) -> Just id -- TODO maybe?
    _ -> Nothing
    where
    oneToSeven p@(T.Pitch _ T.P1) = T.addPcAbs (-1) p
    oneToSeven p = p
    sevenToOne p@(T.Pitch _ T.P7) = T.addPcAbs 1 p
    sevenToOne p = p

{- | Drop each instrument's blocks before the given section, or the section in
    the given irama, and the balungan before the section.  The balungan has no
    irama, so it starts at the section.  Metas are kept, since they apply to
    the remaining blocks.
-}
dropUntilSection :: T.Section -> Maybe T.Irama -> T.Score a -> T.Score a
dropUntilSection section mbIrama (T.Score toplevels) =
    T.Score $ go False [] toplevels
    where
    -- found means the instrument has reached the section.
    go found metas = \case
        [] -> []
        (_, T.ToplevelOrder {}) : tops -> go found metas tops
        top@(_, T.ToplevelMeta meta) : tops ->
            top : go (found && not (isInstrument meta)) (meta : metas) tops
        (pos, T.ToplevelBalungan (T.Balungan sections)) : tops ->
            (pos, T.ToplevelBalungan $ T.Balungan $
                dropWhile ((/= section) . fst) sections)
            : go found metas tops
        top@(_, T.BlockDefinition {}) : tops
            | found || atSection metas -> top : go True metas tops
            | otherwise -> go False metas tops
    atSection metas =
        Lists.head [s | T.Section s <- metas] == Just section
        && maybe True ((== Lists.head [i | T.Irama i <- metas]) . Just) mbIrama
    isInstrument (T.Instrument {}) = True
    isInstrument _ = False

dropBalungan :: T.Score a -> T.Score a
dropBalungan (T.Score tops) = T.Score $ filter (not . isBalungan . snd) tops
    where
    isBalungan (T.ToplevelBalungan {}) = True
    isBalungan _ = False

-- | Keep only the blocks of the given instruments.  Metas and the balungan are
-- kept, since they apply to the remaining blocks.
filterInstruments :: [T.Instrument] -> T.Score a -> T.Score a
filterInstruments insts (T.Score tops) = T.Score $ go Nothing tops
    where
    go current = \case
        [] -> []
        top@(_, T.ToplevelMeta (T.Instrument inst)) : tops ->
            top : go (Just inst) tops
        (_, T.BlockDefinition {}) : tops
            | maybe True (`notElem` insts) current -> go current tops
        top : tops -> top : go current tops
