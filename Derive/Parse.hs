-- Copyright 2013 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

-- | Tracklang parsing.  This re-exports one of the two implementations,
-- "Derive.ParseAtto" or "Derive.ParseMega", so switch by changing the import.
--
-- Modules that use the parsers themselves, rather than the Text functions,
-- depend on the parser library, so they import an implementation directly.
module Derive.Parse (module Derive.ParseMega) where
import Derive.ParseMega
