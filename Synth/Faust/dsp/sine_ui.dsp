// Copyright 2023 Evan Laforge
// This program is distributed under the terms of the GNU General Public
// License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

// Same as sine.dsp, but using GUI controls instead of audio signals.

import("stdfaust.lib");

declare description "Sine wave using GUI UI.";

dyn = hslider("dyn", 0.75, 0, 1, 0.01);
gate = button("gate");
pitch = hslider("pitch[unit: nn]", 440, 1, 1000, 0.01);

smooth = si.smooth(ba.tau2pole(0.005));

// Amplitude is dyn squared, as in Synth.Shared.Control.dynamic.
process =
    (gate > 0) * dyn * dyn : smooth * os.osc(ba.midikey2hz(pitch) : smooth);
