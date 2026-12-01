// Copyright 2019 Evan Laforge
// This program is distributed under the terms of the GNU General Public
// License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

#pragma once

#include "types.h"

struct Zoom {
    // ScoreTime are bigger than ints, so they have to be clipped.  If they
    // are clipped to INT_MIN/INT_MAX, overflow happens easily when they have
    // pixel offsets added to them.  So make it something with plenty of room
    // but still probably bigger than your monitor.
    static constexpr int max_pixels = INT_MAX / 2;
    // You divide by factor to go from ScoreTime -> pixels, so it can't be 0.
    static constexpr double minimum_factor = 0.0001;

    Zoom() : offset(0), factor(1) {}
    Zoom(ScoreTime offset, double factor) :
        offset(offset), factor(std::max(minimum_factor, factor))
    {}
    bool operator==(const Zoom &o) const {
        return offset == o.offset && factor == o.factor;
    }
    bool operator!=(const Zoom &o) const { return !(*this == o); }

    // Pixel position of pos in absolute track coordinates, i.e. relative to
    // ScoreTime(0).  Pixel positions should all round through this, and do
    // arithmetic only on the rounded pixels, never round a difference of
    // times.  Otherwise, the same pos can land on different pixels depending
    // on what it was relative to, e.g. the scroll offset.
    int to_pixels(const ScoreTime pos) const {
        double scaled = to_pixels_d(pos);
        // A ScoreTime is not guaranteed to fit in an int.
        return int(round(std::max(double(-max_pixels),
                                  std::min(double(max_pixels), scaled))));
    }
    // Unrounded, for drawing that wants fractional pixels.  Like 'to_pixels',
    // pos should be absolute, not a difference.
    double to_pixels_d(const ScoreTime pos) const {
        return pos.scale(this->factor);
    }
    // Pixel position of pos in the scrolled view.  This is the absolute pixel
    // minus the absolute pixel of the scroll offset, so scrolling is always
    // a whole pixel shift of the same absolute positions.
    int to_scrolled_pixels(const ScoreTime pos) const {
        return to_pixels(pos) - to_pixels(offset);
    }

    // Given the current zoom, this many pixels corresponds to how much
    // trackpos?
    ScoreTime to_time(int pixels) const {
        return to_time_d(double(pixels));
    }
    ScoreTime to_time_d(double pixels) const {
        return ScoreTime(pixels / factor);
    }

    ScoreTime offset;
    // 1.0 means that each ScoreTime gets 1 pixel.
    // 2.0 each ScoreTime gets 2 pixels.
    // etc.
    double factor;
};

inline std::ostream &
operator<<(std::ostream &os, const Zoom &z)
{
    return os << "Zoom(" << z.offset << ", " << z.factor << ")";
}
