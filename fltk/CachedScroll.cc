// Copyright 2020 Evan Laforge
// This program is distributed under the terms of the GNU General Public
// License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

#include "f_util.h"
#include "util.h"

#include <FL/fl_draw.H>

#include "CachedScroll.h"


void
CachedScroll::resize(int x, int y, int w, int h)
{
    // Override Fl_Group::resize to not resize the child.
    Fl_Widget::resize(x, y, w, h);
}


void
CachedScroll::set_offset(IPoint offset)
{
    this->offset = offset;
    this->damage(FL_DAMAGE_SCROLL);
}


// Cache this many visible heights, centered on the visible area, so scrolls
// smaller than a screen don't need a redraw.
static constexpr int tile_screens = 3;

void
CachedScroll::draw()
{
    ASSERT(children() == 1);
    const Fl_Widget *c = child(0);
    // The visible part of the child, in child coordinates.  Offset goes
    // negative.
    const int top = -offset.y;
    const int bottom = std::min(top + h(), c->h());
    // Previously I checked for FL_DAMAGE_SCROLL, but now I only invalidate
    // explicitly.
    if (!surface || !valid || top < tile.y || bottom > tile.b()) {
        this->redraw_tile(top);
        valid = true;
    };

    // Draw the background if the child won't cover it.
    if (c->w() + offset.x < w() || c->h() + offset.y < h()) {
        fl_color(bg.fl());
        fl_rectf(x(), y(), w(), h());
    }
    fl_copy_offscreen(x(), y(), w(), h(), surface->offscreen(),
        -offset.x, top - tile.y);
}


// Draw the tile around the visible area starting at 'top'.
void
CachedScroll::redraw_tile(int top)
{
    // FLTK matches the window's scale, e.g. 2x for a retina display.
    const int highres = 1;

    Fl_Widget *c = child(0);
    const int height = std::min(c->h(), tile_screens * std::max(1, h()));
    // Center the visible area in the tile, but keep it within the child.
    const int tile_top = util::clamp(
        0, c->h() - height, top - (height - h()) / 2);

    surface = std::make_unique<Fl_Image_Surface>(c->w(), height, highres);
    util::timing(2, "CachedScroll::surface-new");
    // This translates the child's (x, y) to (0, -tile_top), so the tile
    // lands at (0, 0) on the surface, and the rest is clipped.
    surface->draw(c, 0, -tile_top);
    util::timing(2, "CachedScroll::surface.draw");
    this->tile = IRect(0, tile_top, c->w(), height);
}
