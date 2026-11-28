// Copyright 2013 Evan Laforge
// This program is distributed under the terms of the GNU General Public
// License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

#pragma once

#include <FL/Fl_Box.H>
#include <vector>
#include <utility>

#include "Color.h"
#include "utf8.h"


struct SkeletonEdge {
    SkeletonEdge(int parent, int child, int width, Color color)
        : parent(parent), child(child), width(width), color(color) {}
    int parent;
    int child;
    int width;
    Color color;
};

inline std::ostream &
operator<<(std::ostream &os, const SkeletonEdge &e)
{
    return os << "SkeletonEdge(" << e.parent << ", " << e.child << ", "
        << e.width << ", " << e.color << ")";
};

// This is a list of pairs linking parent tracknums to child tracknums.
// "Parent" and "child" have no meaning at the UI level, but it uses them to
// show the relationship visually.  Out of range tracknums will be warned about
// and ignored.
struct SkeletonConfig {
    SkeletonConfig(int edges_len, SkeletonEdge *edges)
        : edges_len(edges_len), edges(edges)
    {}
    int edges_len;
    SkeletonEdge *edges;
};

struct SkeletonStatus {
    SkeletonStatus() : color(), c1(0), c2(0) {}
    SkeletonStatus(Color color, utf8::rune c1, utf8::rune c2) :
        color(color), c1(c1), c2(c2)
    {}
    bool operator==(const SkeletonStatus &that) const {
        return color == that.color && c1 == that.c1 && c2 == that.c2;
    }
    bool operator!=(const SkeletonStatus &that) const {
        return !(*this == that);
    }
    Color color;
    // I'd really like to have a string with a variable number of characters,
    // but then I'd have to do malloc/free and all that C pain.  There are
    // probably ways to treat a short string as a value, e.g. by declaring a
    // struct or stuffing it into an int, but they're either not much better
    // than declaring a bunch of chars, or are kind of grody.
    // '\0' means don't draw a status and ignore the color.  ' ' means draw
    // the color, but with no text, of course.
    utf8::rune c1, c2;
};

inline std::ostream &
operator<<(std::ostream &os, const SkeletonStatus &s)
{
    return os << "SkeletonStatus(" << s.color << ", " << s.c1 << ", " << s.c2
        << ")";
}

class TrackTile;

// Display the arrows for the skeleton tree.
//
// The arrows line up with the tracks below them, so the track positions and
// statuses are read from the TrackTile when drawing, rather than kept here,
// so they can't get out of sync.  Whoever changes the tracks should call
// redraw().  The edges remain the same until told otherwise, so it's not
// fatal for them to point to out of range tracknums.
class SkeletonDisplay : public Fl_Box {
public:
    SkeletonDisplay(int x, int y, int w, int h, const TrackTile &track_tile);
    void print_debug() const;
    // This does not reject configs with tracks out of range because fltk
    // should do what haskell says or it gets out of sync.  But draw() will
    // complain about them.
    // Since this copies the config, it doesn't need to live beyond this call.
    void set_config(const SkeletonConfig &config);
    void set_title(const char *title);

protected:
    void draw() override;

private:
    const TrackTile &track_tile;
    std::string title;
    std::vector<SkeletonEdge> edges;
    // Indexed by tracknum, as defined by 'track_height'.  This depends only on
    // the edges, so it's computed in set_config.  Tracks past the end have no
    // edges, so have height 0.
    std::vector<int> heights;
};
