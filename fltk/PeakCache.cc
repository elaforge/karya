// Copyright 2019 Evan Laforge
// This program is distributed under the terms of the GNU General Public
// License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

#include <chrono>
#include <fcntl.h>
#include <math.h>
#include <stdlib.h>
#include <sys/stat.h>
#include <unistd.h>

#include "PeakCache.h"
#include "types.h"
#include "util.h"

// TODO: this should be a separate library, but it's annoying to do while my
// shakefile setup is a mess.
#include "Synth/play_cache/Wav.h"

// for SAMPLING_RATE.
#include "Synth/Shared/config.h"


// Store a max value at this sampling rate.  This should be small enough to
// make display fast, and large enough to retain resolution in the
// waveform.
static constexpr double reduced_sampling_rate = 120;
// Read this many frames at once when reading the file.
static constexpr int read_buffer_frames = 256;
static constexpr double sampling_rate = SAMPLING_RATE;

// If true, print some stats about resampling times.
static constexpr bool print_metrics = false;


PeakCache *
PeakCache::get()
{
    static PeakCache peak_cache;
    return &peak_cache;
}


double
PeakCache::pixels_per_peak(double zoom_factor)
{
    double period = reduced_sampling_rate / zoom_factor;
    if (period <= 1)
        return 1 / period;
    else
        return 1;
}


void
PeakCache::MixedEntry::add(std::shared_ptr<const Entry> entry)
{
    ASSERT(this->start == entry->start);
    if (this->peaks_n.empty()) {
        // If there's only one thing, reuse the pointer.
        if (!this->peaks1) {
            this->peaks1 = entry->peaks;
        } else {
            this->peaks_n = *peaks1;
            // These can have different sizes if one has run out of samples.
            peaks_n.resize(std::max(peaks1->size(), entry->peaks->size()));
            peaks1.reset();
            const std::vector<float> &samples = *entry->peaks;
            for (size_t i = 0; i < samples.size(); i++)
                peaks_n[i] += samples[i];
        }
    } else {
        // These can have different sizes if one has run out of samples.
        peaks_n.resize(std::max(peaks_n.size(), entry->peaks->size()));
        const std::vector<float> &samples = *entry->peaks;
        for (size_t i = 0; i < samples.size(); i++)
            peaks_n[i] += samples[i];
    }
    sources.push_back(entry);
    this->_max_peak = peaks().empty()
        ? 0 : *std::max_element(peaks().begin(), peaks().end());
}


static std::shared_ptr<const std::vector<float>>
reduce_zoom(const std::vector<float> &peaks, double zoom_factor)
{
    // zoom_factor is the number of pixels in ScoreTime(1).  So that's the
    // desired sampling rate.  E.g. zoom=2 means ScoreTime(1) is 2 pixels.
    double period = reduced_sampling_rate / zoom_factor;
    std::shared_ptr<std::vector<float>> out(new std::vector<float>());
    if (period <= 1) {
        *out = peaks;
        return out;
    }
    out->reserve(ceil(peaks.size() / period));
    double left = period;
    float accum = 0;
    ASSERT(period >= 1);
    for (float n : peaks) {
        if (left < 1) {
            out->push_back(accum);
            accum = n;
            left += period;
        }
        accum = std::max(accum, n);
        left--;
    }
    if (!peaks.empty())
        out->push_back(accum);
    return out;
}


std::shared_ptr<const std::vector<float>>
PeakCache::MixedEntry::at_zoom(double zoom_factor)
{
    if (zoom_factor != cached_zoom || !zoom_cache.get()) {
        auto start = std::chrono::steady_clock::now();
        this->zoom_cache = reduce_zoom(peaks(), zoom_factor);
        this->cached_zoom = zoom_factor;
        if (print_metrics) {
            // Zooming a track with 43 chunks takes 0.1ms.  So I think I don't
            // have to worry about zoom times.
            auto end = std::chrono::steady_clock::now();
            std::chrono::duration<double> dur = end - start;
            DEBUG("METRIC zoom " << peaks().size() << " to "
                << zoom_cache->size() << " dur: " << dur.count());
        }
    }
    return zoom_cache;
}


static double
period_at(const std::vector<double> &ratios, Wav::Frames frame,
    Wav::Frames frames_count)
{
    if (ratios.empty()) {
        return 1;
    }
    size_t i = floor((double(frame) / double(frames_count)) * ratios.size());
    i = std::min(i, ratios.size() - 1);
    return ratios[i];
}


// Originally I returned the vector directly and relied on return value
// optimization, but there was still a copy.  unique_ptr didn't believe that
// I wasn't making a copy either, so raw pointer given to Entry is it.
// Return nullptr if the file couldn't be read.
static std::vector<float> *
read_file(const std::string &filename, const std::vector<double> &ratios)
{
    std::unique_ptr<Wav> wav(new Wav(filename.c_str(), 0));
    if (wav->error()) {
        // TODO should be LOG
        DEBUG("opening " << filename << ": " << wav->error());
        return nullptr;
    } else if (wav->srate() != sampling_rate) {
        DEBUG(filename << ": expected srate of " << sampling_rate << ", got "
            << wav->srate());
        return nullptr;
    }

    std::vector<float> *peaks = new std::vector<float>();
    std::vector<float> buffer(read_buffer_frames * wav->channels());
    Wav::Frames frame = 0;
    Wav::Frames frames_left = 0;
    // How many frames to consume in this period
    double srate = sampling_rate / reduced_sampling_rate;
    // TODO get it from wav->frames()?
    const Wav::Frames frames_count = CHUNK_SECONDS * sampling_rate;
    double period = srate * period_at(ratios, frame, frames_count);
    // This could happen if someone put a 0 in ratios.
    ASSERT(period > 0);
    // DEBUG("period " << srate << " * "
    //     << period_at(ratios, frame, frames_count) << " = " << period);
    unsigned int index = 0;
    float accum = 0;
    // True if frames have gone into accum since it was last pushed.
    bool pending = false;
    for (;;) {
        if (frames_left == 0) {
            frames_left += wav->read(buffer.data(), read_buffer_frames);
            if (!frames_left) {
                if (pending)
                    peaks->push_back(accum);
                break;
            }
            index = 0;
        }
        Wav::Frames consume = floor(std::min(period, double(frames_left)));
        const size_t end = index + consume * wav->channels();
        // TODO can I vectorize?  fabs(3) on OS X documents SIMD vvfabsf().
        for (; index < end; index++) {
            accum = std::max(accum, fabsf(buffer[index]));
        }
        pending = pending || consume > 0;
        frames_left -= consume;
        period -= consume;
        frame += consume;
        if (period < 1) {
            peaks->push_back(accum);
            accum = 0;
            pending = false;
            period += srate * period_at(ratios, frame, frames_count);
        }
    }
    // DEBUG("load frames: " << frame << ", peaks: " << peaks->size());
    return peaks;
}

static bool
write_checked(const std::string &filename, int fd, const void *buf,
    size_t bytes)
{
    ssize_t b = write(fd, buf, bytes);
    if (b != ssize_t(bytes)) {
        DEBUG("error writing '" << filename << "': "
            << (b == -1 ? strerror(errno) : "short write"));
        return false;
    }
    return true;
}

static bool
read_checked(const char *filename, int fd, void *buf, size_t bytes)
{
    ssize_t b = read(fd, buf, bytes);
    if (b != ssize_t(bytes)) {
        DEBUG("failed to read '" << filename << "' :"
            << (b == -1 ? strerror(errno) : "short read"));
        return false;
    }
    return true;
}


static void
write_cache(const char *filename, const std::vector<float> &peaks,
    size_t ratios_hash)
{
    // Use 0644 because if the ratios change, I'll be overwriting this file.
    std::string tmp = std::string(filename) + ".tmp";
    int fd = open(tmp.c_str(), O_WRONLY | O_CREAT | O_TRUNC, 0644);
    if (fd == -1) {
        DEBUG("can't open for writing '" << filename << "': "
            << strerror(errno));
        return;
    }
    // Write hash, then floats for peaks.
    bool ok = write_checked(tmp, fd, &ratios_hash, sizeof(ratios_hash))
        && write_checked(tmp, fd, peaks.data(), sizeof(float) * peaks.size());
    if (close(fd) != 0) {
        DEBUG("error closing '" << tmp << "': " << strerror(errno));
        ok = false;
    }
    // Only replace the cache with a complete file.
    if (!ok) {
        unlink(tmp.c_str());
    } else if (rename(tmp.c_str(), filename) != 0) {
        DEBUG("renaming " << tmp << " to " << filename << ": "
            << strerror(errno));
        unlink(tmp.c_str());
    }
}

static std::vector<float> *
read_cache(const char *filename, size_t ratios_hash)
{
    struct stat stats;
    if (stat(filename, &stats) == -1)
        return nullptr;
    int fd = open(filename, O_RDONLY);
    if (fd == -1) {
        DEBUG("can stat, but can't open '" << filename << "': "
            << strerror(errno));
        return nullptr;
    }
    size_t hash = 0;
    // If the ratios have changed, this cache is invalid.
    if (size_t(stats.st_size) < sizeof(hash)
        || !read_checked(filename, fd, &hash, sizeof(hash))
        || hash != ratios_hash)
    {
        close(fd);
        return nullptr;
    }
    const size_t floats = (stats.st_size - sizeof(hash)) / sizeof(float);
    std::vector<float> *peaks = new std::vector<float>(floats);
    if (!read_checked(filename, fd, peaks->data(), floats * sizeof(float))) {
        delete peaks;
        peaks = nullptr;
    }
    close(fd);
    return peaks;
}


// Return nullptr if the file couldn't be read.  A failure isn't cached, so
// the next load will try again.
static std::vector<float> *
cached_load(const std::string &filename, const std::vector<double> &ratios)
{
    std::string cache_filename = filename + ".peaks";
    size_t ratios_hash = PeakCache::Params::hash_ratios(ratios);
    std::vector<float> *peaks = read_cache(cache_filename.c_str(), ratios_hash);
    if (peaks)
        return peaks;
    peaks = read_file(filename, ratios);
    if (peaks)
        write_cache(cache_filename.c_str(), *peaks, ratios_hash);
    return peaks;
}


std::shared_ptr<const PeakCache::Entry>
PeakCache::load(const Params &unresolved)
{
    // The filename is a symlink like 000.wav, which each render replaces.
    // Its target is named by a hash of its contents, so it can be the cache
    // key, and it can't change underneath the .peaks file.
    char *path = realpath(unresolved.filename.c_str(), nullptr);
    if (!path) {
        DEBUG("resolving '" << unresolved.filename << "': "
            << strerror(errno));
        return nullptr;
    }
    const Params params(path, unresolved.start, unresolved.ratios);
    free(path);

    auto found = this->cache.find(params);
    std::shared_ptr<Entry> entry;
    if (found != cache.end()) {
        // DEBUG("entry exists " << params.filename
        //     << " refs: " << found->second.use_count());
        entry = found->second.lock();
    }
    if (!entry) {
        // DEBUG("load " << params.filename);

        auto start = std::chrono::steady_clock::now();
        std::vector<float> *peaks = cached_load(params.filename, params.ratios);
        if (!peaks)
            return nullptr;
        entry.reset(new PeakCache::Entry(params.start, peaks));

        if (print_metrics) {
            // Loading a 3s chunk takes around 3ms.
            static double total_dur;
            static int total_count;
            auto end = std::chrono::steady_clock::now();
            std::chrono::duration<double> dur = end - start;
            total_dur += dur.count();
            total_count++;
            DEBUG("METRIC load " << params.filename << ": " << dur.count()
                << " total_dur: " << total_dur << " of " << total_count);
        }
        gc_roots.push_back(entry);
        cache[params] = entry;
    }
    return entry;
}


void
PeakCache::gc()
{
    // DEBUG("start gc");
    gc_roots.clear();
    auto it = cache.begin();
    // int del = 0, kept = 0;
    while (it != cache.end()) {
        std::shared_ptr<Entry> entry(it->second.lock());
        if (entry.get()) {
            gc_roots.push_back(entry);
            ++it;
            // kept++;
        } else {
            it = cache.erase(it);
            // del++;
        }
    }
    // DEBUG("end gc, del " << del << " kept " << kept);
}
