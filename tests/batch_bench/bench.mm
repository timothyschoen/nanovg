// Compares builds of nanovg on plugdata-like scenes. See build.sh for the builds.
#include "bench.h"
#import <ImageIO/ImageIO.h>
#include <algorithm>
#include <array>
#include <cstdlib>
#include <dlfcn.h>
#include <memory>
#include <pthread.h>
#include <string>

#define PRESETS "Resources/Patches/Presets/"
#define ELSE_LIB "Libraries/pd-else/"
static std::vector<SceneDef> const scenes {
    { "window", PRESETS "MiniMock/MiniMock.pd", 0, 1, 1.f, true, false, 0 },
    { "patch", ELSE_LIB "Abstractions/Merda/Modules/brane.m~.pd", 0, 1, 1.f, false, false, 0 },
    { "patch-iolet-area", ELSE_LIB "Abstractions/Merda/Modules/brane.m~.pd", 0, 1, 1.f, false, false, 1 },
    { "patch-iolet-split", ELSE_LIB "Abstractions/Merda/Modules/brane.m~.pd", 0, 1, 1.f, false, false, 2 },
    { "gui", PRESETS "MiniMock/MiniMock.pd", 1, 1, 1.f, false, true, 0 },
    { "help", ELSE_LIB "Documentation/Help-files/plaits~-help.pd", 0, 1, 1.f, false, false, 0 },
    { "zoomed-in", ELSE_LIB "Documentation/Help-files/plaits~-help.pd", 0, 1, 3.f, false, false, 0 },
    { "stress-5x5", ELSE_LIB "Abstractions/Merda/Modules/brane.m~.pd", 0, 5, 0.3f, false, false, 0 },
    { "stress-iolet-area", ELSE_LIB "Abstractions/Merda/Modules/brane.m~.pd", 0, 5, 0.3f, false, false, 1 },
    { "stress-iolet-split", ELSE_LIB "Abstractions/Merda/Modules/brane.m~.pd", 0, 5, 0.3f, false, false, 2 },
    { "mixed", nullptr, 0, 1, 1.f, false, false, 0 },
    { "partial-slider", PRESETS "MiniMock/MiniMock.pd", 1, 1, 1.f, true, true, 0, 300, 300, 140, 40 },
    { "partial-drag", PRESETS "MiniMock/MiniMock.pd", 0, 1, 1.f, true, false, 0, 200, 200, 300, 250 },
};

struct Variant {
    std::string name;
    decltype(&create) create;
    int flags;
};

using Values = std::vector<double>;

static double median(Values v)
{
    std::nth_element(v.begin(), v.begin() + v.size() / 2, v.end());
    return v[v.size() / 2];
}

// Quartiles of a[i] / b[i]: frame i of every variant ran right after one another, at the same clock speeds
static std::array<double, 3> ratio(Values const& a, Values const& b)
{
    Values r(a.size());
    for (size_t i = 0; i < r.size(); i++) r[i] = a[i] / b[i];
    std::sort(r.begin(), r.end());
    return { r[r.size() / 4], r[r.size() / 2], r[r.size() * 3 / 4] };
}

static void writePNG(std::string const& path, std::vector<uint8_t>& data)
{
    auto space = CGColorSpaceCreateDeviceRGB();
    auto bitmap = CGBitmapContextCreate(data.data(), width * 2, height * 2, 8, width * 8, space, kCGImageAlphaPremultipliedFirst | (uint32_t)kCGBitmapByteOrder32Little);
    auto image = CGBitmapContextCreateImage(bitmap);
    auto url = CFURLCreateFromFileSystemRepresentation(nullptr, (UInt8 const*)path.data(), path.size(), false);
    auto dest = CGImageDestinationCreateWithURL(url, CFSTR("public.png"), 1, nullptr);
    CGImageDestinationAddImage(dest, image, nullptr);
    CGImageDestinationFinalize(dest);
    CFRelease(dest); CFRelease(url); CGImageRelease(image); CGContextRelease(bitmap); CGColorSpaceRelease(space);
}

static bool selected(std::string const& list, std::string const& name)
{
    return list.empty() || ("," + list + ",").find("," + name + ",") != std::string::npos;
}

// bench <plugdata root> <output dir> <frames> <scenes> <library[:levels]>...
// Everything is compared with the first library and level. Scenes and levels are comma separated, levels by
// the first word of their name, and may be empty for all. With 0 frames, it compares pixels instead of time.
int main(int argc, char** argv)
{
    std::string const root = argv[1], out = argv[2];
    int const frames = atoi(argv[3]);
    if (!frames) setenv("BENCH_COUNT_DRAWS", "1", 1);

    std::vector<Variant> variants;
    for (int i = 5; i < argc; i++) {
        std::string path = argv[i], only;
        if (auto const colon = path.find(':'); colon != std::string::npos) only = path.substr(colon + 1), path.resize(colon);
        void* lib = dlopen(path.c_str(), RTLD_NOW | RTLD_LOCAL);
        if (!lib) return fprintf(stderr, "%s\n", dlerror()), 1;
        std::string const file = path.substr(path.rfind('/') + 1), base = file.substr(0, file.rfind('.'));
        for (auto& level : *((decltype(&levels))dlsym(lib, "levels"))()) {
            std::string const name = level.name, id = name.substr(0, name.find(' '));
            if (selected(only, id)) variants.push_back({ id.empty() ? base : base + "-" + id, (decltype(&create))dlsym(lib, "create"), level.flags });
        }
    }

    pthread_set_qos_class_self_np(QOS_CLASS_USER_INTERACTIVE, 0);
    puts(frames ? "scene,variant,cpu_ms,flush_ms,gpu_ms,cpu_ratio,cpu_q1,cpu_q3,gpu_ratio,gpu_q1,gpu_q3" : "scene,variant,draws,max_diff,diff_pixels,diff_over_2");
    for (auto& def : scenes) {
        if (!selected(argv[4], def.name)) continue;
        std::vector<std::unique_ptr<Run>> runs;
        for (auto& v : variants) runs.emplace_back(v.create(def, v.flags, root.c_str()));

        std::vector<uint8_t> reference;
        for (size_t i = 0; !frames && i < runs.size(); i++) {
            auto const stats = runs[i]->frame();
            auto pixels = runs[i]->pixels();
            if (i == 0) reference = pixels;
            int maxDiff = 0, differing = 0, over = 0;
            for (size_t p = 0; p < pixels.size(); p += 4) {
                int d = 0;
                for (int c = 0; c < 4; c++) d = std::max(d, abs(pixels[p + c] - reference[p + c]));
                maxDiff = std::max(maxDiff, d);
                differing += d > 0;
                over += d > 2;
            }
            printf("%s,%s,%d,%d,%d,%d\n", def.name, variants[i].name.c_str(), stats.draws, maxDiff, differing, over);
            writePNG(out + "/" + def.name + "-" + variants[i].name + ".png", pixels);
        }

        // Alternate every frame, so clock speed changes affect all variants equally
        int const warmup = 20;
        std::vector<std::array<Values, 3>> times(runs.size());
        for (int i = 0; frames && i < warmup + frames; i++)
            for (size_t j = 0; j < runs.size(); j++) {
                size_t const k = (i + j) % runs.size();
                auto const stats = runs[k]->frame();
                if (i < warmup) continue;
                times[k][0].push_back(stats.cpu);
                times[k][1].push_back(stats.flush);
                times[k][2].push_back(stats.gpu);
            }
        for (size_t i = 0; frames && i < runs.size(); i++) {
            auto& t = times[i];
            auto const c = ratio(t[0], times[0][0]), g = ratio(t[2], times[0][2]);
            printf("%s,%s,%.4f,%.4f,%.4f,%.3f,%.3f,%.3f,%.3f,%.3f,%.3f\n", def.name, variants[i].name.c_str(),
                median(t[0]), median(t[1]), median(t[2]), c[1], c[0], c[2], g[1], g[0], g[2]);
        }
        fflush(stdout);
    }
}
