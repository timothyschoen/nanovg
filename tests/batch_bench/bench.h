#pragma once
#include <cstdint>
#include <vector>

struct Level { char const* name; int flags; };

struct SceneDef {
    char const* name;
    char const* file; // null for drawMixed
    int rank, tiles;
    float zoom;
    bool chrome, locked;
    int ioletArea; // 1: like plugdata, 2: as separate fills
    float damageX, damageY, damageW, damageH; // no width for everything
};

struct FrameStats { double cpu, flush, gpu; int calls, culled, batches, draws; };

static constexpr int width = 1400, height = 900;

// One backend, one scene and one level. Every backend is a library that exports `levels` and `create`
struct Run {
    virtual ~Run() = default;
    virtual FrameStats frame() = 0;
    virtual std::vector<uint8_t> pixels() = 0;
};
extern "C" std::vector<Level> const* levels();
extern "C" Run* create(SceneDef const& def, int flags, char const* root);
