// The scene on one build of nanovg, see build.sh
#include <cstdint>
#include <cstdio>
#include <mach/mach_time.h>
#include <sstream>
#include <unistd.h>
#include <unordered_map>
#include "bench.h"
#include "plugdata_scene.h"

static int draws;

#if NANOVG_METAL_IMPLEMENTATION
#include "nanovg_mtl.h"
#import <Metal/Metal.h>
#import <QuartzCore/CAMetalLayer.h>
#import <objc/runtime.h>

struct Backend {
    CAMetalLayer* layer = [CAMetalLayer layer];
    NVGcontext* create(int flags)
    {
        auto* nvg = nvgCreateContextForLayer((__bridge void*)layer, NVG_DOUBLE_BUFFER, 64, 64);
#ifdef BENCH_BATCH
        mnvgSetBatchFlags(nvg, flags);
#endif
        return nvg;
    }
    void makeCurrent() { }
    void beginTimer(NVGcontext* nvg) { mnvgBeginGPUTimer(nvg); }
    double endTimer(NVGcontext* nvg)
    {
        double ms = 0;
        while (!mnvgGetGPUTimerResult(nvg, &ms)) usleep(5);
        return ms;
    }
};

#else
#define GL_SILENCE_DEPRECATION
#include <OpenGL/OpenGL.h>
#include <OpenGL/gl3.h>
#define glDrawArrays(...) (draws++, glDrawArrays(__VA_ARGS__))
#define glDrawElements(...) (draws++, glDrawElements(__VA_ARGS__))
#include "nanovg_gl.h"

struct Backend {
    CGLContextObj context = nullptr;
    GLuint query = 0;
    Backend()
    {
        CGLPixelFormatAttribute const attributes[] = { kCGLPFAOpenGLProfile, (CGLPixelFormatAttribute)kCGLOGLPVersion_3_2_Core, kCGLPFAAccelerated, (CGLPixelFormatAttribute)0 };
        CGLPixelFormatObj format;
        GLint count;
        CGLChoosePixelFormat(attributes, &format, &count);
        CGLCreateContext(format, nullptr, &context);
        CGLDestroyPixelFormat(format);
        makeCurrent();
        glGenQueries(1, &query);
    }
    ~Backend() { CGLSetCurrentContext(nullptr); CGLDestroyContext(context); }
    void makeCurrent() { CGLSetCurrentContext(context); }
    void beginTimer(NVGcontext*) { glBeginQuery(GL_TIME_ELAPSED, query); }
    double endTimer(NVGcontext*)
    {
        glEndQuery(GL_TIME_ELAPSED);
        GLuint64 ns = 0;
        glGetQueryObjectui64v(query, GL_QUERY_RESULT, &ns);
        return ns * 1e-6;
    }
    NVGcontext* create(int)
    {
        makeCurrent();
        return nvgCreateContext(0);
    }
};
#endif

struct SceneRun : Run {
    Backend backend;
    NVGcontext *real, *nvg;
    NVGframebuffer* fb;
    Typeface font;
    std::unique_ptr<Scene> scene;
    Area damage;

    SceneRun(SceneDef const& def, int flags, std::string const& root) : font(root + "/Resources/Fonts/InterVariable.ttf")
    {
        real = backend.create(flags);
        nvg = nanovg::create(real);
        fb = nvgCreateFramebuffer(real, width * 2, height * 2, 0);
        nanovg::setMainFramebuffer(nvg, fb);
        scene = std::make_unique<Scene>(nvg, font);
        scene->mixed = !def.file;
        if (def.file) scene->patch = PdPatch::load(root + "/" + def.file, def.rank, font);
        scene->tiles = def.tiles;
        scene->zoom = def.zoom;
        scene->chrome = def.chrome;
        scene->locked = def.locked;
        scene->splitIoletArea = def.ioletArea == 2;
        if (def.ioletArea) scene->theme.ioletArea = rgb(0x808080);
        scene->createImages();
        // Full frames first, so there's something behind a partial redraw and all caches are filled
        damage = { 0, 0, width, height };
        for (int i = 0; i < 4; i++) {
            for (auto& o : scene->patch.objects) o->dirty = true;
            frame();
        }
        if (def.damageW > 0) damage = { def.damageX, def.damageY, def.damageW, def.damageH };
    }

    FrameStats frame() override
    {
        @autoreleasepool {
            backend.makeCurrent();
            scene->record(width, height, damage);
            nvgBindFramebuffer(fb);
            nvgViewport(0, 0, width * 2, height * 2);
            draws = 0;
            FrameStats stats {};
            backend.beginTimer(real);
            double const start = clock_gettime_nsec_np(CLOCK_UPTIME_RAW) * 1e-6;
            nanovg::performRender(nvg);
            stats.cpu = clock_gettime_nsec_np(CLOCK_UPTIME_RAW) * 1e-6 - start;
            stats.gpu = backend.endTimer(real);
            stats.draws = draws;
#ifdef BENCH_BATCH
            auto const s = mnvgGetBatchStats(real);
            stats = { stats.cpu, s.flushMs, stats.gpu, s.calls, s.culled, s.batches, s.draws };
#endif
            return stats;
        }
    }

    std::vector<uint8_t> pixels() override
    {
        backend.makeCurrent();
        std::vector<uint8_t> data(width * height * 16);
        nvgReadPixels(real, fb, 0, 0, width * 2, height * 2, height * 2, data.data());
        return data;
    }

    ~SceneRun() override
    {
        backend.makeCurrent();
        nanovg::destroy(nvg);
        nvgBindFramebuffer(nullptr);
        nvgDeleteFramebuffer(fb);
        nvgDeleteContext(real);
    }
};

#ifdef BENCH_BATCH
static int const L2 = NVG_BATCH_INDEXED, L3 = L2 | NVG_BATCH_MULTITEXTURE, L4 = L3 | NVG_BATCH_REORDER, L5 = L4 | NVG_BATCH_PRECISE;
static std::vector<Level> const allLevels {
    { "0 off", 0 },
    { "0r off runtime shader", NVG_BATCH_RUNTIME_SHADER },
    { "0c off cull", NVG_BATCH_CULL },
    { "1 same uniforms", NVG_BATCH_DEDUPE },
    { "2n indexed unmerged", L2 | NVG_BATCH_NO_MERGE },
    { "2 in order", L2 },
    { "2o reorder 1 texture", L2 | NVG_BATCH_REORDER },
    { "3 multi texture", L3 },
    { "4 reorder", L4 },
    { "5 reorder precise", L5 },
    { "5c 5 + cull", L5 | NVG_BATCH_CULL },
    { "2v 2 + vertex coords", L2 | NVG_BATCH_VERTEX_COORDS },
    { "2s 2 + solo", L2 | NVG_BATCH_SOLO },
    { "2sv 2 + solo + vertex", L2 | NVG_BATCH_SOLO | NVG_BATCH_VERTEX_COORDS },
    { "3sv 3 + solo + vertex", L3 | NVG_BATCH_SOLO | NVG_BATCH_VERTEX_COORDS },
    { "4sv 4 + solo + vertex", L4 | NVG_BATCH_SOLO | NVG_BATCH_VERTEX_COORDS },
    { "osv 2o + solo + vertex", L2 | NVG_BATCH_REORDER | NVG_BATCH_SOLO | NVG_BATCH_VERTEX_COORDS },
};
#else
static std::vector<Level> const allLevels { { "", 0 } };
#endif

#define EXPORT extern "C" __attribute__((visibility("default")))
EXPORT std::vector<Level> const* levels() { return &allLevels; }
EXPORT Run* create(SceneDef const& def, int flags, char const* root)
{
#if NANOVG_METAL_IMPLEMENTATION
    // Counts draw calls when not timing, on whatever class the driver uses for its encoders
    static bool hooked = false;
    if (!hooked && getenv("BENCH_COUNT_DRAWS")) {
        hooked = true;
        id<MTLDevice> device = MTLCreateSystemDefaultDevice();
        auto* pass = [MTLRenderPassDescriptor renderPassDescriptor];
        auto* desc = [MTLTextureDescriptor texture2DDescriptorWithPixelFormat:MTLPixelFormatBGRA8Unorm width:16 height:16 mipmapped:NO];
        desc.usage = MTLTextureUsageRenderTarget;
        pass.colorAttachments[0].texture = [device newTextureWithDescriptor:desc];
        id<MTLRenderCommandEncoder> encoder = [[[device newCommandQueue] commandBuffer] renderCommandEncoderWithDescriptor:pass];
        SEL const plain = @selector(drawPrimitives:vertexStart:vertexCount:);
        SEL const indexed = @selector(drawIndexedPrimitives:indexCount:indexType:indexBuffer:indexBufferOffset:);
        Class cls = object_getClass(encoder);
        [encoder endEncoding];
        using Plain = void (*)(id, SEL, MTLPrimitiveType, NSUInteger, NSUInteger);
        using Indexed = void (*)(id, SEL, MTLPrimitiveType, NSUInteger, MTLIndexType, id, NSUInteger);
        auto const oldPlain = (Plain)class_getMethodImplementation(cls, plain);
        auto const oldIndexed = (Indexed)class_getMethodImplementation(cls, indexed);
        class_replaceMethod(cls, plain, imp_implementationWithBlock(^(id self, MTLPrimitiveType t, NSUInteger s, NSUInteger n) {
            draws++;
            oldPlain(self, plain, t, s, n);
        }), method_getTypeEncoding(class_getInstanceMethod(cls, plain)));
        class_replaceMethod(cls, indexed, imp_implementationWithBlock(^(id self, MTLPrimitiveType t, NSUInteger n, MTLIndexType i, id b, NSUInteger o) {
            draws++;
            oldIndexed(self, indexed, t, n, i, b, o);
        }), method_getTypeEncoding(class_getInstanceMethod(cls, indexed)));
    }
#endif
    return new SceneRun(def, flags, root);
}
