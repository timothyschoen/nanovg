// Copyright (c) 2017 Ollix
//
// Permission is hereby granted, free of charge, to any person obtaining a copy
// of this software and associated documentation files (the "Software"), to deal
// in the Software without restriction, including without limitation the rights
// to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
// copies of the Software, and to permit persons to whom the Software is
// furnished to do so, subject to the following conditions:
//
// The above copyright notice and this permission notice shall be included in all
// copies or substantial portions of the Software.
//
// THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
// IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
// FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
// AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
// LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
// OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
// SOFTWARE.
//
// ---
// Author: olliwang@ollix.com (Olli Wang)

#include <math.h>
#include <stdlib.h>
#include <stdint.h>
#include <stdbool.h>
#include <stdio.h>
#include <string.h>
#include <stdatomic.h>

#define NANOVG_METAL_IMPLEMENTATION 1

#include "nanovg_mtl.h"

// Compiles the shaders when creating a context instead of loading them from mnvg_bitcode.
// Needed as long as the bitcode is older than nanovg_mtl_shaders.metal, see tools/metallib
#ifndef MNVG_COMPILE_SHADERS
#define MNVG_COMPILE_SHADERS 1
#endif
#import <Metal/Metal.h>
#if TARGET_OS_IPHONE
#import <UIKit/UIKit.h>
#else
#import <Cocoa/Cocoa.h>
#import <QuartzCore/QuartzCore.h>
#endif
#import <QuartzCore/CAMetalLayer.h>
#import <simd/simd.h>
#include <TargetConditionals.h>

#include "nanovg.h"

#if TARGET_OS_SIMULATOR
#  include "mnvg_bitcode/simulator.h"
#elif TARGET_OS_IOS
#  include "mnvg_bitcode/ios.h"
#elif TARGET_OS_OSX
#  include "mnvg_bitcode/macos.h"
#elif TARGET_OS_TV
#  include "mnvg_bitcode/tvos.h"
#else
#  define MNVG_INVALID_TARGET
#endif
#if MNVG_COMPILE_SHADERS
#  include "mnvg_bitcode/source.h"
#endif

// ObjC class names are shared by the whole process. Define MNVG_CLASS_SUFFIX when another
// binary in the same process may also contain this file, so the classes don't clash.
#ifdef MNVG_CLASS_SUFFIX
#  define MNVG_JOIN_(a, b) a##_##b
#  define MNVG_JOIN(a, b) MNVG_JOIN_(a, b)
#  define MNVGtexture MNVG_JOIN(MNVGtexture, MNVG_CLASS_SUFFIX)
#  define MNVGbuffers MNVG_JOIN(MNVGbuffers, MNVG_CLASS_SUFFIX)
#  define MNVGcontext MNVG_JOIN(MNVGcontext, MNVG_CLASS_SUFFIX)
#endif

#define MNVG_GET_CONTEXT(ctx) (__bridge MNVGcontext*)(*(void**)ctx)

typedef enum MNVGvertexInputIndex {
    MNVG_VERTEX_INPUT_INDEX_VERTICES = 0,
    MNVG_VERTEX_INPUT_INDEX_VIEW_SIZE = 1,
    MNVG_VERTEX_INPUT_INDEX_CALLS = 2,
    MNVG_VERTEX_INPUT_INDEX_VERTEX_CALLS = 3,
} MNVGvertexInputIndex;

static const float kMNVGidentityXform[6] = { 1.0f, 0.0f, 0.0f, 1.0f, 0.0f, 0.0f };

const MTLBlendFactor MNVGBlendFactors[12] = {
    0,
    MTLBlendFactorZero,
    MTLBlendFactorOne,
    MTLBlendFactorSourceColor,
    MTLBlendFactorOneMinusSourceColor,
    MTLBlendFactorDestinationColor,
    MTLBlendFactorOneMinusDestinationColor,
    MTLBlendFactorSourceAlpha,
    MTLBlendFactorOneMinusSourceAlpha,
    MTLBlendFactorDestinationAlpha,
    MTLBlendFactorOneMinusDestinationAlpha,
    MTLBlendFactorSourceAlphaSaturated
};

struct MNVGblend {
    MTLBlendFactor srcRGB;
    MTLBlendFactor dstRGB;
    MTLBlendFactor srcAlpha;
    MTLBlendFactor dstAlpha;
};
typedef struct MNVGblend MNVGblend;

// One or more consecutive fills, strokes or triangles that can be drawn at once. Its indices are
// contiguous; for a stencil fill they are the shapes, then the fringes, then a quad covering both.
struct MNVGbatch {
    bool stencil;
    int single; // index of the uniforms if this is a single big fill, or -1
    int image;
    int indexOffset;
    int indexCount;
    int shapeCount;
    float bounds[4]; // only for stencil fills, empty if unknown
    MNVGblend blendFunc;
};
typedef struct MNVGbatch MNVGbatch;

// Mirrors `Uniforms` in nanovg_mtl_shaders.metal
struct MNVGfragUniforms {
    int type;
    int innerCol;
    int outerCol;
    int dashCol;
    float scissorMat[6];
    float paintMat[6];
    vector_float2 scissorExt;
    vector_float2 extent;
    float radius;
    float feather;
    float strokeMult;
    float scissorRadius;
    float offset;
    float lineLength;
    int stateData;
    // 2x3 matrix the vertex shader applies to this call's vertices; identity for
    // everything except a cached path replayed at a transform it was not saved at.
    float xform[6];
};

typedef struct MNVGfragUniforms MNVGfragUniforms;


struct MNVGrenderData {
    atomic_int image;
    MNVGbatch* batches;
    atomic_int cbatches;
    atomic_int nbatches;
    uint32_t* indexes;
    atomic_int cindexes;
    atomic_int nindexes;
    struct NVGvertex* verts;
    uint32_t* vertCalls; // for every vertex, the index of its uniforms
    atomic_int cverts;
    atomic_int nverts;
    unsigned char* uniforms;
    atomic_int cuniforms;
    atomic_int nuniforms;
};
typedef struct MNVGrenderData MNVGrenderData;

__attribute__((objc_direct_members))
@interface MNVGtexture : NSObject {
@public
    int id;
    int type;
    int flags;
    id<MTLTexture> tex;
    id<MTLSamplerState> sampler;
    bool valid;
}
@end

__attribute__((objc_direct_members))
@interface MNVGbuffers : NSObject

@property (nonatomic, strong) id<MTLCommandBuffer> commandBuffer;
@property (nonatomic, strong) id<MTLBuffer> viewSizeBuffer;
@property (nonatomic, strong) id<MTLTexture> stencilTexture;
@property (nonatomic, strong) id<MTLBuffer> indexBuffer;
@property (nonatomic, strong) id<MTLBuffer> vertBuffer;
@property (nonatomic, strong) id<MTLBuffer> vertCallBuffer;
@property (nonatomic, strong) id<MTLBuffer> uniformBuffer;
@property (nonatomic, assign) atomic_int isBusy;
@property (nonatomic, assign) MNVGrenderData* renderData;
@end

__attribute__((objc_direct_members))
@interface MNVGcontext : NSObject

@property (nonatomic, strong) id<MTLCommandQueue> commandQueue;
@property (nonatomic, strong) CAMetalLayer* metalLayer;
@property (nonatomic, strong) id <MTLRenderCommandEncoder> renderEncoder;

@property (nonatomic, assign) int fragSize;
@property (nonatomic, assign) int indexSize;
@property (nonatomic, assign) int flags;
@property (nonatomic, assign) vector_uint2 viewPortSize;
@property (nonatomic, assign) MTLClearColor clearColor;
@property (nonatomic, assign) BOOL clearBufferOnFlush;
@property (nonatomic, assign) BOOL captureNextGPUTime;
@property (nonatomic, assign) BOOL gpuTimeReady;
@property (nonatomic, assign) double lastGPUTimeMs;
@property (nonatomic, assign) int lastBoundTexture;
@property (nonatomic, weak)   id<MTLTexture> lastColorTexture;
// Textures
@property (nonatomic, strong) NSMutableArray<MNVGtexture*>* textures;
@property (nonatomic, strong) NSMutableDictionary<NSNumber*, id<MTLFence>>* framebufferFences;
@property int textureId;

// Per frame buffers
@property (nonatomic, assign) MNVGbuffers* buffers;
@property (nonatomic, assign) MNVGrenderData* renderData;
@property (nonatomic, strong) NSMutableArray* cbuffers;
@property (nonatomic, assign) int maxBuffers;
@property (nonatomic, strong) dispatch_semaphore_t semaphore;

@property (nonatomic, strong) dispatch_semaphore_t presentSemaphore;
@property (nonatomic, assign) int maxPresentsInFlight;

// Cached states.
@property (nonatomic, assign) MNVGblend* blendFunc;
@property (nonatomic, strong) id<MTLDepthStencilState> defaultStencilState;
@property (nonatomic, strong) id<MTLDepthStencilState> fillShapeStencilState;
@property (nonatomic, strong) id<MTLDepthStencilState>
fillAntiAliasStencilState;
@property (nonatomic, strong) id<MTLDepthStencilState> fillStencilState;
@property (nonatomic, strong) id<MTLDepthStencilState> strokeShapeStencilState;
@property (nonatomic, strong) id<MTLDepthStencilState>
strokeAntiAliasStencilState;
@property (nonatomic, strong) id<MTLDepthStencilState> strokeClearStencilState;
@property (nonatomic, strong) id<MTLFunction> fragmentFunction;
@property (nonatomic, strong) id<MTLFunction> singleFragmentFunction;
@property (nonatomic, strong) id<MTLFunction> vertexFunction;
@property MTLPixelFormat piplelinePixelFormat;
@property (nonatomic, strong) id<MTLRenderPipelineState> pipelineState;
@property (nonatomic, strong) id<MTLRenderPipelineState> singlePipelineState;
@property (nonatomic, strong) id<MTLRenderPipelineState>
stencilOnlyPipelineState;
@property (nonatomic, strong) id<MTLSamplerState> pseudoSampler;
@property (nonatomic, strong) id<MTLTexture> pseudoTexture;
@property (nonatomic, strong) MTLVertexDescriptor* vertexDescriptor;

- (MNVGtexture*)allocTexture;

- (MNVGtexture*)findTexture:(int)id;

- (void)renderCancel;

- (int)renderCreate;

- (void)renderDelete;

- (int)renderDeleteTexture:(int)image;

- (int)renderCreateTextureWithType:(int)type
                             width:(int)width
                            height:(int)height
                        imageFlags:(int)imageFlags
                              data:(const unsigned char*)data;

- (void)renderFillWithPaint:(NVGpaint*)paint
         compositeOperation:(NVGcompositeOperationState)compositeOperation
                    scissor:(NVGscissor*)scissor
                     fringe:(float)fringe
                     bounds:(const float*)bounds
                      xform:(const float*)xform
                      paths:(const NVGpath*)paths
                     npaths:(int)npaths;

- (void)renderFlush:(MTLScissorRect)scissorRect;

- (int)renderGetTextureSizeForImage:(int)image
                              width:(int*)width
                             height:(int*)height;

- (int)renderGetMaxTextureSize;

- (int)renderGetTextureValid:(int)image;

- (void)blitTextureToScreen:(MNVGtexture*)mnvgTexture;

- (void)renderStrokeWithPaint:(NVGpaint*)paint
           compositeOperation:(NVGcompositeOperationState)compositeOperation
                      scissor:(NVGscissor*)scissor
                       fringe:(float)fringe
                  strokeWidth:(float)strokeWidth
                    lineStyle:(int)lineStyle
                   lineLength:(float)lineLength
                        xform:(const float*)xform
                        paths:(const NVGpath*)paths
                       npaths:(int)npaths;

- (void)renderTrianglesWithPaint:(NVGpaint*) paint
              compositeOperation:(NVGcompositeOperationState)compositeOperation
                         scissor:(NVGscissor*)scissor
                           verts:(const NVGvertex*)verts
                          nverts:(int)nverts
                          fringe:(float)fringe
                            text:(int)text;

- (int)renderUpdateTextureWithImage:(int)image
                                  x:(int)x
                                  y:(int)y
                              width:(int)width
                             height:(int)height
                               data:(const unsigned char*)data;

- (int)renderUpdateTextureWithImage:(int)image
                                  x:(int)x
                                  y:(int)y
                              width:(int)width
                             height:(int)height
                        bytesPerRow:(NSUInteger)bytesPerRow
                               data:(const unsigned char*)data;

- (void)renderViewportWithWidth:(float)width
                         height:(float)height
               devicePixelRatio:(float)devicePixelRatio;

- (void)updateRenderPipelineStatesForBlend:(MNVGblend*)blend
                               pixelFormat:(MTLPixelFormat)pixelFormat;

@end

// Each context is rendered on its owning thread. A process-wide binding lets
// another window redirect a framebuffer pass (including cached images) to the
// drawable between bind and flush. Match OpenGL's per-thread binding semantics.
static _Thread_local NVGframebuffer* s_framebuffer = NULL;

// Not write-combined: that's a lot slower for all the small writes that make up a frame
const MTLResourceOptions kMetalBufferOptions = MTLResourceStorageModeShared;

// A fill that covers more than this many points gets its own draw, see `fragmentShaderSingle`
static const float kSingleFillArea = 150.0f * 150.0f;

#if TARGET_OS_SIMULATOR
const MTLPixelFormat kStencilFormat = MTLPixelFormatDepth32Float_Stencil8;
#else
const MTLPixelFormat kStencilFormat = MTLPixelFormatStencil8;
#endif  // TARGET_OS_SIMULATOR

typedef enum {
    PACK_LINE_STYLE,
    PACK_TEX_TYPE,
    PACK_REVERSE,
    PACK_FLAG_TYPE,
    PACK_OBJECT_STYLE
} PackType;

static int nvg__packStateDataUniform(PackType packType, int value) {
    switch (packType) {
        case PACK_OBJECT_STYLE:
            return (value & 0x01) << 11;
        case PACK_FLAG_TYPE:
            return (value & 0x03) << 9;
        case PACK_LINE_STYLE:
            return (value & 0x03) << 7;
        case PACK_TEX_TYPE:
            return (value & 0x03) << 5;
        case PACK_REVERSE:
            return value & 0x01;
        default:
            return 0;
    }
}

static int nvg__maxi(int a, int b) { return a > b ? a : b; }

void nvg__renderCancel(void* uptr) {
    MNVGcontext* mtl = (__bridge MNVGcontext*)uptr;
    [mtl renderCancel];
}

int nvg__renderCreateTexture(void* uptr, int type, int width,
                             int height, int imageFlags,
                             const unsigned char* data) {
    MNVGcontext* mtl = (__bridge MNVGcontext*)uptr;
    return [mtl renderCreateTextureWithType:type
                                      width:width
                                     height:height
                                 imageFlags:imageFlags
                                       data:data];
}

int nvg__renderCreate(void* uptr) {
    MNVGcontext* mtl = (__bridge MNVGcontext*)uptr;
    return [mtl renderCreate];
}

void nvg__renderDelete(void* uptr) {
    MNVGcontext* mtl = (__bridge_transfer MNVGcontext*)uptr;
    [mtl renderDelete];
}

int nvg__renderDeleteTexture(void* uptr, int image) {
    MNVGcontext* mtl = (__bridge MNVGcontext*)uptr;
    return [mtl renderDeleteTexture:image];
}

void nvg__renderFill(void* uptr, NVGpaint* paint,
                     NVGcompositeOperationState compositeOperation,
                     NVGscissor* scissor, float fringe,
                     const float* bounds, const float* xform,
                     const NVGpath* paths, int npaths) {
    MNVGcontext* mtl = (__bridge MNVGcontext*)uptr;
    [mtl renderFillWithPaint:paint
          compositeOperation:compositeOperation
                     scissor:scissor
                      fringe:fringe
                      bounds:bounds
                       xform:xform
                       paths:paths
                      npaths:npaths];
}

void nvg__renderFlush(void* uptr, NVGscissorBounds scissor) {
    MNVGcontext* mtl = (__bridge MNVGcontext*)uptr;
    MTLScissorRect scissorRect = { .x = scissor.x, .y = scissor.y, .width = scissor.w, .height = scissor.h, };
    [mtl renderFlush: scissorRect];
}


int nvg__renderGetTextureSize(void* uptr, int image, int* w, int* h) {
    MNVGcontext* mtl = (__bridge MNVGcontext*)uptr;
    return [mtl renderGetTextureSizeForImage:image width:w height:h];
}

int nvg__renderGetMaxTextureSize(void* uptr) {
    MNVGcontext* mtl = (__bridge MNVGcontext*)uptr;
    return [mtl renderGetMaxTextureSize];
}

void nvg__renderStroke(void* uptr, NVGpaint* paint,
                       NVGcompositeOperationState compositeOperation,
                       NVGscissor* scissor, float fringe,
                       float strokeWidth, int lineStyle, float lineLength,
                       const float* xform, const NVGpath* paths,
                       int npaths) {
    MNVGcontext* mtl = (__bridge MNVGcontext*)uptr;
    [mtl renderStrokeWithPaint:paint
            compositeOperation:compositeOperation
                       scissor:scissor
                        fringe:fringe
                   strokeWidth:strokeWidth
                     lineStyle:lineStyle
                    lineLength:lineLength
                         xform:xform
                         paths:paths
                        npaths:npaths];
}

void nvg__renderTriangles(
                          void* uptr, NVGpaint* paint, NVGcompositeOperationState compositeOperation,
                          NVGscissor* scissor, const NVGvertex* verts, int nverts, float fringe, int text) {
    MNVGcontext* mtl = (__bridge MNVGcontext*)uptr;
    [mtl renderTrianglesWithPaint:paint
               compositeOperation:compositeOperation
                          scissor:scissor
                            verts:verts
                           nverts:nverts
                           fringe:fringe
                             text:text];
}

int nvg__renderUpdateTexture(void* uptr, int image, int x, int y,
                             int w, int h,
                             const unsigned char* data) {
    MNVGcontext* mtl = (__bridge MNVGcontext*)uptr;
    return [mtl renderUpdateTextureWithImage:image
                                           x:x
                                           y:y
                                       width:w
                                      height:h
                                        data:data];
}

int nvg__renderUpdateTextureWithStride(void* uptr, int image, int x, int y,
                                       int w, int h, int stride,
                                       const unsigned char* data) {
    MNVGcontext* mtl = (__bridge MNVGcontext*)uptr;
    return [mtl renderUpdateTextureWithImage:image
                                           x:x
                                           y:y
                                       width:w
                                      height:h
                                 bytesPerRow:(NSUInteger)stride
                                        data:data];
}

void nvg__renderViewport(void* uptr, float width, float height,
                         float devicePixelRatio) {
    MNVGcontext* mtl = (__bridge MNVGcontext*)uptr;
    [mtl renderViewportWithWidth:width
                          height:height
                devicePixelRatio:devicePixelRatio];
}

int nvg__isTexture(void* uptr, int image)
{
    MNVGcontext* mtl = (__bridge MNVGcontext*)uptr;
    return [mtl renderGetTextureValid: image];
}

#if TARGET_OS_IPHONE

void mnvgSetViewBounds(void* view, int width, int height) {
    [(CAMetalLayer*)[(__bridge UIView*)view layer] setDrawableSize:CGSizeMake(width, height)];
}

NVGcontext* nvgCreateContext(void* view, int flags, int width, int height) {
    CAMetalLayer *metalLayer = (CAMetalLayer*)[(__bridge UIView*)view layer];
    id<MTLDevice> metalDevice = MTLCreateSystemDefaultDevice();
    if (!metalDevice) return NULL;
    
    MTLPixelFormat pixelFormat = MTLPixelFormatBGRA8Unorm;
    
    [metalLayer setPixelFormat:pixelFormat];
    [metalLayer setDevice: metalDevice];
    [metalLayer setDrawableSize:CGSizeMake(width, height)];
    [metalLayer setFramebufferOnly:FALSE];
    return nvgCreateMTL((__bridge void*)metalLayer, flags);
}
#else
void mnvgSetViewBounds(void* view, int width, int height) {
    CGSize newSize = CGSizeMake(width, height);
    CAMetalLayer* layer = (CAMetalLayer*)[(__bridge NSView*)view layer];
    
    if (!CGSizeEqualToSize(layer.drawableSize, newSize)) {
        [layer setDrawableSize:CGSizeMake(width, height)];
    }
}

NVGcontext* nvgCreateContext(void* view, int flags, int width, int height) {
    NSView* nsView = (__bridge NSView*) view;
    CAMetalLayer* metalLayer = (CAMetalLayer*)nsView.layer;
    if (![metalLayer isKindOfClass:[CAMetalLayer class]])
        return NULL;

    if (metalLayer.device == nil)
        metalLayer.device = MTLCreateSystemDefaultDevice();
    if (metalLayer.device == nil)
        return NULL;

    [metalLayer setDrawableSize:CGSizeMake(width, height)];
    return nvgCreateMTL((__bridge void*)metalLayer, flags);
}
#endif

// Layer-based variants: operate on the CAMetalLayer directly, never touching the
// hosting view, so they are safe to call off the main thread.
void mnvgSetLayerDrawableSize(void* layer, int width, int height) {
    CAMetalLayer* metalLayer = (__bridge CAMetalLayer*)layer;
    CGSize const newSize = CGSizeMake(width, height);
    if (!CGSizeEqualToSize(metalLayer.drawableSize, newSize))
        [metalLayer setDrawableSize:newSize];
}

NVGcontext* nvgCreateContextForLayer(void* layer, int flags, int width, int height) {
    CAMetalLayer* metalLayer = (__bridge CAMetalLayer*)layer;
    if (![metalLayer isKindOfClass:[CAMetalLayer class]])
        return NULL;

    if (metalLayer.device == nil)
        metalLayer.device = MTLCreateSystemDefaultDevice();
    if (metalLayer.device == nil)
        return NULL;

    [metalLayer setPixelFormat:MTLPixelFormatBGRA8Unorm];
    [metalLayer setFramebufferOnly:FALSE];
    [metalLayer setDrawableSize:CGSizeMake(width, height)];
    return nvgCreateMTL((__bridge void*)metalLayer, flags);
}

NVGcontext* nvgCreateMTL(void* metalLayer, int flags) {
#ifdef MNVG_INVALID_TARGET
    printf("Metal is only supported on iOS, macOS, and tvOS.\n");
    return NULL;
#endif  // MNVG_INVALID_TARGET
    
    MNVGcontext* mtl = [MNVGcontext new];
    
    mtl.flags = flags;
    mtl.fragSize = sizeof(MNVGfragUniforms);
    mtl.lastBoundTexture = -1;
    mtl.indexSize = 4;  // MTLIndexTypeUInt32
    mtl.metalLayer = (__bridge CAMetalLayer*)metalLayer;
    
    NVGcontext* ctx = nvgCreateInternal((__bridge_retained void*)mtl);
    if (ctx == NULL) goto error;
    return ctx;
    
error:
    // 'mtl' is freed by nvgDeleteInternal.
    if (ctx != NULL) nvgDeleteInternal(ctx);
    return NULL;
}

static void nvg__vset(NVGvertex* vtx, float x, float y, float u, float v) {
    int16_t scaling_factor = 1 << 14;
    vtx->x = x;
    vtx->y = y;
    vtx->u = u * scaling_factor;
    vtx->v = v * scaling_factor;
}

void nvgDeleteContext(NVGcontext* ctx) {
    nvgDeleteInternal(ctx);
}

void nvgBindFramebuffer(NVGframebuffer* framebuffer) {
    s_framebuffer = framebuffer;
}

NVGframebuffer* nvgCreateFramebuffer(NVGcontext* ctx, int width,
                                       int height, int imageFlags) {
    NVGframebuffer* framebuffer = (NVGframebuffer*)malloc(sizeof(NVGframebuffer));
    if (framebuffer == NULL)
        return NULL;
    
    memset(framebuffer, 0, sizeof(NVGframebuffer));
    framebuffer->image = nvgCreateImageARGB(ctx, width, height,
                                            imageFlags,
                                            NULL);
    
    framebuffer->ctx = ctx;
    return framebuffer;
}

void nvgDeleteFramebuffer(NVGframebuffer* framebuffer) {
    if (framebuffer == NULL) return;
    if (s_framebuffer == framebuffer)
        s_framebuffer = NULL;
    if (framebuffer->image > 0) {
        nvgDeleteImage(framebuffer->ctx, framebuffer->image);
    }
    free(framebuffer);
}

void nvgBlitFramebuffer(NVGcontext* ctx, NVGframebuffer* fb, int x, int y, int w, int h)
{
    MNVGcontext* mtl = MNVG_GET_CONTEXT(ctx);
    MNVGtexture* tex = [mtl findTexture:fb->image];
    [mtl blitTextureToScreen:tex];
}

int nvgFramebufferImage(NVGframebuffer* fb)
{
    return fb->image;
}

void nvgViewport(int x, int y, int w, int h) {
    // no-op for Metal
}

void nvgClear(NVGcontext* ctx) {
    MNVGcontext* mtl = MNVG_GET_CONTEXT(ctx);
    mtl.clearColor = MTLClearColorMake(0.f, 0.f, 0.f, 0.f);
    mtl.clearBufferOnFlush = YES;
}

void nvgClearWithColor(NVGcontext* ctx, NVGcolor color) {
    
    MNVGcontext* mtl = MNVG_GET_CONTEXT(ctx);
    float alpha = (float)color.a;
    mtl.clearColor = MTLClearColorMake((float)color.r * alpha,
                                       (float)color.g * alpha,
                                       (float)color.b * alpha,
                                       (float)color.a);
    mtl.clearBufferOnFlush = YES;
}

void nvgReadPixels(NVGcontext* ctx, NVGframebuffer* fb, int x, int y, int width,
                    int height, int total_height, void* data) {
    MNVGcontext* mtl = MNVG_GET_CONTEXT(ctx);
    
    MNVGtexture* tex = [mtl findTexture:fb->image];
    if (tex == nil) return;
    
    NSUInteger bytesPerRow;
    if (tex->type == NVG_TEXTURE_ARGB || tex->type == NVG_TEXTURE_ARGB_SRGB) {
        bytesPerRow = width * 4;
    } else {
        bytesPerRow = width;
    }
    
    // Makes sure the command execution for the image has been done.
    for (MNVGbuffers* buffers in mtl.cbuffers) {
        if (buffers.isBusy && buffers.renderData && buffers.renderData->image == fb->image && buffers.commandBuffer) {
            id<MTLCommandBuffer> commandBuffer = buffers.commandBuffer;
            while(buffers.isBusy) usleep(10);
            break;
        }
    }
    
#if TARGET_OS_SIMULATOR
    CAMetalLayer* metalLayer = mtl.metalLayer;
    const NSUInteger kBufferSize = bytesPerRow * height;
    id<MTLBuffer> buffer = [metalLayer.device
                            newBufferWithLength:kBufferSize
                            options:MTLResourceStorageModeShared];
    
    id<MTLCommandBuffer> commandBuffer = [mtl.commandQueue commandBuffer];
    id<MTLBlitCommandEncoder> blitCommandEncoder = [commandBuffer
                                                    blitCommandEncoder];
    [blitCommandEncoder copyFromTexture:tex->tex
                            sourceSlice:0
                            sourceLevel:0
                           sourceOrigin:MTLOriginMake(x, y, 0)
                             sourceSize:MTLSizeMake(width, height, 1)
                               toBuffer:buffer
                      destinationOffset:0
                 destinationBytesPerRow:bytesPerRow
               destinationBytesPerImage:kBufferSize];
    
    [blitCommandEncoder endEncoding];
    [commandBuffer commit];
    [commandBuffer waitUntilCompleted];
    memcpy(data, [buffer contents], kBufferSize);
#else
    [tex->tex getBytes:data
           bytesPerRow:bytesPerRow
            fromRegion:MTLRegionMake2D(x, y, width, height)
           mipmapLevel:0];
#endif  // TARGET_OS_SIMULATOR
}

void* mnvgDevice(NVGcontext* ctx) {
    MNVGcontext* mtl = MNVG_GET_CONTEXT(ctx);
    return (__bridge void*)mtl.metalLayer.device;
}

void mnvgBeginGPUTimer(NVGcontext* ctx) {
    if (ctx == NULL) return;
    MNVGcontext* mtl = MNVG_GET_CONTEXT(ctx);
    mtl.captureNextGPUTime = YES;
}

int mnvgGetGPUTimerResult(NVGcontext* ctx, double* gpuTimeMs) {
    if (ctx == NULL || gpuTimeMs == NULL) return 0;
    MNVGcontext* mtl = MNVG_GET_CONTEXT(ctx);
    @synchronized (mtl) {
        if (!mtl.gpuTimeReady) return 0;
        *gpuTimeMs = mtl.lastGPUTimeMs;
        mtl.gpuTimeReady = NO;
        return 1;
    }
}

@implementation MNVGbuffers
@end

@implementation MNVGcontext

- (MNVGbatch*)allocBatch {
    MNVGrenderData* renderData = _renderData;
    if (renderData->nbatches + 1 > renderData->cbatches) {
        int cbatches = nvg__maxi(renderData->nbatches + 1, 128) + renderData->cbatches / 2;
        MNVGbatch* batches = (MNVGbatch*)realloc(renderData->batches, sizeof(MNVGbatch) * cbatches);
        if (batches == NULL) return NULL;
        renderData->batches = batches;
        renderData->cbatches = cbatches;
    }
    return &renderData->batches[renderData->nbatches++];
}

- (int)allocFragUniforms:(int)n {
    MNVGrenderData* renderData = _renderData;
    int ret = 0;
    if (renderData->nuniforms + n > renderData->cuniforms) {
        int cuniforms = nvg__maxi(renderData->nuniforms + n, 128) + renderData->cuniforms / 2;
        id<MTLBuffer> buffer = [_metalLayer.device
                                newBufferWithLength:(_fragSize * cuniforms)
                                options:kMetalBufferOptions];
        unsigned char* uniforms = [buffer contents];
        if (_buffers.uniformBuffer != nil) {
            memcpy(uniforms, renderData->uniforms,
                   _fragSize * renderData->nuniforms);
        }
        _buffers.uniformBuffer = buffer;
        renderData->uniforms = uniforms;
        renderData->cuniforms = cuniforms;
    }
    ret = renderData->nuniforms;
    renderData->nuniforms += n;
    return ret;
}

- (int)allocIndexes:(int)n {
    int ret = 0;
    MNVGrenderData* renderData = _renderData;
    if (renderData->nindexes + n > renderData->cindexes) {
        int cindexes = nvg__maxi(renderData->nindexes + n, 4096) + renderData->cindexes / 2;
        id<MTLBuffer> buffer = [_metalLayer.device
                                newBufferWithLength:(_indexSize * cindexes)
                                options:kMetalBufferOptions];
        uint32_t* indexes = [buffer contents];
        if (_buffers.indexBuffer != nil) {
            memcpy(indexes, renderData->indexes, _indexSize * renderData->nindexes);
        }
        _buffers.indexBuffer = buffer;
        renderData->indexes = indexes;
        renderData->cindexes = cindexes;
    }
    ret = renderData->nindexes;
    renderData->nindexes += n;
    return ret;
}

- (MNVGtexture*)allocTexture {
    MNVGtexture* tex = nil;
    
    for (MNVGtexture* texture in _textures) {
        if (texture->valid == 0) {
            tex = texture;
            break;
        }
    }
    if (tex == nil) {
        tex = [MNVGtexture new];
        [_textures addObject:tex];
        tex->id = ++_textureId;
    }
    tex->valid = true;
    return tex;
}

- (int)allocVerts:(int)n {
    MNVGrenderData* renderData = _renderData;
    int ret = 0;
    if (renderData->nverts + n > renderData->cverts) {
        int cverts = nvg__maxi(renderData->nverts + n, 4096) + renderData->cverts / 2;
        id<MTLBuffer> buffer = [_metalLayer.device
                                newBufferWithLength:(sizeof(NVGvertex) * cverts)
                                options:kMetalBufferOptions];
        id<MTLBuffer> callBuffer = [_metalLayer.device
                                    newBufferWithLength:(sizeof(uint32_t) * cverts)
                                    options:kMetalBufferOptions];
        NVGvertex* verts = [buffer contents];
        uint32_t* vertCalls = [callBuffer contents];
        if (_buffers.vertBuffer != nil) {
            memcpy(verts, renderData->verts, sizeof(NVGvertex) * renderData->nverts);
            memcpy(vertCalls, renderData->vertCalls, sizeof(uint32_t) * renderData->nverts);
        }
        _buffers.vertBuffer = buffer;
        _buffers.vertCallBuffer = callBuffer;
        renderData->verts = verts;
        renderData->vertCalls = vertCalls;
        renderData->cverts = cverts;
    }
    ret = renderData->nverts;
    renderData->nverts += n;
    return ret;
}

- (MNVGblend)blendCompositeOperation:(NVGcompositeOperationState)op {
    MNVGblend blend;
    if (op.srcRGB == 0 || op.dstRGB == 0 || op.srcAlpha == 0 || op.dstAlpha == 0)
    {
        blend.srcRGB = MTLBlendFactorOne;
        blend.dstRGB = MTLBlendFactorOneMinusSourceAlpha;
        blend.srcAlpha = MTLBlendFactorOne;
        blend.dstAlpha = MTLBlendFactorOneMinusSourceAlpha;
    }
    else {
        blend.srcRGB = MNVGBlendFactors[op.srcRGB];
        blend.dstRGB = MNVGBlendFactors[op.dstRGB];
        blend.srcAlpha = MNVGBlendFactors[op.srcAlpha];
        blend.dstAlpha = MNVGBlendFactors[op.dstAlpha];
    }
    
    return blend;
}

- (void)checkError:(NSError*)error withMessage:(const char*)message {
    if ((_flags & NVG_DEBUG) == 0) return;
    if (error) {
        printf("Error occurs after %s: %s\n",
               message, [[error localizedDescription] UTF8String]);
    }
}

- (int)convertPaintForFrag:(MNVGfragUniforms*)frag
                     paint:(NVGpaint*)paint
                   scissor:(NVGscissor*)scissor
                     width:(float)width
                    fringe:(float)fringe
                 lineStyle:(int)lineStyle
                lineLength:(float)lineLength
              lineReversed: (int)lineReversed {
    memset(frag, 0, sizeof(*frag));
    
    frag->type = paint->type;
    frag->innerCol = paint->innerColor.rgba32;
    frag->outerCol = paint->outerColor.rgba32;
    frag->dashCol = paint->dashColor.rgba32;
    frag->stateData = nvg__packStateDataUniform(PACK_LINE_STYLE, lineStyle);
    frag->radius = paint->radius;
    frag->feather = paint->feather;
    frag->extent = (vector_float2){paint->extent[0], paint->extent[1]};
    frag->strokeMult = (width * 0.5f + fringe * 0.5f) / fringe;
    frag->lineLength = lineLength;
    memcpy(frag->paintMat, paint->xform, 6 * sizeof(float));
    
    if (scissor->extent[0] < -0.5f || scissor->extent[1] < -0.5f) {
        memset(frag->scissorMat, 0, 6 * sizeof(float));
        frag->scissorExt.x = 1.0f;
        frag->scissorExt.y = 1.0f;
        frag->scissorRadius = 0.0f;
    } else {
        memcpy(frag->scissorMat, scissor->xform, 6 * sizeof(float));
        frag->scissorExt.x = scissor->extent[0];
        frag->scissorExt.y = scissor->extent[1];
        frag->scissorRadius = scissor->radius;
    }
    
    switch (paint->type) {
        case PAINT_TYPE_FILLIMG_ALPHA:
        case PAINT_TYPE_FILLIMG: {
            MNVGtexture* tex = [self findTexture:paint->image];
            if (tex == nil) return 0;
            frag->stateData |= nvg__packStateDataUniform(PACK_TEX_TYPE, tex->type);
            if (tex->flags & NVG_IMAGE_FLIPY)
                frag->stateData |= nvg__packStateDataUniform(PACK_REVERSE, true);
            break;
        }
        case PAINT_TYPE_OBJECT_RECT: {
            frag->stateData |= nvg__packStateDataUniform(PACK_FLAG_TYPE, paint->flag_type);
            frag->stateData |= nvg__packStateDataUniform(PACK_OBJECT_STYLE, paint->flag_outline);
            frag->dashCol = paint->dashColor.rgba32;
            break;
        }
        case PAINT_TYPE_DOUBLE_STROKE_GRAD:
        case PAINT_TYPE_DOUBLE_STROKE:
        case PAINT_TYPE_DOUBLE_STROKE_GRAD_ACTIVITY:
        case PAINT_TYPE_DOUBLE_STROKE_ACTIVITY: {
            if(paint->type == PAINT_TYPE_DOUBLE_STROKE_GRAD_ACTIVITY ||
               paint->type == PAINT_TYPE_DOUBLE_STROKE_ACTIVITY)
            {
                frag->offset = paint->offset;
                frag->strokeMult = (width * 0.18f + fringe * 0.5f) / fringe;
            }
            else {
                frag->strokeMult = (width * 0.11f + fringe * 0.5f) / fringe;
            }
            frag->stateData |= nvg__packStateDataUniform(PACK_REVERSE, lineReversed);
            if(width * 0.4f < fringe)
            {
                float alphaMult = (width * 0.4f) / fringe;
                if(alphaMult < 0.0f) alphaMult = 0.0f;
                if(alphaMult > 1.0f) alphaMult = 1.0f;
                alphaMult *= alphaMult;
                uint32_t alpha = ((uint32_t)frag->innerCol >> 24) & 0xFF;
                frag->innerCol = (int)(((uint32_t)frag->innerCol & 0x00FFFFFFu) | ((uint32_t)(alpha * alphaMult) << 24));
            }
            break;
        }
        default: break;
    }
    return 1;
}

- (int)addVerts:(const NVGvertex*)verts count:(int)n {
    const int first = [self allocVerts:n];
    const uint32_t call = _renderData->nuniforms;
    memcpy(&_renderData->verts[first], verts, sizeof(NVGvertex) * n);
    for (int i = 0; i < n; i++)
        _renderData->vertCalls[first + i] = call;
    return first;
}

- (void)addFan:(const NVGvertex*)verts count:(int)n {
    if (n < 3) return;
    const uint32_t first = [self addVerts:verts count:n];
    const int offset = [self allocIndexes:(n - 2) * 3];
    uint32_t* index = &_renderData->indexes[offset];
    for (int i = 2; i < n; i++) {
        *index++ = first;
        *index++ = first + i - 1;
        *index++ = first + i;
    }
}

- (void)addStrip:(const NVGvertex*)verts count:(int)n {
    if (n < 3) return;
    const uint32_t first = [self addVerts:verts count:n];
    const int offset = [self allocIndexes:(n - 2) * 3];
    uint32_t* index = &_renderData->indexes[offset];
    for (int i = 0; i < n - 2; i++) {
        // Every other triangle is flipped, to keep the same winding
        *index++ = first + i + (i & 1);
        *index++ = first + i + 1 - (i & 1);
        *index++ = first + i + 2;
    }
}

// Takes the uniforms that belong to the vertices added since the last call, and draws everything from
// `indexOffset` on along with the previous batch if possible
- (MNVGbatch*)addCall:(MNVGfragUniforms*)uniforms
                xform:(const float*)xform
                image:(int)image
   compositeOperation:(NVGcompositeOperationState)compositeOperation
          indexOffset:(int)indexOffset
              stencil:(bool)stencil
           shapeCount:(int)shapeCount
               single:(bool)single {
    MNVGrenderData* renderData = _renderData;
    const MNVGblend blend = [self blendCompositeOperation:compositeOperation];
    memcpy(uniforms->xform, xform ? xform : kMNVGidentityXform, sizeof(uniforms->xform));
    const int call = [self allocFragUniforms:1];
    ((MNVGfragUniforms*)renderData->uniforms)[call] = *uniforms;

    if (renderData->nbatches > 0 && !stencil && !single) {
        MNVGbatch* last = &renderData->batches[renderData->nbatches - 1];
        if (!last->stencil && last->single < 0 && memcmp(&last->blendFunc, &blend, sizeof(blend)) == 0
            && (last->image == image || last->image == 0 || image == 0)) {
            if (image != 0) last->image = image;
            last->indexCount = renderData->nindexes - last->indexOffset;
            return last;
        }
    }

    MNVGbatch* batch = [self allocBatch];
    if (batch != NULL)
        *batch = (MNVGbatch){ stencil, single ? call : -1, image, indexOffset, renderData->nindexes - indexOffset, shapeCount, { 0 }, blend };
    return batch;
}

- (void)drawIndexes:(int)offset count:(int)count {
    if (count > 0) {
        [_renderEncoder drawIndexedPrimitives:MTLPrimitiveTypeTriangle
                                   indexCount:count
                                    indexType:MTLIndexTypeUInt32
                                  indexBuffer:_buffers.indexBuffer
                            indexBufferOffset:offset * _indexSize];
    }
}

// Whether `next` can go through the stencil passes together with fills that cover `area`. Adds it to `area` if so
static bool nvg__joinStencilFill(float* area, const MNVGbatch* batch, const MNVGbatch* next) {
    const float* b = next->bounds;
    const bool disjoint = b[2] < area[0] || b[0] > area[2] || b[3] < area[1] || b[1] > area[3];
    if (!next->stencil || !disjoint || area[0] >= area[2] || b[0] >= b[2] || next->image != batch->image
        || memcmp(&next->blendFunc, &batch->blendFunc, sizeof(batch->blendFunc)) != 0)
        return false;

    area[0] = MIN(area[0], b[0]);
    area[1] = MIN(area[1], b[1]);
    area[2] = MAX(area[2], b[2]);
    area[3] = MAX(area[3], b[3]);
    return true;
}

- (void)stencilFills:(const MNVGbatch*)fills count:(int)count {
    const int kCoverCount = 6;

    // Draws shapes.
    [_renderEncoder setCullMode:MTLCullModeNone];
    [_renderEncoder setDepthStencilState:_fillShapeStencilState];
    [_renderEncoder setRenderPipelineState:_stencilOnlyPipelineState];
    for (int i = 0; i < count; i++)
        [self drawIndexes:fills[i].indexOffset count:fills[i].shapeCount];

    // Restores states.
    [_renderEncoder setCullMode:MTLCullModeBack];
    [_renderEncoder setRenderPipelineState:_pipelineState];

    // Draws anti-aliased fragments.
    [_renderEncoder setDepthStencilState:_fillAntiAliasStencilState];
    for (int i = 0; i < count; i++)
        [self drawIndexes:fills[i].indexOffset + fills[i].shapeCount count:fills[i].indexCount - fills[i].shapeCount - kCoverCount];

    // Draws fill.
    [_renderEncoder setDepthStencilState:_fillStencilState];
    for (int i = 0; i < count; i++)
        [self drawIndexes:fills[i].indexOffset + fills[i].indexCount - kCoverCount count:kCoverCount];

    // The fill pass discards fragments outside the scissor, so clear the stencil it left there
    [_renderEncoder setDepthStencilState:_strokeClearStencilState];
    [_renderEncoder setRenderPipelineState:_stencilOnlyPipelineState];
    for (int i = 0; i < count; i++)
        [self drawIndexes:fills[i].indexOffset + fills[i].indexCount - kCoverCount count:kCoverCount];
    [_renderEncoder setRenderPipelineState:_pipelineState];
    [_renderEncoder setDepthStencilState:_defaultStencilState];
}

- (MNVGtexture* __unsafe_unretained)findTexture:(int)id {
    if (id <= 0) return nil;
    return _textures[id - 1];
}

- (void)renderCancel {
    MNVGrenderData* renderData = _buffers.renderData;
    BOOL const heldSlot = (_buffers != nil && _buffers.isBusy);

    _buffers.isBusy = NO;
    if(renderData) {
        renderData->image = 0;
        renderData->nindexes = 0;
        renderData->nverts = 0;
        renderData->nbatches = 0;
        renderData->nuniforms = 0;
    }

    if (heldSlot)
        dispatch_semaphore_signal(_semaphore);
}

- (id<MTLRenderCommandEncoder>)renderCommandEncoderWithColorTexture:
(id<MTLTexture>)colorTexture {
    MTLRenderPassDescriptor *descriptor = [MTLRenderPassDescriptor renderPassDescriptor];
    if (descriptor == nil) {
        return nil;
    }
    
    descriptor.colorAttachments[0].clearColor = _clearColor;
    descriptor.colorAttachments[0].loadAction = _clearBufferOnFlush ? MTLLoadActionClear : MTLLoadActionLoad;
    descriptor.colorAttachments[0].storeAction = MTLStoreActionStore;
    descriptor.colorAttachments[0].texture = colorTexture;
    _clearBufferOnFlush = NO;
    
    descriptor.stencilAttachment.clearStencil = 0;
    descriptor.stencilAttachment.loadAction = MTLLoadActionClear;
    descriptor.stencilAttachment.storeAction = MTLStoreActionDontCare;
    descriptor.stencilAttachment.texture = _buffers.stencilTexture;
    
    id<MTLCommandBuffer> commandBuffer = _buffers.commandBuffer;
    id<MTLRenderCommandEncoder> encoder = [commandBuffer
                                           renderCommandEncoderWithDescriptor:descriptor];
    
    [encoder setCullMode:MTLCullModeBack];
    [encoder setFrontFacingWinding:MTLWindingCounterClockwise];
    [encoder setStencilReferenceValue:0];
    [encoder setViewport:(MTLViewport)
     {0.0, 0.0, _viewPortSize.x, _viewPortSize.y, 0.0, 1.0}];
    
    [encoder setVertexBuffer:_buffers.vertBuffer
                      offset:0
                     atIndex:MNVG_VERTEX_INPUT_INDEX_VERTICES];
    
    [encoder setVertexBuffer:_buffers.viewSizeBuffer
                      offset:0
                     atIndex:MNVG_VERTEX_INPUT_INDEX_VIEW_SIZE];
    
    [encoder setFragmentBuffer:_buffers.uniformBuffer offset:0 atIndex:0];
    
    [encoder setVertexBuffer:_buffers.uniformBuffer
                      offset:0
                     atIndex:MNVG_VERTEX_INPUT_INDEX_CALLS];
    
    [encoder setVertexBuffer:_buffers.vertCallBuffer
                      offset:0
                     atIndex:MNVG_VERTEX_INPUT_INDEX_VERTEX_CALLS];
    
    return encoder;
}

- (int)renderCreate {
    if (_metalLayer.device == nil) {
        id<MTLDevice> device = MTLCreateSystemDefaultDevice();
        _metalLayer.device = device;
    }
    
    // Loads shaders from pre-compiled metal library..
    NSError* error;
    id<MTLDevice> device = _metalLayer.device;
#ifdef MNVG_INVALID_TARGET
    id<MTLLibrary> library = nil;
    return 0;
#endif
    
#if MNVG_COMPILE_SHADERS
    NSString* source = [[NSString alloc] initWithBytes:nanovg_mtl_shaders_metal
                                                length:nanovg_mtl_shaders_metal_len
                                              encoding:NSUTF8StringEncoding];
    id<MTLLibrary> library = [device newLibraryWithSource:source options:nil error:&error];
#else
    unsigned char* metal_library_bitcode;
    unsigned int metal_library_bitcode_len;
#if TARGET_OS_SIMULATOR
    metal_library_bitcode = mnvg_bitcode_simulator;
    metal_library_bitcode_len = mnvg_bitcode_simulator_len;
#elif TARGET_OS_IOS
    if (@available(iOS 8, *)) {
    } else {
        return 0;
    }
    metal_library_bitcode = mnvg_bitcode_ios;
    metal_library_bitcode_len = mnvg_bitcode_ios_len;
#elif TARGET_OS_OSX
    if (@available(macOS 10.11, *)) {
        metal_library_bitcode = mnvg_bitcode_macos;
        metal_library_bitcode_len = mnvg_bitcode_macos_len;
    } else {
        return 0;
    }
#elif TARGET_OS_TV
    metal_library_bitcode = mnvg_bitcode_tvos;
    metal_library_bitcode_len = mnvg_bitcode_tvos_len;
#endif
    
    dispatch_data_t data = dispatch_data_create(metal_library_bitcode,
                                                metal_library_bitcode_len,
                                                NULL,
                                                DISPATCH_DATA_DESTRUCTOR_DEFAULT);
    id<MTLLibrary> library = [device newLibraryWithData:data error:&error];
#endif
    
    [self checkError:error withMessage:"init library"];
    if (library == nil) {
        return 0;
    }
    
    _vertexFunction = [library newFunctionWithName:@"vertexShader"];
    _fragmentFunction = [library newFunctionWithName:@"fragmentShaderAA"];
    _singleFragmentFunction = [library newFunctionWithName:@"fragmentShaderSingle"];
    
    _commandQueue = [device newCommandQueue];
    
    // Initializes the number of available buffers.
    if (_flags & NVG_TRIPLE_BUFFER) {
        _maxBuffers = 3;
    } else if (_flags & NVG_DOUBLE_BUFFER) {
        _maxBuffers = 2;
    } else {
        _maxBuffers = 1;
    }
    _cbuffers = [NSMutableArray arrayWithCapacity:_maxBuffers];
    for (int i = _maxBuffers; i--;) {
        MNVGbuffers *buffer = [MNVGbuffers new];
        buffer.renderData = malloc(sizeof(MNVGrenderData));
        memset(buffer.renderData, 0, sizeof(MNVGrenderData));
        [_cbuffers addObject:buffer];
    }
    _clearBufferOnFlush = NO;
    _semaphore = dispatch_semaphore_create(_maxBuffers);

    // maximumDrawableCount is 2 or 3; clamp defensively in case the layer reports 0
    // (it can, before the layer has been laid out).
    _maxPresentsInFlight = (int)_metalLayer.maximumDrawableCount;
    if (_maxPresentsInFlight < 2) _maxPresentsInFlight = 2;
    if (_maxPresentsInFlight > 3) _maxPresentsInFlight = 3;
    _presentSemaphore = dispatch_semaphore_create(_maxPresentsInFlight);
    
    // Initializes vertex descriptor.
    _vertexDescriptor = [MTLVertexDescriptor vertexDescriptor];
    _vertexDescriptor.attributes[0].format = MTLVertexFormatFloat2;
    _vertexDescriptor.attributes[0].bufferIndex = 0;
    _vertexDescriptor.attributes[0].offset = offsetof(NVGvertex, x);
    
    _vertexDescriptor.attributes[1].format = MTLVertexFormatShort4Normalized;
    _vertexDescriptor.attributes[1].bufferIndex = 0;
    _vertexDescriptor.attributes[1].offset = offsetof(NVGvertex, u);
    
    _vertexDescriptor.attributes[2].format = MTLVertexFormatUInt;
    _vertexDescriptor.attributes[2].bufferIndex = MNVG_VERTEX_INPUT_INDEX_VERTEX_CALLS;
    _vertexDescriptor.attributes[2].offset = 0;
    
    _vertexDescriptor.layouts[0].stride = sizeof(NVGvertex);
    _vertexDescriptor.layouts[0].stepFunction = MTLVertexStepFunctionPerVertex;
    _vertexDescriptor.layouts[MNVG_VERTEX_INPUT_INDEX_VERTEX_CALLS].stride = sizeof(uint32_t);
    _vertexDescriptor.layouts[MNVG_VERTEX_INPUT_INDEX_VERTEX_CALLS].stepFunction = MTLVertexStepFunctionPerVertex;
    
    // Initialzes textures.
    _textureId = 0;
    _textures = [NSMutableArray array];
    
    MTLSamplerDescriptor* samplerDescriptor = [MTLSamplerDescriptor new];
    _pseudoSampler = [_metalLayer.device
                      newSamplerStateWithDescriptor:samplerDescriptor];
    
    // Initializes pseudo texture
    const int kPseudoTextureImage = [self
                                     renderCreateTextureWithType:NVG_TEXTURE_ALPHA
                                     width:1
                                     height:1
                                     imageFlags:0
                                     data:NULL];
    MNVGtexture* tex = [self findTexture:kPseudoTextureImage];
    _pseudoTexture = tex->tex;
    
    // Initializes default blend states.
    _blendFunc = malloc(sizeof(MNVGblend));
    _blendFunc->srcRGB = MTLBlendFactorOne;
    _blendFunc->dstRGB = MTLBlendFactorOneMinusSourceAlpha;
    _blendFunc->srcAlpha = MTLBlendFactorOne;
    _blendFunc->dstAlpha = MTLBlendFactorOneMinusSourceAlpha;
    
    // Initializes stencil states.
    MTLDepthStencilDescriptor* stencilDescriptor = [MTLDepthStencilDescriptor new];
    
    // Default stencil state.
    _defaultStencilState = [device
                            newDepthStencilStateWithDescriptor:stencilDescriptor];
    
    
    // Fill shape stencil.
    MTLStencilDescriptor* frontFaceStencilDescriptor = [MTLStencilDescriptor new];
    frontFaceStencilDescriptor.stencilCompareFunction = MTLCompareFunctionAlways;
    frontFaceStencilDescriptor.depthStencilPassOperation = MTLStencilOperationIncrementWrap;
    
    MTLStencilDescriptor* backFaceStencilDescriptor = [MTLStencilDescriptor new];
    backFaceStencilDescriptor.stencilCompareFunction = MTLCompareFunctionAlways;
    backFaceStencilDescriptor.depthStencilPassOperation = MTLStencilOperationDecrementWrap;
    
    stencilDescriptor.depthCompareFunction = MTLCompareFunctionAlways;
    stencilDescriptor.backFaceStencil = backFaceStencilDescriptor;
    stencilDescriptor.frontFaceStencil = frontFaceStencilDescriptor;
    _fillShapeStencilState = [device
                              newDepthStencilStateWithDescriptor:stencilDescriptor];
    
    // Fill anti-aliased stencil.
    frontFaceStencilDescriptor.stencilCompareFunction = MTLCompareFunctionEqual;
    frontFaceStencilDescriptor.stencilFailureOperation = MTLStencilOperationKeep;
    frontFaceStencilDescriptor.depthFailureOperation = MTLStencilOperationKeep;
    frontFaceStencilDescriptor.depthStencilPassOperation = MTLStencilOperationZero;
    
    stencilDescriptor.backFaceStencil = nil;
    stencilDescriptor.frontFaceStencil = frontFaceStencilDescriptor;
    _fillAntiAliasStencilState = [device
                                  newDepthStencilStateWithDescriptor:stencilDescriptor];
    
    // Fill stencil.
    frontFaceStencilDescriptor.stencilCompareFunction = MTLCompareFunctionNotEqual;
    frontFaceStencilDescriptor.stencilFailureOperation = MTLStencilOperationZero;
    frontFaceStencilDescriptor.depthFailureOperation = MTLStencilOperationZero;
    frontFaceStencilDescriptor.depthStencilPassOperation = MTLStencilOperationZero;
    
    stencilDescriptor.backFaceStencil = nil;
    stencilDescriptor.frontFaceStencil = frontFaceStencilDescriptor;
    _fillStencilState = [device
                         newDepthStencilStateWithDescriptor:stencilDescriptor];
    
    // Stroke shape stencil.
    frontFaceStencilDescriptor.stencilCompareFunction = MTLCompareFunctionEqual;
    frontFaceStencilDescriptor.stencilFailureOperation = MTLStencilOperationKeep;
    frontFaceStencilDescriptor.depthFailureOperation = MTLStencilOperationKeep;
    frontFaceStencilDescriptor.depthStencilPassOperation = MTLStencilOperationIncrementClamp;
    
    stencilDescriptor.backFaceStencil = nil;
    stencilDescriptor.frontFaceStencil = frontFaceStencilDescriptor;
    _strokeShapeStencilState = [device
                                newDepthStencilStateWithDescriptor:stencilDescriptor];
    
    // Stroke anti-aliased stencil.
    frontFaceStencilDescriptor.depthStencilPassOperation = MTLStencilOperationKeep;
    
    stencilDescriptor.backFaceStencil = nil;
    stencilDescriptor.frontFaceStencil = frontFaceStencilDescriptor;
    _strokeAntiAliasStencilState = [device
                                    newDepthStencilStateWithDescriptor:stencilDescriptor];
    
    // Stroke clear stencil.
    frontFaceStencilDescriptor.stencilCompareFunction = MTLCompareFunctionAlways;
    frontFaceStencilDescriptor.stencilFailureOperation = MTLStencilOperationZero;
    frontFaceStencilDescriptor.depthFailureOperation = MTLStencilOperationZero;
    frontFaceStencilDescriptor.depthStencilPassOperation = MTLStencilOperationZero;
    
    stencilDescriptor.backFaceStencil = nil;
    stencilDescriptor.frontFaceStencil = frontFaceStencilDescriptor;
    _strokeClearStencilState = [device
                                newDepthStencilStateWithDescriptor:stencilDescriptor];
    
    _framebufferFences = [NSMutableDictionary dictionary];
    
    return 1;
}

- (int)renderCreateTextureWithType:(int)type
                             width:(int)width
                            height:(int)height
                        imageFlags:(int)imageFlags
                              data:(const unsigned char*)data {
    MNVGtexture* tex = [self allocTexture];
    
    if (tex == nil) return 0;
    
    MTLPixelFormat pixelFormat = MTLPixelFormatBGRA8Unorm;
    if (type == NVG_TEXTURE_ALPHA) {
        pixelFormat = MTLPixelFormatR8Unorm;
    }
    else if(type == NVG_TEXTURE_ARGB_SRGB)
    {
        pixelFormat = MTLPixelFormatBGRA8Unorm_sRGB;
    }
    
    tex->type = type;
    tex->flags = imageFlags;
    
    MTLTextureDescriptor *textureDescriptor = [MTLTextureDescriptor
                                               texture2DDescriptorWithPixelFormat:pixelFormat
                                               width:width
                                               height:height
                                               mipmapped:(imageFlags & NVG_IMAGE_GENERATE_MIPMAPS ? YES : NO)];
    textureDescriptor.usage = MTLTextureUsageShaderRead
    | MTLTextureUsageRenderTarget;
#if TARGET_OS_SIMULATOR
    textureDescriptor.storageMode = MTLStorageModePrivate;
#endif  // TARGET_OS_SIMULATOR
    tex->tex = [_metalLayer.device newTextureWithDescriptor:textureDescriptor];
    
    if (data != NULL) {
        NSUInteger bytesPerRow;
        if (tex->type == NVG_TEXTURE_ARGB || tex->type == NVG_TEXTURE_ARGB_SRGB) {
            bytesPerRow = width * 4;
        } else {
            bytesPerRow = (width + 3) & ~3;
        }
        
        if (textureDescriptor.storageMode == MTLStorageModePrivate) {
            const NSUInteger kBufferSize = bytesPerRow * height;
            id<MTLBuffer> buffer = [_metalLayer.device
                                    newBufferWithLength:kBufferSize
                                    options:MTLResourceStorageModeShared];
            memcpy([buffer contents], data, kBufferSize);
            
            id<MTLCommandBuffer> commandBuffer = [_commandQueue commandBuffer];
            id<MTLBlitCommandEncoder> blitCommandEncoder = [commandBuffer
                                                            blitCommandEncoder];
            [blitCommandEncoder copyFromBuffer:buffer
                                  sourceOffset:0
                             sourceBytesPerRow:bytesPerRow
                           sourceBytesPerImage:kBufferSize
                                    sourceSize:MTLSizeMake(width, height, 1)
                                     toTexture:tex->tex
                              destinationSlice:0
                              destinationLevel:0
                             destinationOrigin:MTLOriginMake(0, 0, 0)];
            
            [blitCommandEncoder endEncoding];
            [commandBuffer commit];
            [commandBuffer waitUntilCompleted];
        } else {
            [tex->tex replaceRegion:MTLRegionMake2D(0, 0, width, height)
                        mipmapLevel:0
                          withBytes:data
                        bytesPerRow:bytesPerRow];
        }
        
        if (imageFlags & NVG_IMAGE_GENERATE_MIPMAPS) {
            id<MTLCommandBuffer> commandBuffer = [_commandQueue commandBuffer];
            id<MTLBlitCommandEncoder> encoder = [commandBuffer blitCommandEncoder];
            [encoder generateMipmapsForTexture:tex->tex];
            [encoder endEncoding];
            [commandBuffer commit];
            [commandBuffer waitUntilCompleted];
        }
    }
    
    MTLSamplerDescriptor* samplerDescriptor = [MTLSamplerDescriptor new];
    if (imageFlags & NVG_IMAGE_NEAREST) {
        samplerDescriptor.minFilter = MTLSamplerMinMagFilterNearest;
        samplerDescriptor.magFilter = MTLSamplerMinMagFilterNearest;
        if (imageFlags & NVG_IMAGE_GENERATE_MIPMAPS)
            samplerDescriptor.mipFilter = MTLSamplerMipFilterNearest;
    } else {
        samplerDescriptor.minFilter = MTLSamplerMinMagFilterLinear;
        samplerDescriptor.magFilter = MTLSamplerMinMagFilterLinear;
        if (imageFlags & NVG_IMAGE_GENERATE_MIPMAPS)
            samplerDescriptor.mipFilter = MTLSamplerMipFilterLinear;
    }
    
    if (imageFlags & NVG_IMAGE_REPEATX) {
        samplerDescriptor.sAddressMode = MTLSamplerAddressModeRepeat;
    } else {
        samplerDescriptor.sAddressMode = MTLSamplerAddressModeClampToEdge;
    }
    
    if (imageFlags & NVG_IMAGE_REPEATY) {
        samplerDescriptor.tAddressMode = MTLSamplerAddressModeRepeat;
    } else {
        samplerDescriptor.tAddressMode = MTLSamplerAddressModeClampToEdge;
    }
    
    tex->sampler = [_metalLayer.device
                    newSamplerStateWithDescriptor:samplerDescriptor];
    
    return tex->id;
}

- (void)renderDelete {
    if (_presentSemaphore != nil) {
        for (int i = 0; i < _maxPresentsInFlight; ++i) {
            if (dispatch_semaphore_wait(_presentSemaphore,
                                        dispatch_time(DISPATCH_TIME_NOW, 500 * NSEC_PER_MSEC)) != 0)
                break;
        }
        for (int i = 0; i < _maxPresentsInFlight; ++i)
            dispatch_semaphore_signal(_presentSemaphore);
    }

    if (_semaphore != nil) {
        for (int i = 0; i < _maxBuffers; ++i) {
            if (dispatch_semaphore_wait(_semaphore,
                                        dispatch_time(DISPATCH_TIME_NOW, 500 * NSEC_PER_MSEC)) != 0)
                break;
        }
        for (int i = 0; i < _maxBuffers; ++i)
            dispatch_semaphore_signal(_semaphore);
    }

    [self renderCancel];

    for (MNVGbuffers* buffers in _cbuffers) {
        buffers.commandBuffer = nil;
        buffers.viewSizeBuffer = nil;
        buffers.stencilTexture = nil;
        buffers.indexBuffer = nil;
        buffers.vertBuffer = nil;
        buffers.vertCallBuffer = nil;
        buffers.uniformBuffer = nil;
        free(buffers.renderData->batches);
    }
    
    for (MNVGtexture* texture in _textures) {
        texture->tex = nil;
        texture->sampler = nil;
    }
    
    free(_blendFunc);
    _commandQueue = nil;
    _renderEncoder = nil;
    _textures = nil;
    _cbuffers = nil;
    _defaultStencilState = nil;
    _fillShapeStencilState = nil;
    _fillAntiAliasStencilState = nil;
    _strokeShapeStencilState = nil;
    _strokeAntiAliasStencilState = nil;
    _strokeClearStencilState = nil;
    _fragmentFunction = nil;
    _singleFragmentFunction = nil;
    _vertexFunction = nil;
    _pipelineState = nil;
    _singlePipelineState = nil;
    _stencilOnlyPipelineState = nil;
    _pseudoTexture = nil;
    _vertexDescriptor = nil;
    _metalLayer.device = nil;
    _metalLayer = nil;
}

- (int)renderDeleteTexture:(int)image {
    if(image <= 0) return 0;
    MNVGtexture* texture = _textures[image-1];
    if(texture == nil) return 0;
    
    if (texture->tex != nil &&
        (texture->flags & NVG_IMAGE_NODELETE) == 0) {
        texture->tex = nil;
        texture->sampler = nil;
    }
    [_framebufferFences removeObjectForKey:@(image)];
    texture->valid = 0;
    texture->flags = 0;
    return 1;
}

- (void)renderFillWithPaint:(NVGpaint*)paint
         compositeOperation:(NVGcompositeOperationState)compositeOperation
                    scissor:(NVGscissor*)scissor
                     fringe:(float)fringe
                     bounds:(const float*)bounds
                      xform:(const float*)xform
                      paths:(const NVGpath*)paths
                     npaths:(int)npaths {
    const bool stencil = npaths != 1 || !paths[0].convex;
    const bool single = !stencil && (bounds[2] - bounds[0]) * (bounds[3] - bounds[1]) > kSingleFillArea;
    const int indexOffset = _renderData->nindexes;
    for (int i = 0; i < npaths; i++)
        [self addFan:paths[i].fill count:paths[i].nfill];
    const int shapeCount = _renderData->nindexes - indexOffset;
    for (int i = 0; i < npaths; i++)
        [self addStrip:paths[i].stroke count:paths[i].nstroke];

    if (stencil) {
        NVGvertex quad[4];
        nvg__vset(&quad[0], bounds[2], bounds[3], 0.5f, 1.0f);
        nvg__vset(&quad[1], bounds[2], bounds[1], 0.5f, 1.0f);
        nvg__vset(&quad[2], bounds[0], bounds[3], 0.5f, 1.0f);
        nvg__vset(&quad[3], bounds[0], bounds[1], 0.5f, 1.0f);
        [self addStrip:quad count:4];
    }

    MNVGfragUniforms frag;
    [self convertPaintForFrag:&frag
                        paint:paint
                      scissor:scissor
                        width:fringe
                       fringe:fringe
                    lineStyle:NVG_LINE_SOLID
                   lineLength:0.0f
                 lineReversed:0];
    MNVGbatch* batch = [self addCall:&frag
                               xform:xform
                               image:paint->image
                  compositeOperation:compositeOperation
                         indexOffset:indexOffset
                             stencil:stencil
                          shapeCount:shapeCount
                              single:single];
    if (batch != NULL && stencil && xform == NULL) {
        batch->bounds[0] = bounds[0] - fringe;
        batch->bounds[1] = bounds[1] - fringe;
        batch->bounds[2] = bounds[2] + fringe;
        batch->bounds[3] = bounds[3] + fringe;
    }
}

- (void)renderFlush:(MTLScissorRect)scissorRect {
    // Cancelled if the drawable is invisible.
    if (_viewPortSize.x == 0 || _viewPortSize.y == 0) {
        [self renderCancel];
        return;
    }
    
    id<MTLCommandBuffer> commandBuffer = [_commandQueue commandBuffer];
    id<MTLTexture> colorTexture = nil;
    vector_uint2 textureSize;
    _buffers.commandBuffer = commandBuffer;
    __block MNVGbuffers* buffers = _buffers;
    __weak MNVGcontext* weakSelf = self;
    __weak MNVGbuffers* weakBuffers = buffers;
    BOOL const captureGPUTime = _captureNextGPUTime;
    _captureNextGPUTime = NO;
    
    [commandBuffer enqueue];
    [commandBuffer addCompletedHandler:^(id<MTLCommandBuffer> buffer) {
        MNVGcontext* strongSelf = weakSelf;
        if (captureGPUTime && strongSelf && buffer.status == MTLCommandBufferStatusCompleted) {
            CFTimeInterval const start = buffer.GPUStartTime;
            CFTimeInterval const end = buffer.GPUEndTime;
            if (end > start) {
                @synchronized (strongSelf) {
                    strongSelf.lastGPUTimeMs = (end - start) * 1000.0;
                    strongSelf.gpuTimeReady = YES;
                }
            }
        }
        if(weakBuffers) {
            MNVGrenderData* renderData = [weakBuffers renderData];
            renderData->image = 0;
            renderData->nindexes = 0;
            renderData->nverts = 0;
            renderData->nbatches = 0;
            renderData->nuniforms = 0;
            [weakBuffers setIsBusy:NO];
            [weakBuffers setCommandBuffer:nil];
        }
        if(strongSelf) {
            dispatch_semaphore_signal([strongSelf semaphore]);
        }
    }];
    
    MNVGrenderData* renderData = _renderData;
    if (s_framebuffer == NULL ||
        MNVG_GET_CONTEXT(s_framebuffer->ctx) != (__bridge void*)self) {
        textureSize = _viewPortSize;
    } else {  // renders in framebuffer
        renderData->image = s_framebuffer->image;
        MNVGtexture* tex = [self findTexture:s_framebuffer->image];
        colorTexture = tex->tex;
        textureSize = (vector_uint2){(uint)colorTexture.width,
            (uint)colorTexture.height};
        
        NSNumber* imageKey = @(renderData->image);
        id<MTLFence> fence = _framebufferFences[imageKey];
        if (!fence) {
            fence = [_metalLayer.device newFence];
            _framebufferFences[imageKey] = fence;
        }
        
        // Signal fence after rendering completes
        [_renderEncoder updateFence:fence afterStages:MTLRenderStageFragment];
    }
    if (textureSize.x == 0 || textureSize.y == 0) return;
    [self updateStencilTextureToSize:&textureSize];
    
    id<CAMetalDrawable> drawable = nil;
    if (colorTexture == nil) {
        drawable = _metalLayer.nextDrawable;
        colorTexture = drawable.texture;
    }
    
    scissorRect.x = MAX(0, scissorRect.x);
    scissorRect.y = MAX(0, scissorRect.y);
    scissorRect.width = MIN(textureSize.x, scissorRect.width);
    scissorRect.height = MIN(textureSize.y, scissorRect.height);
    
    _renderEncoder = [self renderCommandEncoderWithColorTexture:colorTexture];
    [_renderEncoder setScissorRect: scissorRect];
    
    [self updateRenderPipelineStatesForBlend:_blendFunc
                                 pixelFormat:colorTexture.pixelFormat];
    if(_pipelineState != nil) [_renderEncoder setRenderPipelineState:_pipelineState];
    if (_renderEncoder == nil) return;

    for (int i = 0; i < renderData->nbatches; i++) {
        MNVGbatch* batch = &renderData->batches[i];

        [self updateRenderPipelineStatesForBlend:&batch->blendFunc
                                     pixelFormat:colorTexture.pixelFormat];
        [self bindImage:batch->image];

        if (batch->stencil) {
            float area[4];
            memcpy(area, batch->bounds, sizeof(area));
            while (i + 1 < renderData->nbatches && nvg__joinStencilFill(area, batch, &renderData->batches[i + 1]))
                i++;
            [self stencilFills:batch count:(int)(&renderData->batches[i] - batch) + 1];
        } else if (batch->single >= 0) {
            [_renderEncoder setRenderPipelineState:_singlePipelineState];
            [_renderEncoder setFragmentBytes:&((MNVGfragUniforms*)renderData->uniforms)[batch->single]
                                      length:sizeof(MNVGfragUniforms)
                                     atIndex:1];
            [self drawIndexes:batch->indexOffset count:batch->indexCount];
            [_renderEncoder setRenderPipelineState:_pipelineState];
        } else
            [self drawIndexes:batch->indexOffset count:batch->indexCount];
    }

    [_renderEncoder endEncoding];
    _renderEncoder = nil;
    
    if (drawable && !_metalLayer.presentsWithTransaction) {
        [_buffers.commandBuffer presentDrawable:drawable];
    }
    
    [_buffers.commandBuffer commit];
    
    if (drawable && _metalLayer.presentsWithTransaction) {
        [_buffers.commandBuffer waitUntilScheduled];
        [drawable present];
    }
    
    _lastBoundTexture = -1;
}

- (int)renderGetTextureSizeForImage:(int)image
                              width:(int*)width
                             height:(int*)height {
    MNVGtexture* tex = [self findTexture:image];
    if (tex == nil) return 0;
    *width = (int)tex->tex.width;
    *height = (int)tex->tex.height;
    return 1;
}

- (int)renderGetMaxTextureSize {
    return 8192;
}

- (int)renderGetTextureValid:(int)image {
    MNVGtexture* tex = [self findTexture:image];
    return tex != nil && tex->id > 0 && tex->valid && tex->tex != nil;
}

- (void)blitTextureToScreen:(MNVGtexture *)mnvgTexture
{
    dispatch_semaphore_wait(_presentSemaphore, DISPATCH_TIME_FOREVER);

    // Create a blit command encoder
    id<MTLCommandBuffer> commandBuffer = [_commandQueue commandBuffer];
    id<MTLBlitCommandEncoder> blitEncoder = [commandBuffer blitCommandEncoder];

    if (commandBuffer == nil || blitEncoder == nil) {
        dispatch_semaphore_signal(_presentSemaphore);
        return;
    }

    __weak MNVGcontext* weakSelf = self;
    [commandBuffer addCompletedHandler:^(id<MTLCommandBuffer> buffer) {
        MNVGcontext* strongSelf = weakSelf;
        if (strongSelf) {
            dispatch_semaphore_signal([strongSelf presentSemaphore]);
        }
    }];

    NSNumber* imageKey = @(mnvgTexture->id);
    id<MTLFence> fence = _framebufferFences[imageKey];
    if (fence) {
        [blitEncoder waitForFence:fence];
    }

    id<CAMetalDrawable> drawable = nil;
    drawable = _metalLayer.nextDrawable;

    // Get the texture from the drawable (the screen or render target)
    id<MTLTexture> drawableTexture = drawable.texture;

    if (drawableTexture) {
        NSUInteger const copyWidth  = MIN(mnvgTexture->tex.width,  drawableTexture.width);
        NSUInteger const copyHeight = MIN(mnvgTexture->tex.height, drawableTexture.height);

        // Blit the texture onto the drawable texture
        [blitEncoder copyFromTexture:mnvgTexture->tex
                         sourceSlice:0
                         sourceLevel:0
                        sourceOrigin:MTLOriginMake(0, 0, 0)
                          sourceSize:MTLSizeMake(copyWidth, copyHeight, 1)
                           toTexture:drawableTexture
                    destinationSlice:0
                    destinationLevel:0
                   destinationOrigin:MTLOriginMake(0, 0, 0)];
    }

    // End encoding
    [blitEncoder endEncoding];
    
    if (drawable && _metalLayer.presentsWithTransaction) {
        [commandBuffer commit];
        [commandBuffer waitUntilScheduled];
        [drawable present];
    }
    else if(drawable) {
        [commandBuffer presentDrawable:drawable];
        [commandBuffer commit];
    }
    else {
        [commandBuffer commit];
    }
}


- (void)renderStrokeWithPaint:(NVGpaint*)paint
           compositeOperation:(NVGcompositeOperationState)compositeOperation
                      scissor:(NVGscissor*)scissor
                       fringe:(float)fringe
                  strokeWidth:(float)strokeWidth
                    lineStyle: (int)lineStyle
                   lineLength: (float)lineLength
                        xform:(const float*)xform
                        paths:(const NVGpath*)paths
                       npaths:(int)npaths
{
    const int indexOffset = _renderData->nindexes;
    int lineReversed = 0;
    for (int i = 0; i < npaths; i++) {
        if (paths[i].nstroke > 0) lineReversed = paths[i].reversed;
        [self addStrip:paths[i].stroke count:paths[i].nstroke];
    }

    MNVGfragUniforms frag;
    [self convertPaintForFrag:&frag
                        paint:paint
                      scissor:scissor
                        width:strokeWidth
                       fringe:fringe
                    lineStyle:lineStyle
                   lineLength:lineLength
                 lineReversed:lineReversed];
    [self addCall:&frag
                 xform:xform
                 image:paint->image
    compositeOperation:compositeOperation
           indexOffset:indexOffset
               stencil:false
            shapeCount:0
                single:false];
}

- (void)renderTrianglesWithPaint:(NVGpaint*) paint
              compositeOperation:(NVGcompositeOperationState)compositeOperation
                         scissor:(NVGscissor*)scissor
                           verts:(const NVGvertex*)verts
                          nverts:(int)nverts
                          fringe:(float)fringe
                            text:(int)text {
    const uint32_t first = [self addVerts:verts count:nverts];
    const int indexOffset = [self allocIndexes:nverts];
    for (int i = 0; i < nverts; i++)
        _renderData->indexes[indexOffset + i] = first + i;

    MNVGfragUniforms frag;
    [self convertPaintForFrag:&frag
                        paint:paint
                      scissor:scissor
                        width:1.0f
                       fringe:fringe
                    lineStyle:NVG_LINE_SOLID
                   lineLength:0.0f
                 lineReversed:0];
    if (text) frag.type = PAINT_TYPE_TEXT;

    // The first triangle of a quad is half of it, also when it is rotated
    const float area = nverts == 6 ? fabsf((verts[1].x - verts[0].x) * (verts[2].y - verts[0].y) - (verts[2].x - verts[0].x) * (verts[1].y - verts[0].y)) : 0.0f;
    [self addCall:&frag
                 xform:NULL
                 image:paint->image
    compositeOperation:compositeOperation
           indexOffset:indexOffset
               stencil:false
            shapeCount:0
                single:area > kSingleFillArea];
}

- (int)renderUpdateTextureWithImage:(int)image
                                  x:(int)x
                                  y:(int)y
                              width:(int)width
                             height:(int)height
                               data:(const unsigned char*)data {
    MNVGtexture* tex = [self findTexture:image];
    
    if (tex == nil) return 0;
    
    unsigned char* bytes;
    NSUInteger bytesPerRow;
    if (tex->type == NVG_TEXTURE_ARGB || tex->type == NVG_TEXTURE_ARGB_SRGB) {
        bytesPerRow = tex->tex.width * 4;
        bytes = (unsigned char*)data + y * bytesPerRow + x * 4;
    } else {
        bytesPerRow = tex->tex.width;
        bytes = (unsigned char*)data + y * bytesPerRow + x;
    }
    
#if TARGET_OS_SIMULATOR
    const NSUInteger kBufferSize = bytesPerRow * height;
    id<MTLBuffer> buffer = [_metalLayer.device
                            newBufferWithLength:kBufferSize
                            options:MTLResourceStorageModeShared];
    memcpy([buffer contents], bytes, kBufferSize);
    
    id<MTLCommandBuffer> commandBuffer = [_commandQueue commandBuffer];
    id<MTLBlitCommandEncoder> blitCommandEncoder = [commandBuffer
                                                    blitCommandEncoder];
    [blitCommandEncoder copyFromBuffer:buffer
                          sourceOffset:0
                     sourceBytesPerRow:bytesPerRow
                   sourceBytesPerImage:kBufferSize
                            sourceSize:MTLSizeMake(width, height, 1)
                             toTexture:tex->tex
                      destinationSlice:0
                      destinationLevel:0
                     destinationOrigin:MTLOriginMake(x, y, 0)];
    
    [blitCommandEncoder endEncoding];
    [commandBuffer commit];
    [commandBuffer waitUntilCompleted];
#else
    id<MTLTexture> texture = tex->tex;
    [texture replaceRegion:MTLRegionMake2D(x, y, width, height)
               mipmapLevel:0
                 withBytes:bytes
               bytesPerRow:bytesPerRow];
#endif
    
    return 1;
}

- (int)renderUpdateTextureWithImage:(int)image
                                  x:(int)x
                                  y:(int)y
                              width:(int)width
                             height:(int)height
                        bytesPerRow:(NSUInteger)bytesPerRow
                               data:(const unsigned char*)data {
    MNVGtexture* tex = [self findTexture:image];

    if (tex == nil) return 0;

    if (bytesPerRow == 0) {
        if (tex->type == NVG_TEXTURE_ARGB || tex->type == NVG_TEXTURE_ARGB_SRGB) {
            bytesPerRow = width * 4;
        } else {
            bytesPerRow = width;
        }
    }

#if TARGET_OS_SIMULATOR
    const NSUInteger kBufferSize = bytesPerRow * height;
    id<MTLBuffer> buffer = [_metalLayer.device
                            newBufferWithLength:kBufferSize
                            options:MTLResourceStorageModeShared];
    memcpy([buffer contents], data, kBufferSize);

    id<MTLCommandBuffer> commandBuffer = [_commandQueue commandBuffer];
    id<MTLBlitCommandEncoder> blitCommandEncoder = [commandBuffer
                                                    blitCommandEncoder];
    [blitCommandEncoder copyFromBuffer:buffer
                          sourceOffset:0
                     sourceBytesPerRow:bytesPerRow
                   sourceBytesPerImage:kBufferSize
                            sourceSize:MTLSizeMake(width, height, 1)
                             toTexture:tex->tex
                      destinationSlice:0
                      destinationLevel:0
                     destinationOrigin:MTLOriginMake(x, y, 0)];

    [blitCommandEncoder endEncoding];
    [commandBuffer commit];
    [commandBuffer waitUntilCompleted];
#else
    id<MTLTexture> texture = tex->tex;
    [texture replaceRegion:MTLRegionMake2D(x, y, width, height)
               mipmapLevel:0
                 withBytes:data
               bytesPerRow:bytesPerRow];
#endif

    return 1;
}

- (void)renderViewportWithWidth:(float)width
                         height:(float)height
               devicePixelRatio:(float)devicePixelRatio {
    _viewPortSize = (vector_uint2){width * devicePixelRatio,
        height * devicePixelRatio};
    
    dispatch_semaphore_wait(_semaphore, DISPATCH_TIME_FOREVER);
    
    for (MNVGbuffers* buffers in _cbuffers) {
        if (!buffers.isBusy) {
            buffers.isBusy = YES;
            _buffers = buffers;
            break;
        }
    }
    _renderData = _buffers.renderData;

    // Initializes view size buffer for vertex function.
    if (_buffers.viewSizeBuffer == nil) {
        _buffers.viewSizeBuffer = [_metalLayer.device
                                   newBufferWithLength:sizeof(vector_float2)
                                   options:kMetalBufferOptions];
    }
    float* viewSize = (float*)[_buffers.viewSizeBuffer contents];
    viewSize[0] = width;
    viewSize[1] = height;
}

- (void)bindImage:(int)image {
    if ( _lastBoundTexture != image) {
        MNVGtexture* tex = image ? [self findTexture:image] : nil;
        [_renderEncoder setFragmentTexture:(tex != nil ? tex->tex : _pseudoTexture) atIndex:0];
        [_renderEncoder setFragmentSamplerState:(tex != nil ? tex->sampler : _pseudoSampler) atIndex:0];
        _lastBoundTexture = image;
    }
}

- (void)updateRenderPipelineStatesForBlend:(MNVGblend*)blend
                               pixelFormat:(MTLPixelFormat)pixelFormat
{
    if (_pipelineState != nil &&
        _stencilOnlyPipelineState != nil &&
        _piplelinePixelFormat == pixelFormat &&
        _blendFunc->srcRGB == blend->srcRGB &&
        _blendFunc->dstRGB == blend->dstRGB &&
        _blendFunc->srcAlpha == blend->srcAlpha &&
        _blendFunc->dstAlpha == blend->dstAlpha) {
        return;
    }
    
    MTLRenderPipelineDescriptor* pipelineStateDescriptor = [MTLRenderPipelineDescriptor new];
    
    MTLRenderPipelineColorAttachmentDescriptor* colorAttachmentDescriptor = pipelineStateDescriptor.colorAttachments[0];
    colorAttachmentDescriptor.pixelFormat = pixelFormat;
    pipelineStateDescriptor.stencilAttachmentPixelFormat = kStencilFormat;
    pipelineStateDescriptor.fragmentFunction = _fragmentFunction;
    pipelineStateDescriptor.vertexFunction = _vertexFunction;
    pipelineStateDescriptor.vertexDescriptor = _vertexDescriptor;
    
    // Sets blending states.
    colorAttachmentDescriptor.blendingEnabled = YES;
    colorAttachmentDescriptor.sourceRGBBlendFactor = blend->srcRGB;
    colorAttachmentDescriptor.sourceAlphaBlendFactor = blend->srcAlpha;
    colorAttachmentDescriptor.destinationRGBBlendFactor = blend->dstRGB;
    colorAttachmentDescriptor.destinationAlphaBlendFactor = blend->dstAlpha;
    _blendFunc->srcRGB = blend->srcRGB;
    _blendFunc->dstRGB = blend->dstRGB;
    _blendFunc->srcAlpha = blend->srcAlpha;
    _blendFunc->dstAlpha = blend->dstAlpha;
    
    NSError* error;
    _pipelineState = [_metalLayer.device
                      newRenderPipelineStateWithDescriptor:pipelineStateDescriptor
                      error:&error];
    [self checkError:error withMessage:"init pipeline state"];
    
    pipelineStateDescriptor.fragmentFunction = _singleFragmentFunction;
    _singlePipelineState = [_metalLayer.device
                            newRenderPipelineStateWithDescriptor:pipelineStateDescriptor
                            error:&error];
    [self checkError:error withMessage:"init pipeline single state"];
    
    pipelineStateDescriptor.fragmentFunction = nil;
    colorAttachmentDescriptor.writeMask = MTLColorWriteMaskNone;
    _stencilOnlyPipelineState = [_metalLayer.device
                                 newRenderPipelineStateWithDescriptor:pipelineStateDescriptor
                                 error:&error];
    [self checkError:error withMessage:"init pipeline stencil only state"];
    
    _piplelinePixelFormat = pixelFormat;
    [_renderEncoder setRenderPipelineState:_pipelineState];
}

// Re-creates the stencil texture whenever the specified size is bigger, growing it to cover both the old and new size.
- (void)updateStencilTextureToSize:(vector_uint2*)size {
    id<MTLTexture> const old = _buffers.stencilTexture;
    if (old != nil && (old.width < size->x || old.height < size->y)) {
        _buffers.stencilTexture = nil;
    }
    if (_buffers.stencilTexture == nil) {
        MTLTextureDescriptor* stencilTextureDescriptor = [MTLTextureDescriptor
                                                          texture2DDescriptorWithPixelFormat:kStencilFormat
                                                          width:MAX(size->x, (uint)old.width)
                                                          height:MAX(size->y, (uint)old.height)
                                                          mipmapped:NO];
        stencilTextureDescriptor.usage = MTLTextureUsageRenderTarget;
        stencilTextureDescriptor.storageMode = MTLStorageModePrivate;
#if !TARGET_OS_SIMULATOR
        // The stencil is cleared at the start of every render pass and never stored, so Apple GPUs can keep it in tile memory only
        if (@available(macOS 10.15, iOS 13, *)) {
            if ([_metalLayer.device supportsFamily:MTLGPUFamilyApple1])
                stencilTextureDescriptor.storageMode = MTLStorageModeMemoryless;
        }
#endif
        _buffers.stencilTexture = [_metalLayer.device
                                   newTextureWithDescriptor:stencilTextureDescriptor];
    }
}

@end

@implementation MNVGtexture
@end
