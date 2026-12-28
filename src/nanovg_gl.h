//
// Copyright (c) 2009-2013 Mikko Mononen memon@inside.org
//
// This software is provided 'as-is', without any express or implied
// warranty.  In no event will the authors be held liable for any damages
// arising from the use of this software.
// Permission is granted to anyone to use this software for any purpose,
// including commercial applications, and to alter it and redistribute it
// freely, subject to the following restrictions:
// 1. The origin of this software must not be misrepresented; you must not
//    claim that you wrote the original software. If you use this software
//    in a product, an acknowledgment in the product documentation would be
//    appreciated but is not required.
// 2. Altered source versions must be plainly marked as such, and must not be
//    misrepresented as being the original software.
// 3. This notice may not be removed or altered from any source distribution.
//
#ifndef NANOVG_GL_H
#define NANOVG_GL_H

#ifdef __cplusplus
extern "C" {
#endif

#define NVG_DEBUG 0

enum PackType {
    PACK_LINE_STYLE,
    PACK_TEX_TYPE,
    PACK_REVERSE,
    PACK_FLAG_TYPE,
    PACK_OBJECT_STYLE
};

// This allows us to place 4 int values into a single int to save space and improve speed for CPU->GPU upload
// and openGL checking of uniform state as it only needs to do this for 1 int uniform as opposed to 4
int glnvg__packStateDataUniform(PackType packType, int value) {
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

#if defined NANOVG_GL3_IMPLEMENTATION
#define NANOVG_GL3 1
#define NANOVG_GL_IMPLEMENTATION 1
NVGcontext* nvgCreateGL3(int flags);
void nvgDeleteGL3(NVGcontext* ctx);
#else
#define NANOVG_GLES3 1
#define NANOVG_GL_IMPLEMENTATION 1
NVGcontext* nvgCreateGLES3(int flags);
void nvgDeleteGLES3(NVGcontext* ctx);
#endif


// These are additional flags on top of NVGimageFlags.
enum NVGimageFlagsGL {
    NVG_IMAGE_NODELETE            = 1<<16,    // Do not delete GL texture handle.
};

#ifdef __cplusplus
}
#endif

#endif /* NANOVG_GL_H */

#ifdef NANOVG_GL_IMPLEMENTATION

#include <stdlib.h>
#include <stdio.h>
#include <string.h>
#include <math.h>
#include <algorithm>
#include <initializer_list>
#include <limits>
#include <sstream>
#include <string>
#include <unordered_map>
#include "nanovg.h"

enum GLNVGuniformLoc {
    GLNVG_LOC_VIEWSIZE,
    GLNVG_LOC_TEX,
    GLNVG_LOC_FRAG,
    GLNVG_LOC_SINGLE_CALL,
    GLNVG_MAX_LOCS
};

enum GLNVGuniformBindings {
    GLNVG_FRAG_BINDING = 0,
};

struct GLNVGshader {
    GLuint prog;
    GLuint frag;
    GLuint vert;
    GLint loc[GLNVG_MAX_LOCS];
};
typedef struct GLNVGshader GLNVGshader;

struct GLNVGtexture {
    int id;
    GLuint tex;
    int width, height;
    int type;
    int flags;
    int valid;
};
typedef struct GLNVGtexture GLNVGtexture;


const GLenum GLNVGBlendFactors[12] = {
    0,
    GL_ZERO,
    GL_ONE,
    GL_SRC_COLOR,
    GL_ONE_MINUS_SRC_COLOR,
    GL_DST_COLOR,
    GL_ONE_MINUS_DST_COLOR,
    GL_SRC_ALPHA,
    GL_ONE_MINUS_SRC_ALPHA,
    GL_DST_ALPHA,
    GL_ONE_MINUS_DST_ALPHA,
    GL_SRC_ALPHA_SATURATE
};

struct GLNVGblend
{
    GLenum srcRGB;
    GLenum dstRGB;
    GLenum srcAlpha;
    GLenum dstAlpha;
};
typedef struct GLNVGblend GLNVGblend;

// One or more consecutive fills, strokes or triangles that can be drawn at once. Its indices are
// contiguous; for a stencil fill they are the shapes, then the fringes, then a quad covering both.
struct GLNVGbatch {
    int stencil;
    int single; // index of the uniforms within the block if this is a single big fill, or -1
    int image;
    int uniformBlock;
    int baseVertex;  // the vertex that index 0 stands for
    int wide;        // whether its indices have 32 bits instead of 16
    int indexOffset; // in bytes
    int indexCount;
    int shapeCount;
    float bounds[4]; // only for stencil fills, empty if unknown
    GLNVGblend blendFunc;
};
typedef struct GLNVGbatch GLNVGbatch;

// A fill that covers more than this many points gets its own draw, see `SINGLE_CALL` in the shader
static const float kGLNVGsingleFillArea = 150.0f * 150.0f;

static const float kGLNVGidentityXform[6] = { 1.0f, 0.0f, 0.0f, 1.0f, 0.0f, 0.0f };

// Mirrors the std140 layout of `Call` in the shaders
struct GLNVGfragUniforms {
    float scissorMat[8];
    float paintMat[8];
    uint32_t innerCol;
    uint32_t outerCol;
    uint32_t dashCol;
    int stateData;
    float scissorExt[2];
    float extent[2];
    float radius;
    float feather;
    float strokeMult;
    float scissorRadius;
    float lineLength;
    float offset;
    int type;
    int unused;
    // 2x3 matrix the vertex shader applies to this call's vertices; identity for
    // everything except a cached path replayed at a transform it was not saved at.
    float xform[8];
};
typedef struct GLNVGfragUniforms GLNVGfragUniforms;

struct GLNVGcontext {
    GLNVGshader shader;
    GLNVGshader singleShader;
    GLNVGtexture* textures;
    float view[2];
    float devicePixelRatio;
    int ntextures;
    int ctextures;
    int textureId;
    GLuint vertBuf;
    GLuint vertArr;
    GLuint vertCallBuf;
    GLuint indexBuf;
    GLuint fragBuf;
    int callsPerBlock; // how many calls' uniforms fit in a uniform block
    int flags;

    // Per frame buffers
    GLNVGbatch* batches;
    int cbatches;
    int nbatches;
    // Everything is drawn as indexed triangle strips, so that calls of any kind fit in one draw. The
    // highest index ends a strip. Uploading the frame is a large part of drawing it, so indices have 16
    // bits and count from `baseVertex`, which moves along with the frame. Only a call with too many
    // vertices for that gets 32 bit indices, see `wide`.
    unsigned char* indices;
    int cindexBytes;
    int nindexBytes;
    int baseVertex;
    bool wide;
    // What the vertex attributes and the strip end are set up for, while flushing
    int boundBaseVertex;
    int boundWide;
    struct NVGvertex* verts;
    uint16_t* vertCalls; // for every vertex, the index of its uniforms within the uniform block
    int cverts;
    int nverts;
    GLNVGfragUniforms* uniforms;
    int cuniforms;
    int nuniforms;

    // cached state
    GLuint boundTexture;
    GLuint stencilMask;
    GLenum stencilFunc;
    GLint stencilFuncRef;
    GLuint stencilFuncMask;
    GLNVGblend blendFunc;

    int current_uniform_size;
    int current_vert_array_size;
    int current_vert_call_size;
    int current_index_size;

    int dummyTex;
};
typedef struct GLNVGcontext GLNVGcontext;

static int glnvg__maxi(int a, int b) { return a > b ? a : b; }

static void glnvg__bindTexture(GLNVGcontext* gl, GLuint tex)
{
    if (gl->boundTexture != tex) {
        gl->boundTexture = tex;
        glBindTexture(GL_TEXTURE_2D, tex);
    }
}

static void glnvg__stencilMask(GLNVGcontext* gl, GLuint mask)
{
    if (gl->stencilMask != mask) {
        gl->stencilMask = mask;
        glStencilMask(mask);
    }
}

static void glnvg__stencilFunc(GLNVGcontext* gl, GLenum func, GLint ref, GLuint mask)
{
    if ((gl->stencilFunc != func) ||
        (gl->stencilFuncRef != ref) ||
        (gl->stencilFuncMask != mask)) {

        gl->stencilFunc = func;
        gl->stencilFuncRef = ref;
        gl->stencilFuncMask = mask;
        glStencilFunc(func, ref, mask);
    }
}
static void glnvg__blendFuncSeparate(GLNVGcontext* gl, const GLNVGblend* blend)
{
    if ((gl->blendFunc.srcRGB != blend->srcRGB) ||
        (gl->blendFunc.dstRGB != blend->dstRGB) ||
        (gl->blendFunc.srcAlpha != blend->srcAlpha) ||
        (gl->blendFunc.dstAlpha != blend->dstAlpha)) {

        gl->blendFunc = *blend;
        glBlendFuncSeparate(blend->srcRGB, blend->dstRGB, blend->srcAlpha,blend->dstAlpha);
    }
}

static GLNVGtexture* glnvg__allocTexture(GLNVGcontext* gl)
{
    GLNVGtexture* tex = NULL;
    int i;
    for (i = 0; i < gl->ntextures; i++) {
        if (gl->textures[i].valid == 0) {
            tex = &gl->textures[i];
            break;
        }
    }
    if (tex == NULL) {
        if (gl->ntextures+1 > gl->ctextures) {
            GLNVGtexture* textures;
            int ctextures = glnvg__maxi(gl->ntextures+1, 4) +  gl->ctextures/2; // 1.5x Overallocate
            textures = (GLNVGtexture*)realloc(gl->textures, sizeof(GLNVGtexture)*ctextures);
            if (textures == NULL) return NULL;
            gl->textures = textures;
            gl->ctextures = ctextures;
        }
        tex = &gl->textures[gl->ntextures++];
        memset(tex, 0, sizeof(*tex));
        tex->id = ++gl->textureId;
    }
    tex->valid = 1;
    return tex;
}

static GLNVGtexture* glnvg__findTexture(GLNVGcontext* gl, int id)
{
    if(id <= 0 || id > gl->ntextures) return NULL;
    return &gl->textures[id - 1];
}

static int glnvg__deleteTexture(GLNVGcontext* gl, int id)
{
    if(id <= 0) return 0;
    GLNVGtexture* texture = &gl->textures[id-1];

    if (texture->tex != 0 && (texture->flags & NVG_IMAGE_NODELETE) == 0)
        glDeleteTextures(1, &texture->tex);

    texture->valid = 0;
    return 1;
}

static void glnvg__dumpShaderError(GLuint shader, const char* name, const char* type)
{
    GLchar str[512+1];
    GLsizei len = 0;
    glGetShaderInfoLog(shader, 512, &len, str);
    if (len > 512) len = 512;
    str[len] = '\0';
    printf("Shader %s/%s error:\n%s\n", name, type, str);
}

static void glnvg__dumpProgramError(GLuint prog, const char* name)
{
    GLchar str[512+1];
    GLsizei len = 0;
    glGetProgramInfoLog(prog, 512, &len, str);
    if (len > 512) len = 512;
    str[len] = '\0';
    printf("Program %s error:\n%s\n", name, str);
}

static void glnvg__checkError(GLNVGcontext* gl, const char* str)
{
    GLenum err;
    if (!NVG_DEBUG) return;
    err = glGetError();
    if (err != GL_NO_ERROR) {
        printf("Error %08x after %s\n", err, str);
        return;
    }
}

static int glnvg__createShader(GLNVGshader* shader, const char* header, const char* vshader, const char* fshader)
{
    GLint status;
    GLuint prog, vert, frag;
    const char* str[2];
    str[0] = header;

    memset(shader, 0, sizeof(*shader));

    prog = glCreateProgram();
    vert = glCreateShader(GL_VERTEX_SHADER);
    frag = glCreateShader(GL_FRAGMENT_SHADER);
    str[1] = vshader;
    glShaderSource(vert, 2, str, 0);
    str[1] = fshader;
    glShaderSource(frag, 2, str, 0);

    glCompileShader(vert);
    glGetShaderiv(vert, GL_COMPILE_STATUS, &status);
    if (status != GL_TRUE) {
        glnvg__dumpShaderError(vert, "shader", "vert");
        return 0;
    }

    glCompileShader(frag);
    glGetShaderiv(frag, GL_COMPILE_STATUS, &status);
    if (status != GL_TRUE) {
        glnvg__dumpShaderError(frag, "shader", "frag");
        return 0;
    }

    glAttachShader(prog, vert);
    glAttachShader(prog, frag);

    glBindAttribLocation(prog, 0, "vertex");
    glBindAttribLocation(prog, 1, "tcoord");
    glBindAttribLocation(prog, 2, "call");

    glLinkProgram(prog);
    glGetProgramiv(prog, GL_LINK_STATUS, &status);
    if (status != GL_TRUE) {
        glnvg__dumpProgramError(prog, "shader");
        return 0;
    }

    shader->prog = prog;
    shader->vert = vert;
    shader->frag = frag;

    return 1;
}

static void glnvg__deleteShader(GLNVGshader* shader)
{
    if (shader->prog != 0)
        glDeleteProgram(shader->prog);
    if (shader->vert != 0)
        glDeleteShader(shader->vert);
    if (shader->frag != 0)
        glDeleteShader(shader->frag);
}

static void glnvg__getUniforms(GLNVGshader* shader)
{
    shader->loc[GLNVG_LOC_VIEWSIZE] = glGetUniformLocation(shader->prog, "viewSize");
    shader->loc[GLNVG_LOC_TEX] = glGetUniformLocation(shader->prog, "tex");
    shader->loc[GLNVG_LOC_FRAG] = glGetUniformBlockIndex(shader->prog, "frag");
    shader->loc[GLNVG_LOC_SINGLE_CALL] = glGetUniformLocation(shader->prog, "singleCall");
}

static void glnvg__updateTexPixelStoreiVals(int alignement, int x, int y, int w)
{
    glPixelStorei(GL_UNPACK_ALIGNMENT, alignement);
    glPixelStorei(GL_UNPACK_ROW_LENGTH, w);
    glPixelStorei(GL_UNPACK_SKIP_PIXELS, x);
    glPixelStorei(GL_UNPACK_SKIP_ROWS, y);
}


int nvg__renderCreateTexture(void* uptr, int type, int w, int h, int imageFlags, const unsigned char* data)
{
    GLNVGcontext* gl = (GLNVGcontext*)uptr;
    GLNVGtexture* tex = glnvg__allocTexture(gl);

    if (tex == NULL) return 0;

    glGenTextures(1, &tex->tex);
    tex->width = w;
    tex->height = h;
    tex->type = type;
    tex->flags = imageFlags;
    glnvg__bindTexture(gl, tex->tex);

    glnvg__updateTexPixelStoreiVals(4, 0, 0, 0);

    if (type == NVG_TEXTURE_ARGB)
        glTexImage2D(GL_TEXTURE_2D, 0, GL_RGBA, w, h, 0, GL_BGRA, GL_UNSIGNED_BYTE, data);
    else if(type == NVG_TEXTURE_ARGB_SRGB)
        glTexImage2D(GL_TEXTURE_2D, 0, GL_SRGB8_ALPHA8, w, h, 0, GL_BGRA, GL_UNSIGNED_BYTE, data);
    else
        glTexImage2D(GL_TEXTURE_2D, 0, GL_R8, w, h, 0, GL_RED, GL_UNSIGNED_BYTE, data);

    if (imageFlags & NVG_IMAGE_GENERATE_MIPMAPS) {
        if (imageFlags & NVG_IMAGE_NEAREST) {
            glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_NEAREST_MIPMAP_NEAREST);
        } else {
            glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_LINEAR_MIPMAP_LINEAR);
        }
    } else {
        if (imageFlags & NVG_IMAGE_NEAREST) {
            glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_NEAREST);
        } else {
            glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_LINEAR);
        }
    }

    if (imageFlags & NVG_IMAGE_NEAREST) {
        glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, GL_NEAREST);
    } else {
        glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, GL_LINEAR);
    }

    if (imageFlags & NVG_IMAGE_REPEATX)
        glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_S, GL_REPEAT);
    else
        glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_S, GL_CLAMP_TO_EDGE);

    if (imageFlags & NVG_IMAGE_REPEATY)
        glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_T, GL_REPEAT);
    else
        glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_T, GL_CLAMP_TO_EDGE);

    // The new way to build mipmaps on GLES and GL3
    if (imageFlags & NVG_IMAGE_GENERATE_MIPMAPS) {
        glGenerateMipmap(GL_TEXTURE_2D);
    }

    glnvg__checkError(gl, "create tex");
    glnvg__bindTexture(gl, 0);

    return tex->id;
}


int nvg__renderDeleteTexture(void* uptr, int image)
{
    GLNVGcontext* gl = (GLNVGcontext*)uptr;
    return glnvg__deleteTexture(gl, image);
}

int nvg__renderUpdateTexture(void* uptr, int image, int x, int y, int w, int h, const unsigned char* data)
{
    GLNVGcontext* gl = (GLNVGcontext*)uptr;
    GLNVGtexture* tex = glnvg__findTexture(gl, image);

    if (tex == NULL) return 0;
    glnvg__bindTexture(gl, tex->tex);

    glnvg__updateTexPixelStoreiVals(4, x, y, tex->width);

    if (tex->type == NVG_TEXTURE_ARGB || tex->type == NVG_TEXTURE_ARGB_SRGB)
        glTexSubImage2D(GL_TEXTURE_2D, 0, x,y, w,h, GL_BGRA, GL_UNSIGNED_BYTE, data);
    else
        glTexSubImage2D(GL_TEXTURE_2D, 0, x,y, w,h, GL_RED, GL_UNSIGNED_BYTE, data);

    glnvg__bindTexture(gl, 0);

    return 1;
}

int nvg__renderUpdateTextureWithStride(void* uptr, int image, int x, int y, int w, int h, int stride, const unsigned char* data)
{
    GLNVGcontext* gl = (GLNVGcontext*)uptr;
    GLNVGtexture* tex = glnvg__findTexture(gl, image);
    int bytesPerPixel = 1;

    if (tex == NULL) return 0;
    if (tex->type == NVG_TEXTURE_ARGB || tex->type == NVG_TEXTURE_ARGB_SRGB)
        bytesPerPixel = 4;
    if (stride <= 0)
        stride = w * bytesPerPixel;
    if ((stride % bytesPerPixel) != 0)
        return 0;

    glnvg__bindTexture(gl, tex->tex);

    glnvg__updateTexPixelStoreiVals(1, 0, 0, stride / bytesPerPixel);

    if (tex->type == NVG_TEXTURE_ARGB || tex->type == NVG_TEXTURE_ARGB_SRGB)
        glTexSubImage2D(GL_TEXTURE_2D, 0, x,y, w,h, GL_BGRA, GL_UNSIGNED_BYTE, data);
    else
        glTexSubImage2D(GL_TEXTURE_2D, 0, x,y, w,h, GL_RED, GL_UNSIGNED_BYTE, data);

    glnvg__bindTexture(gl, 0);

    return 1;
}

int nvg__renderGetTextureSize(void* uptr, int image, int* w, int* h)
{
    GLNVGcontext* gl = (GLNVGcontext*)uptr;
    GLNVGtexture* tex = glnvg__findTexture(gl, image);
    if (tex == NULL) return 0;
    *w = tex->width;
    *h = tex->height;
    return 1;
}

int nvg__renderGetMaxTextureSize(void* uptr)
{
    NVG_NOTUSED(uptr);
    GLint maxTextureSize = 0;
    glGetIntegerv(GL_MAX_TEXTURE_SIZE, &maxTextureSize);
    return maxTextureSize;
}

int nvg_checkGLVersion()
{
    GLint majorVersion = 0;
    glGetIntegerv(GL_MAJOR_VERSION, &majorVersion);
    GLenum error = glGetError();

    if (error != GL_NO_ERROR || majorVersion < 3) {
        // Fall back to parsing GL_VERSION string for older OpenGL
        char const* version = (char const*)glGetString(GL_VERSION);
        if (version == NULL)
            return 0; // Failed

        // Parse version string (format: "X.Y" or "X.Y.Z")
        majorVersion = version[0] - '0';

        if (majorVersion < 3)
            return 0; // OpenGL 3.0+ required
    }

    return 1;
}

int nvg__renderCreate(void* uptr)
{
    if (!nvg_checkGLVersion()) return 0;

    GLNVGcontext* gl = (GLNVGcontext*)uptr;
    int maxBlockSize = 16384;

    // Whole multiples of 16 satisfy any GL_UNIFORM_BUFFER_OFFSET_ALIGNMENT
    glGetIntegerv(GL_MAX_UNIFORM_BLOCK_SIZE, &maxBlockSize);
    gl->callsPerBlock = std::min(maxBlockSize, 65536) / (int)sizeof(GLNVGfragUniforms) & ~15;

    // Construct the shader header with correct defines
    std::ostringstream shaderHeader;

#if defined NANOVG_GL3
    shaderHeader << "#version 150 core\n";
#elif defined NANOVG_GLES3
    shaderHeader << "#version 300 es\n";
#endif

    shaderHeader << "#define NANOVG_GL3 1\n"
    << "#define CALLS_PER_BLOCK                    " << gl->callsPerBlock << "\n"
    << "#define NSVG_SHADER_FILLGRAD               " << PAINT_TYPE_FILLGRAD << "\n"
    << "#define NSVG_SHADER_FILLIMG                " << PAINT_TYPE_FILLIMG << "\n"
    << "#define NSVG_SHADER_FILLCOLOR              " << PAINT_TYPE_FILLCOLOR << "\n"
    << "#define NSVG_SHADER_TEXT                   " << PAINT_TYPE_TEXT << "\n"
    << "#define NSVG_SHADER_FAST_ROUNDEDRECT       " << PAINT_TYPE_FAST_ROUNDEDRECT << "\n"
    << "#define NSVG_SHADER_OBJECT_RECT            " << PAINT_TYPE_OBJECT_RECT << "\n"
    << "#define NSVG_SMOOTH_GLOW                   " << PAINT_TYPE_SMOOTH_GLOW << "\n"
    << "#define NSVG_DOUBLE_STROKE                 " << PAINT_TYPE_DOUBLE_STROKE << "\n"
    << "#define NSVG_DOUBLE_STROKE_GRAD            " << PAINT_TYPE_DOUBLE_STROKE_GRAD << "\n"
    << "#define NSVG_DOUBLE_STROKE_ACTIVITY        " << PAINT_TYPE_DOUBLE_STROKE_ACTIVITY << "\n"
    << "#define NSVG_DOUBLE_STROKE_GRAD_ACTIVITY   " << PAINT_TYPE_DOUBLE_STROKE_GRAD_ACTIVITY << "\n"
    << "#define NSVG_SHADER_FILLIMG_ALPHA          " << PAINT_TYPE_FILLIMG_ALPHA << "\n"

    << "#define NSVG_TEXTURE_ALPHA                 " << NVG_TEXTURE_ALPHA << "\n"
    << "#define NSVG_TEXTURE_ARGB                  " << NVG_TEXTURE_ARGB << "\n"
    << "#define NSVG_TEXTURE_ARGB_SRGB             " << NVG_TEXTURE_ARGB_SRGB << "\n"
    << "\n"

    // One draw covers many calls: every vertex carries the index of its call, for looking up the rest
    << R"(
        #ifdef GL_ES
        precision highp float;
        precision highp int;
        #endif

        // Has easier alignment than mat3x2 or float[6]
        struct affine_transform
        {
            float t0, t1, t2, t3, t4, t5;
        };

        struct Call
        {
            affine_transform scissorMat;
            affine_transform paintMat;
            ivec4 colours; // inner, outer, dash, state
            vec4 extents;  // scissor, paint
            vec4 shape;    // radius, feather, stroke multiplier, scissor radius
            float lineLength;
            float offset;
            int type;
            vec4 xform[2];
        };

        layout(std140) uniform frag {
            Call calls[CALLS_PER_BLOCK];
        };
    )";

    // xform is a 2x3 affine matrix, (a, b, c, d) then (e, f), so a cached path can be replayed at a
    // new transform without the CPU rewriting its vertices. With the identity the math is
    // x*1 + y*0 + 0, which is exact.
    static char const* fillVertShader = R"(
        uniform vec2 viewSize;
        in vec2 vertex;
        in vec4 tcoord;
        in uint call;
        out vec4 texCoords;
        out vec4 localPos; // relative to the scissor, relative to the paint
        flat out int callIndex;
        flat out float inverseScale;

        mat3 transformInverse(const affine_transform t) {
            float det = t.t0 * t.t3 - t.t1 * t.t2;
            if(det == 0.0f) return mat3(0.0f);

            float invdet = 1.0f / det;

            return mat3(
                vec3(t.t3 * invdet, -t.t1 * invdet, 0.0f),
                vec3(-t.t2 * invdet, t.t0 * invdet, 0.0f),
                vec3((t.t2 * t.t5 - t.t3 * t.t4) * invdet, (t.t1 * t.t4 - t.t0 * t.t5) * invdet, 1.0f));
        }

        void main(void) {
            callIndex = int(call);
            vec4 m = calls[callIndex].xform[0];
            vec2 pos = vec2(vertex.x*m.x + vertex.y*m.z + calls[callIndex].xform[1].x,
                            vertex.x*m.y + vertex.y*m.w + calls[callIndex].xform[1].y);
            mat3 paintInverse = transformInverse(calls[callIndex].paintMat);
            texCoords = vec4(tcoord.xy * 2.0f, tcoord.zw);
            localPos = vec4((transformInverse(calls[callIndex].scissorMat) * vec3(pos, 1.0f)).xy, (paintInverse * vec3(pos, 1.0f)).xy);
            inverseScale = length(paintInverse[0].xy);
            gl_Position = vec4(2.0f*pos.x/viewSize.x - 1.0f, 1.0f - 2.0f*pos.y/viewSize.y, 0.f, 1.f);
        }
    )";

    std::stringstream fillFragShader;

    fillFragShader << R"(
        uniform sampler2D tex;
        in vec4 texCoords;
        in vec4 localPos;
    #ifdef SINGLE_CALL // The GPU can load the uniforms ahead of time, which is faster for big fills
        uniform int singleCall;
        #define callIndex singleCall
    #else
        flat in int callIndex;
    #endif
        flat in float inverseScale;
        out vec4 outColor;

        // Set at the start of main
        vec2 ftcoord, uv, scissorPos, paintPos;
        int innerCol, outerCol, dashCol, stateData, type;
        vec2 scissorExt, extent;
        float radius, feather, strokeMult, scissorRadius, lineLength, offset;

        vec4 getRawColour(int bgra){
            return vec4(
                (bgra >> 16) & 0xFF,  // R
                (bgra >> 8)  & 0xFF,  // G
                 bgra        & 0xFF,  // B
                (bgra >> 24) & 0xFF   // A
            ) / 255.0;
        }

        vec4 convertColour(int bgra){
            vec4 col = getRawColour(bgra);
            return vec4(col.rgb * col.a, col.a);
        }

        float sdroundrect(vec2 pt, vec2 ext, float rad) {
            vec2 ext2 = ext - vec2(rad,rad);
            vec2 d = abs(pt) - ext2;
            return min(max(d.x,d.y),0.0f) + length(max(d,0.0f)) - rad;
        }
        vec2 rotatePoint(vec2 p, float angle) {
            float cosAngle = cos(angle);
            float sinAngle = sin(angle);
            mat2 rotationMatrix = mat2(
                cosAngle, -sinAngle,
                sinAngle,  cosAngle
            );
            return rotationMatrix * p;
        }
        float sdSegment(vec2 p, vec2 a, vec2 b ) {
            vec2 pa = p-a, ba = b-a;
            float h = clamp( dot(pa,ba)/dot(ba,ba), 0.0f, 1.0f );
            return length( pa - ba*h );
        }
        float inverseLerp(float a, float b, float value) {
            return (value - a) / (b - a);
        }
        vec4 normalBlend(vec4 src, vec4 dst) {
            float finalAlpha = src.a + dst.a * (1.0 - src.a);
            return vec4((src.rgb * src.a + dst.rgb * dst.a * (1.0 - src.a)) / finalAlpha, finalAlpha);
        }
        vec4 linearToSrgb(vec4 col)
        {
            vec3 c = col.rgb;
            vec3 lo = c * 12.92;
            vec3 hi = 1.055 * pow(c, vec3(1.0/2.4)) - 0.055;

            bvec3 mask = lessThanEqual(c, vec3(0.0031308));
            return vec4(mix(hi, lo, mask), col.a);  // mix(a,b,mask) selects b where mask is true
        }
        float sigmoid(float t) {
            return 1.0 / (1.0 + exp(-t));
        }
        // Calculate scissor path with rounded corners
        float scissorMask() {
            float sc2 = sdroundrect(scissorPos, scissorExt, scissorRadius) - 0.04f;
            float sc3 = max(fwidth(sc2) * 0.5, 1e-6); // no scissor is an all-zero matrix
            return clamp(inverseLerp(sc3, -sc3, sc2), 0.0f, 1.0f);
        }
        float glow(vec2 uv){
            return smoothstep(0.0f, 1.0f, 1.0f - 2.0f * abs(uv.x));
        }
        float circleDist(vec2 p, vec2 center, float d) {
             return distance(center, p) - d;
        }
        float dashed(vec2 uv, float rad, float thickness, float featherVal){
            float fy = mod(uv.y, rad);
            float radThick = rad * .25f;
            float seg = sdSegment(vec2(uv.x, fy), vec2(0.0f, radThick + thickness), vec2(0.0f, (rad * 0.5f) + radThick - thickness)) - thickness;
            float delta = fwidth(seg) * 0.5f;
            float aa = delta;
            float w = clamp(inverseLerp(aa, -aa, seg), 0.0f, 1.0f);
            return w;
        }
        float dotted(vec2 uv){
            float fy = 4.0f * fract(uv.y / (4.0)) - 0.5f;
            return smoothstep(0.0f, 1.0f, 6.0f * (0.25f - (uv.x * uv.x  + fy * fy)));
        }
        // Stroke - from [0..1] to clipped pyramid, where the slope is 1px.
        float strokeMask(int lineStyle) {
            float mask = min(1.0f, (1.0f-abs(ftcoord.x*2.0f-1.0f))*strokeMult) * min(1.0f, ftcoord.y);
            if(lineStyle == 2) mask*=dashed(vec2(uv.x, uv.y * lineLength - offset), radius, 0.45f, 0.0f);
            if(lineStyle == 3) mask*=dotted(uv);
            if(lineStyle == 4) mask*=glow(uv);
            return mask;
        }
        int getLineStyle(){
            return (stateData >> 7) & 0x03;     // 2 bits
        }
        int getTexType(){
            return (stateData >> 5) & 0x03;     // 3 bits (0,1,2,3,4)
        }
        bool getReverse(){
            return bool(stateData & 0x01);      // 1 bit
        }

        vec4 sampleLevel0( sampler2D tex, vec2 uv )
        {
            return textureLod( tex, uv, 0.0 );
        }

        float mitchell(float x, float B, float C) {
            x = abs(x);
            if (x < 1.0) {
                return ((12.0 - 9.0*B - 6.0*C) * x*x*x +
                        (-18.0 + 12.0*B + 6.0*C) * x*x +
                        (6.0 - 2.0*B)) / 6.0;
            } else if (x < 2.0) {
                return ((-B - 6.0*C) * x*x*x +
                        (6.0*B + 30.0*C) * x*x +
                        (-12.0*B - 48.0*C) * x +
                        (8.0*B + 24.0*C)) / 6.0;
            }
            return 0.0;
        }

        vec4 textureMitchellNetravali(sampler2D tex, vec2 uv) {
            const float B = 1.0/2.0;
            const float C = 1.0/6.0;

            vec2 texSize = vec2(textureSize(tex, 0));
            vec2 samplePos = uv * texSize;
            vec2 texPos1 = floor(samplePos - 0.5) + 0.5;
            vec2 f = samplePos - texPos1;

            // Calculate weights for 4 taps in each direction
            float wx[4], wy[4];
            for (int i = 0; i < 4; i++) {
                wx[i] = mitchell(f.x - float(i - 1), B, C);
                wy[i] = mitchell(f.y - float(i - 1), B, C);
            }

            // Combine middle weights for bilinear optimization
            float wx12 = wx[1] + wx[2];
            float wy12 = wy[1] + wy[2];
            vec2 offset12 = vec2(wx[2] / (wx12 + 0.0001), wy[2] / (wy12 + 0.0001));

            // Calculate sample positions
            vec2 texPos0 = texPos1 - 1.0;
            vec2 texPos3 = texPos1 + 2.0;
            vec2 texPos12 = texPos1 + offset12;

            texPos0 /= texSize;
            texPos3 /= texSize;
            texPos12 /= texSize;

            // Sample with bilinear optimization (9 samples instead of 16)
            vec4 result = vec4(0.0);
            result += sampleLevel0(tex, vec2(texPos0.x, texPos0.y)) * wx[0] * wy[0];
            result += sampleLevel0(tex, vec2(texPos12.x, texPos0.y)) * wx12 * wy[0];
            result += sampleLevel0(tex, vec2(texPos3.x, texPos0.y)) * wx[3] * wy[0];
            result += sampleLevel0(tex, vec2(texPos0.x, texPos12.y)) * wx[0] * wy12;
            result += sampleLevel0(tex, vec2(texPos12.x, texPos12.y)) * wx12 * wy12;
            result += sampleLevel0(tex, vec2(texPos3.x, texPos12.y)) * wx[3] * wy12;
            result += sampleLevel0(tex, vec2(texPos0.x, texPos3.y)) * wx[0] * wy[3];
            result += sampleLevel0(tex, vec2(texPos12.x, texPos3.y)) * wx12 * wy[3];
            result += sampleLevel0(tex, vec2(texPos3.x, texPos3.y)) * wx[3] * wy[3];

            return result;
        }

        // Smart texture sampling that only interpolates when scaling
        vec4 sampleTextureAdaptive(sampler2D tex, vec2 uv) {
        #ifdef GL_ES // Don't do extra interpolation on embedded platforms, it's too slow
            return texture(tex, uv);
        #endif
            vec2 texSize = vec2(textureSize(tex, 0));

            vec2 dudx = dFdx(uv) * texSize;
            vec2 dudy = dFdy(uv) * texSize;

            float footprint = max(length(dudx), length(dudy));

            // Upscale using Mitchell-Netravali
            if (footprint < 0.995)
                return textureMitchellNetravali(tex, uv);

            return texture(tex, uv, -0.5);
        }

        float sdfCov(float D, float sdfscale)
        {
          return clamp((D - 0.5f)/sdfscale + radius, 0.0f, 1.0f);
        }

        float superSDF(sampler2D tex, vec2 st)
        {
          vec2 tex_wh = vec2(textureSize(tex, 0));
          vec2 dst_dx = dFdx(st) * tex_wh;
          float s = (32.0f/255.0f) * length(dst_dx);
          s = 0.5f*s;  // subpixel adjustment

          // Subpixel offsets
          float dx = dFdx(st).x / 4.0f;
          float dy = dFdy(st).y / 4.0f;

          float d11 = texture(tex, st + vec2(dx, dy)).r;
          float d10 = texture(tex, st + vec2(dx,-dy)).r;
          float d01 = texture(tex, st + vec2(-dx, dy)).r;
          float d00 = texture(tex, st + vec2(-dx,-dy)).r;

          return 0.25f*(sdfCov(d11, s) + sdfCov(d10, s) + sdfCov(d01, s) + sdfCov(d00, s));
        }

        )" << R"(
        void main(void) {
            ftcoord = texCoords.xy;
            uv = texCoords.zw;
            scissorPos = localPos.xy;
            paintPos = localPos.zw;
            ivec4 colours = calls[callIndex].colours;
            innerCol = colours.x;
            outerCol = colours.y;
            dashCol = colours.z;
            stateData = colours.w;
            vec4 extents = calls[callIndex].extents;
            scissorExt = extents.xy;
            extent = extents.zw;
            vec4 shape = calls[callIndex].shape;
            radius = shape.x;
            feather = shape.y;
            strokeMult = shape.z;
            scissorRadius = shape.w;
            lineLength = calls[callIndex].lineLength;
            offset = calls[callIndex].offset;
            type = calls[callIndex].type;

            vec4 result;
            float scissor = scissorMask();
            if(scissor == 0.0f) {
                outColor = vec4(0, 0, 0, 0);
            }
            switch(type) {
            case NSVG_SHADER_FAST_ROUNDEDRECT: {
                vec2 pt = paintPos;

                float oD = sdroundrect(pt, extent, radius) - 0.04f;
                float outerD = fwidth(oD) * 0.5f;
                float iD = oD + 1.0f;
                float innerD = fwidth(iD) * 0.5f;
                float outerRoundedRectAlpha = clamp(inverseLerp(outerD, -outerD, oD), 0.0f, 1.0f);
                float innerRoundedRectAlpha = clamp(inverseLerp(innerD, -innerD, iD), 0.0f, 1.0f);
                result = vec4(mix(convertColour(outerCol).rgba, convertColour(innerCol).rgba, innerRoundedRectAlpha).rgba * outerRoundedRectAlpha) * scissor;
                outColor = result;
                return;
            }
            case NSVG_SHADER_OBJECT_RECT: {
                vec2 pt = paintPos;

                int flagType = (stateData >> 9) & 0x03;     // 2 bits
                float flagSize = 5.0f;
                bool objectOutline = bool((stateData >> 11) & 0x01); // 1 bit (off or on)
                float offset = objectOutline ? 0.2f : -0.5f;
                float flag;

                switch (flagType){
                    case 1: { // triangle flag top bottom
                        vec2 flagPosTopBottom = vec2(pt.x, -abs(pt.y)) - vec2(extent.x + offset, -extent.y);
                        vec2 rPoint = rotatePoint(flagPosTopBottom, 0.7854f); // 45 in radians
                        flag = sdroundrect(rPoint, vec2(flagSize), 0.0f);
                        break;
                    }
                    case 2: { // triangle flag top only
                        vec2 flagPosTop = pt - vec2(extent.x + offset, -extent.y);
                        vec2 rPoint2 = rotatePoint(flagPosTop, 0.7854f); // 45 in radians
                        flag = sdroundrect(rPoint2, vec2(flagSize), 0.0f);
                        break;
                    }
                    case 3: { // composite square & triangle top / bottom
                        flagSize = 3.5f;
                        float hypot = length(vec2(flagSize));
                        vec2 messageFlag = vec2(pt.x, -abs(pt.y)) - vec2(extent.x + offset, -extent.y + hypot);
                        vec2 rPoint3 = rotatePoint(messageFlag, 0.7854f); // 45 in radians
                        float triangle = sdroundrect(rPoint3, vec2(flagSize), 0.0f);
                        float squareMid = (extent.y - flagSize) * 0.5f;
                        float square = sdroundrect(vec2(messageFlag.x, messageFlag.y - squareMid), vec2(hypot, squareMid), 0.0f);
                        flag = min(triangle, square); // union
                        break;
                    }
                    default:
                        break;
                    }

                float oD = sdroundrect(pt, extent, radius) - 0.04f; // Calculate outer rectangle

                if (objectOutline) {
                    oD = max(oD, -flag); // subtract flag shape from background
                }

                float flagD = fwidth(flag) * 0.5f;
                float triFlagShape = clamp(inverseLerp(flagD, -flagD, flag), 0.0f, 1.0f);

                float outerD = fwidth(oD) * 0.5f;
                // Use same SDF and reduce by 1px for border
                float iD = oD + 1.0f;
                float innerD = fwidth(iD) * 0.5f;

                float outerRoundedRectAlpha = clamp(inverseLerp(outerD, -outerD, oD), 0.0f, 1.0f);
                float innerRoundedRectAlpha = clamp(inverseLerp(innerD, -innerD, iD), 0.0f, 1.0f);

                vec4 finalColor;
                if (objectOutline) {
                    finalColor = mix(convertColour(outerCol), convertColour(innerCol), innerRoundedRectAlpha);
                } else {
                    finalColor = mix(convertColour(outerCol), mix(convertColour(innerCol), convertColour(dashCol), triFlagShape), innerRoundedRectAlpha);
                }

                outColor = vec4(finalColor * outerRoundedRectAlpha) * scissor;
                return;
            }
            case NSVG_SHADER_FILLCOLOR: { // fill color
                float strokeAlpha = strokeMask(getLineStyle());
                outColor = convertColour(innerCol) * strokeAlpha * scissor;
                return;
            }
            case NSVG_DOUBLE_STROKE:
            case NSVG_DOUBLE_STROKE_GRAD:
            case NSVG_DOUBLE_STROKE_ACTIVITY:
            case NSVG_DOUBLE_STROKE_GRAD_ACTIVITY: {
                // Deal with path flipping here - instead of in geometry
                // We only need to flip the Y as the X (width) of the line is symmetrical currently
                float revUVy = (getReverse()) ? 0.5f - uv.y : uv.y;
                vec2 uvLine = vec2(uv.x, revUVy * lineLength);

                float zoom = 1.0f / inverseScale;
                float lineScale = mix(1.0, 2.0, smoothstep(1.0, 0.5, zoom));
                float innerSize = 0.22 * lineScale;
                float outerSize = 0.49 * lineScale;

                float innerMask = min(1.0f, (1.0f-abs(ftcoord.x*2.0f-1.0f))*strokeMult);

                float seg = sdSegment(uvLine, vec2(0.0f), vec2(0.0f, lineLength * 0.5f));
                float outerSeg = seg - outerSize;
                float outerDelta = fwidth(outerSeg);
                float outerShape = clamp(inverseLerp(outerDelta, -outerDelta, outerSeg), 0.0f, 1.0f);
                float innerSeg = seg - innerSize;
                float innerDelta = fwidth(innerSeg);
                float innerShape = clamp(inverseLerp(innerDelta, -innerDelta, innerSeg), 0.0f, 1.0f);

                float pattern = 0.0f;
                if (radius > 0.0f) {
                    pattern = dashed(uvLine, radius, innerSize, feather);
                }
                float activity = 0.0f;
                if (type == NSVG_DOUBLE_STROKE_ACTIVITY || type == NSVG_DOUBLE_STROKE_GRAD_ACTIVITY) {
                    activity = dashed(vec2(uvLine.x, uvLine.y - (offset * 3.0f)), 3.0f, 0.4f * lineScale, feather);
                }
                if (type == NSVG_DOUBLE_STROKE) {
                    result = mix(mix(convertColour(outerCol), convertColour(innerCol), smoothstep(0.0, 1.0, innerShape)), convertColour(dashCol), pattern * innerShape) * outerShape * scissor * innerMask;
                } else if (type == NSVG_DOUBLE_STROKE_ACTIVITY) {
                    vec4 overlay = mix(convertColour(outerCol), vec4(convertColour(innerCol).rgb * 0.8f, 1.0f), activity);
                    vec4 mixedResult = mix(overlay, convertColour(innerCol), innerShape);
                    result = mixedResult * outerShape * scissor * innerMask;
                } else if (type == NSVG_DOUBLE_STROKE_GRAD || type == NSVG_DOUBLE_STROKE_GRAD_ACTIVITY) {
                    vec4 cable;
                    if (type == NSVG_DOUBLE_STROKE_GRAD) {
                        cable = mix(mix(convertColour(outerCol), convertColour(innerCol), smoothstep(0.0, 1.0, innerShape)), convertColour(dashCol), pattern * innerShape);
                    } else {
                        vec4 overlay = mix(convertColour(outerCol), vec4(convertColour(innerCol).rgb * 0.8f, 1.0f), activity);
                        vec4 mixedResult = mix(overlay, convertColour(innerCol), innerShape);
                        cable = mixedResult * outerShape;
                    }
                    float scaledUV = uv.y * 2.0f * lineLength;
                    // Define the proportion of the line length where the fade should occur
                    float fadeProportion = 0.3;

                    // Calculate the fade range based on the line length, and make connections shorter than 60px solid
                    float fadeRange = max(fadeProportion * lineLength, 60.0f);

                    float fade = smoothstep(0.4, fadeRange, scaledUV) * smoothstep(0.4, fadeRange, lineLength - scaledUV);

                    // limit fade transparency so it doesn't become fully transparent
                    fade = min(fade, 0.7f);

                    result = (mix(cable, vec4(0.0), fade)) * outerShape * scissor * innerMask;
                }
                outColor = result;
                return;
            }
            case NSVG_SMOOTH_GLOW: {
                vec2 pt = paintPos;

                float blurRadius = clamp(radius, 2.0f, 20.0f) + feather;
                float distShadow = clamp(sigmoid(sdroundrect(pt, extent - vec2(blurRadius), blurRadius) / feather), 0.0f, 1.0f);
                float distRect = clamp(sdroundrect(pt, extent - vec2(5.5f), radius), 0.0f, 1.0f);
                vec4 col = vec4(convertColour(innerCol) * (1.0f - distShadow));
                col = mix(vec4(0.0f), col, distRect);
                outColor = normalBlend(vec4(0.0f), col) * scissor;
                return;
            }
            case NSVG_SHADER_FILLGRAD: {
                // Calculate gradient color using box gradient
                vec2 pt = paintPos;

                int lineStyle = getLineStyle();
                float strokeAlpha = strokeMask(lineStyle);
                float d = clamp((sdroundrect(pt, extent, radius) + feather*0.5f) / feather, 0.0f, 1.0f);
                vec4 color = mix(convertColour(innerCol), convertColour(outerCol), d);
                // Combine alpha
                color *= strokeAlpha * scissor;
                outColor = color;
                return;
            }
            case NSVG_SHADER_FILLIMG: {
                // Calculate color from texture
                vec2 pt = paintPos / extent;
                float strokeAlpha = strokeMask(getLineStyle());
                vec4 color = sampleTextureAdaptive(tex, vec2(pt.x, getReverse() ? 1.0f - pt.y : pt.y));

                int texType = getTexType();
                if (texType == NSVG_TEXTURE_ALPHA) color = vec4(color.x);
                else if (texType == NSVG_TEXTURE_ARGB) color = color;
                else if (texType == NSVG_TEXTURE_ARGB_SRGB) color = linearToSrgb(color);
                outColor = color.rgba * strokeAlpha * scissor;
                outColor.a *= getRawColour(innerCol).a;
                return;
            }
            case NSVG_SHADER_FILLIMG_ALPHA: {
                // Calculate alpha from texture
                vec2 pt = paintPos / extent;
                float strokeAlpha = strokeMask(getLineStyle());
                vec4 color = texture(tex, pt);
                float alpha = color.a;
                if (getTexType() == NSVG_TEXTURE_ALPHA) alpha = color.r;
                vec3 maskColor = getRawColour(innerCol).rgb;
                outColor = vec4(maskColor * alpha, alpha) * strokeAlpha * scissor;
                return;
            }
            case NSVG_SHADER_TEXT: {
                float cov = scissor * superSDF(tex, ftcoord);
                outColor = vec4(cov) * convertColour(innerCol);
                return;
            }
            default:
                return;
            }
        }
    )";

    glnvg__checkError(gl, "init");

    const std::string header = shaderHeader.str(), singleHeader = header + "\n#define SINGLE_CALL\n", fragShader = fillFragShader.str();
    if (glnvg__createShader(&gl->shader, header.c_str(), fillVertShader, fragShader.c_str()) == 0
        || glnvg__createShader(&gl->singleShader, singleHeader.c_str(), fillVertShader, fragShader.c_str()) == 0)
        return 0;

    glnvg__checkError(gl, "uniform locations");
    glnvg__getUniforms(&gl->shader);
    glnvg__getUniforms(&gl->singleShader);

    // Create dynamic vertex array

    glGenVertexArrays(1, &gl->vertArr);
    glGenBuffers(1, &gl->vertBuf);
    glGenBuffers(1, &gl->vertCallBuf);
    glGenBuffers(1, &gl->indexBuf);

    // Create UBOs
    glUniformBlockBinding(gl->shader.prog, gl->shader.loc[GLNVG_LOC_FRAG], GLNVG_FRAG_BINDING);
    glUniformBlockBinding(gl->singleShader.prog, gl->singleShader.loc[GLNVG_LOC_FRAG], GLNVG_FRAG_BINDING);
    glGenBuffers(1, &gl->fragBuf);

    // Some platforms does not allow to have samples to unset textures.
    // Create empty one which is bound when there's no texture specified.
    gl->dummyTex = nvg__renderCreateTexture(gl, NVG_TEXTURE_ALPHA, 1, 1, 0, NULL);

    glnvg__checkError(gl, "create done");

    glFinish();

    return 1;
}

static int glnvg__convertPaint(GLNVGcontext* gl, GLNVGfragUniforms* frag, NVGpaint* paint,
                               NVGscissor* scissor, float width, float fringe, float lineLength, int lineStyle, bool lineReversed = false)
{
    memset(frag, 0, sizeof(*frag));

    frag->type = paint->type;
    frag->innerCol = paint->innerColor.rgba32;
    frag->outerCol = paint->outerColor.rgba32;
    frag->dashCol = paint->dashColor.rgba32;
    frag->stateData |= glnvg__packStateDataUniform(PACK_LINE_STYLE, lineStyle);
    frag->radius = paint->radius;
    frag->feather = paint->feather;
    memcpy(frag->extent, paint->extent, sizeof(frag->extent));
    frag->strokeMult = (width * 0.5f + fringe * 0.5f) / fringe;
    frag->lineLength = lineLength;
    memcpy(frag->paintMat, paint->xform, 6 * sizeof(float));

    if (scissor->extent[0] < -0.5f || scissor->extent[1] < -0.5f) {
        memset(frag->scissorMat, 0, sizeof(frag->scissorMat));
        frag->scissorExt[0] = 1.0f;
        frag->scissorExt[1] = 1.0f;
        frag->scissorRadius = 0.0f;
    } else {
        memcpy(frag->scissorMat, scissor->xform, 6 * sizeof(float));
        frag->scissorExt[0] = scissor->extent[0];
        frag->scissorExt[1] = scissor->extent[1];
        frag->scissorRadius = scissor->radius;
    }

    switch (paint->type) {
        case PAINT_TYPE_FILLIMG_ALPHA:
        case PAINT_TYPE_FILLIMG: {
            GLNVGtexture* tex = glnvg__findTexture(gl, paint->image);
            if (tex == NULL) return 0;
            frag->stateData |= glnvg__packStateDataUniform(PACK_TEX_TYPE, tex->type);
            if ((tex->flags & NVG_IMAGE_FLIPY) != 0) {
                frag->stateData |= glnvg__packStateDataUniform(PACK_REVERSE, true);
            }
            break;
        }
        case PAINT_TYPE_OBJECT_RECT: {
            frag->stateData |= glnvg__packStateDataUniform(PACK_FLAG_TYPE, paint->flag_type);
            frag->stateData |= glnvg__packStateDataUniform(PACK_OBJECT_STYLE, paint->flag_outline);
            break;
        }
        case PAINT_TYPE_DOUBLE_STROKE_GRAD_ACTIVITY:
        case PAINT_TYPE_DOUBLE_STROKE_ACTIVITY:
        case PAINT_TYPE_DOUBLE_STROKE_GRAD:
        case PAINT_TYPE_DOUBLE_STROKE:
            if(paint->type == PAINT_TYPE_DOUBLE_STROKE_GRAD_ACTIVITY ||
               paint->type == PAINT_TYPE_DOUBLE_STROKE_ACTIVITY)
            {
                frag->offset = paint->offset;
                frag->strokeMult = (width * 0.18f + fringe * 0.5f) / fringe;
            }
            else {
                frag->strokeMult = (width * 0.11f + fringe * 0.5f) / fringe;
                frag->stateData |= glnvg__packStateDataUniform(PACK_REVERSE, lineReversed);
            }
            if(width * 0.4f < fringe)
            {
                float alphaMult = std::clamp((width * 0.4f) / fringe, 0.0f, 1.0f);
                alphaMult *= alphaMult;
                uint32_t alpha = (frag->innerCol >> 24) & 0xFF;
                frag->innerCol = (frag->innerCol & 0x00FFFFFF) | ((uint32_t)(alpha * alphaMult) << 24);
            }



            break;
        default: break;
    }
    return 1;
}

void nvg__renderViewport(void* uptr, float width, float height, float devicePixelRatio)
{
    GLNVGcontext* gl = (GLNVGcontext*)uptr;
    gl->view[0] = width;
    gl->view[1] = height;
    gl->devicePixelRatio = devicePixelRatio;
}

#if defined NANOVG_GL3
#define GLNVG_PRIMITIVE_RESTART GL_PRIMITIVE_RESTART
#else
#define GLNVG_PRIMITIVE_RESTART GL_PRIMITIVE_RESTART_FIXED_INDEX
#endif

// Draws `count` indices of a batch, from its index `first` on
static void glnvg__drawIndices(GLNVGcontext* gl, const GLNVGbatch* batch, int first, int count)
{
    if (count <= 0) return;

    if (batch->baseVertex != gl->boundBaseVertex) {
        const size_t base = (size_t)batch->baseVertex;
        gl->boundBaseVertex = batch->baseVertex;
        glBindBuffer(GL_ARRAY_BUFFER, gl->vertCallBuf);
        glVertexAttribIPointer(2, 1, GL_UNSIGNED_SHORT, sizeof(uint16_t), (const GLvoid*)(base * sizeof(uint16_t)));
        glBindBuffer(GL_ARRAY_BUFFER, gl->vertBuf);
        glVertexAttribPointer(0, 2, GL_FLOAT, GL_FALSE, sizeof(NVGvertex), (const GLvoid*)(base * sizeof(NVGvertex)));
        glVertexAttribPointer(1, 4, GL_SHORT, GL_TRUE, sizeof(NVGvertex), (const GLvoid*)(base * sizeof(NVGvertex) + 2 * sizeof(float)));
    }

#if defined NANOVG_GL3
    // GLES always takes the highest index of the type
    if (batch->wide != gl->boundWide) {
        gl->boundWide = batch->wide;
        glPrimitiveRestartIndex(batch->wide ? 0xFFFFFFFFu : 0xFFFFu);
    }
#endif

    const size_t size = batch->wide ? sizeof(uint32_t) : sizeof(uint16_t);
    glDrawElements(GL_TRIANGLE_STRIP, count, batch->wide ? GL_UNSIGNED_INT : GL_UNSIGNED_SHORT, (const GLvoid*)(batch->indexOffset + first * size));
}

// Whether `next` can go through the stencil passes together with fills that cover `area`. Adds it to `area` if so
static bool glnvg__joinStencilFill(float* area, const GLNVGbatch* batch, const GLNVGbatch* next)
{
    const float* b = next->bounds;
    const bool disjoint = b[2] < area[0] || b[0] > area[2] || b[3] < area[1] || b[1] > area[3];
    if (!next->stencil || !disjoint || area[0] >= area[2] || b[0] >= b[2] || next->image != batch->image
        || next->uniformBlock != batch->uniformBlock || memcmp(&next->blendFunc, &batch->blendFunc, sizeof(batch->blendFunc)) != 0)
        return false;

    area[0] = std::min(area[0], b[0]);
    area[1] = std::min(area[1], b[1]);
    area[2] = std::max(area[2], b[2]);
    area[3] = std::max(area[3], b[3]);
    return true;
}

static void glnvg__stencilFills(GLNVGcontext* gl, const GLNVGbatch* fills, int count)
{
    const int coverCount = 5; // the corners of the bounds and the end of that strip
    int i;

    // Draw shapes
    glEnable(GL_STENCIL_TEST);
    glnvg__stencilMask(gl, 0xff);
    glnvg__stencilFunc(gl, GL_ALWAYS, 0, 0xff);
    glColorMask(GL_FALSE, GL_FALSE, GL_FALSE, GL_FALSE);

    glStencilOpSeparate(GL_FRONT, GL_KEEP, GL_KEEP, GL_INCR_WRAP);
    glStencilOpSeparate(GL_BACK, GL_KEEP, GL_KEEP, GL_DECR_WRAP);
    glDisable(GL_CULL_FACE);
    for (i = 0; i < count; i++)
        glnvg__drawIndices(gl, &fills[i], 0, fills[i].shapeCount);
    glEnable(GL_CULL_FACE);

    glColorMask(GL_TRUE, GL_TRUE, GL_TRUE, GL_TRUE);

    // Draw anti-aliased fringes
    glnvg__stencilFunc(gl, GL_EQUAL, 0x00, 0xff);
    glStencilOp(GL_KEEP, GL_KEEP, GL_KEEP);
    for (i = 0; i < count; i++)
        glnvg__drawIndices(gl, &fills[i], fills[i].shapeCount, fills[i].indexCount - fills[i].shapeCount - coverCount);

    // Draw fills
    glnvg__stencilFunc(gl, GL_NOTEQUAL, 0x0, 0xff);
    glStencilOp(GL_ZERO, GL_ZERO, GL_ZERO);
    for (i = 0; i < count; i++)
        glnvg__drawIndices(gl, &fills[i], fills[i].indexCount - coverCount, coverCount);

    glDisable(GL_STENCIL_TEST);
}

void nvg__renderCancel(void* uptr) {
    GLNVGcontext* gl = (GLNVGcontext*)uptr;
    gl->nverts = 0;
    gl->nindexBytes = 0;
    gl->baseVertex = 0;
    gl->nbatches = 0;
    gl->nuniforms = 0;
}

static GLNVGblend glnvg__blendCompositeOperation(NVGcompositeOperationState op)
{
    GLNVGblend blend;
    if (op.srcRGB == 0 || op.dstRGB == 0 || op.srcAlpha == 0 || op.dstAlpha == 0)
    {
        blend.srcRGB = GL_ONE;
        blend.dstRGB = GL_ONE_MINUS_SRC_ALPHA;
        blend.srcAlpha = GL_ONE;
        blend.dstAlpha = GL_ONE_MINUS_SRC_ALPHA;
    }
    else {
        blend.srcRGB = GLNVGBlendFactors[op.srcRGB];
        blend.dstRGB = GLNVGBlendFactors[op.dstRGB];
        blend.srcAlpha = GLNVGBlendFactors[op.srcAlpha];
        blend.dstAlpha = GLNVGBlendFactors[op.dstAlpha];
    }
    return blend;
}

// Only reallocates if the data doesn't fit in the current buffer
static void glnvg__upload(GLenum target, GLuint buffer, int* capacity, int needed, const void* data, int size)
{
    glBindBuffer(target, buffer);
    if (needed > *capacity) {
        glBufferData(target, needed, NULL, GL_DYNAMIC_DRAW);
        *capacity = needed;
    }
    glBufferSubData(target, 0, size, data);
}

void nvg__renderFlush(void* uptr, NVGscissorBounds scissor)
{
    GLNVGcontext* gl = (GLNVGcontext*)uptr;
    int i;

    if (gl->nbatches > 0) {

        // Setup require GL state.
        glDisable(GL_SCISSOR_TEST);
        glClear(GL_STENCIL_BUFFER_BIT);
        glEnable(GL_SCISSOR_TEST);

        glEnable(GL_CULL_FACE);
        glCullFace(GL_BACK);
        glFrontFace(GL_CCW);
        glEnable(GL_BLEND);
        glDisable(GL_DEPTH_TEST);
        glColorMask(GL_TRUE, GL_TRUE, GL_TRUE, GL_TRUE);
        glStencilMask(0xffffffff);
        glStencilOp(GL_KEEP, GL_KEEP, GL_KEEP);
        glStencilFunc(GL_ALWAYS, 0, 0xffffffff);
        glActiveTexture(GL_TEXTURE0);
        glBindTexture(GL_TEXTURE_2D, 0);

        glScissor(scissor.x, (gl->view[1] * gl->devicePixelRatio) - (scissor.y + scissor.h), scissor.w, scissor.h);

        gl->boundTexture = 0;
        gl->stencilMask = 0xffffffff;
        gl->stencilFunc = GL_ALWAYS;
        gl->stencilFuncRef = 0;
        gl->stencilFuncMask = 0xffffffff;
        gl->blendFunc.srcRGB = GL_INVALID_ENUM;
        gl->blendFunc.srcAlpha = GL_INVALID_ENUM;
        gl->blendFunc.dstRGB = GL_INVALID_ENUM;
        gl->blendFunc.dstAlpha = GL_INVALID_ENUM;

        // The bound range always spans a whole uniform block, so the buffer has to as well
        const int blockSize = gl->callsPerBlock * sizeof(GLNVGfragUniforms);
        const int blocks = (gl->nuniforms + gl->callsPerBlock - 1) / gl->callsPerBlock;
        glnvg__upload(GL_UNIFORM_BUFFER, gl->fragBuf, &gl->current_uniform_size, blocks * blockSize,
                      gl->uniforms, gl->nuniforms * sizeof(GLNVGfragUniforms));

        glBindVertexArray(gl->vertArr);
        glnvg__upload(GL_ELEMENT_ARRAY_BUFFER, gl->indexBuf, &gl->current_index_size, gl->nindexBytes, gl->indices, gl->nindexBytes);

        const int vertCallSize = gl->nverts * sizeof(uint16_t);
        glnvg__upload(GL_ARRAY_BUFFER, gl->vertCallBuf, &gl->current_vert_call_size, vertCallSize, gl->vertCalls, vertCallSize);

        const int vertSize = gl->nverts * sizeof(NVGvertex);
        glnvg__upload(GL_ARRAY_BUFFER, gl->vertBuf, &gl->current_vert_array_size, vertSize, gl->verts, vertSize);

        // Every draw says where in these buffers the attributes start, see `glnvg__drawIndices`
        glEnableVertexAttribArray(0);
        glEnableVertexAttribArray(1);
        glEnableVertexAttribArray(2);
        gl->boundBaseVertex = -1;
        gl->boundWide = -1;
        glEnable(GLNVG_PRIMITIVE_RESTART);

        // Set view and texture just once per frame.
        for (const GLNVGshader* shader : { &gl->singleShader, &gl->shader }) {
            glUseProgram(shader->prog);
            glUniform1i(shader->loc[GLNVG_LOC_TEX], 0);
            glUniform2fv(shader->loc[GLNVG_LOC_VIEWSIZE], 1, gl->view);
        }

        int boundBlock = -1;
        for (i = 0; i < gl->nbatches; i++)
        {
            GLNVGbatch* batch = &gl->batches[i];

            glnvg__blendFuncSeparate(gl, &batch->blendFunc);

            if (batch->uniformBlock != boundBlock) {
                boundBlock = batch->uniformBlock;
                glBindBufferRange(GL_UNIFORM_BUFFER, GLNVG_FRAG_BINDING, gl->fragBuf, boundBlock * blockSize, blockSize);
            }

            GLNVGtexture* tex = glnvg__findTexture(gl, batch->image != 0 ? batch->image : gl->dummyTex);
            glnvg__bindTexture(gl, tex != NULL ? tex->tex : 0);

            if (batch->stencil) {
                float area[4];
                memcpy(area, batch->bounds, sizeof(area));
                while (i + 1 < gl->nbatches && glnvg__joinStencilFill(area, batch, &gl->batches[i + 1]))
                    i++;
                glnvg__stencilFills(gl, batch, (int)(&gl->batches[i] - batch) + 1);
            } else if (batch->single >= 0) {
                glUseProgram(gl->singleShader.prog);
                glUniform1i(gl->singleShader.loc[GLNVG_LOC_SINGLE_CALL], batch->single);
                glnvg__drawIndices(gl, batch, 0, batch->indexCount);
                glUseProgram(gl->shader.prog);
            } else
                glnvg__drawIndices(gl, batch, 0, batch->indexCount);

            glnvg__checkError(gl, "draw batch");
        }
        glDisable(GLNVG_PRIMITIVE_RESTART);
        glDisableVertexAttribArray(0);
        glDisableVertexAttribArray(1);
        glDisableVertexAttribArray(2);
        glBindVertexArray(0);

        glDisable(GL_CULL_FACE);
        glBindBuffer(GL_ARRAY_BUFFER, 0);
        glUseProgram(0);
        glnvg__bindTexture(gl, 0);
    }

    // Reset calls
    gl->nverts = 0;
    gl->nindexBytes = 0;
    gl->baseVertex = 0;
    gl->nbatches = 0;
    gl->nuniforms = 0;
}

// Reserves room for one more call, and sees to it that its indices can reach its vertices
static bool glnvg__alloc(GLNVGcontext* gl, int nverts, int nindices)
{
    if (gl->nuniforms + 1 > gl->cuniforms) {
        int cuniforms = glnvg__maxi(gl->nuniforms + 1, 128) + gl->cuniforms / 2; // 1.5x Overallocate
        GLNVGfragUniforms* uniforms = (GLNVGfragUniforms*)realloc(gl->uniforms, sizeof(GLNVGfragUniforms) * cuniforms);
        if (uniforms == NULL) return false;
        gl->uniforms = uniforms;
        gl->cuniforms = cuniforms;
    }
    if (gl->nbatches + 1 > gl->cbatches) {
        int cbatches = glnvg__maxi(gl->nbatches + 1, 128) + gl->cbatches / 2;
        GLNVGbatch* batches = (GLNVGbatch*)realloc(gl->batches, sizeof(GLNVGbatch) * cbatches);
        if (batches == NULL) return false;
        gl->batches = batches;
        gl->cbatches = cbatches;
    }
    if (gl->nverts + nverts > gl->cverts) {
        int cverts = glnvg__maxi(gl->nverts + nverts, 4096) + gl->cverts / 2;
        NVGvertex* verts = (NVGvertex*)realloc(gl->verts, sizeof(NVGvertex) * cverts);
        if (verts == NULL) return false;
        gl->verts = verts;
        uint16_t* vertCalls = (uint16_t*)realloc(gl->vertCalls, sizeof(uint16_t) * cverts);
        if (vertCalls == NULL) return false;
        gl->vertCalls = vertCalls;
        gl->cverts = cverts;
    }

    // 16 bit indices reach this many vertices from the base vertex, as the highest one ends a strip
    const int reach = 65535;
    gl->wide = nverts > reach;
    if (gl->nverts + nverts - gl->baseVertex > reach) gl->baseVertex = gl->nverts;
    if (gl->wide) gl->nindexBytes = (gl->nindexBytes + 3) & ~3;

    const int indexBytes = nindices * (int)(gl->wide ? sizeof(uint32_t) : sizeof(uint16_t));
    if (gl->nindexBytes + indexBytes > gl->cindexBytes) {
        int cindexBytes = glnvg__maxi(gl->nindexBytes + indexBytes, 16384) + gl->cindexBytes / 2;
        unsigned char* indices = (unsigned char*)realloc(gl->indices, cindexBytes);
        if (indices == NULL) return false;
        gl->indices = indices;
        gl->cindexBytes = cindexBytes;
    }
    return true;
}

// How many indices were added since this offset
static int glnvg__indexCount(const GLNVGcontext* gl, int indexOffset)
{
    return (gl->nindexBytes - indexOffset) / (int)(gl->wide ? sizeof(uint32_t) : sizeof(uint16_t));
}

// Returns the index of the first one
static uint32_t glnvg__addVerts(GLNVGcontext* gl, const NVGvertex* verts, int n)
{
    const int first = gl->nverts;
    memcpy(&gl->verts[first], verts, sizeof(NVGvertex) * n);
    std::fill_n(&gl->vertCalls[first], n, (uint16_t)(gl->nuniforms % gl->callsPerBlock));
    gl->nverts += n;
    return first - gl->baseVertex;
}

// The index that ends a strip
template <typename Index>
static constexpr Index glnvg__stripEnd = std::numeric_limits<Index>::max();

// A fan as a strip: every other triangle of it is empty
template <typename Index>
static void glnvg__fanIndices(GLNVGcontext* gl, uint32_t first, int n)
{
    Index* const start = (Index*)&gl->indices[gl->nindexBytes];
    Index* out = start;
    *out++ = (Index)(first + 1);
    *out++ = (Index)(first + 2);
    for (int i = 3; i < n; i++) {
        *out++ = (Index)first;
        *out++ = (Index)(first + i);
    }
    if (n == 3) *out++ = (Index)first;
    *out++ = glnvg__stripEnd<Index>;
    gl->nindexBytes += (int)((out - start) * sizeof(Index));
}

template <typename Index>
static void glnvg__stripIndices(GLNVGcontext* gl, uint32_t first, int n)
{
    Index* out = (Index*)&gl->indices[gl->nindexBytes];
    for (int i = 0; i < n; i++)
        out[i] = (Index)(first + i);
    out[n] = glnvg__stripEnd<Index>;
    gl->nindexBytes += (n + 1) * (int)sizeof(Index);
}

template <typename Index>
static void glnvg__triangleIndices(GLNVGcontext* gl, const NVGvertex* verts, int n)
{
    NVGvertex* const firstVert = &gl->verts[gl->nverts];
    NVGvertex* vert = firstVert;
    Index* const start = (Index*)&gl->indices[gl->nindexBytes];
    Index* out = start;
    uint32_t next = (uint32_t)(gl->nverts - gl->baseVertex);
    int i = 0;

    // Text and rectangles are quads: two triangles that start at the same corner and share one more,
    // which the second triangle has either last or second. A quad takes four vertices instead of six.
    for (; i + 6 <= n; i += 6) {
        const NVGvertex* quad = &verts[i];
        if (memcmp(&quad[3], &quad[0], sizeof(NVGvertex)) != 0) break;
        const bool sharesSecond = memcmp(&quad[5], &quad[1], sizeof(NVGvertex)) == 0;
        if (!sharesSecond && memcmp(&quad[4], &quad[2], sizeof(NVGvertex)) != 0) break;
        vert[0] = quad[0];
        vert[1] = quad[1];
        vert[2] = quad[2];
        vert[3] = quad[sharesSecond ? 4 : 5];
        out[0] = (Index)(next + (sharesSecond ? 2 : 1));
        out[1] = (Index)(next + (sharesSecond ? 0 : 2));
        out[2] = (Index)(next + (sharesSecond ? 1 : 0));
        out[3] = (Index)(next + 3);
        out[4] = glnvg__stripEnd<Index>;
        vert += 4;
        out += 5;
        next += 4;
    }

    // Anything else is a strip of one triangle
    memcpy(vert, &verts[i], sizeof(NVGvertex) * (n - i));
    vert += n - i;
    for (; i + 3 <= n; i += 3) {
        out[0] = (Index)next;
        out[1] = (Index)(next + 1);
        out[2] = (Index)(next + 2);
        out[3] = glnvg__stripEnd<Index>;
        out += 4;
        next += 3;
    }

    const int added = (int)(vert - firstVert);
    std::fill_n(&gl->vertCalls[gl->nverts], added, (uint16_t)(gl->nuniforms % gl->callsPerBlock));
    gl->nverts += added;
    gl->nindexBytes += (int)((out - start) * sizeof(Index));
}

static void glnvg__addFan(GLNVGcontext* gl, const NVGvertex* verts, int n)
{
    if (n < 3) return;
    const uint32_t first = glnvg__addVerts(gl, verts, n);
    if (gl->wide) glnvg__fanIndices<uint32_t>(gl, first, n);
    else glnvg__fanIndices<uint16_t>(gl, first, n);
}

static void glnvg__addStrip(GLNVGcontext* gl, const NVGvertex* verts, int n)
{
    if (n < 3) return;
    const uint32_t first = glnvg__addVerts(gl, verts, n);
    if (gl->wide) glnvg__stripIndices<uint32_t>(gl, first, n);
    else glnvg__stripIndices<uint16_t>(gl, first, n);
}

static void glnvg__addTriangles(GLNVGcontext* gl, const NVGvertex* verts, int n)
{
    if (gl->wide) glnvg__triangleIndices<uint32_t>(gl, verts, n);
    else glnvg__triangleIndices<uint16_t>(gl, verts, n);
}

// Takes the uniforms that belong to the vertices added since the last call, and draws everything from
// `indexOffset` on along with the previous batch if possible
static GLNVGbatch* glnvg__addCall(GLNVGcontext* gl, const GLNVGfragUniforms* uniforms, const float* xform, int image,
                           NVGcompositeOperationState compositeOperation, int indexOffset, int stencil, int shapeCount, bool single)
{
    const int block = gl->nuniforms / gl->callsPerBlock;
    const int call = gl->nuniforms % gl->callsPerBlock;
    const GLNVGblend blend = glnvg__blendCompositeOperation(compositeOperation);
    GLNVGfragUniforms* dst = &gl->uniforms[gl->nuniforms++];
    *dst = *uniforms;
    memcpy(dst->xform, xform ? xform : kGLNVGidentityXform, 6 * sizeof(float));

    if (gl->nbatches > 0 && !stencil && !single && !gl->wide) {
        GLNVGbatch* last = &gl->batches[gl->nbatches - 1];
        if (!last->stencil && last->single < 0 && !last->wide && last->uniformBlock == block && last->baseVertex == gl->baseVertex
            && memcmp(&last->blendFunc, &blend, sizeof(blend)) == 0 && (last->image == image || last->image == 0 || image == 0)) {
            if (image != 0) last->image = image;
            last->indexCount = glnvg__indexCount(gl, last->indexOffset);
            return last;
        }
    }

    GLNVGbatch* batch = &gl->batches[gl->nbatches++];
    *batch = { stencil, single ? call : -1, image, block, gl->baseVertex, gl->wide, indexOffset, glnvg__indexCount(gl, indexOffset), shapeCount, {}, blend };
    return batch;
}

static void glnvg__vset(NVGvertex* vtx, float x, float y, float u, float v)
{
    int16_t scaling_factor = 1 << 14;
    vtx->x = x;
    vtx->y = y;
    vtx->u = u * scaling_factor;
    vtx->v = v * scaling_factor;
}

void nvg__renderFill(void* uptr, NVGpaint* paint, NVGcompositeOperationState compositeOperation, NVGscissor* scissor, float fringe,
                     const float* bounds, const float* xform, const NVGpath* paths, int npaths)
{
    GLNVGcontext* gl = (GLNVGcontext*)uptr;
    const int stencil = npaths != 1 || !paths[0].convex;
    const bool single = !stencil && (bounds[2] - bounds[0]) * (bounds[3] - bounds[1]) > kGLNVGsingleFillArea;
    int i, nverts = 4;
    GLNVGfragUniforms frag;

    for (i = 0; i < npaths; i++)
        nverts += paths[i].nfill + paths[i].nstroke;
    if (!glnvg__alloc(gl, nverts, nverts * 3)) return;

    const int indexOffset = gl->nindexBytes;
    for (i = 0; i < npaths; i++)
        glnvg__addFan(gl, paths[i].fill, paths[i].nfill);
    const int shapeCount = glnvg__indexCount(gl, indexOffset);
    for (i = 0; i < npaths; i++)
        glnvg__addStrip(gl, paths[i].stroke, paths[i].nstroke);

    if (stencil) {
        NVGvertex quad[4];
        glnvg__vset(&quad[0], bounds[2], bounds[3], 0.5f, 1.0f);
        glnvg__vset(&quad[1], bounds[2], bounds[1], 0.5f, 1.0f);
        glnvg__vset(&quad[2], bounds[0], bounds[3], 0.5f, 1.0f);
        glnvg__vset(&quad[3], bounds[0], bounds[1], 0.5f, 1.0f);
        glnvg__addStrip(gl, quad, 4);
    }

    glnvg__convertPaint(gl, &frag, paint, scissor, fringe, fringe, -1.0f, 0.0f, 0);
    GLNVGbatch* batch = glnvg__addCall(gl, &frag, xform, paint->image, compositeOperation, indexOffset, stencil, shapeCount, single);
    if (stencil && xform == NULL) {
        batch->bounds[0] = bounds[0] - fringe;
        batch->bounds[1] = bounds[1] - fringe;
        batch->bounds[2] = bounds[2] + fringe;
        batch->bounds[3] = bounds[3] + fringe;
    }
}

void nvg__renderStroke(void* uptr, NVGpaint* paint, NVGcompositeOperationState compositeOperation, NVGscissor* scissor, float fringe,
                       float strokeWidth, int lineStyle, float lineLength, const float* xform, const NVGpath* paths, int npaths)
{
    GLNVGcontext* gl = (GLNVGcontext*)uptr;
    int i, nverts = 0;
    bool lineReversed = false;
    GLNVGfragUniforms frag;

    for (i = 0; i < npaths; i++)
        nverts += paths[i].nstroke;
    if (!glnvg__alloc(gl, nverts, nverts * 3)) return;

    const int indexOffset = gl->nindexBytes;
    for (i = 0; i < npaths; i++) {
        if (paths[i].nstroke) lineReversed = paths[i].reversed;
        glnvg__addStrip(gl, paths[i].stroke, paths[i].nstroke);
    }

    glnvg__convertPaint(gl, &frag, paint, scissor, strokeWidth, fringe, lineLength, lineStyle, lineReversed);
    glnvg__addCall(gl, &frag, xform, paint->image, compositeOperation, indexOffset, 0, 0, false);
}

void nvg__renderTriangles(void* uptr, NVGpaint* paint, NVGcompositeOperationState compositeOperation, NVGscissor* scissor,
                          const NVGvertex* verts, int nverts, float fringe, int text)
{
    GLNVGcontext* gl = (GLNVGcontext*)uptr;
    GLNVGfragUniforms frag;

    if (!glnvg__alloc(gl, nverts, nverts * 2)) return; // a lone triangle takes four indices

    const int indexOffset = gl->nindexBytes;
    glnvg__addTriangles(gl, verts, nverts);

    glnvg__convertPaint(gl, &frag, paint, scissor, 1.0f, fringe, -1.0f, 0.0f, 0);
    if (text) frag.type = PAINT_TYPE_TEXT;

    // The first triangle of a quad is half of it, also when it is rotated
    const float area = nverts == 6 ? fabsf((verts[1].x - verts[0].x) * (verts[2].y - verts[0].y) - (verts[2].x - verts[0].x) * (verts[1].y - verts[0].y)) : 0.0f;
    glnvg__addCall(gl, &frag, NULL, paint->image, compositeOperation, indexOffset, 0, 0, area > kGLNVGsingleFillArea);
}

void nvg__renderDelete(void* uptr)
{
    GLNVGcontext* gl = (GLNVGcontext*)uptr;
    int i;
    if (gl == NULL) return;

    glnvg__deleteShader(&gl->shader);
    glnvg__deleteShader(&gl->singleShader);

    if (gl->fragBuf != 0)
        glDeleteBuffers(1, &gl->fragBuf);

    if (gl->vertArr != 0)
        glDeleteVertexArrays(1, &gl->vertArr);

    if (gl->vertBuf != 0)
        glDeleteBuffers(1, &gl->vertBuf);

    if (gl->vertCallBuf != 0)
        glDeleteBuffers(1, &gl->vertCallBuf);

    if (gl->indexBuf != 0)
        glDeleteBuffers(1, &gl->indexBuf);

    for (i = 0; i < gl->ntextures; i++) {
        if (gl->textures[i].tex != 0 && (gl->textures[i].flags & NVG_IMAGE_NODELETE) == 0)
            glDeleteTextures(1, &gl->textures[i].tex);
    }
    free(gl->textures);

    free(gl->batches);
    free(gl->indices);
    free(gl->verts);
    free(gl->vertCalls);
    free(gl->uniforms);

    free(gl);
}

int nvg__isTexture(void* uptr, int image)
{
    GLNVGcontext* gl = (GLNVGcontext*)uptr;
    GLNVGtexture* tex = glnvg__findTexture(gl, image);

    if (!tex)
        return 0;

    return glIsTexture(tex->tex);
}

NVGcontext* nvgCreateContext(int flags)
{
    NVGcontext* ctx = NULL;
    GLNVGcontext* gl = (GLNVGcontext*)malloc(sizeof(GLNVGcontext));
    if (gl == NULL) goto error;
    memset(gl, 0, sizeof(GLNVGcontext));

    gl->flags = flags;

    // If the context is recreated, force opengl to re-upload the full UBO & VBO
    gl->current_uniform_size = -1;
    gl->current_vert_array_size = -1;
    gl->current_vert_call_size = -1;
    gl->current_index_size = -1;

    ctx = nvgCreateInternal((void*)gl);
    if (ctx == NULL) goto error;

    return ctx;

error:
    // 'gl' is freed by nvgDeleteInternal.
    if (ctx != NULL) nvgDeleteInternal(ctx);
    return NULL;
}

void nvgDeleteContext(NVGcontext* ctx)
{
    nvgDeleteInternal(ctx);
}

void nvgClearWithColor(NVGcontext* ctx, NVGcolor col)
{
    (void)ctx;
    glDisable(GL_SCISSOR_TEST);

    glClearColor(col.r / 255.0f, col.g / 255.0f, col.b / 255.0f, 1.0f);
    glClear(GL_COLOR_BUFFER_BIT);

    glEnable(GL_SCISSOR_TEST);
}

GLuint nvgImageHandle(NVGcontext* ctx, int image)
{
    GLNVGcontext* gl = *(GLNVGcontext**)ctx;
    GLNVGtexture* tex = glnvg__findTexture(gl, image);
    return tex->tex;
}

struct NVGframebuffer {
    NVGcontext* ctx;
    GLuint fbo;
    GLuint rbo;
    GLuint texture;
    int image;
};

static GLint defaultFBO = -1;

// Corner radius (physical pixels) and per-corner enable flags for the blit pass.
static float nvglu__cornerRadius = 0.0f;

static void nvgClearCurrentFramebufferTransparent() {
    GLboolean previousColorMask[4] = { GL_TRUE, GL_TRUE, GL_TRUE, GL_TRUE };
    glGetBooleanv(GL_COLOR_WRITEMASK, previousColorMask);

    GLboolean scissorWasEnabled = glIsEnabled(GL_SCISSOR_TEST);

    glDisable(GL_SCISSOR_TEST);
    glColorMask(GL_TRUE, GL_TRUE, GL_TRUE, GL_TRUE);
    glClearColor(0.0f, 0.0f, 0.0f, 0.0f);
    glClear(GL_COLOR_BUFFER_BIT | GL_DEPTH_BUFFER_BIT | GL_STENCIL_BUFFER_BIT);

    glColorMask(previousColorMask[0], previousColorMask[1], previousColorMask[2], previousColorMask[3]);

    if (scissorWasEnabled)
        glEnable(GL_SCISSOR_TEST);
    else
        glDisable(GL_SCISSOR_TEST);
}

void nvgSetCornerRadius(float radius) {
    nvglu__cornerRadius = radius;
}

struct NVGLUblitShader {
    GLuint program;
    GLuint vao;
    GLuint vbo;
    GLint locScreenTexture;
    GLint locRadius;
};

std::unordered_map<NVGcontext*, NVGLUblitShader> blitShaders;

NVGLUblitShader getBlitShaderProgram(NVGcontext* ctx) {
    if(blitShaders.contains(ctx) && glIsProgram(blitShaders[ctx].program)) return blitShaders[ctx];

    const char* vertexShaderSrc =
#if defined NANOVG_GL3
    "#version 150 core\n"
    "#extension GL_ARB_explicit_attrib_location : enable\n"
#elif defined NANOVG_GLES3
    "#version 300 es\n"
#endif
    "in vec2 aPos;\n"
    "in vec2 aTexCoord;\n"
    "out vec2 TexCoord;\n"
    "void main() {\n"
    "    TexCoord = aTexCoord;\n"
    "    gl_Position = vec4(aPos, 0.0, 1.0);\n"
    "}";

    const char* fragmentShaderSrc =
#if defined NANOVG_GL3
    "#version 150 core\n"
#elif defined NANOVG_GLES3
    "#version 300 es\n"
    "precision highp float;\n"
#endif
    "out vec4 FragColor;\n"
    "in vec2 TexCoord;\n"
    "uniform sampler2D screenTexture;\n"
    "uniform float uRadius;\n"
    "\n"
    "// Coverage for a rounded corner: 1.0 fully inside, 0.0 fully outside,\n"
    "// with a 1px antialiased band on the edge of the quarter circle.\n"
    "float cornerCoverage(vec2 fc, vec2 center, float rad) {\n"
    "    float d = length(fc - center) - rad;\n"
    "    float aa = fwidth(d) * 0.5;\n"
    "    return clamp(0.5 - d / max(aa * 2.0, 0.0001), 0.0, 1.0);\n"
    "}\n"
    "\n"
    "void main() {\n"
    "    if (uRadius > 0.0) {\n"
    "        // gl_FragCoord origin is the bottom-left of the default framebuffer,\n"
    "        // so y < uRadius is the bottom edge.\n"
    "        vec2 res = vec2(textureSize(screenTexture, 0));\n"
    "        vec2 fc  = gl_FragCoord.xy;\n"
    "        float inside = 1.0;\n"
    "\n"
    "        if (fc.x < uRadius && fc.y < uRadius) {\n"
    "            inside = cornerCoverage(fc, vec2(uRadius, uRadius), uRadius);\n"
    "        }\n"
    "        else if (fc.x > res.x - uRadius && fc.y < uRadius) {\n"
    "            inside = cornerCoverage(fc, vec2(res.x - uRadius, uRadius), uRadius);\n"
    "        }\n"
    "\n"
    "        if (inside <= 0.0) discard;\n"
    "        FragColor = texture(screenTexture, TexCoord) * inside;\n"
    "    } else {\n"
    "        FragColor = texture(screenTexture, TexCoord);\n"
    "    }\n"
    "}";

    GLint success;
    GLchar infoLog[512];

    // Compile Vertex Shader
    GLuint vertexShader = glCreateShader(GL_VERTEX_SHADER);
    glShaderSource(vertexShader, 1, &vertexShaderSrc, NULL);
    glCompileShader(vertexShader);
    glGetShaderiv(vertexShader, GL_COMPILE_STATUS, &success);
    if (!success) {
        glGetShaderInfoLog(vertexShader, 512, NULL, infoLog);
        printf("Vertex Shader Compilation Failed:\n%s\n", infoLog);
    }

    // Compile Fragment Shader
    GLuint fragmentShader = glCreateShader(GL_FRAGMENT_SHADER);
    glShaderSource(fragmentShader, 1, &fragmentShaderSrc, NULL);
    glCompileShader(fragmentShader);
    glGetShaderiv(fragmentShader, GL_COMPILE_STATUS, &success);
    if (!success) {
        glGetShaderInfoLog(fragmentShader, 512, NULL, infoLog);
        printf("Fragment Shader Compilation Failed:\n%s\n", infoLog);
    }

    // Link Shader Program
    GLuint shaderProgram = glCreateProgram();
    glAttachShader(shaderProgram, vertexShader);
    glAttachShader(shaderProgram, fragmentShader);

#if defined NANOVG_GL3
    glBindAttribLocation(shaderProgram, 0, "aPos");
    glBindAttribLocation(shaderProgram, 1, "aTexCoord");
#endif

    glLinkProgram(shaderProgram);
    glGetProgramiv(shaderProgram, GL_LINK_STATUS, &success);
    if (!success) {
        glGetProgramInfoLog(shaderProgram, 512, NULL, infoLog);
        printf("Shader Program Linking Failed:\n%s\n", infoLog);
    }

    // Cleanup
    glDeleteShader(vertexShader);
    glDeleteShader(fragmentShader);

    float quadVertices[] = {
        // Positions    // TexCoords
        -1.0f,  1.0f,  0.0f, 1.0f, // Top-left
        -1.0f, -1.0f,  0.0f, 0.0f, // Bottom-left
        1.0f, -1.0f,  1.0f, 0.0f, // Bottom-right
        1.0f, -1.0f,  1.0f, 0.0f, // Bottom-right
        1.0f,  1.0f,  1.0f, 1.0f, // Top-right
        -1.0f,  1.0f,  0.0f, 1.0f  // Top-left
    };

    GLuint quadVAO, quadVBO;
    glGenVertexArrays(1, &quadVAO);
    glGenBuffers(1, &quadVBO);
    glBindVertexArray(quadVAO);
    glBindBuffer(GL_ARRAY_BUFFER, quadVBO);
    glBufferData(GL_ARRAY_BUFFER, sizeof(quadVertices), quadVertices, GL_STATIC_DRAW);

    glEnableVertexAttribArray(0);
    glVertexAttribPointer(0, 2, GL_FLOAT, GL_FALSE, 4 * sizeof(float), (void*)0);

    glEnableVertexAttribArray(1);
    glVertexAttribPointer(1, 2, GL_FLOAT, GL_FALSE, 4 * sizeof(float), (void*)(2 * sizeof(float)));

    glBindBuffer(GL_ARRAY_BUFFER, 0);
    glBindVertexArray(0);

    NVGLUblitShader entry;
    entry.program          = shaderProgram;
    entry.vao              = quadVAO;
    entry.vbo              = quadVBO;
    entry.locScreenTexture = glGetUniformLocation(shaderProgram, "screenTexture");
    entry.locRadius        = glGetUniformLocation(shaderProgram, "uRadius");
    blitShaders[ctx] = entry;
    return entry;
}

// Function to blit framebuffer using a shader
void nvgBlitFramebuffer(NVGcontext* ctx, NVGframebuffer* fb, int x, int y, int w, int h) {
    NVGLUblitShader blit = getBlitShaderProgram(ctx);
    glDisable(GL_SCISSOR_TEST);
    glDisable(GL_CULL_FACE);

    // Bind default framebuffer for rendering
    glBindFramebuffer(GL_FRAMEBUFFER, defaultFBO);

    // Clear to fully transparent so corner-discarded pixels show the compositor.
    nvgClearCurrentFramebufferTransparent();

    bool cornersActive = nvglu__cornerRadius > 0.0f;

    // Enable blending so the AA band on the corner edge composites correctly
    // against the cleared (0,0,0,0) destination. Premultiplied source.
    if (cornersActive) {
        glEnable(GL_BLEND);
        glBlendFuncSeparate(GL_ONE, GL_ONE_MINUS_SRC_ALPHA, GL_ONE, GL_ONE_MINUS_SRC_ALPHA);
    } else {
        glDisable(GL_BLEND);
    }

    // Use the shader program
    glUseProgram(blit.program);

    // Bind the framebuffer texture
    glActiveTexture(GL_TEXTURE0);
    glBindTexture(GL_TEXTURE_2D, fb->texture);
    glUniform1i(blit.locScreenTexture, 0);
    glUniform1f(blit.locRadius, cornersActive ? nvglu__cornerRadius : 0.0f);

    // Draw the fullscreen quad
    glBindVertexArray(blit.vao);
    glDrawArrays(GL_TRIANGLES, 0, 6);
    glBindVertexArray(0);

    // Restore OpenGL states
    glEnable(GL_SCISSOR_TEST);
    glEnable(GL_BLEND);
    glEnable(GL_CULL_FACE);

    // Error check
    GLenum error = glGetError();
    if (error != GL_NO_ERROR) {
        printf("OpenGL Error after shader quad blit: %d\n", error);
    }
}

NVGframebuffer* nvgCreateFramebuffer(NVGcontext* ctx, int w, int h, int imageFlags)
{
    GLint defaultFBO;
    GLint defaultRBO;
    NVGframebuffer* fb = NULL;

    glGetIntegerv(GL_FRAMEBUFFER_BINDING, &defaultFBO);
    glGetIntegerv(GL_RENDERBUFFER_BINDING, &defaultRBO);

    fb = (NVGframebuffer*)malloc(sizeof(NVGframebuffer));
    if (fb == NULL) goto error;
    memset(fb, 0, sizeof(NVGframebuffer));

    fb->image = nvgCreateImageARGB(ctx, w, h, imageFlags | NVG_IMAGE_FLIPY, NULL);
    fb->texture = nvgImageHandle(ctx, fb->image);

    fb->ctx = ctx;

    // frame buffer object
    glGenFramebuffers(1, &fb->fbo);
    glBindFramebuffer(GL_FRAMEBUFFER, fb->fbo);

    // render buffer object
    glGenRenderbuffers(1, &fb->rbo);
    glBindRenderbuffer(GL_RENDERBUFFER, fb->rbo);
    glRenderbufferStorage(GL_RENDERBUFFER, GL_STENCIL_INDEX8, w, h);

    // combine all
    glFramebufferTexture2D(GL_FRAMEBUFFER, GL_COLOR_ATTACHMENT0, GL_TEXTURE_2D, fb->texture, 0);
    glFramebufferRenderbuffer(GL_FRAMEBUFFER, GL_STENCIL_ATTACHMENT, GL_RENDERBUFFER, fb->rbo);

    if (glCheckFramebufferStatus(GL_FRAMEBUFFER) != GL_FRAMEBUFFER_COMPLETE) {
#ifdef GL_DEPTH24_STENCIL8
        // If GL_STENCIL_INDEX8 is not supported, try GL_DEPTH24_STENCIL8 as a fallback.
        // Some graphics cards require a depth buffer along with a stencil.
        glRenderbufferStorage(GL_RENDERBUFFER, GL_DEPTH24_STENCIL8, w, h);
        glFramebufferTexture2D(GL_FRAMEBUFFER, GL_COLOR_ATTACHMENT0, GL_TEXTURE_2D, fb->texture, 0);
        glFramebufferRenderbuffer(GL_FRAMEBUFFER, GL_STENCIL_ATTACHMENT, GL_RENDERBUFFER, fb->rbo);

        if (glCheckFramebufferStatus(GL_FRAMEBUFFER) != GL_FRAMEBUFFER_COMPLETE)
#endif // GL_DEPTH24_STENCIL8
            goto error;
    }

    nvgClearCurrentFramebufferTransparent();

    glBindFramebuffer(GL_FRAMEBUFFER, defaultFBO);
    glBindRenderbuffer(GL_RENDERBUFFER, defaultRBO);
    return fb;
error:
    glBindFramebuffer(GL_FRAMEBUFFER, defaultFBO);
    glBindRenderbuffer(GL_RENDERBUFFER, defaultRBO);
    nvgDeleteFramebuffer(fb);
    return NULL;
}

void nvgBindFramebuffer(NVGframebuffer* fb)
{
    if (defaultFBO == -1) glGetIntegerv(GL_FRAMEBUFFER_BINDING, &defaultFBO);
    glBindFramebuffer(GL_FRAMEBUFFER, fb != NULL ? fb->fbo : defaultFBO);
}

int nvgFramebufferImage(NVGframebuffer* fb)
{
    return fb->image;
}

void nvgReadPixels(NVGcontext* ctx, NVGframebuffer* fb, int x, int y, int width, int height, int total_height, void* data) {
    // Bind the framebuffer associated with the NVGframebuffer
    glBindFramebuffer(GL_FRAMEBUFFER, fb->fbo);

    // Set the pixel storage alignment (important for correct data reads)
    glPixelStorei(GL_PACK_ALIGNMENT, 1);

    glReadPixels(x, total_height - y - height, width, height, GL_BGRA, GL_UNSIGNED_BYTE, data);

    auto* buffer = static_cast<uint32_t*>(data);
    for (int row = 0; row < height / 2; row++) {
        std::swap_ranges(buffer + row * width,
                         buffer + (row + 1) * width,
                         buffer + (height - 1 - row) * width);
    }

    // Unbind the framebuffer to restore the default state
    glBindFramebuffer(GL_FRAMEBUFFER, 0);
}


void nvgGenerateMipmaps(NVGframebuffer* fb)
{
    glActiveTexture(GL_TEXTURE0);
    glBindTexture(GL_TEXTURE_2D, fb->texture);
    glGenerateMipmap(GL_TEXTURE_2D);
}

void nvgDeleteFramebuffer(NVGframebuffer* fb)
{
    if (fb == NULL) return;
    if (fb->fbo != 0)
        glDeleteFramebuffers(1, &fb->fbo);
    if (fb->rbo != 0)
        glDeleteRenderbuffers(1, &fb->rbo);
    if (fb->image >= 0)
        nvgDeleteImage(fb->ctx, fb->image);
    fb->ctx = NULL;
    fb->fbo = 0;
    fb->rbo = 0;
    fb->texture = 0;
    fb->image = -1;
    free(fb);
}

void nvgViewport(int x, int y, int w, int h) {
    glViewport(x, y, w, h);
}

void nvgClear(NVGcontext* ctx) {
    (void)ctx;
    glDisable(GL_SCISSOR_TEST);
    glColorMask(GL_TRUE, GL_TRUE, GL_TRUE, GL_TRUE);
    glClearColor(0.0f, 0.0f, 0.0f, 0.0f);
    glClear(GL_COLOR_BUFFER_BIT | GL_DEPTH_BUFFER_BIT | GL_STENCIL_BUFFER_BIT);
    glEnable(GL_SCISSOR_TEST);
}

void nvgMaxTextureSize(int* size) {
    if (size) {
        glGetIntegerv(GL_MAX_TEXTURE_SIZE, size);
    }
}

#endif /* NANOVG_GL_IMPLEMENTATION */
