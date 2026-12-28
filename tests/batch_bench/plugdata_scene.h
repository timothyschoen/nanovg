// A stand-in for plugdata's canvas and editor: loads real .pd patches, and draws them with the
// drawing code copied from Object, Iolet, Connection, Canvas, NVGGraphicsContext and the GUI objects.
#pragma once
#include <CoreText/CoreText.h>
#include <algorithm>
#include <cmath>
#include <fstream>
#include <iterator>
#include <memory>
#include <string>
#include <vector>
#include "mixed_scene.h"
#include "nanovg_async.h"

struct Area {
    float x = 0, y = 0, w = 0, h = 0;
    Area reduced(float dx, float dy) const { return { x + dx, y + dy, std::max(0.f, w - 2 * dx), std::max(0.f, h - 2 * dy) }; }
    Area reduced(float d) const { return reduced(d, d); }
    bool intersects(Area const& o) const { return x < o.x + o.w && o.x < x + w && y < o.y + o.h && o.y < y + h; }
};

inline NVGcolor rgb(uint32_t c, uint8_t a = 255) { return nanovg::nvgRGBA(c >> 16 & 255, c >> 8 & 255, c & 255, a); }

// plugdata's default dark theme
struct Theme {
    NVGcolor canvas = rgb(0x232323), text = rgb(0xe1e1e1), dots = rgb(0x7f7f7f), guiBackground = rgb(0x191919);
    NVGcolor outline = rgb(0x555555), selected = rgb(0x42a2c8), internal = rgb(0x696969), data = rgb(0x42a2c8), signal = rgb(0xff8500);
    NVGcolor connection = rgb(0xe1e1e1), textBackground = rgb(0x232323), ioletArea = rgb(0x232323);
    NVGcolor sidebar = rgb(0x191919), sidebarActive = rgb(0x282828), toolbarOutline = rgb(0x2f2f2f), scrollbar = rgb(0x7f7f7f);
};

struct ScopedState {
    NVGcontext* nvg;
    explicit ScopedState(NVGcontext* n) : nvg(n) { nanovg::nvgSave(nvg); }
    ~ScopedState() { nanovg::nvgRestore(nvg); }
};

// NVGGraphicsContext::drawGlyphs
class Typeface {
    CTFontRef font;
    static constexpr float em = 1000.f;
public:
    explicit Typeface(std::string const& path)
    {
        auto url = CFURLCreateFromFileSystemRepresentation(nullptr, (UInt8 const*)path.data(), path.size(), false);
        auto descriptors = CTFontManagerCreateFontDescriptorsFromURL(url);
        font = CTFontCreateWithFontDescriptor((CTFontDescriptorRef)CFArrayGetValueAtIndex(descriptors, 0), em, nullptr);
        CFRelease(descriptors);
        CFRelease(url);
    }

    std::vector<CGGlyph> glyphs(std::string const& s) const
    {
        std::vector<UniChar> chars(s.begin(), s.end());
        std::vector<CGGlyph> g(s.size());
        CTFontGetGlyphsForCharacters(font, chars.data(), g.data(), g.size());
        return g;
    }

    float width(std::string const& s, float size) const
    {
        auto g = glyphs(s);
        return CTFontGetAdvancesForGlyphs(font, kCTFontOrientationHorizontal, g.data(), nullptr, g.size()) * size / em;
    }

    void draw(NVGcontext* nvg, std::string const& s, float x, float baseline, float size, NVGcolor colour) const
    {
        if (s.empty()) return;
        auto const g = glyphs(s);
        std::vector<CGSize> advances(g.size());
        CTFontGetAdvancesForGlyphs(font, kCTFontOrientationHorizontal, g.data(), advances.data(), g.size());
        std::vector<uint64_t> hashes;
        std::vector<float> xforms;
        for (size_t i = 0; i < g.size(); i++) {
            uint64_t const hash = 0x1000 + g[i];
            if (!nanovg::nvgSDFGlyphCached(nvg, hash)) {
                nanovg::nvgSave(nvg);
                nanovg::nvgResetTransform(nvg);
                nanovg::nvgScale(nvg, 32.f, 32.f);
                nanovg::nvgBeginPath(nvg);
                if (auto path = CTFontCreatePathForGlyph(font, g[i], nullptr)) {
                    CGPathApplyWithBlock(path, ^(CGPathElement const* e) {
                        auto p = [e](int j) { return CGPointMake(e->points[j].x / em, -e->points[j].y / em); };
                        switch (e->type) {
                        case kCGPathElementMoveToPoint: nanovg::nvgMoveTo(nvg, p(0).x, p(0).y); nanovg::nvgPathWinding(nvg, NVG_NONZERO); break;
                        case kCGPathElementAddLineToPoint: nanovg::nvgLineTo(nvg, p(0).x, p(0).y); break;
                        case kCGPathElementAddQuadCurveToPoint: nanovg::nvgQuadTo(nvg, p(0).x, p(0).y, p(1).x, p(1).y); break;
                        case kCGPathElementAddCurveToPoint: nanovg::nvgBezierTo(nvg, p(0).x, p(0).y, p(1).x, p(1).y, p(2).x, p(2).y); break;
                        case kCGPathElementCloseSubpath: nanovg::nvgClosePath(nvg); break;
                        }
                    });
                    CGPathRelease(path);
                }
                nanovg::nvgSaveSDFGlyph(nvg, hash);
                nanovg::nvgRestore(nvg);
            }
            hashes.push_back(hash);
            xforms.insert(xforms.end(), { size, 0, 0, size, x, baseline });
            x += advances[i].width * size / em;
        }
        nanovg::nvgFillSDFGlyphRun(nvg, hashes.data(), xforms.data(), (int)hashes.size(), colour);
    }

    // ScopedAnchoredDraw + TextLayout::draw
    void drawIn(NVGcontext* nvg, std::vector<std::string> const& lines, Area b, float size, NVGcolor colour, bool centred = false) const
    {
        ScopedState state(nvg);
        nanovg::nvgIntersectScissor(nvg, b.x, b.y, b.w, b.h);
        float y = b.y + b.h * 0.5f - lines.size() * size * 0.5f + size * 0.82f;
        for (auto& line : lines) {
            draw(nvg, line, centred ? b.x + (b.w - width(line, size)) * 0.5f : b.x, y, size, colour);
            y += size;
        }
    }
};

struct PdObject {
    static constexpr int margin = 6;
    std::string type;
    std::vector<std::string> args, lines;
    Area bounds; // including margin
    int inlets = 0, outlets = 0;
    bool signal = false, selected = false;
    std::string label;
    float labelX = 0, labelY = 0;
    float value = 0.4f;
    nanovg::CommandBuffer commands;
    bool dirty = true;
};

struct Cable {
    int from, outlet, to, inlet;
    int32_t cached = -1;
};

struct PdPatch {
    std::vector<std::unique_ptr<PdObject>> objects;
    std::vector<Cable> connections;
    float width = 0, height = 0;

    // Loads the `rank`th largest canvas in a file
    static PdPatch load(std::string const& file, int rank, Typeface const& font)
    {
        std::ifstream in(file);
        std::string const text((std::istreambuf_iterator<char>(in)), {});
        std::vector<PdPatch> stack, done;
        size_t pos = 0;
        while (pos < text.size()) {
            size_t end = pos;
            while (end < text.size() && !(text[end] == ';' && text[end - 1] != '\\')) end++;
            std::vector<std::string> w;
            std::string token;
            for (size_t i = pos; i <= end; i++) {
                char const c = i < end ? text[i] : ' ';
                if (c == ' ' || c == '\n' || c == '\r') {
                    if (!token.empty()) w.push_back(token);
                    token.clear();
                } else if (c != '\\')
                    token += c;
            }
            pos = end + 1;
            if (w.size() < 2) continue;
            if (w[0] == "#N" && w[1] == "canvas") { stack.emplace_back(); continue; }
            if (w[0] != "#X" || stack.empty()) continue;
            if (w[1] == "restore") {
                if (stack.size() > 1) {
                    done.push_back(std::move(stack.back()));
                    stack.pop_back();
                }
                stack.back().add(w, font);
            } else if (w[1] == "connect" && w.size() >= 6)
                stack.back().connections.push_back({ stoi(w[2]), stoi(w[3]), stoi(w[4]), stoi(w[5]) });
            else if (w[1] == "obj" || w[1] == "msg" || w[1] == "text" || w[1] == "floatatom" || w[1] == "symbolatom" || w[1] == "listbox")
                stack.back().add(w, font);
        }
        for (auto& p : stack) done.push_back(std::move(p));
        std::stable_sort(done.begin(), done.end(), [](auto& a, auto& b) { return a.objects.size() + a.connections.size() > b.objects.size() + b.connections.size(); });
        auto p = std::move(done.at(rank));
        p.finish();
        return p;
    }

    void add(std::vector<std::string> const& w, Typeface const& font)
    {
        auto o = std::make_unique<PdObject>();
        auto num = [&](size_t i, float fallback) { try { return i < w.size() ? stof(w[i]) : fallback; } catch (...) { return fallback; } };
        float const x = num(2, 0), y = num(3, 0);
        float width = 0, height = 20;
        o->type = w[1] == "restore" ? "obj" : w[1];
        if (w[1] == "obj" && w.size() > 4) {
            auto const& n = w[4];
            size_t labelAt = 0;
            if (n == "bng") width = height = num(5, 25), labelAt = 11;
            else if (n == "tgl") width = height = num(5, 25), labelAt = 9;
            else if (n == "knob") width = height = num(5, 50);
            else if (n == "hsl" || n == "vsl") width = num(5, 128), height = num(6, 17), labelAt = 13;
            else if (n == "nbx") width = num(5, 5) * 8 + 14, height = num(6, 14), labelAt = 13;
            else if (n == "hradio") width = num(5, 15) * num(8, 8), height = num(5, 15), o->value = num(8, 8), labelAt = 11;
            else if (n == "vradio") height = num(5, 15) * num(8, 8), width = num(5, 15), o->value = num(8, 8), labelAt = 11;
            else if (n == "cnv") width = num(6, 100), height = num(7, 60), labelAt = 10;
            else if (n == "vu") width = num(5, 15), height = num(6, 120);
            if (width > 0) o->type = n;
            if (labelAt && labelAt + 2 < w.size() && w[labelAt] != "empty") {
                o->label = w[labelAt];
                o->labelX = num(labelAt + 1, 0);
                o->labelY = num(labelAt + 2, 0);
            }
        }
        if (width == 0) {
            if (w[1] == "floatatom" || w[1] == "symbolatom" || w[1] == "listbox")
                width = std::max(3.f, num(4, 5)) * 8 + 10, o->lines = { "0" };
            else {
                std::string line;
                for (size_t i = 4; i < w.size() && !(w[i] == "f" && i + 2 == w.size()); i++) {
                    if (line.size() + w[i].size() > 60) o->lines.push_back(line), line.clear();
                    line += (line.empty() ? "" : " ") + w[i];
                }
                o->lines.push_back(line);
                for (auto& l : o->lines) width = std::max(width, font.width(l, 15) + 14);
                height = o->lines.size() * 15 + 5;
                width = std::max(width, 24.f);
            }
        }
        o->signal = w.size() > 4 && w[4].back() == '~';
        o->bounds = { x - PdObject::margin, y - PdObject::margin, width + 2 * PdObject::margin, height + 2 * PdObject::margin };
        o->selected = objects.size() % 23 == 5;
        objects.push_back(std::move(o));
    }

    void finish()
    {
        connections.erase(std::remove_if(connections.begin(), connections.end(), [&](auto& c) { return std::max(c.from, c.to) >= (int)objects.size(); }), connections.end());
        for (auto& c : connections) {
            objects[c.from]->outlets = std::max(objects[c.from]->outlets, c.outlet + 1);
            objects[c.to]->inlets = std::max(objects[c.to]->inlets, c.inlet + 1);
        }
        for (auto& o : objects) {
            if (o->type == "obj" || o->type == "msg") o->inlets = std::max(1, o->inlets);
            width = std::max(width, o->bounds.x + o->bounds.w);
            height = std::max(height, o->bounds.y + o->bounds.h);
        }
    }
};

struct Scene {
    NVGcontext* nvg;
    Typeface const& font;
    Theme theme;
    PdPatch patch;
    int tiles = 1;        // repeat the patch in a grid, for stress testing
    float zoom = 1, scale = 2;
    bool chrome = false;  // draw toolbar, tabs and sidebar around the canvas
    bool locked = false, splitIoletArea = false;
    bool mixed = false;   // only drawMixed
    int dotsImage = 0, handleImage = 0;

    Scene(NVGcontext* n, Typeface const& f) : nvg(n), font(f) { }

    void createImages()
    {
        // Canvas::updateCanvasDots renders this with nanovg, the result is the same kind of texture
        int const size = 600;
        std::vector<uint32_t> pixels(size * size, theme.canvas.rgba32);
        for (int y = 0; y < size; y++)
            for (int x = 0; x < size; x++)
                if (hypotf(x % 50 - 5.f, y % 50 - 5.f) < 1.8f) pixels[y * size + x] = theme.dots.rgba32;
        dotsImage = nanovg::nvgCreateImageARGB(nvg, size, size, NVG_IMAGE_REPEATX | NVG_IMAGE_REPEATY, (unsigned char*)pixels.data());
        std::vector<uint8_t> handle(32 * 32, 0);
        for (int y = 3; y < 29; y++)
            for (int x = 3; x < 29; x++)
                handle[y * 32 + x] = x < 12 || y < 12 ? 255 : 0;
        handleImage = nanovg::nvgCreateImageAlpha(nvg, 32, 32, 0, handle.data());
    }

    void drawConnection(Cable& c)
    {
        auto &from = *patch.objects[c.from], &to = *patch.objects[c.to];
        auto const start = ioletBounds(from, c.outlet, from.outlets, false), end = ioletBounds(to, c.inlet, to.inlets, true);
        float const x1 = from.bounds.x + start.x + start.w * 0.5f, y1 = from.bounds.y + start.y + start.h * 0.5f;
        float const x2 = to.bounds.x + end.x + end.w * 0.5f, y2 = to.bounds.y + end.y + end.h * 0.5f;
        bool const selected = from.selected;
        ScopedState state(nvg);
        auto shadow = theme.canvas, dash = shadow;
        if (from.signal) dash = nanovg::nvgRGBA(shadow.r * 0.4f, shadow.g * 0.4f, shadow.b * 0.4f, 255);
        auto const colour = selected ? (from.signal ? theme.signal : theme.data) : theme.connection;
        nanovg::nvgStrokePaint(nvg, nanovg::nvgDoubleStroke(nvg, colour, shadow, dash, from.signal ? 2.5f : 0.f, false, false, 0));
        nanovg::nvgStrokeWidth(nvg, 4.5f);
        if (c.cached != -1 && nanovg::nvgStrokeCachedPath(nvg, c.cached)) return;

        float const width = fabsf(x1 - x2), height = fabsf(y1 - y2), lo = std::min(width, height), hi = std::max(width, height);
        float const shiftY = std::min(20.f, hi * 0.5f), shiftX = (y1 >= y2 ? std::min(20.f, lo * 0.5f) : 0.f) * (x1 < x2 ? -1 : 1);
        nanovg::nvgBeginPath(nvg);
        nanovg::nvgMoveTo(nvg, x1, y1);
        nanovg::nvgBezierTo(nvg, x1 - shiftX, y1 + shiftY, x2 + shiftX, y2 - shiftY, x2, y2);
        nanovg::nvgStroke(nvg);
        c.cached = nanovg::nvgSavePath(nvg, c.cached);
    }

    static Area ioletBounds(PdObject const& o, int index, int total, bool inlet)
    {
        constexpr float size = 13;
        float const y = (inlet ? PdObject::margin + 1 : o.bounds.h - PdObject::margin) - size * 0.5f;
        float const left = 10, width = o.bounds.w - 20;
        float const x = total <= 1 ? (o.bounds.w < 25 + size ? o.bounds.w * 0.5f - (size - 1) * 0.5f : left) : left + (width - size) / (total - 1) * index;
        return { x, y, size, size };
    }

    void roundRect(Area b, NVGcolor fill, NVGcolor outline, float radius = 6) { nanovg::nvgDrawRoundedRect(nvg, b.x, b.y, b.w, b.h, fill, outline, radius); }
    void fillRoundRect(Area b, NVGcolor fill, float radius)
    {
        nanovg::nvgFillColor(nvg, fill);
        nanovg::nvgFillRoundedRect(nvg, b.x, b.y, b.w, b.h, radius);
    }

    void flagRect(Area b, NVGcolor fill, NVGcolor outline, NVGcolor flag, ObjectFlagType type)
    {
        nanovg::nvgDrawObjectWithFlag(nvg, b.x, b.y, b.w, b.h, fill, outline, flag, 6, type, false);
    }

    // The render() functions of the GUI objects
    void drawGUI(PdObject& o)
    {
        Area const b { 0, 0, o.bounds.w - 12, o.bounds.h - 12 };
        auto const outline = o.selected ? theme.selected : theme.outline;
        auto const& t = o.type;
        if (t == "obj") {
            roundRect(b, theme.textBackground, outline);
            if (theme.ioletArea.rgba32 != theme.textBackground.rgba32) {
                nanovg::nvgFillColor(nvg, theme.ioletArea);
                nanovg::nvgBeginPath(nvg);
                nanovg::nvgRoundedRectVarying(nvg, 0, 0, b.w, 3.5f, 6, 6, 0, 0);
                if (splitIoletArea) {
                    nanovg::nvgFill(nvg);
                    nanovg::nvgBeginPath(nvg);
                }
                nanovg::nvgRoundedRectVarying(nvg, 0, b.h - 3.5f, b.w, 3.5f, 0, 0, 6, 6);
                nanovg::nvgFill(nvg);
                roundRect(b, nanovg::nvgRGBA(0, 0, 0, 0), outline);
            }
            font.drawIn(nvg, o.lines, b.reduced(6, 0), 15, theme.text);
        } else if (t == "msg") {
            flagRect(b.reduced(0.5f), theme.guiBackground, theme.guiBackground, theme.guiBackground, FlagMessage);
            flagRect(b, nanovg::nvgRGBA(0, 0, 0, 0), outline, theme.internal, FlagMessage);
            font.drawIn(nvg, o.lines, b.reduced(6, 0), 15, theme.text);
        } else if (t == "text") {
            font.drawIn(nvg, o.lines, b.reduced(6, 0), 15, theme.text);
        } else if (t == "floatatom" || t == "symbolatom" || t == "listbox") {
            flagRect(b.reduced(0.5f), theme.guiBackground, theme.guiBackground, theme.guiBackground, FlagTop);
            font.drawIn(nvg, o.lines, b.reduced(3, 0), 13, theme.text);
            flagRect(b, nanovg::nvgRGBA(0, 0, 0, 0), outline, theme.internal, FlagTop);
        } else if (t == "nbx") {
            roundRect(b, theme.guiBackground, outline);
            nanovg::nvgBeginPath(nvg);
            nanovg::nvgMoveTo(nvg, 4, b.h * 0.5f + 5);
            nanovg::nvgLineTo(nvg, 9, b.h * 0.5f);
            nanovg::nvgLineTo(nvg, 4, b.h * 0.5f - 5);
            nanovg::nvgClosePath(nvg);
            nanovg::nvgFillColor(nvg, theme.internal);
            nanovg::nvgFill(nvg);
            font.drawIn(nvg, { "127" }, b.reduced(12, 0), 12, theme.text);
        } else if (t == "tgl") {
            roundRect(b, theme.guiBackground, outline);
            float const reduction = std::min(1.f, b.w / 20);
            auto const c = b.reduced((b.w * 0.08f + 4.5f) * reduction);
            nanovg::nvgBeginPath(nvg);
            nanovg::nvgMoveTo(nvg, c.x, c.y);
            nanovg::nvgLineTo(nvg, c.x + c.w, c.y + c.h);
            nanovg::nvgMoveTo(nvg, c.x + c.w, c.y);
            nanovg::nvgLineTo(nvg, c.x, c.y + c.h);
            nanovg::nvgStrokeColor(nvg, theme.text);
            nanovg::nvgStrokeWidth(nvg, std::max(c.w * 0.15f, 2.f) * reduction);
            nanovg::nvgStroke(nvg);
        } else if (t == "bng") {
            roundRect(b, theme.guiBackground, outline);
            nanovg::nvgBeginPath(nvg);
            nanovg::nvgCircle(nvg, b.w * 0.5f, b.h * 0.5f, b.w * 0.36f);
            nanovg::nvgStrokeColor(nvg, theme.internal);
            nanovg::nvgStrokeWidth(nvg, std::max(b.w * 0.06f, 1.5f));
            nanovg::nvgStroke(nvg);
        } else if (t == "hsl" || t == "vsl") {
            roundRect(b, theme.guiBackground, outline);
            auto const i = b.reduced(1);
            fillRoundRect(t == "hsl" ? Area { i.x + (i.w - 4) * o.value, i.y, 4, i.h } : Area { i.x, i.y + (i.h - 4) * o.value, i.w, 4 }, theme.text, 3);
        } else if (t == "hradio" || t == "vradio") {
            bool const vertical = t == "vradio";
            int const items = std::max(1, (int)o.value);
            float const size = (vertical ? b.h : b.w) / items;
            roundRect(b, theme.guiBackground, outline);
            nanovg::nvgStrokeColor(nvg, theme.internal);
            nanovg::nvgStrokeWidth(nvg, 1);
            nanovg::nvgBeginPath(nvg);
            for (int i = 1; i < items; i++) {
                nanovg::nvgMoveTo(nvg, vertical ? 1 : i * size, vertical ? i * size : 1);
                nanovg::nvgLineTo(nvg, vertical ? size - 0.5f : i * size, vertical ? i * size : size - 0.5f);
            }
            nanovg::nvgStroke(nvg);
            float const at = (items / 3) * size;
            fillRoundRect(Area { vertical ? 0 : at, vertical ? at : 0, size, vertical ? b.w : b.h }.reduced(std::min(size * 0.25f, 5.f)), theme.text, 3);
        } else if (t == "cnv") {
            nanovg::nvgFillColor(nvg, theme.sidebarActive);
            nanovg::nvgFillRect(nvg, 0, 0, b.w, b.h);
        } else if (t == "vu") {
            roundRect(b.reduced(0.5f), theme.guiBackground, theme.guiBackground);
            nanovg::nvgFillColor(nvg, theme.data);
            nanovg::nvgBeginPath(nvg);
            nanovg::nvgRoundedRectVarying(nvg, 4, b.h * 0.4f, b.w - 8, b.h * 0.6f, 0, 0, 6, 6);
            nanovg::nvgFill(nvg);
            nanovg::nvgBeginPath(nvg);
            for (int i = 0; i < 30; i++) {
                nanovg::nvgMoveTo(nvg, 0, i * (int)(b.h / 30) + 3);
                nanovg::nvgLineTo(nvg, b.w, i * (int)(b.h / 30) + 3);
            }
            nanovg::nvgStrokeWidth(nvg, 1);
            nanovg::nvgStrokeColor(nvg, theme.guiBackground);
            nanovg::nvgStroke(nvg);
            nanovg::nvgFillColor(nvg, theme.signal);
            nanovg::nvgFillRect(nvg, 0, b.h * 0.3f, b.w, 5);
            roundRect(b, nanovg::nvgRGBA(0, 0, 0, 0), outline);
        } else if (t == "knob") {
            roundRect(b, theme.guiBackground, outline);
            auto const k = b.reduced(b.w * 0.14f);
            float const thickness = std::max(k.w * 0.09f, 1.5f), radius = k.w * 0.5f - thickness, cx = b.w * 0.5f, cy = b.h * 0.5f;
            float const start = NVG_PI * 0.75f, end = NVG_PI * 2.25f, angle = start + (end - start) * o.value;
            nanovg::nvgStrokeWidth(nvg, (radius - thickness) / radius * thickness);
            nanovg::nvgBeginPath(nvg);
            nanovg::nvgArc(nvg, cx, cy, radius, start, end, NVG_HOLE);
            nanovg::nvgStrokeColor(nvg, theme.internal);
            nanovg::nvgStroke(nvg);
            nanovg::nvgBeginPath(nvg);
            nanovg::nvgArc(nvg, cx, cy, radius, start, angle, NVG_HOLE);
            nanovg::nvgStrokeColor(nvg, theme.data);
            nanovg::nvgStroke(nvg);
            nanovg::nvgBeginPath(nvg);
            nanovg::nvgMoveTo(nvg, cx, cy);
            nanovg::nvgLineTo(nvg, cx + k.w * 0.4f * cosf(angle), cy + k.w * 0.4f * sinf(angle));
            nanovg::nvgStrokeWidth(nvg, thickness);
            nanovg::nvgLineCap(nvg, NVG_ROUND);
            nanovg::nvgStroke(nvg);
        }
    }

    // Object::performRender
    void drawObject(PdObject& o)
    {
        Area const b = Area { 0, 0, o.bounds.w, o.bounds.h }.reduced(PdObject::margin);
        if (o.selected && !locked) {
            constexpr float size = 11;
            auto const h = b.reduced(-2.5f);
            ScopedState state(nvg);
            for (int i = 0; i < 4; i++) {
                bool const right = i == 1 || i == 2, bottom = i >= 2;
                float const x = right ? h.x + h.w + 1 : h.x - 1, y = bottom ? h.y + h.h + 1 : h.y - 1;
                nanovg::nvgFillPaint(nvg, nanovg::nvgImageAlphaPattern(nvg, x, y, size, size, i * NVG_PI * 0.5f, handleImage, theme.selected));
                nanovg::nvgFillRect(nvg, right ? x - size : x, bottom ? y - size : y, size, size);
            }
        }
        nanovg::nvgTranslate(nvg, PdObject::margin, PdObject::margin);
        drawGUI(o);
        nanovg::nvgTranslate(nvg, -PdObject::margin, -PdObject::margin);

        // Object::renderIolets
        if (locked) nanovg::nvgIntersectScissor(nvg, b.x, b.y, b.w, b.h);
        float lastX = 0, lastY = 0;
        for (int i = 0; i < o.inlets + o.outlets; i++) {
            bool const inlet = i < o.inlets;
            auto const iolet = ioletBounds(o, inlet ? i : i - o.inlets, inlet ? o.inlets : o.outlets, inlet);
            nanovg::nvgTranslate(nvg, iolet.x - lastX, iolet.y - lastY);
            roundRect(Area { 0, 0, iolet.w, iolet.h }.reduced(2), o.signal ? theme.signal : theme.data, theme.outline, 4.5f);
            lastX = iolet.x, lastY = iolet.y;
        }
    }

    // Canvas::performRender, `area` is the invalidated area in window coordinates
    void drawCanvas(Area view, Area area)
    {
        ScopedState canvasState(nvg);
        nanovg::nvgIntersectScissor(nvg, view.x, view.y, view.w, view.h);
        nanovg::nvgTranslate(nvg, view.x, view.y);
        nanovg::nvgScale(nvg, zoom, zoom);
        area = { (area.x - view.x) / zoom, (area.y - view.y) / zoom, area.w / zoom, area.h / zoom };
        if (locked) {
            nanovg::nvgFillColor(nvg, theme.canvas);
            nanovg::nvgFillRect(nvg, area.x, area.y, area.w, area.h);
        } else {
            ScopedState state(nvg);
            nanovg::nvgFillPaint(nvg, nanovg::nvgImagePattern(nvg, 0, 0, 300, 300, 0, dotsImage, 1));
            nanovg::nvgFillRect(nvg, -64000, -64000, 128000, 128000);
        }
        for (int tile = 0; tile < tiles * tiles; tile++) {
            ScopedState state(nvg);
            float const dx = tile % tiles * patch.width, dy = tile / tiles * patch.height;
            nanovg::nvgTranslate(nvg, dx, dy);
            Area const local { area.x - dx, area.y - dy, area.w, area.h };
            for (auto& o : patch.objects) {
                if (o->bounds.intersects(local)) {
                    ScopedState objectState(nvg);
                    nanovg::nvgTranslate(nvg, o->bounds.x, o->bounds.y);
                    if (o->dirty) {
                        o->commands.clear();
                        nanovg::ScopedCommandRecorder recorder(nvg, o->commands);
                        drawObject(*o);
                        o->dirty = false;
                    }
                    nanovg::replay(nvg, o->commands);
                }
                // Object::renderLabel, which draws regardless of the invalidated area
                if (!o->label.empty())
                    font.drawIn(nvg, { o->label }, { o->bounds.x + 6 + o->labelX, o->bounds.y + 6 + o->labelY - 8, font.width(o->label, 11) + 4, 16 }, 11, theme.text);
            }
            for (auto& c : patch.connections) {
                auto &a = patch.objects[c.from]->bounds, &b = patch.objects[c.to]->bounds;
                float const x = std::min(a.x, b.x) - 24, y = std::min(a.y, b.y) - 24;
                if (Area { x, y, std::max(a.x + a.w, b.x + b.w) + 24 - x, std::max(a.y + a.h, b.y + b.h) + 24 - y }.intersects(local))
                    drawConnection(c);
            }
        }
    }

    // A JUCE component painting through NVGGraphicsContext: clipped to its bounds, skipped if not invalidated
    template <typename F>
    void component(Area b, Area area, F&& paint)
    {
        if (!b.intersects(area)) return;
        ScopedState state(nvg);
        nanovg::nvgIntersectScissor(nvg, b.x, b.y, b.w, b.h);
        nanovg::nvgTranslate(nvg, b.x, b.y);
        paint();
    }

    void fillRect(Area b, NVGcolor c)
    {
        nanovg::nvgFillColor(nvg, c);
        nanovg::nvgBeginPath(nvg);
        nanovg::nvgRect(nvg, b.x, b.y, b.w, b.h);
        nanovg::nvgFill(nvg);
    }

    void drawChrome(float w, float h, Area area)
    {
        component({ 0, 0, w, 40 }, area, [&] {
            fillRect({ 0, 0, w, 40 }, theme.sidebar);
            for (int i = 0; i < 12; i++)
                font.drawIn(nvg, { std::string(1, "ABCDEFGHIJKL"[i]) }, { 80.f + i * 40, 0, 40, 40 }, 17, theme.text, true);
            fillRect({ 0, 39, w, 1 }, theme.toolbarOutline);
        });
        component({ 0, 40, w - 300, 30 }, area, [&] {
            fillRect({ 0, 0, w - 300, 30 }, theme.sidebar);
            for (int i = 0; i < 4; i++) {
                Area const tab { i * 160.f, 0, 160, 30 };
                if (i == 1) fillRoundRect(tab.reduced(4), theme.sidebarActive, 6);
                font.drawIn(nvg, { "patch-" + std::to_string(i) + ".pd" }, tab.reduced(8, 2), 14, theme.text, true);
            }
        });
        component({ w - 300, 40, 300, h - 40 }, area, [&] {
            fillRect({ 0, 0, 300, h - 40 }, theme.sidebar);
            for (int i = 0; i * 26 + 30 < h - 40; i++) {
                Area const row { 4, i * 26 + 30.f, 288, 24 };
                component(row, { area.x - (w - 300), area.y - 40, area.w, area.h }, [&] {
                    fillRoundRect({ 0, 0, row.w, row.h }, i % 2 ? theme.sidebar : theme.sidebarActive, 5);
                    font.drawIn(nvg, { "!" }, { 4, 0, 20, 24 }, 13, theme.signal, true);
                    font.drawIn(nvg, { "print: " + std::to_string(i * 7919 % 1000) + " list 1 2 3 symbol foo" }, { 26, 0, 250, 24 }, 14, theme.text);
                });
            }
            fillRoundRect({ 292, 60, 5, 180 }, theme.scrollbar, 2.5f);
        });
    }

    // NVGSurface::recordFrame
    void record(float w, float h, Area damage)
    {
        bool const full = damage.w >= w && damage.h >= h;
        nanovg::bindMainFramebuffer(nvg);
        nanovg::viewport(nvg, 0, 0, w * scale, h * scale);
        if (full) nanovg::clear(nvg);
        nanovg::nvgBeginFrame(nvg, w, h, scale);
        nanovg::nvgScissor(nvg, damage.x, damage.y, damage.w, damage.h);
        Area const view = chrome ? Area { 0, 70, w - 300, h - 70 } : Area { 0, 0, w, h };
        if (chrome) drawChrome(w, h, damage);
        if (mixed) drawMixed(nvg, w, h, dotsImage, handleImage);
        else if (view.intersects(damage)) drawCanvas(view, damage);
        nanovg::nvgGlobalScissor(nvg, damage.x * scale, damage.y * scale, damage.w * scale, damage.h * scale);
        nanovg::nvgEndFrame(nvg);
    }
};
