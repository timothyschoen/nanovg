// Every kind of draw, overlapping and in random order, to check that combining them changes nothing
#pragma once
#include <random>
#include "nanovg_async.h"

inline void drawMixed(NVGcontext* nvg, float w, float h, int argbImage, int alphaImage)
{
    std::mt19937 random(1);
    auto f = [&](float lo, float hi) { return lo + (hi - lo) * (random() % 10000) / 10000.f; };
    auto colour = [&] { return nanovg::nvgRGBA(random() % 256, random() % 256, random() % 256, random() % 4 ? 255 : 100); };
    auto shape = [&](float x, float y, float s, int kind) {
        nanovg::nvgBeginPath(nvg);
        switch (kind) {
        case 0: nanovg::nvgRoundedRect(nvg, x, y, s, s * 0.6f, s * 0.1f); break;
        case 1: nanovg::nvgCircle(nvg, x + s / 2, y + s / 2, s / 2); break;
        case 2: // concave
            nanovg::nvgMoveTo(nvg, x, y);
            nanovg::nvgLineTo(nvg, x + s, y + s * 0.2f);
            nanovg::nvgLineTo(nvg, x + s * 0.4f, y + s * 0.4f);
            nanovg::nvgLineTo(nvg, x + s * 0.2f, y + s);
            nanovg::nvgClosePath(nvg);
            break;
        case 3: // with a hole
            nanovg::nvgRect(nvg, x, y, s, s);
            nanovg::nvgCircle(nvg, x + s / 2, y + s / 2, s / 4);
            nanovg::nvgPathWinding(nvg, NVG_HOLE);
            break;
        }
    };

    nanovg::nvgFillColor(nvg, nanovg::nvgRGB(40, 40, 40));
    nanovg::nvgFillRect(nvg, 0, 0, w, h);
    shape(0, 0, 60, 2);
    nanovg::nvgStrokeWidth(nvg, 3);
    nanovg::nvgSavePath(nvg, 1);

    for (int i = 0; i < 1500; i++) {
        float const x = f(-20, w), y = f(-20, h), s = f(5, i % 50 ? 60 : 400);
        nanovg::nvgSave(nvg);
        if (random() % 3 == 0) {
            nanovg::nvgTranslate(nvg, x, y);
            nanovg::nvgRotate(nvg, f(-1, 1));
            nanovg::nvgScale(nvg, f(0.5f, 2), f(0.5f, 2));
            nanovg::nvgTranslate(nvg, -x, -y);
        }
        if (random() % 3 == 0) nanovg::nvgIntersectRoundedScissor(nvg, x, y, s, s * 0.7f, f(0, 10));
        if (random() % 10 == 0) nanovg::nvgGlobalCompositeOperation(nvg, NVG_LIGHTER);
        if (random() % 5 == 0) nanovg::nvgGlobalAlpha(nvg, 0.5f);
        NVGcolor const a = colour(), b = colour(), c = colour();
        nanovg::nvgFillColor(nvg, a);
        nanovg::nvgStrokeColor(nvg, b);
        nanovg::nvgStrokeWidth(nvg, f(0.5f, 6));
        switch (random() % 16) {
        case 0: nanovg::nvgFillRect(nvg, x, y, s, s); break;
        case 1: nanovg::nvgStrokeRect(nvg, x, y, s, s); break;
        case 2: nanovg::nvgDrawRoundedRect(nvg, x, y, s, s, a, b, 5); break;
        case 3: nanovg::nvgDrawObjectWithFlag(nvg, x, y, s + 20, s + 10, a, b, c, 4, (ObjectFlagType)(random() % 4), random() % 2); break;
        case 4: nanovg::nvgSmoothGlow(nvg, x, y, s + 20, s + 20, a, b, 5, 4); break;
        case 5: nanovg::nvgStrokeRoundedRect(nvg, x, y, s, s, 6); break;
        case 6: nanovg::nvgFillPaint(nvg, nanovg::nvgLinearGradient(nvg, x, y, x + s, y + s, a, b)); shape(x, y, s, random() % 4); nanovg::nvgFill(nvg); break;
        case 7: nanovg::nvgFillPaint(nvg, nanovg::nvgImagePattern(nvg, x, y, 300, 300, 0.2f, argbImage, 0.8f)); shape(x, y, s, random() % 4); nanovg::nvgFill(nvg); break;
        case 8: nanovg::nvgFillPaint(nvg, nanovg::nvgImageAlphaPattern(nvg, x, y, s, s, 0, alphaImage, a)); nanovg::nvgFillRect(nvg, x, y, s, s); break;
        case 9: shape(x, y, s, 2); nanovg::nvgLineStyle(nvg, NVG_LINE_DASHED); nanovg::nvgDashLength(nvg, 8); nanovg::nvgStroke(nvg); break;
        case 10: shape(x, y, s, 1); nanovg::nvgLineStyle(nvg, NVG_LINE_DOTTED); nanovg::nvgStroke(nvg); break;
        case 11:
            nanovg::nvgBeginPath(nvg);
            nanovg::nvgMoveTo(nvg, x, y);
            nanovg::nvgBezierTo(nvg, x, y + s, x + s, y, x + s, y + s);
            nanovg::nvgLineStyle(nvg, NVG_DOUBLE_STROKE);
            nanovg::nvgStrokeWidth(nvg, 4);
            nanovg::nvgStrokePaint(nvg, nanovg::nvgDoubleStroke(nvg, a, b, c, random() % 2 * 2.5f, random() % 2, random() % 2, 0.3f));
            nanovg::nvgStroke(nvg);
            break;
        case 12: nanovg::nvgTranslate(nvg, x, y); nanovg::nvgFillCachedPath(nvg, 1); break;
        case 13: nanovg::nvgTranslate(nvg, x, y); nanovg::nvgStrokeCachedPath(nvg, 1); break;
        case 14: shape(x, y, s, random() % 4); nanovg::nvgStroke(nvg); break;
        case 15: shape(x, y, s, random() % 4); nanovg::nvgFill(nvg); break;
        }
        nanovg::nvgRestore(nvg);
    }
}
