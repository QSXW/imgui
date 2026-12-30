#pragma once

#include "imgui.h"

#ifndef IMGUI_DISABLE
// Borrowed by the current drawing thread. Return false without emitting any
// vertices to let ImDrawList draw the original primitive. Zero stroke fills it.
struct ImDrawAdapter
{
    virtual ~ImDrawAdapter() = default;
    virtual bool Measure(ImFont* font, float size, const char* begin, const char* end, float& width) = 0;
    virtual bool Text(ImDrawList* draw, ImFont* font, float size, ImVec2 pos, ImU32 col, const char* begin, const char* end, ImVec4 clip) = 0;
    virtual bool Box(ImDrawList* draw, ImVec2 p_min, ImVec2 p_max, float radius, ImU32 col, float stroke) = 0;
    virtual bool Ellipse(ImDrawList* draw, ImVec2 center, ImVec2 radii, ImU32 col, float stroke) = 0;
};

IMGUI_API ImDrawAdapter* ImGetDrawAdapter();
IMGUI_API void ImSetDrawAdapter(ImDrawAdapter* adapter);

// Keep character-level editing and truncation paired with their own glyph metrics.
struct ImScopedDisableDrawAdapter
{
    ImDrawAdapter* saved;
    ImScopedDisableDrawAdapter() : saved(ImGetDrawAdapter()) { ImSetDrawAdapter(NULL); }
    ~ImScopedDisableDrawAdapter() { ImSetDrawAdapter(saved); }
};

// ImDrawVert::a is zero for ordinary images and positive for SDF primitives.
constexpr float ImDrawPremultipliedImage = -1.0f;
#endif
