#include "imgui_msdfgen.h"
#include "imgui_internal.h"

#ifdef _WIN32
#include <windows.h>
#else
#include <dlfcn.h>
#endif
#include <cstring>

#include <cmsdfgen.h>
#include <ft2build.h>
#include FT_FREETYPE_H
#include FT_OUTLINE_H

#include <memory>
#include <unordered_map>

MsdfgenHandle* (*CreateMsdfgenHandle)(void);
void (*DestroyMsdfgenHandle)(MsdfgenHandle**);
MsdfgenFont* (*MsdfgenHandleCreateMsdfgenFont)(MsdfgenHandle*, const uint8_t*, uint32_t, MSDFType);
void (*MsdfgenHandleDestroyMsdfgenFont)(MsdfgenHandle*, MsdfgenFont**);
int (*MsdfgenFontGetGlyphIndex)(MsdfgenFont*, int);
bool (*MsdfgenFontRasterizeGlyph)(MsdfgenFont*, float, int, GlyphInfo*, uint8_t**, int*, int*, int*);
const uint8_t* (*MsdfgenFontGetGlyphScratchBuffer)(void);
bool (*MsdfgenFontGetGlyphAdvanceX)(MsdfgenFont*, int, float*);
MsdfgenFontMetrics (*MsdfgenFontGetFontMetrics)(MsdfgenFont*);
int (*MsdfgenConvertFont)(const char*, const char*, MSDFType, MsdfgenGlyphRagen*);

#if defined(_WIN32)
static HMODULE g_CMsdfgenModule;
static char    g_CMsdfgenDllPath[1024] = "CMsdfgen.dll";
#else
static void*   g_CMsdfgenModule;
static char    g_CMsdfgenDllPath[1024] = "libCMsdfgen.so";
#endif

static int g_CMsdfgenAtlasRef;

#ifdef _WIN32
#define CMsdfgen_Dlsym(mod, name) GetProcAddress((HMODULE)(mod), (name))
#else
#define CMsdfgen_Dlsym(mod, name) dlsym((mod), (name))
#endif

#define LOADF(name) \
    do { \
        name = reinterpret_cast<decltype(name)>(CMsdfgen_Dlsym(mod, #name)); \
        if (!name) \
        { \
            CMsdfgen_ClearProcAddresses(); \
            return false; \
        } \
    } while (0)

static void CMsdfgen_ClearProcAddresses()
{
    CreateMsdfgenHandle = nullptr;
    DestroyMsdfgenHandle = nullptr;
    MsdfgenHandleCreateMsdfgenFont = nullptr;
    MsdfgenHandleDestroyMsdfgenFont = nullptr;
    MsdfgenFontGetGlyphIndex = nullptr;
    MsdfgenFontRasterizeGlyph = nullptr;
    MsdfgenFontGetGlyphScratchBuffer = nullptr;
    MsdfgenFontGetGlyphAdvanceX = nullptr;
    MsdfgenFontGetFontMetrics = nullptr;
    MsdfgenConvertFont = nullptr;
}

static bool CMsdfgen_ResolveAll(void* mod)
{
    LOADF(CreateMsdfgenHandle);
    LOADF(DestroyMsdfgenHandle);
    LOADF(MsdfgenHandleCreateMsdfgenFont);
    LOADF(MsdfgenHandleDestroyMsdfgenFont);
    LOADF(MsdfgenFontGetGlyphIndex);
    LOADF(MsdfgenFontRasterizeGlyph);
    LOADF(MsdfgenFontGetGlyphScratchBuffer);
    LOADF(MsdfgenFontGetGlyphAdvanceX);
    LOADF(MsdfgenFontGetFontMetrics);
    LOADF(MsdfgenConvertFont);
    return true;
}
#undef LOADF

static bool CMsdfgen_EnsureModule()
{
    if (g_CMsdfgenModule)
        return true;

#ifdef _WIN32
    ImVector<wchar_t> wbuf;
    int n = MultiByteToWideChar(CP_UTF8, 0, g_CMsdfgenDllPath, -1, nullptr, 0);
    if (n <= 0)
        return false;
    wbuf.resize(n);
    MultiByteToWideChar(CP_UTF8, 0, g_CMsdfgenDllPath, -1, wbuf.Data, n);
    g_CMsdfgenModule = LoadLibraryW(wbuf.Data);
#else
    g_CMsdfgenModule = dlopen(g_CMsdfgenDllPath, RTLD_NOW);
#endif
    if (!g_CMsdfgenModule)
        return false;
    if (!CMsdfgen_ResolveAll(g_CMsdfgenModule))
    {
#ifdef _WIN32
        FreeLibrary((HMODULE)g_CMsdfgenModule);
#else
        dlclose(g_CMsdfgenModule);
#endif
        g_CMsdfgenModule = nullptr;
        return false;
    }
    return true;
}

static void CMsdfgen_FreeModule()
{
    if (!g_CMsdfgenModule)
        return;
#ifdef _WIN32
    FreeLibrary((HMODULE)g_CMsdfgenModule);
#else
    dlclose(g_CMsdfgenModule);
#endif
    g_CMsdfgenModule = nullptr;
    CMsdfgen_ClearProcAddresses();
}

namespace ImGuiMsdfgen
{
// ---------------------------------------------------------------------------
// Loader internals: live CMsdfgen DLL vs pre-baked .dat + atlas pixels.
// EmToLayoutPx converts msdf "em" plane coords to ImGui layout pixels (blend of baked->Size and SizePixels/lineHeight).
// ---------------------------------------------------------------------------

struct ImGui_ImplMsdfgen_Data
{
    MsdfgenHandle* Handle;
    ImGui_ImplMsdfgen_Data() { memset((void*)this, 0, sizeof(*this)); }
};

struct ImGui_ImplMsdfgen_FontSrcData
{
    MsdfgenFont* Font;
    FT_Library HintLibrary;
    FT_Face HintFace;
    bool HintInitAttempted;
    const MsdfgenAtlasData* Atlas;
    float AtlasUnitsToEm;
    MsdfgenFontMetrics Metrics;
    std::unique_ptr<std::unordered_map<uint32_t, const MsdfgenGlyphData*>> GlyphMap;
    const uint8_t* PixelsRGBA;
    int Width;
    int Height;
    bool YOriginBottom;

    ImGui_ImplMsdfgen_FontSrcData() { memset((void*)this, 0, sizeof(*this)); }
};

struct ImGui_ImplMsdfgen_FontSrcBakedData
{
    MsdfgenFontMetrics Metrics{};
    bool YOriginBottom = false;
    float EmToLayoutPx = 1.0f;
};

static const float kCMsdfgenUnitRange = 0.225f;
static const float kCMsdfgenLivePixelRange = 2.0f;

static float ImGui_ImplMsdfgen_ComputePixelRange(float raster_em, float pixel_range)
{
    return pixel_range + kCMsdfgenUnitRange * raster_em;
}

static float ImGui_ImplMsdfgen_ComputeEmToLayoutPx(const ImFontConfig* src, float bake_size, const MsdfgenFontMetrics& metrics)
{
    // Blend (SizePixels/lineHeight) toward baked->Size. CJK line metrics differ; blend can drift EmToLayoutPx.
    // MSDF geometry is rasterized at ImMax(IMGUI_SDF_DETAIL, baked->Size) while imgui_freetype uses FT pixel metrics
    // Ascent/glyph quads/advances match hinted bitmap sizing (~0.8x empirically; tune if your DLL/atlas differs).
    static const float kLineHeightBlend = 0.25f;
    static const float kEmToLayoutVsFreetypeBitmap = 0.85f;
    const double lh = metrics.lineHeight;
    if (lh <= 0.0)
        return bake_size * kEmToLayoutVsFreetypeBitmap;
    const float lh_px = src->SizePixels / (float)lh;
    const float em = bake_size + (lh_px - bake_size) * kLineHeightBlend;
    return em * kEmToLayoutVsFreetypeBitmap;
}

static float PlaneUnitsToEm(double width, double height, int w, int h, float raster_em)
{
    if (raster_em <= 0.0f || w <= 0 || h <= 0)
        return 1.0f;
    const double em_error = ImAbs(width * raster_em - (w - 1)) + ImAbs(height * raster_em - (h - 1));
    const double px_error = ImAbs(width - (w - 1)) + ImAbs(height - (h - 1));
    return em_error <= px_error ? 1.0f : 1.0f / raster_em;
}

static void ScaleGlyphInfo(GlyphInfo* info, float scale)
{
    info->pl *= scale;
    info->pr *= scale;
    info->pb *= scale;
    info->pt *= scale;
    info->AdvanceX *= scale;
}

static bool ImGui_ImplMsdfgen_LoaderInit(ImFontAtlas* atlas)
{
    IM_ASSERT(atlas->FontLoaderData == nullptr);
    if (!CMsdfgen_EnsureModule())
        return false;
    ImGui_ImplMsdfgen_Data* bd = IM_NEW(ImGui_ImplMsdfgen_Data)();
    bd->Handle = CreateMsdfgenHandle();
    if (!bd->Handle)
    {
        IM_DELETE(bd);
        return false;
    }
    g_CMsdfgenAtlasRef++;
    atlas->FontLoaderData = (void*)bd;
    return true;
}

static void ImGui_ImplMsdfgen_LoaderShutdown(ImFontAtlas* atlas)
{
    ImGui_ImplMsdfgen_Data* bd = (ImGui_ImplMsdfgen_Data*)atlas->FontLoaderData;
    // LoaderInit() may fail when the dynamic CMsdfgen runtime is absent or a
    // transitive DLL cannot be resolved.  ImFontAtlas still destroys its
    // builder in that case, so shutdown must tolerate the unsuccessful init.
    if (bd == nullptr)
        return;
    if (bd->Handle)
        DestroyMsdfgenHandle(&bd->Handle);
    IM_DELETE(bd);
    atlas->FontLoaderData = nullptr;
    g_CMsdfgenAtlasRef--;
    if (g_CMsdfgenAtlasRef <= 0)
    {
        g_CMsdfgenAtlasRef = 0;
        CMsdfgen_FreeModule();
    }
}

static bool ImGui_ImplMsdfgen_FontSrcInit(ImFontAtlas* atlas, ImFontConfig* src)
{
    ImGui_ImplMsdfgen_Data* bd = (ImGui_ImplMsdfgen_Data*)atlas->FontLoaderData;
    // ImFontAtlasBuildInit() cannot propagate LoaderInit() failures. Return a
    // normal AddFont failure here rather than asserting after a failed DLL
    // load; the caller can then report the unreadable font and skip merges.
    if (bd == nullptr || bd->Handle == nullptr)
        return false;

    ImGui_ImplMsdfgen_FontSrcData* bd_font = IM_NEW(ImGui_ImplMsdfgen_FontSrcData);
    IM_ASSERT(src->FontLoaderData == nullptr);
    src->FontLoaderData = bd_font;

    const float ref_size = src->DstFont->Sources[0]->SizePixels;
    if (src->MergeMode && src->SizePixels == 0.0f)
        src->SizePixels = ref_size;

    if (src->FontPixels)
    {
        bd_font->PixelsRGBA = (const uint8_t*)src->FontPixels;
        bd_font->Width = src->width;
        bd_font->Height = src->heigth;

        const uint8_t* p = (const uint8_t*)src->FontData;
        if (p == nullptr || (size_t)src->FontDataSize < sizeof(MsdfgenAtlasData) + sizeof(MsdfgenFontMetrics))
            return false;

        bd_font->Atlas = (const MsdfgenAtlasData*)p;
        p += sizeof(MsdfgenAtlasData);
        bd_font->YOriginBottom = (strcmp(bd_font->Atlas->yOrigin, "bottom") == 0);

        bd_font->Metrics = *(const MsdfgenFontMetrics*)p;
        p += sizeof(MsdfgenFontMetrics);

        const size_t remaining = (size_t)src->FontDataSize - (size_t)(p - (const uint8_t*)src->FontData);
        const size_t num_glyphs = remaining / sizeof(MsdfgenGlyphData);
        const MsdfgenGlyphData* glyph_data = (const MsdfgenGlyphData*)p;

        bd_font->GlyphMap.reset(new std::unordered_map<uint32_t, const MsdfgenGlyphData*>{});
        bd_font->GlyphMap->reserve(num_glyphs);
        bd_font->AtlasUnitsToEm = 1.0f;
        for (size_t i = 0; i < num_glyphs; i++)
        {
            const MsdfgenGlyphData& g = glyph_data[i];
            if (g.width > 1 && g.height > 1 && g.planeBoundsRight > g.planeBoundsLeft && g.planeBoundsTop > g.planeBoundsBottom)
            {
                bd_font->AtlasUnitsToEm = PlaneUnitsToEm(g.planeBoundsRight - g.planeBoundsLeft, g.planeBoundsTop - g.planeBoundsBottom,
                    (int)g.width, (int)g.height, bd_font->Atlas->size);
                break;
            }
        }
        for (size_t i = 0; i < num_glyphs; i++)
            bd_font->GlyphMap->insert({ glyph_data[i].codepoint, glyph_data + i });

        return true;
    }

    bd_font->Font = MsdfgenHandleCreateMsdfgenFont(bd->Handle, (const uint8_t *) src->FontData, (uint32_t) src->FontDataSize, MSDFType::MTSDF);
    if (!bd_font->Font)
        return false;

    bd_font->Metrics = MsdfgenFontGetFontMetrics(bd_font->Font);

    return true;
}

static void ImGui_ImplMsdfgen_FontSrcDestroy(ImFontAtlas* atlas, ImFontConfig* src)
{
    ImGui_ImplMsdfgen_Data* bd = (ImGui_ImplMsdfgen_Data*)atlas->FontLoaderData;
    ImGui_ImplMsdfgen_FontSrcData* bd_font = (ImGui_ImplMsdfgen_FontSrcData*)src->FontLoaderData;
    if (bd_font)
    {
        if (bd_font->HintFace)
            FT_Done_Face(bd_font->HintFace);
        if (bd_font->HintLibrary)
            FT_Done_FreeType(bd_font->HintLibrary);
        if (bd_font->Font)
            MsdfgenHandleDestroyMsdfgenFont(bd->Handle, &bd_font->Font);
        IM_DELETE(bd_font);
    }
    src->FontLoaderData = nullptr;
}

static bool ImGui_ImplMsdfgen_FontSrcContainsGlyph(ImFontAtlas* atlas, ImFontConfig* src, ImWchar codepoint)
{
    IM_UNUSED(atlas);
    ImGui_ImplMsdfgen_FontSrcData* bd_font = (ImGui_ImplMsdfgen_FontSrcData*)src->FontLoaderData;
    IM_ASSERT(bd_font != nullptr);

    if (bd_font->GlyphMap)
        return bd_font->GlyphMap->find((uint32_t)codepoint) != bd_font->GlyphMap->end();

    if (!bd_font->Font)
        return false;

    if (MsdfgenFontGetGlyphIndex(bd_font->Font, (int)codepoint) != 0)
        return true;
    // Space may use glyph index 0; confirm via advance.
    if (codepoint == (ImWchar)' ')
    {
        float adv = 0.0f;
        return MsdfgenFontGetGlyphAdvanceX(bd_font->Font, (int)codepoint, &adv);
    }
    return false;
}

static bool IsHintedSize(float size)
{
    return size >= 12.0f && size <= 21.0f && size == IM_ROUND(size);
}

static bool ImGui_ImplMsdfgen_FontBakedInit(ImFontAtlas* atlas, ImFontConfig* src, ImFontBaked* baked, void* loader_data_for_baked_src)
{
    IM_UNUSED(atlas);
    ImGui_ImplMsdfgen_FontSrcData* bd_font = (ImGui_ImplMsdfgen_FontSrcData*)src->FontLoaderData;
    ImGui_ImplMsdfgen_FontSrcBakedData* bd_baked = (ImGui_ImplMsdfgen_FontSrcBakedData*)loader_data_for_baked_src;
    IM_ASSERT(bd_font && bd_baked);

    IM_PLACEMENT_NEW(bd_baked) ImGui_ImplMsdfgen_FontSrcBakedData();

    bd_baked->Metrics = bd_font->Metrics;
    const bool hinted = IsHintedSize(baked->Size) && (src->FontLoaderFlags & ImGuiMsdfgenFlags_HintSmallText);
    const float base_size = hinted ? ImGui::GetRoundedFontSize((float)IMGUI_SDF_DETAIL) : baked->Size;
    bd_baked->EmToLayoutPx = ImGui_ImplMsdfgen_ComputeEmToLayoutPx(src, base_size, bd_baked->Metrics) * (baked->Size / base_size);
    if (src->MergeMode == false)
    {
        baked->Ascent = (float)(bd_baked->Metrics.ascenderY * bd_baked->EmToLayoutPx);
        baked->Descent = (float)(bd_baked->Metrics.descenderY * bd_baked->EmToLayoutPx);
    }
    bd_baked->YOriginBottom = bd_font->YOriginBottom;

    return true;
}

static void ImGui_ImplMsdfgen_FontBakedDestroy(ImFontAtlas* atlas, ImFontConfig* src, ImFontBaked* baked, void* loader_data_for_baked_src)
{
    IM_UNUSED(atlas);
    IM_UNUSED(src);
    IM_UNUSED(baked);
    ImGui_ImplMsdfgen_FontSrcBakedData* bd_baked = (ImGui_ImplMsdfgen_FontSrcBakedData*)loader_data_for_baked_src;
    if (!bd_baked)
        return;
    bd_baked->~ImGui_ImplMsdfgen_FontSrcBakedData();
}

static const int kPhaseCount = 4;
static const int kPhaseStride = 128;

const ImFontGlyph* FindHintedGlyph(ImFontBaked* hinted, ImWchar codepoint, float pen_x, float* origin_x)
{
    if (!hinted || codepoint < 33 || codepoint > 126)
        return nullptr;
    const float position = ImFloor(pen_x * kPhaseCount + 0.5f);
    const float origin = ImFloor(position / kPhaseCount);
    const int phase = (int)(position - origin * kPhaseCount);
    const ImFontGlyph* mask = hinted->FindGlyphNoFallback((ImWchar)(codepoint + phase * kPhaseStride));
    if (mask)
        *origin_x = origin;
    return mask;
}

static bool LoadHintedGlyph(ImFontAtlas* atlas, ImFontConfig* src, ImFontBaked* baked, FT_Face face, float em, ImWchar key, ImFontGlyph* glyph)
{
    const int phase = key / kPhaseStride;
    const int c = key % kPhaseStride;
    if (!face || phase >= kPhaseCount || c < 32 || c > 126 || (phase != 0 && c == ' '))
        return false;
    const FT_UInt index = FT_Get_Char_Index(face, c);
    if (!index || FT_Set_Char_Size(face, 0, (FT_F26Dot6)IM_ROUND(em * 64.0f), 72, 72) ||
        FT_Load_Glyph(face, index, FT_LOAD_NO_BITMAP | FT_LOAD_FORCE_AUTOHINT | FT_LOAD_TARGET_LIGHT))
        return false;
    const FT_GlyphSlot slot = face->glyph;
    if (slot->format != FT_GLYPH_FORMAT_OUTLINE)
        return false;
    FT_Outline_Translate(&slot->outline, phase * (64 / kPhaseCount), 0);
    if (FT_Render_Glyph(slot, FT_RENDER_MODE_NORMAL))
        return false;
    const FT_Bitmap& bitmap = slot->bitmap;
    glyph->Codepoint = key;
    glyph->AdvanceX = slot->linearHoriAdvance / 65536.0f;
    if (!bitmap.width || !bitmap.rows)
        return c == ' ';
    if (bitmap.pixel_mode != FT_PIXEL_MODE_GRAY || bitmap.pitch < (int)bitmap.width)
        return false;
    glyph->PackId = ImFontAtlasPackAddRect(atlas, (int)bitmap.width, (int)bitmap.rows);
    if (glyph->PackId == ImFontAtlasRectId_Invalid)
        return false;
    ImTextureRect* r = ImFontAtlasPackGetRect(atlas, glyph->PackId);
    const float scale = baked->Size / src->SizePixels;
    glyph->X0 = IM_ROUND(src->GlyphOffset.x * scale) + slot->bitmap_left;
    glyph->Y0 = IM_ROUND(baked->Ascent + src->GlyphOffset.y * scale) - slot->bitmap_top;
    glyph->X1 = glyph->X0 + bitmap.width;
    glyph->Y1 = glyph->Y0 + bitmap.rows;
    glyph->Visible = true;
    ImFontAtlasBakedSetFontGlyphBitmap(atlas, baked, src, glyph, r, bitmap.buffer, ImTextureFormat_Alpha8, bitmap.pitch);
    return true;
}

static bool ImGui_ImplMsdfgen_FontBakedLoadGlyph(ImFontAtlas* atlas, ImFontConfig* src, ImFontBaked* baked, void* loader_data_for_baked_src, ImWchar codepoint, ImFontGlyph* out_glyph, float* out_advance_x)
{
    ImGui_ImplMsdfgen_FontSrcData* bd_font = (ImGui_ImplMsdfgen_FontSrcData*)src->FontLoaderData;
    ImGui_ImplMsdfgen_FontSrcBakedData* bd_baked = (ImGui_ImplMsdfgen_FontSrcBakedData*)loader_data_for_baked_src;
    IM_ASSERT(bd_font && bd_baked);

    // Advance-only (CalcTextSize / layout): DLL returns em-based advance; scale to layout pixels.
    if (out_advance_x != nullptr)
    {
        IM_ASSERT(out_glyph == nullptr);
        if (bd_font->GlyphMap)
        {
            auto it = bd_font->GlyphMap->find((uint32_t)codepoint);
            if (it == bd_font->GlyphMap->end())
                return false;
            *out_advance_x = it->second->advance * (bd_baked->EmToLayoutPx * bd_font->AtlasUnitsToEm);
            return true;
        }
        if (!bd_font->Font)
            return false;
        if (!MsdfgenFontGetGlyphAdvanceX(bd_font->Font, (int)codepoint, out_advance_x))
            return false;
        *out_advance_x *= bd_baked->EmToLayoutPx;
        return true;
    }

    if (IsHintedSize(baked->Size) && (baked->OwnerFont->Sources[0]->FontLoaderFlags & ImGuiMsdfgenFlags_HintSmallText))
        return LoadHintedGlyph(atlas, src, baked, bd_font->HintFace, bd_baked->EmToLayoutPx, codepoint, out_glyph);

    GlyphInfo info{};
    const uint8_t* src_pixels = nullptr;
    int src_stride = 0;
    int live_channels = -1;
    float sdf_pixel_range = 0.0f;

    // Pre-baked atlas + glyph table from .dat
    if (bd_font->GlyphMap)
    {
        auto it = bd_font->GlyphMap->find((uint32_t)codepoint);
        if (it == bd_font->GlyphMap->end())
            return false;
        const MsdfgenGlyphData* g = it->second;

        info.Width = (int)g->width;
        info.Height = (int)g->height;
        info.OffsetX = (int)g->x;
        info.OffsetY = (int)g->y;
        info.AdvanceX = g->advance;
        info.IsColored = false;
        info.pl = g->planeBoundsLeft;
        info.pr = g->planeBoundsRight;
        info.pb = g->planeBoundsBottom;
        info.pt = g->planeBoundsTop;
        ScaleGlyphInfo(&info, bd_baked->EmToLayoutPx * bd_font->AtlasUnitsToEm);

        if (bd_font->Atlas != nullptr && bd_font->Atlas->size > 0.0f &&
            bd_font->Atlas->distanceRange > 0 && bd_font->Atlas->distanceRangeMiddle == 0)
            sdf_pixel_range = ImGui_ImplMsdfgen_ComputePixelRange(bd_font->Atlas->size, (float)bd_font->Atlas->distanceRange);

        const int atlas_w = bd_font->Width;
        const int atlas_h = bd_font->Height;
        const int gx = (int)g->x;
        const int gy = (int)g->y;
        const int row = bd_font->YOriginBottom ? (atlas_h - gy - (int)g->height) : gy;
        src_stride = atlas_w * 4;
        src_pixels = bd_font->PixelsRGBA + (size_t)(row * atlas_w + gx) * 4;
    }
    else
    {
        if (!bd_font->Font)
            return false;
        if (MsdfgenFontGetGlyphIndex(bd_font->Font, (int)codepoint) == 0 && codepoint != (ImWchar)' ')
            return false;

        const float sdf_raster_em = ImMax((float)IMGUI_SDF_DETAIL, baked->Size);

        GlyphInfo rinfo{};
        uint8_t* out_pixels = nullptr;
        int rw = 0, rh = 0, ch = 0;
        if (!MsdfgenFontRasterizeGlyph(bd_font->Font, sdf_raster_em, (int)codepoint, &rinfo, &out_pixels, &rw, &rh, &ch))
            return false;
        info = rinfo;
        IM_ASSERT(rw == info.Width && rh == info.Height);
        const float units_to_em = PlaneUnitsToEm(info.pr - info.pl, info.pt - info.pb, rw, rh, sdf_raster_em);
        ScaleGlyphInfo(&info, bd_baked->EmToLayoutPx * units_to_em);

        if (out_pixels == nullptr || info.Width <= 0 || info.Height <= 0)
        {
            out_glyph->Codepoint = codepoint;
            out_glyph->AdvanceX = info.AdvanceX;
            return true;
        }

        if (ch == 4)
        {
            src_pixels = out_pixels;
            src_stride = info.Width * 4;
            sdf_pixel_range = ImGui_ImplMsdfgen_ComputePixelRange(sdf_raster_em, kCMsdfgenLivePixelRange);
        }
        else if (ch == 1)
        {
            src_pixels = out_pixels;
            src_stride = info.Width;
        }
        else
            return false;
        live_channels = ch;
    }

    out_glyph->Codepoint = codepoint;
    out_glyph->AdvanceX = info.AdvanceX;

    const int w = info.Width;
    const int h = info.Height;
    const bool is_visible = (w > 0 && h > 0);
    if (!is_visible)
        return true;

    IM_ASSERT(w <= 256 && h <= 256);

    ImFontAtlasRectId pack_id = ImFontAtlasPackAddRect(atlas, w, h);
    if (pack_id == ImFontAtlasRectId_Invalid)
    {
        IM_ASSERT(pack_id != ImFontAtlasRectId_Invalid && "Out of texture memory.");
        return false;
    }
    ImTextureRect* r = ImFontAtlasPackGetRect(atlas, pack_id);

    // Quad in layout pixels (same structure as imgui_freetype FontBakedLoadGlyph: font_off_* + glyph_off_*).
    // replace extents with pixel w/h, which can disagree with plane units after ScaleGlyphInfo_* and stretch the UV quad.
    const float ref_size = baked->OwnerFont->Sources[0]->SizePixels;
    const float offsets_scale = (ref_size != 0.0f) ? (baked->Size / ref_size) : 1.0f;
    float font_off_x = ImFloor(src->GlyphOffset.x * offsets_scale + 0.5f);
    float font_off_y = ImFloor(src->GlyphOffset.y * offsets_scale + 0.5f) + baked->Ascent;
    float glyph_off_x0 = (float)info.pl;
    float glyph_off_x1 = (float)info.pr;
    float glyph_off_y0 = -(float)info.pt;
    float glyph_off_y1 = -(float)info.pb;
    out_glyph->X0 = glyph_off_x0 + font_off_x;
    out_glyph->X1 = glyph_off_x1 + font_off_x;
    out_glyph->Y0 = glyph_off_y0 + font_off_y;
    out_glyph->Y1 = glyph_off_y1 + font_off_y;
    out_glyph->Visible = true;
    out_glyph->Colored = false;
    out_glyph->SdfPixelRange = sdf_pixel_range;
    out_glyph->AtlasUvInset = 0.5f;
    out_glyph->PackId = pack_id;

    // Upload to atlas (pre-baked RGBA slice vs live SDF/MSDF)
    if (bd_font->GlyphMap)
    {
        ImFontAtlasBakedSetFontGlyphBitmap(atlas, baked, src, out_glyph, r, src_pixels, ImTextureFormat_RGBA32, src_stride);
        atlas->TexPixelsUseColors = true;
    }
    else if (live_channels == 1)
    {
        ImFontAtlasBakedSetFontGlyphBitmap(atlas, baked, src, out_glyph, r, src_pixels, ImTextureFormat_Alpha8, w);
        atlas->TexPixelsUseColors = true;
    }
    else
    {
        ImFontAtlasBakedSetFontGlyphBitmap(atlas, baked, src, out_glyph, r, src_pixels, ImTextureFormat_RGBA32, w * 4);
        atlas->TexPixelsUseColors = true;
    }
    return true;
}

ImFontBaked* GetHintedGlyphs(ImFontBaked* sdf_baked, float size)
{
    ImFont* font = sdf_baked->OwnerFont;
    ImFontAtlas* atlas = font->OwnerAtlas;
    if (!IsHintedSize(size) || sdf_baked->RasterizerDensity != 1.0f || atlas->Locked ||
        (font->Flags & (ImFontFlags_LockBakedSizes | ImFontFlags_NoLoadGlyphs)) || font->Sources.empty())
        return nullptr;
    ImFontConfig* src = font->Sources[0];
    const ImFontLoader* loader = src->FontLoader ? src->FontLoader : atlas->FontLoader;
    if (!(src->FontLoaderFlags & ImGuiMsdfgenFlags_HintSmallText) || src->FontPixels || !src->FontLoaderData ||
        !loader || loader->FontBakedLoadGlyph != ImGui_ImplMsdfgen_FontBakedLoadGlyph)
        return nullptr;
    ImGui_ImplMsdfgen_FontSrcData* data = (ImGui_ImplMsdfgen_FontSrcData*)src->FontLoaderData;
    if (!data->HintInitAttempted)
    {
        data->HintInitAttempted = true;
        if (!FT_Init_FreeType(&data->HintLibrary))
            FT_New_Memory_Face(data->HintLibrary, (const FT_Byte*)src->FontData, src->FontDataSize, src->FontNo, &data->HintFace);
    }
    if (!data->HintFace)
        return nullptr;
    ImFontBaked* hinted = ImFontAtlasBakedGetOrAdd(atlas, font, size, 1.0f);
    if (hinted)
        hinted->LastUsedFrame = atlas->Builder->FrameCount;
    return hinted;
}

const ImFontLoader* GetFontLoader()
{
    static ImFontLoader loader;
    loader.Name = "CMsdfgen";
    loader.LoaderInit = ImGui_ImplMsdfgen_LoaderInit;
    loader.LoaderShutdown = ImGui_ImplMsdfgen_LoaderShutdown;
    loader.FontSrcInit = ImGui_ImplMsdfgen_FontSrcInit;
    loader.FontSrcDestroy = ImGui_ImplMsdfgen_FontSrcDestroy;
    loader.FontSrcContainsGlyph = ImGui_ImplMsdfgen_FontSrcContainsGlyph;
    loader.FontBakedInit = ImGui_ImplMsdfgen_FontBakedInit;
    loader.FontBakedDestroy = ImGui_ImplMsdfgen_FontBakedDestroy;
    loader.FontBakedLoadGlyph = ImGui_ImplMsdfgen_FontBakedLoadGlyph;
    loader.FontBakedSrcLoaderDataSize = sizeof(ImGui_ImplMsdfgen_FontSrcBakedData);
    return &loader;
}

static void* (*GImGuiMsdfgenAllocFunc)(size_t size, void* user_data) = nullptr;
static void (*GImGuiMsdfgenFreeFunc)(void* ptr, void* user_data) = nullptr;
static void* GImGuiMsdfgenAllocatorUserData = nullptr;

void SetCMsdfgenDllPath(const char* path)
{
#if defined(_WIN32)
    const char* fallback = "CMsdfgen.dll";
#else
    const char* fallback = "libCMsdfgen.so";
#endif
    if (!path || !path[0])
    {
        strncpy(g_CMsdfgenDllPath, fallback, sizeof(g_CMsdfgenDllPath) - 1);
    }
    else
    {
        strncpy(g_CMsdfgenDllPath, path, sizeof(g_CMsdfgenDllPath) - 1);
    }
    g_CMsdfgenDllPath[sizeof(g_CMsdfgenDllPath) - 1] = 0;
}

void SetAllocatorFunctions(void* (*alloc_func)(size_t sz, void* user_data), void (*free_func)(void* ptr, void* user_data), void* user_data)
{
    GImGuiMsdfgenAllocFunc = alloc_func;
    GImGuiMsdfgenFreeFunc = free_func;
    GImGuiMsdfgenAllocatorUserData = user_data;
}

} // namespace ImGuiMsdfgen
