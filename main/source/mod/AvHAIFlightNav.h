#pragma once

#include <vector>
#include <dlls/extdll.h>

using AIFlightDynamicBrushFilter = bool (*)(const char* Classname);

// Loads maps/<MapName>.bsp from the active mod. Hull zero is excluded.
bool AIFLIGHT_LoadNavMesh(const char* MapName, AIFlightDynamicBrushFilter ExtraDynamicBrush = nullptr);
void AIFLIGHT_UnloadNavMesh();

// The last point must be within MaxShortfall world units of ToLocation.
// If requested, OutSegmentHulls[i] is the SDK hull for OutPoints[i] to OutPoints[i + 1].
bool AIFLIGHT_FindPath(const Vector& FromLocation, const Vector& ToLocation, int PreferredHull, int FallbackHull,
                       float MaxShortfall, std::vector<Vector>& OutPoints, std::vector<int>* OutSegmentHulls = nullptr);
