//
// AvHAIFlightNav.h
//
// This is an AI-generated section for developing a 3D pathfinding system using the map's clipnodes
//

#pragma once

#ifndef AVH_AI_FLIGHT_NAV_H
#define AVH_AI_FLIGHT_NAV_H

#include <vector>
#include <dlls/extdll.h>
#include <dlls/util.h>

struct FlightPathNode
{
    Vector FromLocation = g_vecZero;
    Vector ToLocation = g_vecZero;
    bool bCrouch = false;
};

using AIFlightDynamicBrushFilter = bool (*)(const char* Classname);

// Loads maps/<MapName>.bsp from the active mod. Hull zero is excluded.
bool AIFLIGHT_LoadNavMesh(const char* MapName, AIFlightDynamicBrushFilter ExtraDynamicBrush = nullptr);
void AIFLIGHT_UnloadNavMesh();

// The last point must be within MaxShortfall world units of ToLocation.
// If FromLocation is blocked, the first segment starts at the nearest point in an allowed hull.
bool AIFLIGHT_FindPath(const Vector& FromLocation, const Vector& ToLocation, int PreferredHull, int FallbackHull,
                       float MaxShortfall, std::vector<FlightPathNode>& OutPoints);

#endif
