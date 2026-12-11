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

// Add or update a BSP brush blocker using its current origin and angles.
// Use for brushes excluded from the static graph. Returns false if the update fails.
bool AIFLIGHT_AddBlockingEdict(const edict_t* Entity);

// Remove a registered blocker before its edict is recycled. Returns false if absent or the update fails.
bool AIFLIGHT_RemoveBlockingEdict(const edict_t* Entity);

// Blocked endpoints snap to the nearest point in an allowed hull.
// The last point must be within MaxShortfall world units of the resolved target.
bool AIFLIGHT_FindPath(const Vector& FromLocation, const Vector& ToLocation, int PreferredHull, int FallbackHull,
                       float MaxShortfall, std::vector<FlightPathNode>& OutPoints);

// Uses the same endpoint snapping and shortfall rules as AIFLIGHT_FindPath.
bool AIFLIGHT_IsPointReachable(const Vector& FromLocation, const Vector& ToLocation, int PreferredHull,
                              int FallbackHull, float MaxShortfall = 0.0f);

#endif
