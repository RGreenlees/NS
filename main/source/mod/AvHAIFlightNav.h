//
// AvHAIFlightNav.h
//
// This is an AI-generated section for developing a 3D pathfinding system using the map's clipnodes
//

#pragma once

#ifndef AVH_AI_FLIGHT_NAV_H
#define AVH_AI_FLIGHT_NAV_H

#include <cstdint>
#include <vector>
#include <dlls/extdll.h>
#include <dlls/util.h>

enum class EAINavMovementFlag : uint32;
struct NavAgentProfile;

struct FlightPathNode
{
    Vector FromLocation = g_vecZero;
    Vector ToLocation = g_vecZero;
    bool bCrouch = false;
};

struct FlightBlockerHandle
{
    std::uint32_t ObstacleId = 0;
    std::uint32_t Generation = 0;

    bool IsValid() const;
    void Invalidate() { *this = {}; }
};

using AIFlightDynamicBrushFilter = bool (*)(const char* Classname);

// Loads maps/<MapName>.bsp from the active mod. Hull zero is excluded.
bool AIFLIGHT_LoadNavMesh(const char* MapName, AIFlightDynamicBrushFilter ExtraDynamicBrush = nullptr);
void AIFLIGHT_UnloadNavMesh();

// Add or update a BSP brush blocker using its current origin and angles.
// Applies flags to intersecting portals of brushes excluded from the static graph. Returns an invalid handle on failure.
// Updating the same live edict preserves its handle. Overlapping blockers combine their flags.
FlightBlockerHandle AIFLIGHT_AddBlockingEdict(const edict_t* Entity, EAINavMovementFlag Flags);

// Remove a registered blocker by handle, even after the edict is destroyed. Invalidates the handle on success.
bool AIFLIGHT_RemoveBlockingEdict(FlightBlockerHandle& ObstacleToRemove);

// Portal movement and obstacle flags must be included by the profile and clear of exclusions.
// Blocked endpoints snap to the nearest point in an allowed hull.
// The last point must be within MaxShortfall world units of the resolved target.
bool AIFLIGHT_FindPath(const Vector& FromLocation, const Vector& ToLocation, const NavAgentProfile& Profile,
                       float MaxShortfall, std::vector<FlightPathNode>& OutPoints);

// Uses the same endpoint snapping and shortfall rules as AIFLIGHT_FindPath.
bool AIFLIGHT_IsPointReachable(const Vector& FromLocation, const Vector& ToLocation, const NavAgentProfile& Profile,
                              float MaxShortfall = 0.0f);

#endif
