//
// EvoBot - Neoptolemus' Natural Selection bot, based on Botman's HPB bot template
//
// AvHAIFlightNav.h
//
// Handles 3D path finding for flying and swimming, using a graph built from the map's clipnodes
// See the top of AvHAIFlightNav.cpp for an explanation of how it all works
//

#pragma once

#ifndef AVH_AI_FLIGHT_NAV_H
#define AVH_AI_FLIGHT_NAV_H

#include <cstdint>
#include <vector>
#include <dlls/extdll.h>
#include <dlls/util.h>

// Defined elsewhere. Declared here so that we don't have to include the whole of the ground navigation
enum class EAINavMovementFlag : uint32;
struct NavAgentProfile;

// A straight section of a flight path. A full path is a list of these, with each one starting where the last one ended.
struct FlightPathNode
{
	Vector FromLocation = g_vecZero; // Where this section starts
	Vector ToLocation = g_vecZero; // Where this section ends
	bool bCrouch = false; // Whether the bot has to crouch to fit through this section
	int HullIndex = 3; // Which hull this section was checked with. Defaults to the head hull
};

// Describes how to go through a brush, such as a door, if it wasn't there.
struct FlightCrossing
{
	Vector Direction = Vector(0.0f, 0.0f, 0.0f); // The way through. This can be from either side, as we have no idea which one is the front
	Vector StartPoint = Vector(0.0f, 0.0f, 0.0f); // Open space next to the brush, on the side you would come from when going in Direction
	Vector EndPoint = Vector(0.0f, 0.0f, 0.0f); // Open space next to the brush, on the side you would end up at
};

// Identifies a brush which has been registered as a blocker with AIFLIGHT_AddBlockingEdict.
struct FlightBlockerHandle
{
	uint32_t ObstacleId = 0; // Which blocker this is. Zero means the handle isn't pointing to anything
	uint32_t Generation = 0; // Which map this was created for, so that old handles stop working after a map change

	// Returns true if the blocker still exists.
	bool IsValid() const;

	// Clears the handle. This doesn't remove the blocker, so use AIFLIGHT_RemoveBlockingEdict for that.
	void Invalidate()
	{
		ObstacleId = 0;
		Generation = 0;
	}
};

// Returns true if brushes of this class can move or be removed, and so should not be treated as permanently solid.
using AIFlightDynamicBrushFilter = bool (*)(const char* Classname);

// Loads maps/<MapName>.bsp from the active mod, and builds the flight graph from it. Hull zero is excluded.
// ExtraDynamicBrush can be used to rule out any other types of brush which shouldn't be treated as permanently solid.
// Returns false if the map couldn't be loaded, in which case there will be no flight navigation.
bool AIFLIGHT_LoadNavMesh(const char* MapName, AIFlightDynamicBrushFilter ExtraDynamicBrush = nullptr);

// Clears all flight navigation data. Any existing blocker handles become invalid.
void AIFLIGHT_UnloadNavMesh();

// Add or update a BSP brush blocker using its current origin and angles.
// Applies flags to intersecting portals of brushes excluded from the static graph. Returns an invalid handle on failure.
// Updating the same live edict preserves its handle. Overlapping blockers combine their flags.
FlightBlockerHandle AIFLIGHT_AddBlockingEdict(const edict_t* Entity, EAINavMovementFlag Flags);

// Same as above, but with separate flags for each direction. This is for doors which need something different to open them from each side.
// ForwardFlags are needed to go through in ForwardDirection, and BackwardFlags to come back the other way. Use NAV_FLAG_NONE to leave one open.
FlightBlockerHandle AIFLIGHT_AddBlockingEdict(const edict_t* Entity, const Vector& ForwardDirection, EAINavMovementFlag ForwardFlags, EAINavMovementFlag BackwardFlags);

// Works out which way you would go through a brush where it is right now, based on which sides of it have open space next to them.
// Returns false if there's no way through, for example if one side is up against a wall.
bool AIFLIGHT_GetObjectCrossing(const edict_t* Entity, FlightCrossing& OutCrossing);

// Remove a registered blocker by handle, even after the edict is destroyed. Invalidates the handle on success.
bool AIFLIGHT_RemoveBlockingEdict(FlightBlockerHandle& ObstacleToRemove);

// Changes whenever something opens or seals off part of the graph, so existing paths know they may be out of date.
uint32_t AIFLIGHT_GetObstacleRevision();

// Finds a path between two points, and puts it in OutPoints. Returns false if there isn't one.
// Uses the profile's standing hull wherever possible, and only uses the crouching hull where there's no other way through.
// Stays at least 32 units above the floor where there's enough headroom, except close to the start and end points or when swimming.
// Portal movement and obstacle flags must be included by the profile and clear of exclusions.
// Blocked endpoints snap to the nearest point in an allowed hull.
// The last point must be within MaxShortfall world units of the resolved target.
bool AIFLIGHT_FindPath(const Vector& FromLocation, const Vector& ToLocation, const NavAgentProfile& Profile, float MaxShortfall, std::vector<FlightPathNode>& OutPoints);

// Finds the nearest place to Location which has enough space for the profile to fly in. Returns false if there's nothing within MaxDistance.
bool AIFLIGHT_FindNearestOpenPoint(const Vector& Location, const NavAgentProfile& Profile, float MaxDistance, Vector& OutLocation);

// Checks if there is a path between two points without working out what it is, which is much quicker than AIFLIGHT_FindPath.
// Uses the same endpoint snapping and shortfall rules.
bool AIFLIGHT_IsPointReachable(const Vector& FromLocation, const Vector& ToLocation, const NavAgentProfile& Profile, float MaxShortfall = 0.0f);

#endif
