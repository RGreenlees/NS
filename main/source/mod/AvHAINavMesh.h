//
// EvoBot - Neoptolemus' Natural Selection bot, based on Botman's HPB bot template
//
// AvHAINavMesh.h
//
// Handles the loading and maintaining of the navmesh data for bot navigation
//

#pragma once

#ifndef AVH_AI_NAVMESH_H
#define AVH_AI_NAVMESH_H

#include <cstdint>
#include <vector>

#include "AvHAIMath.h"
#include "DetourStatus.h"
#include "DetourNavMeshQuery.h"
#include "DetourTileCache.h"
#include "DetourTileCacheBuilder.h"
#include "AvHAINavConstants.h"

// The current state of the nav mesh.
enum class EAINavMeshStatus
{
	NAVMESH_STATUS_UNLOADED = 0, // Waiting to try loading the navmesh
	NAVMESH_STATUS_FAILED,		 // Failed to load the navmesh
	NAVMESH_STATUS_SUCCESS		 // Successfully loaded the navmesh
};

// The result of trying to load a navmesh.
enum class EAINavMeshLoadResult
{
	NAVMESH_LOAD_NOTFOUND = 0,		 // The requested .nav file does not exist
	NAVMESH_LOAD_INVALID,		// The .nav file is invalid or corrupted
	NAVMESH_LOAD_WRONGVERSION,  // The .nav file is using a different version of the format
	NAVMESH_STATUS_ALLOCFAIL,		 // Failed to allocate memory for the nav data
	NAVMESH_STATUS_MESHINITFAIL,		 // Failed to initialize the navmesh, possibly due to bad data
	NAVMESH_STATUS_CACHEINITFAIL,		 // Failed to initialize the tile cache, possibly due to bad data
	NAVMESH_STATUS_QUERYINITFAIL,		 // Failed to initialize the nav query, possibly due to bad data
	NAVMESH_LOAD_SUCCESS // Successfully loaded the navmesh
};

struct OffMeshConnectionHandle
{
	EAINavMeshIndex MeshIndex = EAINavMeshIndex::NAV_MESH_INVALID;
	uint32_t ConnectionId = 0;
	uint32_t Generation = 0;

	bool IsValid() const;

	const NavOffMeshConnection* GetConnectionRef() const;
	NavOffMeshConnection* GetConnectionRef_Mutable() const;

	void Invalidate()
	{
		ConnectionId = 0;
		Generation = 0;
		MeshIndex = EAINavMeshIndex::NAV_MESH_INVALID;
	}
};

struct NavTempObstacleHandle
{
	EAINavMeshIndex MeshIndex = EAINavMeshIndex::NAV_MESH_INVALID;
	uint32_t ObstacleId = 0;
	uint32_t Generation = 0;

	bool IsValid() const;

	const NavTempObstacle* GetObstacleRef() const;
	NavTempObstacle* GetObstacleRef_Mutable() const;

	void Invalidate()
	{
		ObstacleId = 0;
		Generation = 0;
		MeshIndex = EAINavMeshIndex::NAV_MESH_INVALID;
	}
};

// Works like a TraceResult, but specifically for running traces on the nav mesh
struct NavHitResult
{
	float flFraction = 0.0f;
	bool bStartOffMesh = false;
	Vector TraceEndPoint = ZERO_VECTOR;
	Vector HitNormal = ZERO_VECTOR;

	void Clear()
	{
		flFraction = 0.0f;
		bStartOffMesh = false;
		TraceEndPoint = ZERO_VECTOR;
		HitNormal = ZERO_VECTOR;
	}
};

typedef std::vector<OffMeshConnectionHandle> OffMeshConnectionHandleList;

// Links together a tile cache, nav query and the nav mesh into one handy structure for all your querying needs
struct NavMesh
{
	EAINavMeshIndex MeshIndex = EAINavMeshIndex::NAV_MESH_INVALID;
	class dtNavMesh* NavMeshRef = nullptr;
	class dtTileCache* TileCacheRef = nullptr;
	class dtNavMeshQuery* NavQueryRef = nullptr;
	dtTileCacheAlloc* TileCacheAllocator = nullptr;
	dtTileCacheCompressor* TileCacheCompressor = nullptr;
	dtTileCacheMeshProcess* TileCacheMeshProcess = nullptr;

	OffMeshConnectionList MeshConnections;
	OffMeshConnectionHandleList MeshConnectionHandles;
	NavHintList MeshHints;
	NavTempObstacleList TempObstacles;
	bool bIsMeshUpToDate = true;

	void Clear();

	bool IsValid()
	{
		return MeshIndex < EAINavMeshIndex::NAV_MESH_INVALID
			&& NavMeshRef != nullptr
			&& TileCacheRef != nullptr
			&& NavQueryRef != nullptr;
	}

	bool IsUpToDate() { return bIsMeshUpToDate; }

	void RemoveOffMeshConnectionFromList(uint32_t ConnectionId);
	void RemoveTempObstacleFromList(NavTempObstacleHandle& ObstacleToRemove);
	void RefreshOffMeshConnectionHandles();
};
typedef std::vector<NavMesh*> NavMeshList;

struct NavMeshSetHeader
{
	int magic;
	int version;
	int numTiles;
	dtNavMeshParams params;
	int MeshBuildOffset;
};

struct TileCacheSetHeader
{
	int magic = 0;
	int version = 0;
	int numTiles = 0;
	dtNavMeshParams meshParams;
	dtTileCacheParams cacheParams;

	int NumOffMeshCons = 0;
	int OffMeshConsOffset = 0;

	int NumConvexVols = 0;
	int ConvexVolsOffset = 0;

	int NumNavHints = 0;
	int NavHintsOffset = 0;

	inline bool IsValid() const
	{
		if (numTiles < 0
			|| cacheParams.maxTiles <= 0
			|| numTiles > cacheParams.maxTiles
			|| cacheParams.maxObstacles < 0
			|| cacheParams.maxOffMeshConnections < 0
			|| NumOffMeshCons < 0
			|| NumOffMeshCons > cacheParams.maxOffMeshConnections
			|| NumConvexVols < 0
			|| NumNavHints < 0)
		{
			return false;
		}

		return true;
	}
};

struct TileCacheExportHeader
{
	int magic;
	int version;

	int numTileCaches;
	int tileCacheDataOffset = 0;

	int tileCacheOffsets[8];

	int NumSurfTypes;
	int SurfTypesOffset;
};

struct TileCacheTileHeader
{
	dtCompressedTileRef tileRef;
	int dataSize;
};

struct NavMeshTileHeader
{
	dtTileRef tileRef;
	int dataSize;
};

struct OffMeshConnectionDef
{
	unsigned int UserID = 0;
	float spos[3] = { 0.0f, 0.0f, 0.0f };
	float epos[3] = { 0.0f, 0.0f, 0.0f };
	bool bBiDir = false;
	float Rad = 0.0f;
	unsigned char Area = 0;
	unsigned int Flag = 0;
	bool bPendingDelete = false;
	bool bDirty = false;
};

// Looks for a .nav file in the appropriate directory for the corresponding map name.
// Returns true if the load was successful. Will back out and clean up if the load is not fully completed.
EAINavMeshLoadResult AIMESH_LoadNavMesh(const char* MapName);

// Will pick up any pending off-mesh obstacles or off-mesh connections waiting to be added/removed/modified
// on the desired navmesh, and will apply the changes. Returns true if the mesh was modified in some way AND is fully up to date.
bool AIMESH_UpdateTileCache(EAINavMeshIndex MeshIndex);

void AIMESH_UpdateTileCaches(std::vector<EAINavMeshIndex>& ModifiedMeshes);

// Returns true if the requested navmesh is fully up to date and has no pending changes to be applied.
bool AIMESH_IsNavMeshUpToDate(EAINavMeshIndex MeshIndex);

// Returns the current state of the nav mesh, whether it is loaded or not.
EAINavMeshStatus AIMESH_GetNavMeshStatus();

// Will unload all nav mesh data if any is present.
void AIMESH_UnloadNavMesh();

// Does a thorough check to confirm valid navmesh data is loaded.
bool AIMESH_IsNavMeshLoaded();

// Returns the appropriate path to the .nav file for the corresponding map name. Nav files are expected to be in mod_root/navmeshes.
void AIMESH_GetNavMeshFilePath(const char* mapname, char* buffer);

// Guarantees that a non-null pointer return will be a valid, fully-initialized NavMesh
NavMesh* AIMESH_GetNavMeshAtIndex(EAINavMeshIndex DesiredIndex);

NavMeshList AIMESH_GetAllNavMeshes();

/* Adds a new off-mesh connection to the specified navmesh at runtime. Bots using this nav mesh will immediately start using this connection if they're allowed to */
bool AIMESH_AddOffMeshConnection(EAINavMeshIndex TargetNavMesh, Vector StartLoc, Vector EndLoc, EAINavArea area, EAINavMovementFlag flags, bool bBiDirectional, OffMeshConnectionHandle& OutHandle);

// Changes the flags on an existing off-mesh connection. Returns true if Detour accepted the change.
bool AIMESH_ModifyOffMeshConnectionFlag(OffMeshConnectionHandle& ConnectionHandle, const EAINavMovementFlag NewFlag);

bool AIMESH_RestoreDefaultOffMeshConnectionFlags(OffMeshConnectionHandle& ConnectionHandle);

/* Removes the off-mesh connection from all nav meshes which contain it */
bool AIMESH_RemoveOffMeshConnection(OffMeshConnectionHandle& ConnectionHandle);

// Returns true if the trace along the nav mesh from start to end made it within the acceptable distance range
bool AIMESH_QuickTraceNavLine(const NavAgentProfile* NavProfile, const Vector StartLocation, const Vector EndLocation, Vector MaxAcceptableExtents = DefaultReachableExtents);

uint32_t AIMESH_GetNavMeshGeneration();

// Returns detailed information on a nav mesh trace. Will return the end location of the trace, as well as populating the details in HitResult
Vector AIMESH_TraceNavLine(const NavAgentProfile* NavProfile, const Vector StartLocation, const Vector EndLocation, NavHitResult* HitResult = nullptr, Vector MaxAcceptableExtents = Vector(18.0f, 18.0f, 55.0f));
EAINavArea AIMESH_GetNavAreaAtLocation(const NavAgentProfile* NavProfile, const Vector Location);

//Vector AIMESH_AdjustPointAwayFromNavWall(const NavAgentProfile* NavProfile, const Vector& Location, const float MaxDistanceFromWall);

Vector AIMESH_AdjustPointAwayFromNavWall(
	const NavAgentProfile* NavProfile,
	const Vector& Location,
	const Vector& NextLocation,
	const float DesiredClearance);

// Applies a temporary obstacle to the navmesh. Returns a pointer to the temp obstacle created if successful.
NavTempObstacleHandle AIMESH_AddTemporaryObstacle(EAINavMeshIndex TargetNavMesh, Vector Position, float Radius, float Height, EAINavArea Area);

// Will remove the temporary obstacle from the navmesh completely.
// NOTE: This will also null the supplied pointer if successful, as the pointer will be gone from the navmesh.
bool AIMESH_RemoveTemporaryObstacle(NavTempObstacleHandle& ObstacleToRemove);

// Add a hint to the requested nav mesh
void AIMESH_AddHintToNavmesh(EAINavMeshIndex TargetNavMesh, Vector Location, unsigned int HintFlags);

/*
	Project point to navmesh:
	Takes the supplied location in the game world, and returns the nearest point on the nav mesh within the supplied extents.
	Uses pExtents by default if not supplying one.
	Returns ZERO_VECTOR if not projected successfully
*/
Vector AIMESH_ProjectPointToNavmesh(const NavAgentProfile* NavProfile, const Vector Location, const Vector Extents = Vector(400.0f, 400.0f, 400.0f));
Vector AIMESH_ProjectPointToNavmesh(const EAINavMeshIndex MeshIndex, const Vector Location, const Vector Extents = Vector(400.0f, 400.0f, 400.0f));

// Finds any random point on the navmesh that is relevant for the bot. Returns ZERO_VECTOR if none found
Vector AIMESH_GetRandomPointOnNavmesh(const NavAgentProfile* NavProfile, const Vector& SearchPoint = ZERO_VECTOR, bool bIgnoreReachability = true);

/*	Finds any random point on the navmesh that is relevant for the bot within a given radius of the origin point,
	taking reachability into account(will not return impossible to reach location).

	Returns ZERO_VECTOR if none found
*/
Vector AIMESH_GetRandomPointOnNavmeshInRadius(const NavAgentProfile* NavProfile, const Vector SearchOrigin, const float MaxRadius, bool bIgnoreReachability, EAINavMovementFlag FlagFilter = EAINavMovementFlag::NAV_FLAG_NONE);

/*	Finds any random point on the navmesh of the area type (e.g. crouch area) that is relevant for the bot within the min and max radius of the origin point,
	taking reachability into account(will not return impossible to reach location).

	Returns ZERO_VECTOR if none found
*/
Vector AIMESH_GetRandomPointOnNavmeshInDonut(const NavAgentProfile* NavProfile, const Vector origin, const float MinRadius, const float MaxRadius, bool bIgnoreReachability, EAINavMovementFlag FlagFilter = EAINavMovementFlag::NAV_FLAG_NONE);

dtPolyRef AIMESH_GetNearestPolyOnNavMesh(const NavAgentProfile* NavProfile, const Vector Location, const Vector Extents = Vector(400.0f, 400.0f, 400.0f));

bool AIMESH_IsPointOnNavmesh(const EAINavMeshIndex MeshIndex, const Vector Location, const NavAgentProfile* NavProfile = GetBaseAgentProfile(EAINavProfileIndex::NAV_PROFILE_DEFAULT), const Vector SearchExtents = DefaultReachableExtents);

void AIMESH_DEBUG_DrawTemporaryObstacles(edict_t* OutputPlayer, EAINavMeshIndex MeshIndex, float DrawTime);
void AIMESH_DEBUG_DrawOffMeshConnections(EAINavMeshIndex MeshIndex, float DrawTime);

#endif // AVH_AI_NAVMESH_H
