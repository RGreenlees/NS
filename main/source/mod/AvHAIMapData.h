//
// EvoBot - Neoptolemus' Natural Selection bot, based on Botman's HPB bot template
//
// AvHAIMapData.h
//
// Handles all dynamic map entities that impact bot navigation and movement (e.g doors, platforms, triggers, etc.)
//

#pragma once

#ifndef AVH_AI_MAP_DATA_H
#define AVH_AI_MAP_DATA_H

#include <cstdint>
#include <string>
#include <vector>
#include "DetourStatus.h"
#include "DetourNavMeshQuery.h"
#include "DetourTileCache.h"
#include "AvHAINavMesh.h"
#include "AvHAINavConstants.h"
#include "AvHAIFlightNav.h"

// Forward declare AvHAI types used only as pointers in this header to avoid circular includes.
struct AvHAIPlayer;
struct AvHAIPathNode;

// Dynamic map object type
enum class EAIDynamicMapObjectType
{
	MAPOBJECT_STATIC = 0,   // Cannot be moved, permanent obstacle
	MAPOBJECT_DOOR,			// Object type that moves between two points (e.g. a door) and can block off routes
	MAPOBJECT_PLATFORM,		// A basic up/down platform with only two states
	MAPOBJECT_TRAIN,        // Train with potentially multiple stops along a route (could also be plain up/down)
	TRIGGER_USE,			// Trigger activated by using it
	TRIGGER_TOUCH,			// Trigger activated by touching it
	TRIGGER_SHOOT,			// Trigger activated by shooting it (damage to activate)
	TRIGGER_BREAK,			// Trigger activated by breaking it (permanently destroy)
	TRIGGER_WELD			// Trigger activated by welding it (permanently destroy)
};

// Dynamic map object type
enum class EAIDynamicMapObjectState
{
	OBJECTSTATE_START = 0,  // The object has just been registered and does not yet know its state
	OBJECTSTATE_IDLE = 1,   // Object is idling and not going to move until triggered
	OBJECTSTATE_PREPARING,	// Object has been triggered and is getting ready to move
	OBJECTSTATE_MOVING,		// Object is on the move
	OBJECTSTATE_OPEN		// For buttons which don't move, this marks a button which has been pressed and is waiting to release for another use
};

// How is a trigger linked to a target. Indirect means it is linked through intermediary (e.g. a multisource or multimanager)
enum class EAITriggerLinkType
{
	NOT_LINKED = 0,  // The object has just been registered and does not yet know its state
	LINKED_DIRECT = 1,   // Object is idling and not going to move until triggered
	LINKED_INDIRECT
};

struct DynamicMapObjectStop
{
	edict_t* CornerEdict = nullptr;
	Vector StopLocation = ZERO_VECTOR;
	bool bWaitForRetrigger = true;
	float WaitTime = 0.0f;
	std::vector<OffMeshConnectionHandle> AffectedConnections;
};

// An off-mesh connection which goes past an object, and what a bot needs to be able to do to get the object out of the way from that side
struct DynamicMapObjectCrossing
{
	Vector FromLocation = ZERO_VECTOR;
	Vector ToLocation = ZERO_VECTOR;
	EAINavMovementFlag RequiredFlag = EAINavMovementFlag::NAV_FLAG_NONE;
};

// What the flight graph needs to know about an object which is in the way. The flags can be different depending on which way you're going through it
struct DynamicMapObjectFlightFlags
{
	Vector ForwardDirection = ZERO_VECTOR; // The way through the object. Not needed if both flags are the same
	EAINavMovementFlag ForwardFlag = EAINavMovementFlag::NAV_FLAG_NONE; // Needed to go through in ForwardDirection
	EAINavMovementFlag BackwardFlag = EAINavMovementFlag::NAV_FLAG_NONE; // Needed to come back the other way

	DynamicMapObjectFlightFlags() {}

	// Uses the same flag for both directions
	explicit DynamicMapObjectFlightFlags(EAINavMovementFlag Flag)
		: ForwardFlag(Flag)
		, BackwardFlag(Flag)
	{
	}
};

struct DynamicMapObject
{
	uint32_t ObjectId = 0;
	CBaseEntity* ObjectRef = nullptr;
	int EdictIndex = -1;
	edict_t* Edict = nullptr;
	const char* ObjectName = nullptr;
	EAIDynamicMapObjectType Type = EAIDynamicMapObjectType::MAPOBJECT_STATIC;
	std::vector<NavTempObstacleHandle> TempObstacles; // Dynamic obstacle ref. Used to add/remove the obstacle as the door is opened/closed
	std::vector<DynamicMapObjectCrossing> BlockedCrossings; // The off-mesh connections this object is blocking where it is now, and what's needed to use each one
	std::vector<FlightBlockerHandle> FlightObstacles; // Flight obstacle ref. Used to add/remove obstacles from the flight graph if it is static or not
	std::vector<struct DynamicMapObjectHandle> Triggers; // Reference to the trigger edicts (e.g. func_trigger, func_button etc.)
	std::vector<DynamicMapObjectStop> StopPoints; // Where the object stops when triggered. Doors will always have two stop points (open and shut positions), trains could have many
	int NextStopIndex = 0;
	std::vector<edict_t*> Targets;
	EAIDynamicMapObjectState State = EAIDynamicMapObjectState::OBJECTSTATE_IDLE; // What is the object currently doing
	edict_t* Master = nullptr; // The entity which has locked this object and must be triggered first
	std::string GlobalState = ""; // The global state this object relies upon to be active
	float Wait = 0.0f; // Once finished its trigger action (e.g. opening), how long it waits before resetting
	float Delay = 0.0f; // After being triggered, how long this object will wait before doing its thing
	float LastActivatedTime = 0.0f;
	bool bToggleActive = false; // Can this be toggled active/inactive?
	bool bIsActive = true; // If false, means this trigger or object has a dependent multisource or env_global which have not been satisfied yet, therefore this object is inert.
	bool bActiveStateChanged = false; // True if bIsActive changed during the latest update, so anything this triggers needs to check again how it can be activated
	int NumTimesActivated = 0; // How many times this object has been triggered
	DynamicMapObjectStop* CurrentStop = nullptr;
	TOGGLE_STATE LastToggleState = TS_AT_TOP; // Used to track when a button or door has changed state
	bool bPendingDestroy = false; // If true, will be cleared out on the next invocation of UpdateDynamicMapObjects()

	bool IsValid() const
	{
		return ObjectRef != nullptr && EdictIndex > -1 && UTIL_IsEdictActive(Edict);
	}

	// Will clear all modifications to off-mesh connections and temporary obstacles, then nulls the ObjectRef and Edict so it will be cleared up next invocation of UpdateDynamicMapObjects
	void Destroy();

	bool BlocksMovement() const
	{
		return UTIL_IsEdictActive(Edict) && (Edict->v.solid == SOLID_BSP || Edict->v.solid == SOLID_BBOX || Edict->v.solid == SOLID_SLIDEBOX);
	}

	bool IsRideablePlatformType() const
	{
		return Type == EAIDynamicMapObjectType::MAPOBJECT_DOOR || Type == EAIDynamicMapObjectType::MAPOBJECT_PLATFORM || Type == EAIDynamicMapObjectType::MAPOBJECT_TRAIN;
	}

	// Returns the current stop the platform / train is at. Will be null if the train is moving (use previous or next stop for that)
	const DynamicMapObjectStop* GetCurrentStop() const
	{
		return CurrentStop;
	}

	// This will be either the next stop once the train has reached a destination OR the stop it's currently heading towards
	const DynamicMapObjectStop* GetNextStop() const
	{
		if (StopPoints.size() <= 1) { return nullptr; }

		return &StopPoints[NextStopIndex];
	}

	// This will be the previous stop visited
	const DynamicMapObjectStop* GetPreviousStop() const
	{
		if (StopPoints.size() <= 1) { return nullptr; }

		return (NextStopIndex - 1 < 0)
			? &StopPoints[StopPoints.size() - 1]
			: &StopPoints[NextStopIndex - 1];
	}

	int32 GetNumTriggers() const
	{
		return Triggers.size();
	}

	bool IsSelfActivated() const;

	void UndoOffMeshConnectionChanges();
	void ClearTemporaryObstacles();
	void ClearFlightObstacles();
};

struct DynamicMapObjectHandle
{
	uint32_t ObjectId = 0;
	uint32_t Generation = 0;

	DynamicMapObjectHandle()
	{
		ObjectId = 0;
		Generation = 0;
	}

	DynamicMapObjectHandle(const DynamicMapObject* ObjectRef);

	bool IsValid() const;

	const DynamicMapObject* GetObjectRef() const;
	DynamicMapObject* GetObjectRef_Mutable() const;

	void Invalidate()
	{
		ObjectId = 0;
		Generation = 0;
	}
};

bool AIMAP_BuildMapData();

// Adds a link to the flight graph for each teleporter in the map, so that flying bots can use them
void AIMAP_AddTeleporterFlightLinks();
void AIMAP_ClearTeleporterFlightLinks();
bool AIMAP_PopulateDynamicMapObjects();
bool AIMAP_PopulateDynamicDoorObject(edict_t* DoorObject);
bool AIMAP_PopulateDynamicTrainObject(edict_t* TrainObject);
void AIMAP_PopulateTrainStopPoints(edict_t* TrainObject, DynamicMapObject* MapObject);
bool AIMAP_PopulateDynamicPlatObject(edict_t* PlatObject);
bool AIMAP_PopulateDynamicButtonObject(edict_t* ButtonObject);
bool AIMAP_PopulateDynamicTriggerObject(edict_t* TriggerObject);
bool AIMAP_PopulateDynamicWeldableObject(edict_t* WeldableObject);
bool AIMAP_PopulateDynamicBreakableObject(edict_t* BreakableObject);
void AIMAP_InitializeDynamicMapObject(DynamicMapObject* Object);

void AIMAP_RefreshDynamicHandleList();

void AIMAP_SetDynamicObjectStatus(DynamicMapObject* Object, EAIDynamicMapObjectState NewState);
void AIMAP_ForceRefreshDynamicObjectConnections(DynamicMapObject* Object);
// Does riding this lift or train take us to the same place as this fall connection? If so, there's no point sending the lift away just so we can drop down after it
bool AIMAP_CanRideObjectInsteadOfFalling(const DynamicMapObject* Object, const NavOffMeshConnection* FallConnection);

void AIMAP_OnDynamicMapObjectStopIdle(DynamicMapObject* Object);
void AIMAP_OnDynamicMapObjectBecomeIdle(DynamicMapObject* Object);
void AIMAP_OnWeldableObjectBecomeIdle(DynamicMapObject* Object);
void AIMAP_OnStaticObjectBecomeIdle(DynamicMapObject* Object);
void AIMAP_OnMovingObjectBecomeIdle(DynamicMapObject* Object);

// Works out how each off-mesh connection blocked by this object needs to be treated, based on how we can activate the object from that side
void AIMAP_RefreshObjectConnections(DynamicMapObject* Object);
// What does the flight graph need to know about this object where it is now? Uses NAV_FLAG_NONE for any direction where we can get past it, or activate it to
// get it out of the way. This does the same job for flying as AIMAP_RefreshObjectConnections does for the nav mesh
DynamicMapObjectFlightFlags AIMAP_GetFlightBlockingFlags(DynamicMapObject* Object);
// Blocks or unblocks the flight graph around the object to match its current state
void AIMAP_RefreshFlightObstacles(DynamicMapObject* Object);

void AIMAP_UpdateDynamicMapObjects();
void AIMAP_UpdateDynamicDoorObject(DynamicMapObject* DoorObject);
void AIMAP_UpdateDynamicTouchTriggerObject(DynamicMapObject* TriggerObject);
void AIMAP_UpdateDynamicBreakableObject(DynamicMapObject* BreakableObject);
void AIMAP_UpdateDynamicWeldableObject(DynamicMapObject* WeldableObject);
void AIMAP_UpdateDynamicPlatformObject(DynamicMapObject* PlatformObject);
void AIMAP_UpdateDynamicTrainObject(DynamicMapObject* TrainObject);
void AIMAP_UpdateDynamicButtonObject(DynamicMapObject* ButtonObject);
void AIMAP_UpdateDynamicInactiveObject(DynamicMapObject* InactiveObject);

DynamicMapObjectHandle AIMAP_TraceForDynamicObject(const Vector& TraceFrom, const Vector& TraceTo);

void AIMAP_OnTriggerActivated(DynamicMapObject* UsedObject);

DynamicMapObjectHandle AIMAP_GetDynamicObjectByEdict(const edict_t* SearchEdict);
void AIMAP_LinkDynamicMapObjectsToTriggers();
void AIMAP_LinkDynamicMapObjectsToOffMeshConnections();
void AIMAP_SetTrainStartPoints();
void AIMAP_PopulateAllConnectionsAffectedByDynamicObjects();
EAITriggerLinkType AIMAP_IsDynamicMapTriggerLinkedToObject(edict_t* TriggerObject, edict_t* TargetObject, vector<edict_t*> CheckedObjects);
void AIMAP_PopulateConnectionsAffectedByDynamicObject(DynamicMapObjectHandle& ObjectHandle);

// Returns the closest dynamic map object to the line between StartPoint and EndPoint, which is reachable by the bot's nav profile. Returns an invalid handle if there isn't one.
DynamicMapObjectHandle AIMAP_GetClosestPlatformToPoints(const NavAgentProfile* NavProfile, const Vector StartPoint, const Vector EndPoint);

// Would the object be in the way of this path node if it was at ObjectLocation? This can be its current position or one of its stop points
bool AIMAP_DoesObjectBlockPathPoint(const DynamicMapObject* Object, const Vector& ObjectLocation, const AvHAIPathNode* PathNode);

// If the object moves to its next stop, will it be out of the way of this path node? If not, there is no point activating it
bool AIMAP_WillNextStopClearPathPoint(const DynamicMapObject* Object, const AvHAIPathNode* PathNode);
// If the player is part-way through a wall climb or fall, have they already gone past this object? If so, it can't get in the way of the rest of the move
bool AIMAP_HasPlayerPassedObject(const edict_t* Player, const DynamicMapObject* Object, const AvHAIPathNode* PathNode);
// Is something moving into the way of this wall climb? If the player is already climbing, then only checks the part of the climb they have left
bool AIMAP_IsWallClimbClosing(const edict_t* Player, const AvHAIPathNode* PathNode);

DynamicMapObjectHandle AIMAP_FindObjectBlockingPathPoint(const AvHAIPathNode* PathNode, const DynamicMapObjectHandle& IgnoreObjectHandle);
std::vector<DynamicMapObjectHandle> AIMAP_FindAllObjectsBlockingPathPoint(const AvHAIPathNode* PathNode);

bool AIMAP_IsOffMeshConnectionAffectedByObject(const DynamicMapObjectHandle& TestObjectHandle, const Vector& ObjectPosition, const OffMeshConnectionHandle& ConnectionHandle);

DynamicMapObjectHandle AIMAP_GetBestTriggerForObject(const NavAgentProfile* NavProfile, const DynamicMapObjectHandle ObjectToActivateHandle, const Vector& ActivateLocation);

// Returns the floor location of a button or trigger, which is where the bot needs to stand to use it. This is not necessarily the same as the button's origin, which could be in mid-air
Vector AIMAP_GetButtonFloorLocation(const NavAgentProfile* NavProfile, const Vector UserLocation, const edict_t* ButtonEdict);
Vector AIMAP_GetNearestPlatformDisembarkPoint(const NavAgentProfile* NavProfile, const Vector& RiderPosition, const DynamicMapObjectHandle& LiftObjectHandle);
OffMeshConnectionHandle AIMAP_GetOffMeshConnectionForPlatform(const NavAgentProfile* NavProfile, const DynamicMapObjectHandle& PlatformRefHandle);
bool AIMAP_PlatformNeedsActivating(const NavAgentProfile* NavProfile, const DynamicMapObjectHandle& PlatformHandle, const Vector& EmbarkPoint, const Vector& DisembarkPoint);
bool AIMAP_GetDesiredPlatformStops(const DynamicMapObjectHandle& PlatformHandle, const Vector& EmbarkPoint, const Vector& DisembarkPoint, DynamicMapObjectStop& EmbarkStop, DynamicMapObjectStop& DisembarkStop);
bool AIMAP_CanBoardPlatform(const NavAgentProfile* NavProfile, const DynamicMapObject* Platform, const Vector& BoardingPoint, const Vector& DesiredStop);
DynamicMapObjectHandle AIMAP_GetTriggerReachableFromPlatform(const DynamicMapObjectHandle& PlatformHandle, float LiftHeight, const Vector& PlatformPosition = ZERO_VECTOR);

// Does the object get in the way of a straight-line move? ObjectLocation is the centre of the object, which can be its current position or one of its stop points
bool AIMAP_DoesObjectBlockMove(const DynamicMapObject* Object, const Vector& ObjectLocation, const Vector& MoveStart, const Vector& MoveEnd);
// Does the object get in the way of flying or swimming in a straight line? Uses the bot's full size, as unlike ground moves there is nothing else keeping it clear of the object
bool AIMAP_DoesObjectBlockFlight(const DynamicMapObject* Object, const Vector& ObjectLocation, const Vector& FlightStart, const Vector& FlightEnd, int HullIndex);
// Does the object stop us dropping down anywhere between the start and end of a fall? Takes map geometry into account, so knows if we can't go around the object
bool AIMAP_DoesObjectBlockFall(const DynamicMapObject* Object, const Vector& ObjectLocation, const Vector& FallStart, const Vector& FallEnd);
// Is the object in the way of a wall climb? Finds the gap in the map next to the ledge we're climbing to, and checks if the object is in it.
// ClimbHeight is the height we need to reach to get over any railings etc. at the top.
// If bAlreadyClimbing is true, ClimbStart is where we are on the wall right now, so everything from there up to the top counts
bool AIMAP_DoesObjectBlockClimb(const DynamicMapObject* Object, const Vector& ObjectLocation, const Vector& ClimbStart, const Vector& ClimbEnd, float ClimbHeight, bool bAlreadyClimbing = false);
bool AIMAP_IsPathBlockedByObject(const NavAgentProfile* NavProfile, const Vector StartLoc, const Vector EndLoc, const DynamicMapObject* SearchObject);

Vector AIMAP_GetTriggerFloorLocation(const NavAgentProfile* NavProfile, const DynamicMapObject* TriggerObject, const Vector& UserLocation);

void AIMAP_ForceActivateTrigger(const AvHAIPlayer* AIPlayer, const DynamicMapObject* TriggerObject);

const DynamicMapObject* AIMAP_GetObjectBlockingPathPoint(const Vector FromLocation, const Vector ToLocation, const EAINavMovementFlag MovementFlag, const float ClimbHeight, const DynamicMapObject* SearchObject, const DynamicMapObject* IgnoreObject);

// Removes all temporary obstacles from the map
void AIMAP_ApplyTempObstaclesToObject(DynamicMapObject* Object, EAINavArea Area);
void AIMAP_RemoveAllTempObstaclesFromObject(DynamicMapObject* Object);

// Clear all stored map data for the AI
void AIMAP_ClearCachedMapData();

void DEBUG_PrintObjectInfo(edict_t* OutputPlayer, const DynamicMapObjectHandle& ObjectHandle);

#endif // AVH_AI_MAP_DATA_H
