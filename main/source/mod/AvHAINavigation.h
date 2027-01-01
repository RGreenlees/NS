//
// EvoBot - Neoptolemus' Natural Selection bot, based on Botman's HPB bot template
//
// AvHAINavigation.h
//
// Handles general navigation logic for finding paths, steering adjustments and nav mesh queries
//

#pragma once

#ifndef AVH_AI_NAVIGATION_H
#define AVH_AI_NAVIGATION_H

#include <unordered_map>

#include "DetourStatus.h"
#include "DetourNavMeshQuery.h"
#include "DetourTileCache.h"

#include "AvHAIConstants.h"
#include "AvHAINavConstants.h"
#include "AvHAIMath.h"

constexpr auto MIN_PATH_RECALC_TIME = 0.33f; // How frequently can a bot recalculate its path? Default to max 3 times per second
constexpr auto MAX_BOT_STUCK_TIME = 30.0f; // How long a bot can be stuck, unable to move, before giving up and suiciding

// What should the lerk do for this movement?
enum LerkFlightBehaviour
{
	FLIGHT_DROP = 0, // Drop like a stone
	FLIGHT_GLIDE, // Hold jump to glide
	FLIGHT_FLAP // Rapidly tap jump to flap and speed up
};

enum class EAIMovementTaskType
{
	MOVE_TASK_NONE = 0,
	MOVE_TASK_MOVE,
	MOVE_TASK_USE,
	MOVE_TASK_BREAK,
	MOVE_TASK_TOUCH,
	MOVE_TASK_PICKUP,
	MOVE_TASK_WELD,
	MOVE_TASK_OBTAIN_WEAPON
};

// Bot path node. A path will be several of these strung together to lead the bot to its destination
struct AvHAIPathNode
{
	Vector FromLocation = ZERO_VECTOR; // Location to move from
	Vector FromFloorLocation = ZERO_VECTOR; // The physical floor location for the from point
	Vector FromNavMeshLocation = ZERO_VECTOR; // The from point on the nav mesh
	Vector ToLocation = ZERO_VECTOR; // Location to move to
	Vector ToFloorLocation = ZERO_VECTOR; // The physical floor location for the to point
	Vector ToNavMeshLocation = ZERO_VECTOR; // The to point on the nav mesh
	float RequiredClimbZ = 0.0f; // If climbing a up ladder or wall, how high should they aim to get before dismounting.
	EAINavMovementFlag MovementFlag = EAINavMovementFlag::NAV_FLAG_DISABLED; // Is this a ladder movement, wall climb, walk etc
	EAINavArea MovementArea = EAINavArea::NAV_AREA_NULL; // Is this a crouch area, normal walking area etc
	unsigned int FromMeshPoly = 0; // The nav mesh poly the start point resides on
	unsigned int ToMeshPoly = 0; // The nav mesh poly the end point resides on
	edict_t* MovementObject = nullptr;
	int FlightHullIndex = head_hull; // For flying and swimming, the hull which this move has been checked with
	Vector LastRecordedPosition = ZERO_VECTOR;
	float TimeSinceMovement = 0.0f; // How long the bot has been frozen in place during this move
	float TimeSinceProgressMade = 0.0f; // How long since the bot managed to make meaningful progress along this path node
	float MovementProgress = 0.0f; // How far along the path node has the bot managed to reach
	float LastUnderClimbTime = 0.0f; // During a wall-climb move, the last time the bot was "under-climbing" (i.e. an overhang)

	void Clear()
	{
		FromLocation = ZERO_VECTOR;
		ToLocation = ZERO_VECTOR;
		RequiredClimbZ = 0.0f;
		MovementFlag = EAINavMovementFlag::NAV_FLAG_DISABLED;
		MovementArea = EAINavArea::NAV_AREA_NULL;
		FromMeshPoly = 0;
		ToMeshPoly = 0;
		MovementObject = nullptr;
		FlightHullIndex = head_hull;
		LastRecordedPosition = ZERO_VECTOR;
		TimeSinceMovement = 0.0f;
		TimeSinceProgressMade = 0.0f;
		LastUnderClimbTime = 0.0f;
	}

	bool IsValidMove() const
	{
		return MovementFlag != EAINavMovementFlag::NAV_FLAG_DISABLED && MovementArea != EAINavArea::NAV_AREA_NULL;
	}

	// Returns true if this movement requires careful alignment from start to end point to avoid screwing it up
	bool IsPrecisionMove() const
	{
		switch (MovementFlag)
		{
			case EAINavMovementFlag::NAV_FLAG_WALLCLIMB:
			case EAINavMovementFlag::NAV_FLAG_LADDER:
			case EAINavMovementFlag::NAV_FLAG_JUMP:
			case EAINavMovementFlag::NAV_FLAG_FATALJUMP:
			case EAINavMovementFlag::NAV_FLAG_FALL:
			case EAINavMovementFlag::NAV_FLAG_FATALFALL:
			case EAINavMovementFlag::NAV_FLAG_LEAP:
				return true;
			default:
				return false;
		}
	}

	bool HasMovementFlag(EAINavMovementFlag CheckFlag) const
	{
		return EnumHasAnyFlags(MovementFlag, CheckFlag);
	}

	bool IsTeleportMove() const
	{
		EAINavMovementFlag TeleportFlags = (EAINavMovementFlag::NAV_FLAG_TELEPORT | EAINavMovementFlag::NAV_FLAG_PHASEGATE_TEAM1 | EAINavMovementFlag::NAV_FLAG_PHASEGATE_TEAM2);
		return HasMovementFlag(TeleportFlags);
	}
};
typedef std::vector<AvHAIPathNode> AvHAIPathList;
typedef std::vector<const AvHAIPathNode*> AvHAIPathNodeList;
typedef std::vector<AvHAIPathNode*> AvHAIMutablePathNodeList;

struct AvHAIPath
{
	AvHAIPathList PathNodes;
	AvHAIPathList FlightPathNodes;

	NavAgentProfile GeneratedWithProfile;
	Vector DesiredDestination = ZERO_VECTOR;
	EAINavMovementFlag RequiredMoveFlags = EAINavMovementFlag::NAV_FLAG_NONE;
	int32 CurrentNodeIndex = 0;
	EAINavMeshIndex UsedNavMesh = EAINavMeshIndex::NAV_MESH_INVALID;
	bool bIsPendingTermination = false;
	bool bTriedGeneratingFlightPath = false;
	bool bGeneratedFlightPath = false;
	uint32_t FlightObstacleRevision = 0; // The state of the flight graph's obstacles when we generated the flight path

	void Clear()
	{
		PathNodes.clear();
		FlightPathNodes.clear();
		GeneratedWithProfile = NavAgentProfile();
		RequiredMoveFlags = EAINavMovementFlag::NAV_FLAG_NONE;
		CurrentNodeIndex = 0;
		DesiredDestination = ZERO_VECTOR;
		UsedNavMesh = EAINavMeshIndex::NAV_MESH_INVALID;
		bIsPendingTermination = false;
		bTriedGeneratingFlightPath = false;
		bGeneratedFlightPath = false;
		FlightObstacleRevision = 0;
	}

	void ClearFlightData()
	{
		FlightPathNodes.clear();
		bTriedGeneratingFlightPath = false;
		bGeneratedFlightPath = false;
		FlightObstacleRevision = 0;
	}

	bool IsValidPath() const
	{
		return UsedNavMesh != EAINavMeshIndex::NAV_MESH_INVALID && !vIsZero(DesiredDestination) && CurrentNodeIndex < PathNodes.size() && CurrentNodeIndex >= 0;
	}

	const AvHAIPathNode* GetCurrentPathNode() const
	{
		if (!IsValidPath()) { return nullptr; }

		return &PathNodes[CurrentNodeIndex];
	}

	AvHAIPathNode* GetCurrentPathNode_Mutable()
	{
		if (!IsValidPath()) { return nullptr; }

		return &PathNodes[CurrentNodeIndex];
	}

	// Replaces every part of the path which can be flown (or swum) with a direct flight path. AgentLocation is where the bot is right now, as it could be well above the start of the path
	bool GenerateFlightPath(const Vector& AgentLocation);

	void JumpToPathNode(const AvHAIPathNode* PathNode)
	{
		if (!PathNode) { return; }

		for (int32 i = 0; i < GetPathSize(); i++)
		{
			if (PathNode == &PathNodes[i])
			{
				CurrentNodeIndex = i;
			}
		}
	}

	AvHAIPathNodeList GetFuturePathNodeList() const
	{
		AvHAIPathNodeList Result;

		for (int32 i = CurrentNodeIndex + 1; i < GetPathSize(); i++)
		{
			if (!PathNodes[i].IsValidMove()) { break; }

			Result.push_back(&PathNodes[i]);
		}

		return Result;
	}

	AvHAIPathNodeList GetCurrentPathNodeList() const
	{
		AvHAIPathNodeList Result;

		for (int32 i = CurrentNodeIndex; i < GetPathSize(); i++)
		{
			if (!PathNodes[i].IsValidMove()) { break; }

			Result.push_back(&PathNodes[i]);
		}

		return Result;
	}

	AvHAIMutablePathNodeList GetMutableFuturePathNodeList()
	{
		AvHAIMutablePathNodeList Result;

		for (int32 i = CurrentNodeIndex + 1; i < GetPathSize(); i++)
		{
			if (!PathNodes[i].IsValidMove()) { break; }

			Result.push_back(&PathNodes[i]);
		}

		return Result;
	}

	const AvHAIPathNode* GetNextPathNode() const
	{
		if (!IsValidPath()) { return nullptr; }

		if (CurrentNodeIndex + 1 < PathNodes.size())
		{
			return &PathNodes[CurrentNodeIndex + 1];
		}

		return nullptr;
	}

	const AvHAIPathNode* GetPreviousPathNode() const
	{
		if (CurrentNodeIndex == 0 || !IsValidPath()) { return nullptr; }

		if (CurrentNodeIndex - 1 < PathNodes.size())
		{
			return &PathNodes[CurrentNodeIndex - 1];
		}

		return nullptr;
	}

	const AvHAIPathNode* GetNodeAtIndex(int32 Index) const
	{
		if (Index >= PathNodes.size() || Index < 0) { return nullptr; }

		return &PathNodes[Index];
	}

	AvHAIPathNode* GetNodeAtIndex_Mutable(int32 Index)
	{
		if (Index >= PathNodes.size() || Index < 0) { return nullptr; }

		return &PathNodes[Index];
	}

	int32 GetPathSize() const
	{
		return PathNodes.size();
	}

	Vector GetStartPoint() const
	{
		if (!IsValidPath()) { return ZERO_VECTOR; }

		return PathNodes[0].FromLocation;
	}

	Vector GetFinalDestination() const
	{
		if (!IsValidPath()) { return ZERO_VECTOR; }

		return PathNodes[PathNodes.size() - 1].ToLocation;
	}

	void OnPathNodeComplete()
	{
		if (!IsValidPath()) { return; }

		if (bIsPendingTermination)
		{
			Clear();
			return;
		}

		if (CurrentNodeIndex < GetPathSize() - 1)
		{
			CurrentNodeIndex++;
		}
	}

	bool HasRequiredFlag(EAINavMovementFlag CheckFlag) const
	{
		return EnumHasAnyFlags(RequiredMoveFlags, CheckFlag);
	}
};

struct AvHAIMoveTask
{
	EAIMovementTaskType TaskType = EAIMovementTaskType::MOVE_TASK_NONE;
	Vector TaskStartLocation = ZERO_VECTOR;
	Vector TaskLocation = ZERO_VECTOR;
	Vector CoreTaskDestination = ZERO_VECTOR;
	const NavAgentProfile* NavProfile = nullptr;
	AvHAIPathNode RelatedPathData;
	const edict_t* TaskTarget = NULL;
	const edict_t* SecondaryTarget = NULL;
	const edict_t* TriggerToActivate = NULL;
	AvHAIPath TaskPath;
	bool bTaskComplete = false;
	EAIWeaponId WeaponToObtain = EAIWeaponId::WEAPON_INVALID;

	void Clear()
	{
		TaskPath.Clear();
		NavProfile = nullptr;
		TaskType = EAIMovementTaskType::MOVE_TASK_NONE;
		RelatedPathData.Clear();
		TaskStartLocation = ZERO_VECTOR;
		TaskLocation = ZERO_VECTOR;
		TaskTarget = NULL;
		SecondaryTarget = NULL;
		TriggerToActivate = NULL;
		bTaskComplete = false;
		WeaponToObtain = EAIWeaponId::WEAPON_INVALID;
	}

	void ClearPath()
	{
		TaskPath.Clear();
	}

	bool HasPath(const Vector DesiredDestination = ZERO_VECTOR) const
	{
		const bool bHasPath = TaskPath.IsValidPath();

		if (!bHasPath) { return false; }

		if (!vIsZero(DesiredDestination))
		{
			if (!vEquals(DesiredDestination, TaskPath.DesiredDestination, 5.0f))
			{
				return false;
			}
		}

		return true;
	}

	bool IsValid() const
	{
		return TaskType != EAIMovementTaskType::MOVE_TASK_NONE;
	}
};
typedef std::vector<AvHAIMoveTask> AIMoveTaskList;

bool AINAV_IsPointDirectlyReachable(const NavAgentProfile* NavProfile, const Vector& FromLocation, const Vector& ToLocation, Vector MaxAcceptableExtents = DefaultReachableExtents);
bool AINAV_IsPointReachable(const NavAgentProfile* NavProfile, const Vector& FromLocation, const Vector& ToLocation, float MaxAcceptableDistance = max_ai_use_reach, Vector* ClosestPoint = nullptr);
Vector AINAV_FindClosestNavigablePointTo(const NavAgentProfile* NavProfile, const Vector& FromLocation, const Vector& ToLocation);

AvHPlayer* AINAV_GetPlayerRidingOnBot(const edict_t* AIPlayer);

bool AINAV_CheckMapObjectForMovementTasks(const NavAgentProfile* NavProfile, const AvHAIPathNode* ImpactedPathNode, const edict_t* ImpactingObject, AvHAIMoveTask& NewMoveTask);
bool AINAV_CheckPlatformForMovementTasks(const NavAgentProfile* NavProfile, const AvHAIPathNode* ImpactedPathNode, const edict_t* Platform, AvHAIMoveTask& NewMoveTask);

Vector AINAV_GetLadderMountPoint(const edict_t* MountLadder, const Vector StartPoint);
// Finds the point next to the ladder where a skulk can climb down it, i.e. the side of the ladder which isn't blocked by the floor we're starting from
Vector AINAV_GetLadderDescentPoint(const edict_t* Ladder, const AvHAIPathNode* PathNode);
// Can we get down this ladder by just walking off the edge and falling? False if we have to move sideways to get on or off the ladder
bool AINAV_CanFallDownLadder(const AvHAIPathNode* PathNode);

Vector AINAV_AdjustPointForPathfinding(const NavAgentProfile* NavProfile, const Vector& Point);

bool AINAV_FindFlightPathClosestToPoint(const NavAgentProfile* NavProfile, const Vector FromLocation, const Vector ToLocation, AvHAIPath* ResultPath, float MaxAcceptableDistance);
bool AINAV_FindPathClosestToPoint(const NavAgentProfile* NavProfile, const Vector FromLocation, const Vector ToLocation, AvHAIPath* ResultPath, float MaxAcceptableDistance);
int32 AINAV_FindCoarsePathClosestToPoint(const NavAgentProfile* NavProfile, const Vector FromLocation, const Vector ToLocation, dtPolyRef* PolyPath, int32 MaxPathSize = MAX_PATH_POLY);
void AINAV_AdjustPathForFlight(AvHAIPath* Path);

edict_t* AINAV_GetMovementObjectForPathNode(const NavAgentProfile* NavProfile, AvHAIPathNode* PathNode);

Vector AINAV_FindNewPathStartPoint(const NavAgentProfile* NavProfile, const AvHAIPath* ExistingPath, const Vector& DesiredStartPoint, const Vector& Destination);


bool AINAV_AddTriggerMovementTask(const NavAgentProfile* NavProfile, const Vector& StartPoint, const Vector& DesiredEndPoint, const edict_t* Trigger, const edict_t* TriggerTarget, AvHAIMoveTask& NewTask);
bool AINAV_AddPickupMovementTask(const NavAgentProfile* NavProfile, const Vector& StartPoint, const edict_t* ThingToPickup, const edict_t* TriggerTarget, AvHAIMoveTask& NewTask, const AvHAIPathNode* RelevantMoveInfo = nullptr);
bool AINAV_AddMoveMovementTask(const NavAgentProfile* NavProfile, const Vector& StartPoint, const Vector& MoveLocation, const edict_t* TriggerTarget, AvHAIMoveTask& NewTask, const AvHAIPathNode* RelevantMoveInfo = nullptr);
bool AINAV_AddTouchMovementTask(const NavAgentProfile* NavProfile, const Vector& StartPoint, const edict_t* EntityToTouch, const edict_t* TriggerTarget, AvHAIMoveTask& NewTask, const AvHAIPathNode* RelevantMoveInfo = nullptr);
bool AINAV_AddUseMovementTask(const NavAgentProfile* NavProfile, const Vector& StartPoint, const edict_t* EntityToUse, const edict_t* TriggerTarget, AvHAIMoveTask& NewTask, const AvHAIPathNode* RelevantMoveInfo = nullptr);
bool AINAV_AddBreakMovementTask(const NavAgentProfile* NavProfile, const Vector& StartPoint, const edict_t* EntityToBreak, const edict_t* TriggerTarget, AvHAIMoveTask& NewTask, const AvHAIPathNode* RelevantMoveInfo = nullptr);
bool AINAV_AddWeldMovementTask(const NavAgentProfile* NavProfile, const Vector& StartPoint, const edict_t* EntityToWeld, const edict_t* TriggerTarget, AvHAIMoveTask& NewTask, const AvHAIPathNode* RelevantMoveInfo = nullptr);
bool AINAV_AddObtainWeaponMovementTask(const NavAgentProfile* NavProfile, const Vector& StartPoint, const edict_t* ArmoryEdict, EAIWeaponId DesiredWeaponType, const edict_t* TriggerTarget, AvHAIMoveTask& NewTask, const AvHAIPathNode* RelevantMoveInfo = nullptr);

bool AINAV_IsPathPointComplete(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* CurrentPathNode, const AvHAIPathNode* NextPathNode);
bool AINAV_IsWalkMoveComplete(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* CurrentPathNode, const AvHAIPathNode* NextPathNode);
bool AINAV_IsFallMoveComplete(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* CurrentPathNode, const AvHAIPathNode* NextPathNode);
bool AINAV_IsLiftMoveComplete(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* CurrentPathNode, const AvHAIPathNode* NextPathNode);
bool AINAV_IsWallClimbMoveComplete(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* CurrentPathNode, const AvHAIPathNode* NextPathNode);
bool AINAV_IsJumpMoveComplete(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* CurrentPathNode, const AvHAIPathNode* NextPathNode);
bool AINAV_IsLadderMoveComplete(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* CurrentPathNode, const AvHAIPathNode* NextPathNode);
bool AINAV_IsObstacleMoveComplete(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* CurrentPathNode, const AvHAIPathNode* NextPathNode);
bool AINAV_IsPhaseGateMoveComplete(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* CurrentPathNode, const AvHAIPathNode* NextPathNode);
bool AINAV_IsWallClimbMoveComplete(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* CurrentPathNode, const AvHAIPathNode* NextPathNode);
bool AINAV_IsTeleportMoveComplete(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* CurrentPathNode, const AvHAIPathNode* NextPathNode);
bool AINAV_IsFlyMoveComplete(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* CurrentPathNode, const AvHAIPathNode* NextPathNode);

bool AINAV_IsOffPathNode(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* PathNode);
bool AINAV_IsOffFlyNode(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* PathNode);
bool AINAV_IsOffWalkNode(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* PathNode);
bool AINAV_IsOffLadderNode(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* PathNode);
// Can the bot get to the bottom of the fall (or at least further down) by carrying on towards the end point from where they are now?
bool AINAV_CanContinueFall(const edict_t* AIPlayer, const AvHAIPathNode* PathNode);
bool AINAV_IsOffFallNode(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* PathNode);
bool AINAV_IsOffJumpNode(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* PathNode);
bool AINAV_IsOffPlatformNode(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* PathNode);
bool AINAV_IsOffPhaseGateNode(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* PathNode);
bool AINAV_IsOffTeleportNode(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* PathNode);
bool AINAV_IsOffWallClimbNode(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* PathNode);

Vector AINAV_GetFurthestVisiblePointOnPath(const Vector& ViewerLocation, const Vector& DesiredMoveDirection, const AvHAIPath* Path);

bool AINAV_TraceMovementSegment(const Vector StartTrace, const Vector EndTrace, const enum_hull Hull, edict_t* IgnoreEdict, TraceResult& HitResult, bool& bHitMovementStructure);
bool AINAV_TraceMovementSegment(const Vector MoveOrigin, const Vector Direction, float TraceDistance, const enum_hull Hull, edict_t* IgnoreEdict);

// From the given start point, determine how high up the bot needs to climb to get to climb end. Will allow the bot to climb over railings
float AINAV_FindZHeightForClimb(const Vector ClimbStart, const Vector ClimbEnd, const int HullNum);

void AINAV_DrawPath(edict_t* OutputPlayer, const AvHAIPath* Path, float DrawTime = 0.0f);

char* UTIL_MovementTaskTypeToChar(const EAIMovementTaskType TaskType);


#endif // BOT_NAVIGATION_H

