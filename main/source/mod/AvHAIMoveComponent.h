//
// EvoBot - Neoptolemus' Natural Selection bot, based on Botman's HPB bot template
//
// AvHAIMoveComponent.h
//
// Handles specific movement logic for the bot, including path following and movement task management
//

#pragma once

#ifndef AVH_AI_MOVE_COMPONENT_H
#define AVH_AI_MOVE_COMPONENT_H

#include "AvHPlayer.h"
#include "AvHAIConstants.h"
#include "AvHAINavConstants.h"
#include "AvHAIMath.h"
#include "AvHAITactical.h"
#include "AvHAINavigation.h"
#include "AvHAIMapData.h"

enum class EAIMovementTraceType
{
	HEAD_CENTER = 0,
	HEAD_LEFT,
	HEAD_RIGHT,
	ORIGIN_CENTER,
	ORIGIN_LEFT,
	ORIGIN_RIGHT,
	LOWER_CENTER,
	LOWER_LEFT,
	LOWER_RIGHT
};

enum class EAILeapMoveAction
{
	Nothing,    // Trajectory is on-target; let gravity finish the landing
	Accelerate, // Falling short slightly; hold forward for GoldSrc air acceleration
	Brake,      // Overshooting slightly; hold opposite direction to air-brake
	Leap        // Falling short significantly (or launching from ground); trigger Leap/Blink
};

struct AvHAIMovementInput
{
	float			ForwardMove = 0.0f;
	float			SideMove = 0.0f;
	float			UpMove = 0.0f;
	int				Button = 0;
	int				Impulse = 0;
	Vector			RequiredLookLocation = g_vecZero; // Where the bot MUST look to complete this movement (e.g. look up on ladder)
	EAIWeaponId		RequiredMovementWeapon = EAIWeaponId::WEAPON_INVALID; // Always takes priority over the combat weapon as it's needed for movement
	Vector			DesiredMoveDirection = g_vecZero;
	Vector			VelocityOverride = g_vecZero; // Used to force a bot's velocity to a particular direction/magnitude for "cheating" moves
	bool			bSnapView = false; // For this frame, should the bot forcefully snap its view to the target position?
	bool			bShouldWalk = false;
	bool			bShouldCrouch = false;
	float			LastFlapTime = 0.0f; // How long ago did a lerk last flap their wings?

	void Clear()
	{
		ForwardMove = 0.0f;
		SideMove = 0.0f;
		UpMove = 0.0f;
		Button = 0;
		DesiredMoveDirection = g_vecZero;
		RequiredLookLocation = g_vecZero;
		RequiredMovementWeapon = EAIWeaponId::WEAPON_INVALID;
		VelocityOverride = g_vecZero;
		bShouldWalk = false;
		bShouldCrouch = false;
		bSnapView = false;
	}

	void ClearMovementOutputs()
	{
		ForwardMove = 0.0f;
		SideMove = 0.0f;
		UpMove = 0.0f;
	}

	void GenerateMovementOutputs(const Vector& CurrentViewAngles, float MaxSpeed);
};

// The different ways a bot can move when it isn't using the nav mesh
enum class EAIBlindMoveType
{
	BLIND_MOVE_WALK = 0,
	BLIND_MOVE_CROUCH,
	BLIND_MOVE_FALL,
	BLIND_MOVE_JUMP,
	BLIND_MOVE_CLIMB
};

enum class EAIBlindMoveState
{
	BLIND_STATE_DIRECT = 0,	// Heading straight for the destination
	BLIND_STATE_SEARCHING,	// Something is in the way, working out how to get past it
	BLIND_STATE_FOLLOWING,	// Following the route we found
	BLIND_STATE_NOROUTE		// Couldn't find a way to get any closer
};

constexpr int kMaxBlindMoveNodes = 512; // Max places to consider in a single search
constexpr int kMaxBlindMoveSteps = 64; // Max steps in a finished route
constexpr int kMaxBlockedBlindMoveSteps = 4; // How many failed steps to remember

// A blind move step is a point the actual generated "path" that the bot has figured out by feeling its way through the environment
struct AvHAIBlindMoveStep
{
	Vector Location = g_vecZero; // Where our feet should end up
	EAIBlindMoveType MoveType = EAIBlindMoveType::BLIND_MOVE_WALK;
	bool bIsOnBase = false; // Is this on top of the same lift or train we started on? If so, it moves with it
};

// A blind move node is essentially a test point. They are generated outwards from the bot as it tries to "feel" the way ahead.
// If a node becomes part of the planned route, a AvHAIBlindMoveStep is created from it.
struct AvHAIBlindMoveNode
{
	AvHAIBlindMoveStep Step;
	int GridX = 0;
	int GridY = 0;
	int Parent = -1;
	float Cost = 0.0f;
	float Heuristic = 0.0f;
	bool bIsClosed = false;
};

// Everything the bot needs to remember when finding its way "blind" without the nav mesh. The search is spread across several frames for performance.
struct AvHAIBlindMoveInfo
{
	EAIBlindMoveState State = EAIBlindMoveState::BLIND_STATE_DIRECT;
	Vector Destination = g_vecZero;
	float LastMoveTime = 0.0f; // When MoveToWithoutNav was last called

	float LastDirectCheckTime = 0.0f;
	bool bDirectMoveClear = false; // Can we go straight there?
	bool bDirectMoveStarts = false; // Can we at least take a step in the right direction?
	bool bDirectMoveCrouch = false; // Do we need to duck right now to go straight there?
	bool bNeedsSearch = false; // Search for a route even if it looks like we could go straight there
	Vector LastProgressLocation = g_vecZero;
	float LastProgressTime = 0.0f;

	edict_t* BaseEdict = nullptr; // The lift or train we were on when we started searching
	Vector BaseOrigin = g_vecZero; // And where it was at the time

	AvHAIBlindMoveNode Nodes[kMaxBlindMoveNodes];
	int NumNodes = 0;
	int NumExpanded = 0;
	int BestNode = 0;
	int ExpandingNode = -1;
	int ExpandingDirection = 0;

	AvHAIBlindMoveStep Steps[kMaxBlindMoveSteps];
	int NumSteps = 0;
	int CurrentStep = 0;
	float StepStartTime = 0.0f;
	Vector StepFromLocation = g_vecZero;
	AvHAIPath ClimbPath; // Lets us use the regular wall climbing logic

	AvHAIBlindMoveStep BlockedSteps[kMaxBlockedBlindMoveSteps]; // Steps which looked possible but weren't
	int NumBlockedSteps = 0;
	float RetryTime = 0.0f;

	float LastTraceTime = 0.0f;
	int TracesThisFrame = 0;
	int TotalTraces = 0;
	int SearchFrames = 0;

	void Reset()
	{
		State = EAIBlindMoveState::BLIND_STATE_DIRECT;
		LastDirectCheckTime = 0.0f;
		bDirectMoveClear = false;
		bDirectMoveStarts = false;
		bDirectMoveCrouch = false;
		bNeedsSearch = false;
		LastProgressLocation = g_vecZero;
		LastProgressTime = 0.0f;
		BaseEdict = nullptr;
		NumNodes = 0;
		ExpandingNode = -1;
		NumSteps = 0;
		CurrentStep = 0;
		NumBlockedSteps = 0;
		ClimbPath.Clear();
	}
};

// Contains the bot's current navigation info, such as current path
struct AvHAIMoveComponent
{
	struct AvHAIPlayer* OwningAIPlayer = nullptr;
	unsigned int CurrentPoly = 0; // Which nav mesh poly the bot is currently on

	float LandedTime = 0.0f; // When the bot last landed after a fall/jump.
	float AirTime = 0.0f; // How long the bot has been in the air
	bool bHasAttemptedJump = false; // Last frame, the bot tried a jump. If the bot is still on the ground, it probably tried to jump in a vent or something

	NavAgentProfile NavProfile;

	AIMoveTaskList MovementTasks;

	AvHAIMovementInput NextFrameMovementInput;

	bool bIsTravelLeaping = false; // Are we still carrying speed from a leap, blink or hop in PerformTravelLeap?
	float NextTravelLeapCheckTime = 0.0f; // When to next check if there is room to leap, if there wasn't last time

	Vector LastOpenSpace = g_vecZero;

	const edict_t* BlockedByObject = nullptr; // The dynamic map object currently stopping us from progressing along our path
	float BlockedByObjectTime = 0.0f; // When we first got stuck behind the above object
	Vector BlockedByObjectLocation = g_vecZero; // Where we were when we got stuck

	float ClimbAbortedTime = 0.0f; // When we let go of a wall because something was closing above us. 0 if we're not aborting a climb

	EAINavMoveResult MoveTo(const Vector& DesiredLocation);

	AvHAIBlindMoveInfo BlindMove; // Used by MoveToWithoutNav, tracks and follows paths generated on-the-fly through "feeling" around the nearby area.

	// Moves to the destination without using the nav mesh. Goes straight there if it can, otherwise it feels its way around, over or under whatever is in the way.
	// Returns NAV_MOVE_STUCK if there is no way to get any closer.
	EAINavMoveResult MoveToWithoutNav(const Vector& DesiredLocation);

	// How many more traces can this bot use this frame?
	int GetRemainingBlindMoveTraces() const;

	// Traces using the player's collision hull, but using the location of their feet. Returns true if nothing was hit.
	bool BlindMoveTrace(const Vector& FromFeet, const Vector& ToFeet, bool bCrouching, bool bCheckStructures, TraceResult& HitResult);
	bool BlindMoveFindFloor(const Vector& Feet, float MaxDrop, bool bCrouching, AvHAIBlindMoveStep& OutStep);
	bool BlindMoveOverObstacle(const Vector& FromFeet, const Vector& MoveDelta, float RaiseHeight, float MaxDrop, bool bCrouching, AvHAIBlindMoveStep& OutStep);

	// Works out if and how the bot can move a short distance from the given location. Returns false if it can't be done.
	bool EvaluateBlindMoveStep(const Vector& FromFeet, const Vector& MoveDir, float MoveDistance, bool bGroundMovesOnly, AvHAIBlindMoveStep& OutStep, float& OutCost);

	void GatherBlindMoveStructures(const Vector& Location);
	bool IsAtBlindMoveDestination(const Vector& FootLocation, const Vector& Destination, float MaxDistance) const;

	// Nudges the location upwards if it's slightly inside the floor. Returns false if we're too far inside something for that to help
	bool FindBlindMoveStart(Vector& Feet);
	void CheckDirectBlindMove(const Vector& FootLocation, const Vector& Destination);
	float GetBlindMoveHeuristic(const Vector& FootLocation, const Vector& Destination) const;
	void StartBlindMoveSearch(const Vector& FootLocation);

	// This is the main function for "feeling" out a blind path for the bot to follow
	void ProgressBlindMoveSearch();
	// Called once either a blind path to the destination is reached, or we run out of search time. If the latter, create a path to wherever we managed to get to,
	// and we will start the process again once we reach that point.
	void FinishBlindMoveSearch(bool bReachedDestination);
	bool IsBlindMoveStepBlocked(const AvHAIBlindMoveStep& Step) const;
	void StartNextBlindMoveStep(int StepIndex);
	bool HasReachedBlindMoveStep(const AvHAIBlindMoveStep& Step, const Vector& StepLocation) const;
	// Once we have a blind path, this will make us follow it, similar to FollowPath below for regular movement
	void FollowBlindMoveRoute();

	// Checks if we can go straight to the destination, and searches for a way around if not
	void UpdateBlindMoveRoute(const Vector& FootLocation, const Vector& Destination);

	// Looks where we're going, and keeps us from bumping into other players on the way
	void ApplyBlindMoveLookAndAvoidance(const Vector& Destination, const Vector& CurrentMoveTarget, bool bIsGroundMove);

	// Where to stand on a platform. Usually the centre, unless there is something in the way (e.g. a pillar the platform wraps around)
	Vector GetPlatformStandLocation(const edict_t* Platform) const;

	// This function will make a skulk or fade leap/blink towards the target point.
	// It will also manipulate their velocity to ensure they land cleanly at the target and don't overshoot or fly off-course
	bool PerformLeapMove(const Vector& TargetPoint);

	// Makes a skulk or fade leap/blink along the path to get around faster, if there is room and energy to spare. This is optional: if it does nothing then the bot just runs.
	// Unlike PerformLeapMove, it isn't trying to land on an exact spot. It keeps as much speed as possible, and hops when landing so the speed isn't lost to friction.
	void PerformTravelLeap(const AvHAIPath* Path);

	// How far along the path can we stay in mid-air? Returns the index of the last simple ground move before something trickier, or -1 if there aren't any.
	int32 GetTravelLeapFinalNode(const AvHAIPath* Path) const;

	// How far is left to go along the path until the end of the above node?
	float GetTravelLeapRunway(const AvHAIPath* Path) const;

	// Predicts where we'd land if we jumped or leapt right now and followed the path in mid-air. Returns false if we'd hit a wall, or land somewhere we shouldn't.
	// bIsCrawling makes it less fussy, for fades in vents. Crawling is so slow that even bumping into the walls is quicker.
	bool FindTravelLeapLanding(const AvHAIPath* Path, const Vector& LaunchVelocity, bool bIsCrawling, float& OutAirTime, float& OutDistance) const;

	EAINavMoveResult FollowPath(AvHAIPath* Path);
	bool NextMove(AvHAIPath* Path);
	bool NextSwimMove(AvHAIPath* Path);

	EAINavMoveResult ProgressMovementTasks();
	AvHAIMoveTask* GetCurrentMoveTask();

	void CheckGroundMoveStuckAndReact(AvHAIPath* Path);
	void CheckFallMoveStuckAndReact(AvHAIPath* Path);
	void CheckJumpMoveStuckAndReact(AvHAIPath* Path);
	void CheckLadderMoveStuckAndReact(AvHAIPath* Path);
	void CheckWallClimbMoveStuckAndReact(AvHAIPath* Path);
	void CheckFlightStuckAndReact(AvHAIPath* Path);

	bool NewGroundMove(AvHAIPath* Path);
	bool NewFallMove(AvHAIPath* Path);
	bool NewJumpMove(AvHAIPath* Path);
	bool NewLadderMove(AvHAIPath* Path);
	bool NewMountLadderMove(AvHAIPath* Path);
	bool NewClimbUpLadderMove(AvHAIPath* Path);
	bool NewClimbDownLadderMove(AvHAIPath* Path);
	bool NewSkulkClimbDownLadderMove(AvHAIPath* Path);
	bool NewPlatformMove(AvHAIPath* Path);
	bool NewBoardPlatformMove(AvHAIPath* Path, const edict_t* Platform);

	// Waits for the platform to arrive at a safe distance, backing up first if we're in the way of it
	bool WaitForPlatformMove(AvHAIPath* Path, const DynamicMapObject* Platform);

	// Will the platform hit someone standing here on its way to the next stop? Clearance is how far to stay away from it, measured from the centre of the player.
	bool IsInPlatformPath(const DynamicMapObject* Platform, const Vector& FootLocation, float Clearance) const;

	// Where to wait for the platform. This is the embark point, or the closest place to it which is out of the platform's way.
	Vector GetPlatformWaitLocation(const DynamicMapObject* Platform, const Vector& EmbarkLocation) const;

	bool NewRidePlatformMove(AvHAIPath* Path, const edict_t* Platform, const Vector& DesiredStop);
	bool NewPhaseGateMove(AvHAIPath* Path);
	bool NewTeleportMove(AvHAIPath* Path);
	bool NewLeapMove(AvHAIPath* Path);
	bool NewFlightMove(AvHAIPath* Path);
	void FlyTowards(const Vector& Destination);
	bool NewSwimMove(AvHAIPath* Path);
	bool NewWallClimbMove(AvHAIPath* Path);
	bool NewBlinkClimbMove(AvHAIPath* Path);

	bool IsMovementTaskComplete(const AvHAIMoveTask* Task);
	bool IsMoveMovementTaskComplete(const AvHAIMoveTask* Task);
	bool IsPickupMovementTaskComplete(const AvHAIMoveTask* Task);
	bool IsTouchMovementTaskComplete(const AvHAIMoveTask* Task);
	bool IsUseMovementTaskComplete(const AvHAIMoveTask* Task);
	bool IsBreakMovementTaskComplete(const AvHAIMoveTask* Task);
	bool IsWeldMovementTaskComplete(const AvHAIMoveTask* Task);
	bool IsObtainWeaponMovementTaskComplete(const AvHAIMoveTask* Task);

	void AddMovementTask(AvHAIMoveTask& NewTask);

	// Checks the bot's current path and sees if there are any necessary movement tasks to progress (e.g. press button, break something)
	// Returns true if a movement task was required and added.
	bool CheckAndAddRequiredMovementTasks(const AvHAIPath* Path, const AvHAIMoveTask* CurrentMoveTask, AvHAIMoveTask& NewMoveTask);

	// Failsafe: if the bot has been stuck behind an object for too long without finding a way to move it, then activate it remotely
	// Let go of the wall, and then find a new path once we've landed
	EAINavMoveResult ProgressAbortedClimb(AvHAIPath* Path);

	// Finds a new path to the same destination from wherever we are now, including the flight path if we can fly or are swimming
	bool RegeneratePath(AvHAIPath* Path);

	void CheckBlockedByObjectAndReact(const AvHAIPath* Path, const std::vector<DynamicMapObjectHandle>& BlockingObjectHandles);

	void RemoveMovementTask(const AvHAIMoveTask* Task);

	void HandlePlayerAvoidance(const AvHAIPathNode* CurrentPathNode);
	void HandleGroundPlayerAvoidance(const AvHAIPathNode* CurrentPathNode);
	void HandleLadderPlayerAvoidance(const AvHAIPathNode* CurrentPathNode);

	EAINavMoveResult ProgressMoveTask(AvHAIMoveTask* MoveTask);
	EAINavMoveResult ProgressBreakTask(AvHAIMoveTask* MoveTask);
	EAINavMoveResult ProgressUseTask(AvHAIMoveTask* MoveTask);
	EAINavMoveResult ProgressWeldTask(AvHAIMoveTask* MoveTask);
	EAINavMoveResult ProgressObtainWeaponTask(AvHAIMoveTask* MoveTask);

	EAIWeaponId GetMarineBestWeaponForBreakTask(const AvHAIMoveTask* BreakTask) const;
	EAIWeaponId GetSkulkBestWeaponForBreakTask(const AvHAIMoveTask* BreakTask) const;
	EAIWeaponId GetFadeBestWeaponForBreakTask(const AvHAIMoveTask* BreakTask) const;
	EAIWeaponId GetBestWeaponForBreakTask(const AvHAIMoveTask* BreakTask) const;

	EAIWeaponId GetRequiredMoveWeapon() const { return NextFrameMovementInput.RequiredMovementWeapon; }
	Vector GetVelocityOverride() const { return NextFrameMovementInput.VelocityOverride; }
	int GetMovementButtonInputs() const { return NextFrameMovementInput.Button; }
	float GetForwardInputAxis() const { return NextFrameMovementInput.ForwardMove; }
	float GetSideInputAxis() const { return NextFrameMovementInput.SideMove; }
	float GetVerticalInputAxis() const { return NextFrameMovementInput.UpMove; }

	void GenerateMovementInputs(const Vector& CurrentViewAngles, float MaxSpeed);
	void ClearMovementInputs();

	bool EvaluateShouldLeap(const Vector& TargetPosition, Vector& OutAimDirection);

	// Returns true once the current move is successfully aborted
	bool CanAbortCurrentMove();

	inline Vector GetRequiredLookTarget() const { return NextFrameMovementInput.RequiredLookLocation; }
	bool HasRequiredLookTarget() const { return !vIsZero(NextFrameMovementInput.RequiredLookLocation); }
	bool RequiresSnapView() const { return NextFrameMovementInput.bSnapView; }

	void Initialize(AvHAIPlayer* NewOwningAIPlayer);

	void Reset()
	{
		MovementTasks.clear();
		BlockedByObject = nullptr;
		ClimbAbortedTime = 0.0f;
		bIsTravelLeaping = false;
		NextTravelLeapCheckTime = 0.0f;
		BlindMove.Reset();
	}

	void ClearPath()
	{
		MovementTasks.clear();
	}
};

#endif