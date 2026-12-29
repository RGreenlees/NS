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

	Vector LastOpenSpace = g_vecZero;

	const edict_t* BlockedByObject = nullptr; // The dynamic map object currently stopping us from progressing along our path
	float BlockedByObjectTime = 0.0f; // When we first got stuck behind the above object
	Vector BlockedByObjectLocation = g_vecZero; // Where we were when we got stuck

	float ClimbAbortedTime = 0.0f; // When we let go of a wall because something was closing above us. 0 if we're not aborting a climb

	EAINavMoveResult MoveTo(const Vector& DesiredLocation);
	EAINavMoveResult MoveToWithoutNav(const Vector& DesiredLocation);

	// This function will make a skulk or fade leap/blink towards the target point.
	// It will also manipulate their velocity to ensure they land cleanly at the target and don't overshoot or fly off-course
	bool PerformLeapMove(const Vector& TargetPoint);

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
	bool NewRidePlatformMove(AvHAIPath* Path, const edict_t* Platform, const Vector& DesiredStop);
	bool NewPhaseGateMove(AvHAIPath* Path);
	bool NewLeapMove(AvHAIPath* Path);
	bool NewFlightMove(AvHAIPath* Path);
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
	}

	void ClearPath()
	{
		MovementTasks.clear();
	}
};

#endif