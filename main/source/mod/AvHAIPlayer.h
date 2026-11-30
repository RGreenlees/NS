#pragma once

#ifndef AVH_AI_PLAYER_H
#define AVH_AI_PLAYER_H

#include "AvHPlayer.h"
#include "AvHAIConstants.h"
#include "AvHAINavConstants.h"
#include "AvHAIMath.h"
#include "AvHAITactical.h"
#include "AvHAINavigation.h"
#include "AvHAIMoveComponent.h"

// These define the bot's view frustum sides
#define FRUSTUM_PLANE_TOP 0
#define FRUSTUM_PLANE_BOTTOM 1
#define FRUSTUM_PLANE_LEFT 2
#define FRUSTUM_PLANE_RIGHT 3
#define FRUSTUM_PLANE_NEAR 4
#define FRUSTUM_PLANE_FAR 5

static const float BOT_FOV = 100.0f;  // Bot's field of view;
static const float BOT_MAX_VIEW = 9999.0f; // Bot's maximum view distance;
static const float BOT_MIN_VIEW = 5.0f; // Bot's minimum view distance;
static const float BOT_ASPECT_RATIO = 1.77778f; // Bot's view aspect ratio, 1.333333 for 4:3, 1.777778 for 16:9, 1.6 for 16:10;

static const float f_fnheight = 2.0f * tan((BOT_FOV * 0.0174532925f) * 0.5f) * BOT_MIN_VIEW;
static const float f_fnwidth = f_fnheight * BOT_ASPECT_RATIO;

static const float f_ffheight = 2.0f * tan((BOT_FOV * 0.0174532925f) * 0.5f) * BOT_MAX_VIEW;
static const float f_ffwidth = f_ffheight * BOT_ASPECT_RATIO;

enum class EAICombatStrategy
{
	COMBAT_STRATEGY_IGNORE = 0, // Don't engage this enemy
	COMBAT_STRATEGY_AMBUSH,		// Set up an ambush for this enemy
	COMBAT_STRATEGY_RETREAT,	// Retreat and find health
	COMBAT_STRATEGY_SKIRMISH,	// Maintain distance, whittle down their health from range and generally be a pain the arse
	COMBAT_STRATEGY_ATTACK		// Attack the enemy
};

struct AvHAIViewInfo
{
	Vector DesiredLookTarget = g_vecZero;
	bool bSnapView = false;

	Vector InterpolatingViewTarget = g_vecZero;
	Vector CurrentInterpolatedView = g_vecZero;
	float LastTargetTrackUpdate = 0.0f; // Add a delay to how frequently a bot can track a target's movements
	float ViewInterpolationSpeed = 0.0f; // How fast should the bot turn its view for this interpolated movement? Depends on distance to turn
	float ViewInterpStartedTime = 0.0f; // Used for interpolation

	float ViewUpdateRate = 0.2f; // How frequently the bot can react to new sightings of enemies etc.
	float LastViewUpdateTime = 0.0f; // Used to throttle view updates based on ViewUpdateRate

	AvHBotViewFrustumPlane ViewFrustumPlanes[6]; // Bot's view frustum. Essentially, their "screen" for determining visibility of stuff
};

// Pending message a bot wants to say. Allows for a delay in sending a message to simulate typing, or prevent too many messages on the same frame
struct AvHAIBotMsg
{
	char Message[64]; // Message to send
	float SendTime = 0.0f; // When the bot should send this message
	bool bIsPending = false; // Represents a valid pending message
	bool bIsTeamSay = false; // Is this a team-only message?
};
typedef std::vector<AvHAIBotMsg> AvHAIPendingMessageList;

struct AvHAIGuardInfo
{
	Vector GuardLocation = g_vecZero; // The central guard location, bot will not stray further than GuardRadius from this position, and will always ensure they have LOS to it
	Vector GuardStandPosition = g_vecZero; // Where the bot should stand to guard position (moves around a bit)
	std::vector<Vector> GuardPoints; // All potential areas to watch that an enemy could approach from
	int NumGuardPoints = 0; // How many watch areas there are for the current location
	Vector GuardLookLocation = g_vecZero; // Which area are we currently watching?
	float GuardRadius = 0.0f; // The bot will randomly shift around within this radius. 0.0 means stay fixed to the guard location and don't move.
	float GuardStartLookTime = 0.0f; // When did we start watching the current area?
	float ThisGuardLookTime = 0.0f; // How long should we watch this area for?
	float ThisGuardStandTime = 0.0f; // How long should we watch this area for?
	float GuardStartStandTime = 0.0f; // How long should we watch this area for?
};

// Bot skill settings. Affects things like aim accuracy and speed.
struct AvHAISkillLevel
{
	float marine_bot_reaction_time = 0.2f; // How quickly the bot will react to seeing an enemy
	float marine_bot_aim_skill = 0.5f; // How quickly the bot can lock on to an enemy
	float marine_bot_motion_tracking_skill = 0.5f; // How well the bot can follow an enemy target's motion
	float marine_bot_view_speed = 1.0f; // How fast a bot can spin its view to aim in a given direction
	float alien_bot_reaction_time = 0.2f; // How quickly the bot will react to seeing an enemy
	float alien_bot_aim_skill = 0.5f; // How quickly the bot can lock on to an enemy
	float alien_bot_motion_tracking_skill = 0.5f; // How well the bot can follow an enemy target's motion
	float alien_bot_view_speed = 0.5f; // How fast a bot can spin its view to aim in a given direction
};

// A bot task is a goal the bot wants to perform, such as attacking a structure, placing a structure etc. NOT USED BY COMMANDER
struct AvHAIPlayerTask
{
	EAITaskType TaskType = EAITaskType::TASK_NONE; // Task Type (e.g. build, attack, defend, heal etc)
	Vector TaskLocation = g_vecZero; // Task location, if task needs one (e.g. where to place structure for TASK_BUILD)
	edict_t* TaskTarget = nullptr; // Reference to a target, if task needs one (e.g. TASK_ATTACK)
	edict_t* TaskSecondaryTarget = nullptr; // Secondary target, if task needs one (e.g. TASK_REINFORCE)
	EAIStructureType StructureType = EAIStructureType::STRUCTURE_NONE; // For Gorges, what structure to build (if TASK_BUILD)
	float TaskStartedTime = 0.0f; // When the bot started this task. Helps time-out if the bot gets stuck trying to complete it
	bool bIssuedByCommander = false; // Was this task issued by the commander? Top priority if so
	bool bTargetIsPlayer = false; // Is the TaskTarget a player?
	bool bTaskIsUrgent = false; // Determines whether this task is prioritised over others if bot has multiple
	bool bIsWaitingForBuildLink = false; // If true, Gorge has sent the build impulse and is waiting to see if the building materialised
	float LastBuildAttemptTime = 0.0f; // When did the Gorge last try to place a structure?
	int BuildAttempts = 0; // How many attempts the Gorge has tried to place it, so it doesn't keep trying forever
	AvHMessageID Evolution = MESSAGE_NULL; // Used by TASK_EVOLVE to determine what to evolve into
	float TaskLength = 0.0f; // If a task has gone on longer than this time, it will be considered completed
};

struct AvHAIPlayer
{
	AvHPlayer* Player = nullptr;
	edict_t* Edict = nullptr;
	byte			AdjustedMsec = 0;

	bool bIsPendingKill = false;
	bool bIsInactive = false;
	bool bIsInitialized = false;

	float LastUseTime = 0.0f;

	AvHAIEnemyStatus TrackedEnemies[32];
	int CurrentEnemy = -1;
	EAICombatStrategy CurrentCombatStrategy = EAICombatStrategy::COMBAT_STRATEGY_ATTACK;
	edict_t* CurrentEnemyRef = nullptr;

	AvHAIPlayerTask PrimaryBotTask;
	AvHAIPlayerTask SecondaryBotTask;
	AvHAIPlayerTask WantsAndNeedsTask;
	AvHAIPlayerTask CommanderTask; // Task assigned by the commander
	AvHAIPlayerTask* CurrentTask = &PrimaryBotTask; // Bot's current task they're performing

	AvHAISkillLevel BotSkillSettings;

	AvHAIMoveComponent BotNavInfo; // Bot's movement information, their current path, where in the path they are etc.

	AvHAIPendingMessageList PendingMessages;

	EAIWeaponId RequiredCombatWeapon = EAIWeaponId::WEAPON_INVALID;
	AvHMessageID Impulse = MESSAGE_NULL;
	int ButtonInputs = 0;
	Vector DesiredLookLocation = g_vecZero;
	bool bSnapView = false;

	float LastCombatTime = 0.0f;

	AvHAIGuardInfo GuardInfo;

	float LastRequestTime = 0.0f; // When bot last used a voice line to request something. Prevents spam

	AvHAIViewInfo ViewInfo;

	float LastTargetTrackUpdate = 0.0f; // Add a delay to how frequently a bot can track a target's movements
	Vector LastSafeLocation = g_vecZero;

	int ExperiencePointsAvailable = 0; // How much experience the bot has to spend
	AvHMessageID NextCombatModeUpgrade = MESSAGE_NULL;

	float HearingThreshold = 0.0f; // How loud does a sound need to be before the bot detects it? This is set when hearing a sound so that louder sounds drown out quieter ones, and decrements quickly

	Vector DebugDestination = g_vecZero;

	void Initialize();
	inline bool IsValid() const { return Player != nullptr && !FNullEnt(Edict) && !Edict->free; }
	inline const NavAgentProfile* GetNavProfile() const { return &BotNavInfo.NavProfile; }
	inline bool IsInitialized() const { return bIsInitialized; }
	bool IsOnGround() const;
	bool IsOnLadder() const;
	bool IsWallSticking() const;
	inline bool IsInWater() const { return (Edict->v.flags & FL_INWATER); }
	bool CanCrouch() const;
	inline bool IsCrouching() const { return (Edict->v.flags & FL_DUCKING); }
	enum_hull GetPlayerHull(bool bIsCrouching) const;
	float GetPlayerRadius() const;
	float GetPlayerHeight() const;
	bool HasLookTarget() const;
	Vector GetLookTarget() const;

	EAINavMoveResult MoveTo(const Vector& DesiredLocation);

	inline Vector GetLocation() const { return Edict->v.origin; }
	inline Vector GetVelocity() const { return Edict->v.velocity; }
	Vector GetEyePosition() const;
	void Jump(bool bDuckJump);
	void Suicide();
	bool IsDead() const;
	float GetDesiredMovementSpeed(bool bShouldWalk) const;
	Vector GetBottomOfHitbox() const;
	Vector GetTopOfHitbox() const;
	void CheckAndSendMessages();
	void Think(float DeltaTime);
	void DroneThink(float DeltaTime);
	void TestNavThink(float DeltaTime);
	void StartThink(float DeltaTime);
	void EndThink(float DeltaTime);
	void UpdateView(float DeltaTime);
	void BotUpdateDesiredViewRotation();
	void InterpolateView(float DeltaTime);
	void LookAt(const Vector& LocationTarget, const bool bSnapView = false);
	void LookAt(const edict_t* Target, const bool bSnapView = false);
	void UpdateViewFrustum();
	bool IsObjectInFOV(const edict_t* Object) const;
	bool UseObject(edict_t* Object, bool bUseContinuously = false);
	void DropWeapon();
	void ReloadWeapon();
	void InterruptReload();
	EAIWeaponId GetCurrentWeapon() const;
	void LeaveCommChair();
	void UpdateReceivedOrders();
	void OnReceiveMoveOrder(const Vector& TargetLocation);
	void OnReceiveBuildOrder(const edict_t* TargetObject);
	void SwitchToWeapon(EAIWeaponId NewWeaponId);
	void RequestEvolveUpgrade(EAIAlienUpgrade DesiredUpgrade);
	void RequestEvolveLifeform(EAIAlienLifeform DesiredLifeform);
	void Say(const char* ThingToSay, bool bTeamSay, float Delay = 0.0f);
	bool ShouldThink() const;
	void HearEnemy(const edict_t* EmittingEdict, float Volume);
	void OnNavMeshModified(EAINavMeshIndex ModifiedMeshIndex);
	void TakeDamage(float DamageAmount, const edict_t* Inflictor);
	void UpdateNavProfile();

	bool HasWeapon(EAIWeaponId DesiredWeapon);
	void ShootTarget(const edict_t* Target, EAIWeaponId DesiredWeapon);

	AvHTeamNumber GetTeam() const;

	void DEBUG_DrawPath();

	Vector GetCurrentMoveDestination() const;

	// Returns true if trace completed without hitting anything
	bool QuickMovementTrace(EAIMovementTraceType TraceType, const Vector MoveDir, bool bPointTrace, float TraceDistance = 5.0f);

	EAIAttackResult PerformAttackLOSCheck(const EAIWeaponId Weapon, const edict_t* Target);

	void PrintDebugInfo();

	void GuardArea(const Vector& GuardPosition, float MaxRadius);
};

#endif