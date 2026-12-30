//
// EvoBot - Neoptolemus' Natural Selection bot, based on Botman's HPB bot template
//
// AvHAIPlayer.h
//
// Primary representation of the bot in code. Handles the bot player logic and current state, including decision-making and combat
//

#pragma once

#ifndef AVH_AI_PLAYER_H
#define AVH_AI_PLAYER_H

#include "AvHPlayer.h"
#include "AvHAIConstants.h"
#include "AvHAINavConstants.h"
#include "AvHAIMath.h"
#include "AvHAITactical.h"
#include "AvHAITask.h"
#include "AvHAINavigation.h"
#include "AvHAIMoveComponent.h"
#include "AvHAIViewComponent.h"

enum class EAICombatStrategy
{
	COMBAT_STRATEGY_IGNORE = 0, // Don't engage this enemy
	COMBAT_STRATEGY_AMBUSH,		// Set up an ambush for this enemy
	COMBAT_STRATEGY_RETREAT,	// Retreat and find health
	COMBAT_STRATEGY_SKIRMISH,	// Maintain distance, whittle down their health from range and generally be a pain the arse
	COMBAT_STRATEGY_ATTACK		// Attack the enemy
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
	AvHAIMoveTask GuardMoveTask;

	void Clear()
	{
		GuardLocation = g_vecZero;
		GuardStandPosition = g_vecZero;
		GuardPoints.clear();
		NumGuardPoints = 0;
		GuardLookLocation = g_vecZero;
		GuardRadius = 0.0f;
		GuardStartLookTime = 0.0f;
		ThisGuardLookTime = 0.0f;
		ThisGuardStandTime = 0.0f;
		GuardStartStandTime = 0.0f;
		GuardMoveTask.Clear();
	}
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

struct AvHAIPlayer
{
	AvHPlayer* Player = nullptr;
	edict_t* Edict = nullptr;
	byte AdjustedMsec = 0;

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

	AvHAIMoveComponent MoveComponent; // The bot's movement code. Handles all logic involved in path-finding, steering, detecting when stuck etc.
	AvHAIViewComponent ViewComponent; // The bot's vision code. Handles all logic involved in determining what the bot can see and when.

	AvHAIPendingMessageList PendingMessages;

	EAIWeaponId RequiredCombatWeapon = EAIWeaponId::WEAPON_INVALID;
	AvHMessageID Impulse = MESSAGE_NULL;
	int ButtonInputs = 0;

	float LastCombatTime = 0.0f;

	AvHAIGuardInfo GuardInfo;

	float LastRequestTime = 0.0f; // When bot last used a voice line to request something. Prevents spam

	float LastTargetTrackUpdate = 0.0f; // Add a delay to how frequently a bot can track a target's movements
	Vector LastSafeLocation = g_vecZero;

	int ExperiencePointsAvailable = 0; // How much experience the bot has to spend
	AvHMessageID NextCombatModeUpgrade = MESSAGE_NULL;

	float HearingThreshold = 0.0f; // How loud does a sound need to be before the bot detects it? This is set when hearing a sound so that louder sounds drown out quieter ones, and decrements quickly

	Vector DebugDestination = g_vecZero;

	// Called once upon spawning, does nothing if called multiple times. DO NOT CALL - AUTOMATED
	void Initialize();

	// Returns true if the bot has a valid AvHPlayer ref, and their edict is not null
	inline bool IsValid() const { return Player != nullptr && !FNullEnt(Edict) && !Edict->free; }

	// Returns the bot's current nav profile, which is routinely updated to reflect correct movement capability
	inline const NavAgentProfile* GetNavProfile() const { return &MoveComponent.NavProfile; }

	inline bool IsInitialized() const { return bIsInitialized; }

	// Returns true if the bot is standing on the floor, and not in the air, wall-climbing or on a ladder
	bool IsOnGround() const;

	// Returns true if the bot is currently on a ladder. NOTE: Skulks will always return false since they never interact with ladder entities
	bool IsOnLadder() const;

	// Returns true if the bot is a skulk and currently clinging to a wall.
	bool IsWallSticking() const;

	// Returns true if the bot is actively playing in the map.
	// Will return false if they are dead, spectating, being digested, commanding, in the ready room or waiting to respawn
	bool IsActiveInGame() const;

	inline bool IsInWater() const { return (Edict->v.flags & FL_INWATER); }

	bool IsAtLocation(const Vector& CheckLocation) const;

	// Returns false if the bot is a skulk, lerk or gorge which have no ability to crouch
	bool CanCrouch() const;

	inline bool IsCrouching() const { return (Edict->v.flags & FL_DUCKING); }

	// Returns the appropriate collision hull for the bot, based on bIsCrouching being true/false. For example,
	// marines will return the "human hull" if standing, and "head hull" if crouching. Skulks always return "head hull"
	enum_hull GetPlayerHull(bool bIsCrouching) const;

	// Returns the current hitbox radius. NOTE: Technically, collisions hulls are axis-aligned bounding boxes, so the radius
	// is not consistent at all angles, however this returns a single value pretending they are a cylinder.
	// This will also take into account if the bot is current crouching. For Onos, this means it might return two different values at different times.
	float GetPlayerRadius() const;

	// Returns the current head-to-toe height of the bot. Takes into account whether they are currently crouching.
	float GetPlayerHeight() const;

	// Returns true if the bot has a particular spot set that they want to look at (e.g. for movement, or combat).
	bool HasLookTarget() const;

	// Returns true if the bot is a skulk with leap unlocked (2 hives), or is a fade
	bool CanLeap() const;

	// If the bot has a look target location, returns what it is they want to look at.
	// NOTE: May not represent where they are *actually* looking if they are in the process of turning their view.
	Vector GetLookTarget() const;

	// Makes the bot attempt to move to the target destination. Will do nothing if the bot is already there
	// (Their hitbox overlaps the target location)
	inline EAINavMoveResult MoveTo(const Vector& DesiredLocation);

	inline Vector GetLocation() const { return Edict->v.origin; }
	inline Vector GetVelocity() const { return Edict->v.velocity; }

	// Returns the "camera" location for the bot, which is also used as the origin point for aim traces
	Vector GetEyePosition() const;

	// Make the bot jump. If bDuckJump is true, the bot will crouch if in the air
	void Jump(bool bDuckJump);

	// Forces the bot to run the "kill" command. Will do nothing if the bot has already run it and is waiting to die
	void Suicide();

	bool IsDead() const;

	// Returns the value of cl_forwardspeed or sv_maxspeed, whichever is lower. Divides by half if bShouldWalk is true
	float GetDesiredMovementSpeed(bool bShouldWalk) const;

	// Returns the center-bottom position of the bot's collision hull
	Vector GetBottomOfHitbox() const;

	// Returns the center-top position of the bot's collision hull
	Vector GetTopOfHitbox() const;

	// Internal function called each frame. Will check for any pending messages from the Say function and broadcast them if the delay has expired.
	// DO NOT CALL DIRECTLY, THIS IS AUTOMATED.
	void CheckAndSendMessages();

	void Think(float DeltaTime);
	void DroneThink(float DeltaTime);
	void TestNavThink(float DeltaTime);
	void StartThink(float DeltaTime);
	void EndThink(float DeltaTime);

	// Make the bot look at a specific point in space. bSnapView will make their view instantly snap to it within a single frame like an aimbot.
	void LookAt(const Vector& LocationTarget, const bool bSnapView = false);

	// Make the bot look at a target entity. It will find the best point that it has LOS to, or the centre of the entity if it can't find one.
	// bSnapView will make their view instantly snap to it within a single frame like an aimbot.
	void LookAt(const edict_t* Target, const bool bSnapView = false);

	// Returns true if the target edict is within the bot's "screen space". Does NOT consider LOS.
	inline bool IsObjectInFOV(const edict_t* Object) const;

	// Returns true if the object is in the bot's FOV and there is a visible point with LOS. bCollisionOnly will only perform the checks on the actual
	// collision hull, which is usually smaller than the visual representation.
	inline bool CanSeeObject(const edict_t* Object, bool bCollisionOnly);

	// Returns any visible point on the object's hitbox, preferring points close to the origin where possible
	// Ignores FOV, this is only interested in LOS from the bot's eye position.
	Vector GetPointOnEdictWithLOS(const edict_t* Object, bool bCollisionOnly);

	// Makes the bot use the target object. bUseContinously determines if the bot is "holding down" the use button, or spamming it 2x per second.
	// WARNING: Ignores distance, so this could allow the bot to use the object from miles away if you don't check proximity first
	bool UseObject(edict_t* Object, bool bUseContinuously = false);

	// Makes the bot drop their current weapon (if they can)
	void DropWeapon();

	// Makes the bot reload their current weapon (if they can)
	void ReloadWeapon();

	// If the bot is reloading, this will make them interrupt it (e.g. stop loading shells into the shotgun)
	void InterruptReload();

	// Returns the weapon the bot currently has equipped
	EAIWeaponId GetCurrentWeapon() const;

	// If the bot is in the comm chair, this will make them get out the way a human does
	void LeaveCommChair();
	void UpdateReceivedOrders();

	// Called when a marine bot receives a movement order from the commander (human or bot).
	void OnReceiveMoveOrder(const Vector& TargetLocation);

	// Called when a marine bot received a build order from the commander (human or bot).
	void OnReceiveBuildOrder(const edict_t* TargetObject);

	// The bot will switch to the weapon if they have it in their inventory
	void SwitchToWeapon(EAIWeaponId NewWeaponId);

	// Bot will attempt to evolve the desired upgrade, if it's available
	void RequestEvolveUpgrade(EAIAlienUpgrade DesiredUpgrade);

	// Bot will attempt to evolve into the desired lifeform, if they have enough resources
	void RequestEvolveLifeform(EAIAlienLifeform DesiredLifeform);

	// Will make the bot say something in chat. Use delay to add a timer before the message is actually broadside
	// (Bot will continue operating as normal during the delay)
	void Say(const char* ThingToSay, bool bTeamSay, float Delay = 0.0f);

	// If this returns false, bot will not run their full think
	bool ShouldThink() const;

	// Called whenever an enemy player makes a noise audible to the bot. Volume is how loud it was
	// Volume is used to determine whether the emitted noise was masked by loader noises (so bot won't hear a footstep while firing the HMG)
	void HearEnemy(const edict_t* EmittingEdict, float Volume);

	// Called whenever a change is made to the navmesh (e.g. a door is welded shut or open, a structure is deployed, blocking part of a hallway)
	void OnNavMeshModified(EAINavMeshIndex ModifiedMeshIndex);

	// Called whenever the bot takes damage. Inflictor will be the player or object which applied the damage.
	void TakeDamage(float DamageAmount, const edict_t* Inflictor);

	// Bot will evaluate their current state and update their movement capabilities accordingly
	void UpdateNavProfile();

	// If skulk with leap or fade, will leap/blink towards the target point. Will automatically adjust
	// their velocity to ensure they cleanly reach the target and don't overshoot or fly off-course
	bool Leap(const Vector& TargetPoint);

	// Returns true if the bot has the weapon in their inventory. In the case of alien weapons, will return false if the weapon is locked due to missing hives.
	bool HasWeapon(EAIWeaponId DesiredWeapon);

	// Makes the bot turn to the target and begin shooting. Bot will switch to the desired weapon first if needed.
	// NOTE: Does not care about LOS with this function, they will just start blasting away unless you check for LOS first.
	void ShootTarget(const edict_t* Target, EAIWeaponId DesiredWeapon);

	// Returns the directional unit vector the bot is currently aiming in
	Vector GetAimDirection() const;

	// Returns the 2D directional unit vector the bot is currently aiming in, without the Z component
	Vector GetAimDirectionXY() const;

	AvHTeamNumber GetTeam() const;

	void DEBUG_DrawPath(edict_t* OutputPlayer);

	// Gets the location the bot is currently moving towards via MoveTo
	Vector GetCurrentMoveDestination() const;

	// Returns true if trace completed without hitting anything
	bool QuickMovementTrace(EAIMovementTraceType TraceType, const Vector MoveDir, bool bPointTrace, float TraceDistance = 5.0f);

	// Will check distance and LOS with the desired weapon, returning SUCCESS if they have LOS and are in range.
	// NOTE: Weapon does not have to be a weapon in the bot's inventory, it will use any weapon type you pass in.
	EAIAttackResult PerformAttackLOSCheck(const EAIWeaponId Weapon, const edict_t* Target);

	void PrintDebugInfo(edict_t* OutputPlayer);

	// Makes the bot hang around at their current position, looking around for threats. MaxRadius determines if the bot will shuffle around within the area randomly.
	// If MaxRadius is 0 then the bot won't move, they'll stand still and look around for threats.
	void GuardArea(const Vector& GuardPosition, float MaxRadius);
};

#endif