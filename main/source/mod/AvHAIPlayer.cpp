
#include "AvHAIPlayer.h"
#include "AvHAIPlayerUtil.h"
#include "AvHAIHelper.h"
#include "AvHAIMath.h"
#include "AvHAINavigation.h"
#include "AvHAIWeaponHelper.h"
#include "AvHAITactical.h"
#include "AvHAITask.h"
#include "AvHAICommander.h"
#include "AvHAIPlayerManager.h"
#include "AvHAIConfig.h"

#include "AvHGamerules.h"
#include "AvHMessage.h"
#include "AvHTurret.h"
#include "AvHWeldable.h"
#include "AvHServerUtil.h"
#include "AvHMovementUtil.h"
#include <pm_shared/pm_shared.h>
#include <pm_shared/pm_defs.h>

extern cvar_t avh_botdebugmode;

void AvHAIPlayer::Initialize()
{
	if (bIsInitialized) { return; }

	MoveComponent.OwningAIPlayer = this;
	ViewComponent.OwningAIPlayer = this;

	bIsInitialized = true;
}

bool AvHAIPlayer::IsOnGround() const
{
	return (!FNullEnt(Edict) && (Edict->v.flags & FL_ONGROUND));
}

bool AvHAIPlayer::IsOnLadder() const
{
	return (!FNullEnt(Edict) && Edict->v.movetype == MOVETYPE_FLY);
}

bool AvHAIPlayer::IsWallSticking() const
{
	return (!FNullEnt(Edict) && IsPlayerSkulk(Edict) && (Edict->v.iuser4 & MASK_WALLSTICKING));
}

bool AvHAIPlayer::IsActiveInGame() const
{
	return IsPlayerActiveInGame(Edict);
}

bool AvHAIPlayer::IsAtLocation(const Vector& CheckLocation) const
{
	return vPointOverlaps3D(CheckLocation, Edict->v.absmin, Edict->v.absmax);
}

bool AvHAIPlayer::CanCrouch() const
{
	if (!IsValid()) { return false; }

	switch (Edict->v.iuser3)
	{
		case AVH_USER3_ALIEN_PLAYER1:
		case AVH_USER3_ALIEN_PLAYER2:
		case AVH_USER3_ALIEN_PLAYER3:
			return false;
		default:
			return true;
	}
}

enum_hull AvHAIPlayer::GetPlayerHull(bool bIsCrouching) const
{
	if (!IsValid()) { return point_hull; }

	AvHUser3 PlayerClass = (AvHUser3)Edict->v.iuser3;

	switch (PlayerClass)
	{
		case AVH_USER3_MARINE_PLAYER: // Regular/heavy marine
		case AVH_USER3_ALIEN_PLAYER4: // Fade
			return (bIsCrouching) ? head_hull : human_hull;
		case AVH_USER3_COMMANDER_PLAYER:
			return head_hull;
		case AVH_USER3_ALIEN_EMBRYO: // Gestating
			return head_hull;
		case AVH_USER3_ALIEN_PLAYER1: // Skulk
		case AVH_USER3_ALIEN_PLAYER2: // Gorge
		case AVH_USER3_ALIEN_PLAYER3:// Lerk
			return head_hull;
		case AVH_USER3_ALIEN_PLAYER5: // Onos
			return (bIsCrouching) ? human_hull : large_hull;
		default:
			return head_hull;
	}
}

float AvHAIPlayer::GetPlayerRadius() const
{
	if (!IsValid()) { return 0.0f; }

	enum_hull PlayerHull = GetPlayerHull(IsCrouching());

	switch (PlayerHull)
	{
		case human_hull:
		case head_hull:
			return 16.0f;
		case large_hull:
			return 32.0f;
		default:
			return 16.0f;
	}
}

bool AvHAIPlayer::HasLookTarget() const
{
	return !vIsZero(MoveComponent.NextFrameMovementInput.RequiredLookLocation) && !vIsZero(ViewComponent.DesiredLookTarget);
}

bool AvHAIPlayer::CanLeap() const
{
	// We don't bother checking for the possession of blink as a fade, since they'd be on 0 hives to lose it and they're fucked at that point anyway
	return (IsPlayerFade(Edict) || PlayerHasWeapon(Player, EAIWeaponId::WEAPON_SKULK_LEAP));
}

bool AvHAIPlayer::Leap(const Vector& TargetPoint)
{
	if (!CanLeap()) { return false; }

	return MoveComponent.PerformLeapMove(TargetPoint);
}

Vector AvHAIPlayer::GetLookTarget() const
{
	return !vIsZero(MoveComponent.NextFrameMovementInput.RequiredLookLocation)
		? MoveComponent.NextFrameMovementInput.RequiredLookLocation
		: ViewComponent.DesiredLookTarget;
}

float AvHAIPlayer::GetPlayerHeight() const
{
	if (!IsValid()) { return 0.0f; }

	enum_hull PlayerHull = GetPlayerHull(IsCrouching());

	switch (PlayerHull)
	{
		case head_hull:
			return 36.0f;
		case human_hull:
			return 72.0f;
		case large_hull:
			return 108.0f;
		default:
			return 72.0f;
	}
}

Vector AvHAIPlayer::GetEyePosition() const
{
	if (FNullEnt(Edict)) { return ZERO_VECTOR; }

	return (Edict->v.origin + Edict->v.view_ofs);
}

EAINavMoveResult AvHAIPlayer::MoveTo(const Vector& DesiredLocation)
{
	return MoveComponent.MoveTo(DesiredLocation);
}

void AvHAIPlayer::InterruptReload()
{
	if (IsPlayerReloading(Player))
	{
		MoveComponent.NextFrameMovementInput.Button |= IN_ATTACK;
	}
}

void AvHAIPlayer::Jump(bool bDuckJump)
{
	if (IsOnGround() || IsOnLadder())
	{
		if (gpGlobals->time - MoveComponent.LandedTime >= 0.2f)
		{
			MoveComponent.NextFrameMovementInput.Button |= IN_JUMP;
			MoveComponent.bHasAttemptedJump = true;
		}
	}
	else
	{
		if (bDuckJump)
		{
			MoveComponent.NextFrameMovementInput.Button |= IN_DUCK;
		}
	}
}

void AvHAIPlayer::Suicide()
{
	if (!bIsPendingKill && !IsDead())
	{
		Player->Suicide();
		bIsPendingKill = true;
	}
}

bool AvHAIPlayer::IsDead() const
{
	return (Edict->v.deadflag != DEAD_NO || Edict->v.health <= 0.0f);
}

float AvHAIPlayer::GetDesiredMovementSpeed(bool bShouldWalk) const
{
	const float MaxSpeed = fminf(CVAR_GET_FLOAT("cl_forwardspeed"), CVAR_GET_FLOAT("sv_maxspeed"));
	return (bShouldWalk) ? MaxSpeed * 0.5f : MaxSpeed;
}

Vector AvHAIPlayer::GetBottomOfHitbox() const
{
	if (FNullEnt(Edict)) { return ZERO_VECTOR; }

	return Vector(Edict->v.origin.x, Edict->v.origin.y, Edict->v.absmin.z + 1.0f);
}

Vector AvHAIPlayer::GetTopOfHitbox() const
{
	if (FNullEnt(Edict)) { return ZERO_VECTOR; }

	return Vector(Edict->v.origin.x, Edict->v.origin.y, Edict->v.absmax.z - 1.0f);
}

void AvHAIPlayer::DroneThink(float DeltaTime)
{
	if (!vIsZero(DebugDestination))
	{
		EAINavMoveResult MoveResult = MoveTo(DebugDestination);

		if (MoveResult == EAINavMoveResult::NAV_MOVE_CORE_PATH_COMPLETE)
		{
			DebugDestination = ZERO_VECTOR;
		}
	}
}

void AvHAIPlayer::TestNavThink(float DeltaTime)
{
	if (IsPlayerAlien(Edict))
	{
		int32 NumGorges = AITAC_GetNumPlayersOnTeamOfClass(Player->GetTeam(), AVH_USER3_ALIEN_PLAYER2, nullptr);

		if (NumGorges == 0)
		{
			const float CurrentResources = Player->GetResources();

			if (CurrentResources < BALANCE_VAR(kGorgeCost))
			{
				Player->GiveResources(BALANCE_VAR(kGorgeCost) - CurrentResources);
			}

			RequestEvolveLifeform(EAIAlienLifeform::ALIEN_LIFEFORM_GORGE);

			return;
		}

		int32 NumLerks = AITAC_GetNumPlayersOnTeamOfClass(Player->GetTeam(), AVH_USER3_ALIEN_PLAYER3, nullptr);

		if (NumLerks == 0)
		{
			const float CurrentResources = Player->GetResources();

			if (CurrentResources < BALANCE_VAR(kLerkCost))
			{
				Player->GiveResources(BALANCE_VAR(kLerkCost) - CurrentResources);
			}

			RequestEvolveLifeform(EAIAlienLifeform::ALIEN_LIFEFORM_LERK);

			return;
		}

		int32 NumFades = AITAC_GetNumPlayersOnTeamOfClass(Player->GetTeam(), AVH_USER3_ALIEN_PLAYER4, nullptr);

		if (NumFades == 0)
		{
			const float CurrentResources = Player->GetResources();

			if (CurrentResources < BALANCE_VAR(kFadeCost))
			{
				Player->GiveResources(BALANCE_VAR(kFadeCost) - CurrentResources);
			}

			RequestEvolveLifeform(EAIAlienLifeform::ALIEN_LIFEFORM_FADE);

			return;
		}
	}

	if (!vIsZero(DebugDestination))
	{
		EAINavMoveResult Result = MoveTo(DebugDestination);

		if (Result == EAINavMoveResult::NAV_MOVE_CORE_PATH_COMPLETE)
		{
			DebugDestination = ZERO_VECTOR;
		}
	}
	else
	{
		const Vector FloorLocation = UTIL_GetFloorUnderEntity(Edict);

		DebugDestination = AIMESH_GetRandomPointOnNavmesh(GetNavProfile(), FloorLocation, false);
	}
}

void AvHAIPlayer::Think(float DeltaTime)
{
	if (IsOnGround() || IsOnLadder())
	{
		if (MoveComponent.AirTime > 0.0f || MoveComponent.bHasAttemptedJump)
		{
			MoveComponent.LandedTime = gpGlobals->time;
			MoveComponent.AirTime = 0.0f;
			MoveComponent.bHasAttemptedJump = false;
		}
	}
	else
	{
		MoveComponent.AirTime += DeltaTime;
	}

	if (ShouldThink())
	{
		UpdateNavProfile();

		EAIDebugMode ActiveDebugMode = static_cast<EAIDebugMode>(static_cast<uint8>(avh_botdebugmode.value));

		switch (ActiveDebugMode)
		{
			case EAIDebugMode::TESTNAV:
				TestNavThink(DeltaTime);
				return;
			case EAIDebugMode::DRONE:
				DroneThink(DeltaTime);
				return;
			default:
				break;
		}

		// Regular AI here
	}
}

void AvHAIPlayer::CheckAndSendMessages()
{
	AvHAIPendingMessageList::iterator MessageToDeliver = PendingMessages.end();
	float OldestMessage = -1.0f;

	for (auto MsgIt = PendingMessages.begin(); MsgIt != PendingMessages.end(); MsgIt++)
	{
		const AvHAIBotMsg* ThisPendingMessage = &(*MsgIt);

		if (ThisPendingMessage->SendTime > gpGlobals->time) { continue; }

		const float MessageAge = gpGlobals->time - ThisPendingMessage->SendTime;

		if (MessageAge > OldestMessage)
		{
			MessageToDeliver = MsgIt;
			OldestMessage = MessageAge;
		}
	}

	if (MessageToDeliver != PendingMessages.end())
	{
		AIPlayer_Say(Edict, MessageToDeliver->bIsTeamSay, MessageToDeliver->Message);
		PendingMessages.erase(MessageToDeliver);
	}
}

void AvHAIPlayer::StartThink(float DeltaTime)
{
	if (!bIsInitialized)
	{
		Initialize();
	}

	CheckAndSendMessages();
}

void AvHAIPlayer::EndThink(float DeltaTime)
{
	MoveComponent.GenerateMovementInputs(Edict->v.v_angle, Edict->v.maxspeed);

	const EAIWeaponId RequiredMovementWeapon = MoveComponent.GetRequiredMoveWeapon();
	const Vector MovementVelocityOverride = MoveComponent.GetVelocityOverride();
	const int MovementButtonInputs = MoveComponent.GetMovementButtonInputs();

	const EAIWeaponId NewSwitchWeapon = (RequiredMovementWeapon != EAIWeaponId::WEAPON_INVALID)
		? RequiredMovementWeapon
		: RequiredCombatWeapon;

	if (NewSwitchWeapon != EAIWeaponId::WEAPON_INVALID && NewSwitchWeapon != GetCurrentWeapon())
	{
		SwitchToWeapon(NewSwitchWeapon);
	}

	ViewComponent.UpdateView(DeltaTime);

	// Thanks to The Storm (ePODBot) for this one, finally fixed the bot running speed!
	int AdjustedTimeMS = (int)roundf((DeltaTime) * 1000.0f);

	if (AdjustedTimeMS > 255)
	{
		AdjustedTimeMS = 255;
	}

	if (!vIsZero(MovementVelocityOverride))
	{
		Edict->v.velocity = MovementVelocityOverride;
	}

	const int ThisFrameButtonInput = ButtonInputs | MoveComponent.GetMovementButtonInputs();

	// Simulate PM_PlayerMove so client prediction and stuff can be executed correctly.
	RUN_AI_MOVE(Edict, Edict->v.v_angle, MoveComponent.GetForwardInputAxis(),
		MoveComponent.GetSideInputAxis(), MoveComponent.GetVerticalInputAxis(), ThisFrameButtonInput, Impulse, (byte)AdjustedTimeMS);

	MoveComponent.ClearMovementInputs();
	ButtonInputs = 0;
	Impulse = MESSAGE_NULL;
	RequiredCombatWeapon = EAIWeaponId::WEAPON_INVALID;
}

void AvHAIPlayer::LookAt(const Vector& LocationTarget, bool bSnapView)
{
	ViewComponent.DesiredLookTarget = LocationTarget;
	ViewComponent.bSnapView = bSnapView;
}

void AvHAIPlayer::LookAt(const edict_t* Target, bool bSnapView)
{
	if (FNullEnt(Target)) { return; }

	Vector VisiblePoint = ViewComponent.GetPointOnEdictWithLOS(Target, false);

	if (vIsZero(VisiblePoint))
	{
		VisiblePoint = UTIL_GetCentreOfEntity(Target);
	}

	ViewComponent.DesiredLookTarget = UTIL_GetCentreOfEntity(Target);
	ViewComponent.bSnapView = bSnapView;
}

bool AvHAIPlayer::IsObjectInFOV(const edict_t* Object) const
{
	return ViewComponent.IsObjectInFOV(Object);
}

bool AvHAIPlayer::CanSeeObject(const edict_t* Object, bool bCollisionOnly)
{
	return ViewComponent.CanSeeObject(Object, bCollisionOnly);
}

Vector AvHAIPlayer::GetPointOnEdictWithLOS(const edict_t* Object, bool bCollisionOnly)
{
	return ViewComponent.GetPointOnEdictWithLOS(Object, bCollisionOnly);
}

bool AvHAIPlayer::UseObject(edict_t* Object, bool bUseContinuously)
{
	if (FNullEnt(Object)) { return false; }

	CBaseEntity* UsedObject = CBaseEntity::Instance(Object);

	if (!UsedObject) { return false; }

	Vector ClosestPoint = UTIL_GetClosestPointOnEntityToLocation(Edict->v.origin, Object);
	Vector TargetCentre = UTIL_GetCentreOfEntity(Object);

	Vector AimPoint = ClosestPoint;

	const bool bIsUsingStructure = AITAC_IsEdictStructure(Object);

	if (bIsUsingStructure)
	{
		AimPoint = TargetCentre;
		AimPoint.z = ClosestPoint.z;
	}

	LookAt(AimPoint);

	if (!bUseContinuously && ((gpGlobals->time - LastUseTime) < min_player_use_interval)) { return false; }

	const Vector AimDir = GetAimDirection();
	const Vector TargetAimDir = vGetNormalized(AimPoint - GetEyePosition());

	float AimDot = vDotProduct(AimDir, TargetAimDir);

	if (AimDot >= 0.90f)
	{
		LastUseTime = gpGlobals->time;

		if (UsedObject)
		{
			UsedObject->Use(Player, Player, USE_TOGGLE, 0);
		}

		return true;
	}

	return false;
}

EAIWeaponId AvHAIPlayer::GetCurrentWeapon() const
{
	if (!Player) { return EAIWeaponId::WEAPON_INVALID; }

	AvHBasePlayerWeapon* theBasePlayerWeapon = dynamic_cast<AvHBasePlayerWeapon*>(Player->m_pActiveItem);

	if (theBasePlayerWeapon)
	{
		return static_cast<EAIWeaponId>(theBasePlayerWeapon->m_iId);
	}

	return EAIWeaponId::WEAPON_INVALID;
}

void AvHAIPlayer::LeaveCommChair()
{
	if (!IsValid() || !IsPlayerCommander(Edict)) { return; }

	Player->SetUser3(AVH_USER3_MARINE_PLAYER);

	// Cheesy way to make sure player class change is sent to everyone
	Player->EffectivePlayerClassChanged();
}

void AvHAIPlayer::UpdateReceivedOrders()
{
	OrderListType ActiveOrders = Player->GetActiveOrders();

	for (auto it = ActiveOrders.begin(); it != ActiveOrders.end(); it++)
	{
		if (it->GetOrderActive() && it->GetReceiver() && ENTINDEX(Edict) == it->GetReceiver())
		{
			Vector OrderLocation = g_vecZero;
			it->GetLocation(OrderLocation);

			switch (it->GetOrderType())
			{
			case ORDERTYPEL_MOVE:
				OnReceiveMoveOrder(OrderLocation);
				break;
			case ORDERTYPET_BUILD:
				OnReceiveBuildOrder(INDEXENT(it->GetTargetIndex()));
				break;
			default:
				break;
			}
		}
	}
}

void AvHAIPlayer::OnReceiveMoveOrder(const Vector& TargetLocation)
{

}

void AvHAIPlayer::OnReceiveBuildOrder(const edict_t* TargetObject)
{
	if (!UTIL_IsEdictActive(TargetObject)) { return; }
}

void AvHAIPlayer::SwitchToWeapon(EAIWeaponId NewWeaponId)
{
	if (NewWeaponId == EAIWeaponId::WEAPON_INVALID) { return; }

	if (!UTIL_PlayerHasWeapon(Player, NewWeaponId)) { return; }

	const char* WeaponName = UTIL_WeaponTypeToClassname(NewWeaponId);
	Player->SwitchWeapon(WeaponName);
}

void AvHAIPlayer::RequestEvolveUpgrade(EAIAlienUpgrade DesiredUpgrade)
{
	AvHMessageID NewImpulse = UTIL_GetEvolveUpgradeImpulse(DesiredUpgrade);

	if (NewImpulse != MESSAGE_NULL)
	{
		Impulse = NewImpulse;
	}
}

void AvHAIPlayer::RequestEvolveLifeform(EAIAlienLifeform DesiredLifeform)
{
	AvHMessageID NewImpulse = UTIL_GetEvolveLifeformImpulse(DesiredLifeform);

	if (NewImpulse != MESSAGE_NULL)
	{
		Impulse = NewImpulse;
	}
}

void AvHAIPlayer::Say(const char* ThingToSay, bool bTeamSay, float Delay)
{
	AvHAIBotMsg NewMessage;
	NewMessage.bIsTeamSay = bTeamSay;
	NewMessage.SendTime = gpGlobals->time + Delay;
	std::sprintf(NewMessage.Message, ThingToSay);

	PendingMessages.push_back(NewMessage);
}

void AvHAIPlayer::DropWeapon()
{
	// Look straight ahead so we don't accidentally drop the weapon right at our feet and pick it up again instantly

	const Vector AimDir = GetAimDirection();
	const Vector TargetAimDir = Vector(AimDir.x, AimDir.y, 0.0f);

	Vector LookLoc = GetEyePosition() + (TargetAimDir * 100.0f);

	LookAt(LookLoc);

	const float AimDot = vDotProduct(AimDir, TargetAimDir);

	if (AimDot >= 0.95f)
	{
		Impulse = WEAPON_DROP;
	}
}

void AvHAIPlayer::ReloadWeapon()
{
	const EAIWeaponId CurrentWeapon = GetCurrentWeapon();

	if (CurrentWeapon == EAIWeaponId::WEAPON_INVALID) { return; }

	if (!UTIL_WeaponCanBeReloaded(CurrentWeapon)) { return; }

	if (!IsPlayerReloading(Player))
	{
		if (gpGlobals->time - LastUseTime > 1.0f)
		{
			ButtonInputs |= IN_RELOAD;
			LastUseTime = gpGlobals->time;
		}
	}
}

bool AvHAIPlayer::ShouldThink() const
{
	return AIMESH_IsNavMeshLoaded()
		&& GetGameRules()->GetGameStarted()
		&& !AIMGR_HasMatchEnded()
		&& (IsPlayerActiveInGame(Edict) || IsPlayerCommander(Edict))
		&& !IsPlayerGestating(Edict);
}

void AvHAIPlayer::HearEnemy(const edict_t* EmittingEdict, float Volume)
{

}

void AvHAIPlayer::OnNavMeshModified(EAINavMeshIndex ModifiedMeshIndex)
{
	for (auto MoveTaskIt = MoveComponent.MovementTasks.begin(); MoveTaskIt != MoveComponent.MovementTasks.end(); MoveTaskIt++)
	{
		AvHAIMoveTask* ThisTask = &(*MoveTaskIt);

		if (!ThisTask || !ThisTask->HasPath()) { continue; }

		if (ThisTask->TaskPath.UsedNavMesh == ModifiedMeshIndex)
		{
			// This will force a recalculation when the bot next wants to handle this movement task
			ThisTask->TaskPath.Clear();
		}
	}
}

void AvHAIPlayer::TakeDamage(float DamageAmount, const edict_t* Inflictor)
{

}

void AvHAIPlayer::UpdateNavProfile()
{
	if (IsPlayerMarine(Edict))
	{
		MoveComponent.NavProfile = *GetBaseAgentProfile(EAINavProfileIndex::NAV_PROFILE_MARINE);

		const EAINavMovementFlag PhaseGateFlag = (Player->GetTeam() == GetGameRules()->GetTeamANumber())
			? EAINavMovementFlag::NAV_FLAG_PHASEGATE_TEAM1
			: EAINavMovementFlag::NAV_FLAG_PHASEGATE_TEAM2;

		const EAINavMovementFlag IgnorePhaseGateFlag = (EnumHasAnyFlags(PhaseGateFlag, EAINavMovementFlag::NAV_FLAG_PHASEGATE_TEAM1))
			? EAINavMovementFlag::NAV_FLAG_PHASEGATE_TEAM2
			: EAINavMovementFlag::NAV_FLAG_PHASEGATE_TEAM1;

		const EAINavMovementFlag IgnoreBlockageFlag = (Player->GetTeam() == GetGameRules()->GetTeamANumber())
			? EAINavMovementFlag::NAV_FLAG_BLOCKAGE_TEAM1
			: EAINavMovementFlag::NAV_FLAG_BLOCKAGE_TEAM2;

		MoveComponent.NavProfile.Filters.addIncludeFlags(static_cast<unsigned int>(PhaseGateFlag));
		MoveComponent.NavProfile.Filters.addExcludeFlags(static_cast<unsigned int>(IgnorePhaseGateFlag));
		MoveComponent.NavProfile.Filters.addExcludeFlags(static_cast<unsigned int>(IgnoreBlockageFlag));
		return;
	}

	if (IsPlayerSkulk(Edict))
	{
		MoveComponent.NavProfile = *GetBaseAgentProfile(EAINavProfileIndex::NAV_PROFILE_SKULK);

		if (PlayerHasWeapon(Player, EAIWeaponId::WEAPON_SKULK_LEAP))
		{
			MoveComponent.NavProfile.Filters.addIncludeFlags(static_cast<unsigned int>(EAINavMovementFlag::NAV_FLAG_LEAP));
		}
		else
		{
			MoveComponent.NavProfile.Filters.addExcludeFlags(static_cast<unsigned int>(EAINavMovementFlag::NAV_FLAG_LEAP));
		}

		const EAINavMovementFlag IgnoreBlockageFlag = (Player->GetTeam() == GetGameRules()->GetTeamANumber())
			? EAINavMovementFlag::NAV_FLAG_BLOCKAGE_TEAM1
			: EAINavMovementFlag::NAV_FLAG_BLOCKAGE_TEAM2;

		MoveComponent.NavProfile.Filters.addExcludeFlags(static_cast<unsigned int>(IgnoreBlockageFlag));

		return;
	}

	if (IsPlayerGorge(Edict))
	{
		MoveComponent.NavProfile = *GetBaseAgentProfile(EAINavProfileIndex::NAV_PROFILE_GORGE);

		const EAINavMovementFlag IgnoreBlockageFlag = (Player->GetTeam() == GetGameRules()->GetTeamANumber())
			? EAINavMovementFlag::NAV_FLAG_BLOCKAGE_TEAM1
			: EAINavMovementFlag::NAV_FLAG_BLOCKAGE_TEAM2;

		MoveComponent.NavProfile.Filters.addExcludeFlags(static_cast<unsigned int>(IgnoreBlockageFlag));

		return;
	}

	if (IsPlayerLerk(Edict))
	{
		MoveComponent.NavProfile = *GetBaseAgentProfile(EAINavProfileIndex::NAV_PROFILE_LERK);

		const EAINavMovementFlag IgnoreBlockageFlag = (Player->GetTeam() == GetGameRules()->GetTeamANumber())
			? EAINavMovementFlag::NAV_FLAG_BLOCKAGE_TEAM1
			: EAINavMovementFlag::NAV_FLAG_BLOCKAGE_TEAM2;

		MoveComponent.NavProfile.Filters.addExcludeFlags(static_cast<unsigned int>(IgnoreBlockageFlag));

		return;
	}

	if (IsPlayerFade(Edict))
	{
		MoveComponent.NavProfile = *GetBaseAgentProfile(EAINavProfileIndex::NAV_PROFILE_FADE);

		const EAINavMovementFlag IgnoreBlockageFlag = (Player->GetTeam() == GetGameRules()->GetTeamANumber())
			? EAINavMovementFlag::NAV_FLAG_BLOCKAGE_TEAM1
			: EAINavMovementFlag::NAV_FLAG_BLOCKAGE_TEAM2;

		MoveComponent.NavProfile.Filters.addExcludeFlags(static_cast<unsigned int>(IgnoreBlockageFlag));

		return;
	}

	if (IsPlayerOnos(Edict))
	{
		MoveComponent.NavProfile = *GetBaseAgentProfile(EAINavProfileIndex::NAV_PROFILE_ONOS);

		const EAINavMovementFlag IgnoreBlockageFlag = (Player->GetTeam() == GetGameRules()->GetTeamANumber())
			? EAINavMovementFlag::NAV_FLAG_BLOCKAGE_TEAM1
			: EAINavMovementFlag::NAV_FLAG_BLOCKAGE_TEAM2;

		MoveComponent.NavProfile.Filters.addExcludeFlags(static_cast<unsigned int>(IgnoreBlockageFlag));

		return;
	}
}

bool AvHAIPlayer::QuickMovementTrace(EAIMovementTraceType TraceType, const Vector MoveDir, bool bPointTrace, float TraceDistance)
{
	if (vIsZero(MoveDir)) { return true; }

	const Vector MoveDirNormal = MoveDir.Normalize();

	Vector StartTrace = GetLocation();
	const Vector RightDir = vGetNormalized2D(vCrossProduct(MoveDir, UP_VECTOR));

	const float HullOffset = (bPointTrace) ? 1.0f : (UTIL_GetHullOffsetFromFloor(head_hull).z + 1.0f);

	switch (TraceType)
	{
		case EAIMovementTraceType::HEAD_CENTER:
			StartTrace.z = GetTopOfHitbox().z - HullOffset;
			break;
		case EAIMovementTraceType::HEAD_LEFT:
			StartTrace.z = GetTopOfHitbox().z - HullOffset;
			StartTrace = StartTrace - (RightDir * GetPlayerRadius());
			break;
		case EAIMovementTraceType::HEAD_RIGHT:
			StartTrace.z = GetTopOfHitbox().z - HullOffset;
			StartTrace = StartTrace + (RightDir * GetPlayerRadius());
			break;
		case EAIMovementTraceType::ORIGIN_LEFT:
			StartTrace = StartTrace - (RightDir * GetPlayerRadius());
			break;
		case EAIMovementTraceType::ORIGIN_RIGHT:
			StartTrace = StartTrace + (RightDir * GetPlayerRadius());
			break;
		case EAIMovementTraceType::LOWER_LEFT:
			StartTrace.z = GetBottomOfHitbox().z + HullOffset;
			StartTrace = StartTrace - (RightDir * GetPlayerRadius());
			break;
		case EAIMovementTraceType::LOWER_RIGHT:
			StartTrace.z = GetBottomOfHitbox().z + HullOffset;
			StartTrace = StartTrace + (RightDir * GetPlayerRadius());
			break;
		case EAIMovementTraceType::LOWER_CENTER:
			StartTrace.z = GetBottomOfHitbox().z + HullOffset;
			break;
		default:
			break;
	}

	// Point probes represent the left/right leading edges of the player's hull.
	if (bPointTrace) { StartTrace = StartTrace + (MoveDirNormal * GetPlayerRadius()); }

	Vector EndTrace = StartTrace + (MoveDirNormal * TraceDistance);

	const enum_hull TraceHull = (bPointTrace) ? point_hull : head_hull;

	if (TraceType == EAIMovementTraceType::LOWER_RIGHT || TraceType == EAIMovementTraceType::LOWER_CENTER || TraceType == EAIMovementTraceType::LOWER_LEFT)
	{
		return AINAV_TraceMovementSegment(StartTrace, MoveDirNormal, TraceDistance, TraceHull, Edict->v.pContainingEntity);
	}

	TraceResult HitResult;
	bool bHitMovementStructure = false;

	if (!AINAV_TraceMovementSegment(StartTrace, EndTrace, TraceHull, Edict->v.pContainingEntity, HitResult, bHitMovementStructure)) { return true; }

	return false;
}

bool AvHAIPlayer::HasWeapon(EAIWeaponId DesiredWeapon)
{
	if (!IsValid()) { return false; }

	return PlayerHasWeapon(Player, DesiredWeapon);
}

Vector AvHAIPlayer::GetAimDirection() const
{
	if (!IsValid()) { return ZERO_VECTOR; }

	return vGetForwardVector(Edict->v.v_angle);
}

Vector AvHAIPlayer::GetAimDirectionXY() const
{
	if (!IsValid()) { return ZERO_VECTOR; }

	return vGetForwardVector2D(Edict->v.v_angle);
}

AvHTeamNumber AvHAIPlayer::GetTeam() const
{
	return Player->GetTeam();
}

void AvHAIPlayer::ShootTarget(const edict_t* Target, EAIWeaponId DesiredWeapon)
{
	if (!UTIL_IsEdictActive(Target) || !HasWeapon(DesiredWeapon)) { return; }

	const EAIWeaponId CurrentWeapon = GetCurrentWeapon();

	if (CurrentWeapon != DesiredWeapon)
	{
		RequiredCombatWeapon = DesiredWeapon;
		return;
	}

	if (IsMeleeWeapon(CurrentWeapon))
	{
		LookAt(Target);
		ButtonInputs |= IN_ATTACK;
		return;
	}

	Vector TargetAimDir = ZERO_VECTOR;

	const Vector EyePosition = GetEyePosition();

	if (IsWeaponAffectedByGravity(DesiredWeapon))
	{
		Vector AimLocation = UTIL_GetCentreOfEntity(Target);

		const float ProjectileVelocity = GetProjectileVelocityForWeapon(DesiredWeapon);

		Vector NewAimAngle = vGetLaunchAngleForProjectile(EyePosition, AimLocation, ProjectileVelocity, GOLDSRC_GRAVITY);

		AimLocation = EyePosition + (NewAimAngle * 200.0f);

		LookAt(AimLocation);
		TargetAimDir = vGetNormalized(AimLocation - EyePosition);
	}
	else
	{
		Vector TargetLOSPoint = ViewComponent.GetPointOnEdictWithLOS(Target, /* Collision Only */ false);

		if (vIsZero(TargetLOSPoint))
		{
			TargetLOSPoint = UTIL_GetCentreOfEntity(Target);
		}

		LookAt(TargetLOSPoint);
		TargetAimDir = vGetNormalized(TargetLOSPoint - EyePosition);
	}

	const Vector AimDir = GetAimDirection();

	bool bWillHit = false;

	const float AimDot = vDotProduct(AimDir, TargetAimDir);

	// We can be less accurate with spores and umbra since they have AoE effects
	const float MinAcceptableAccuracy = 0.9f;

	bWillHit = (AimDot >= MinAcceptableAccuracy);

	if (!bWillHit && IsHitscanWeapon(DesiredWeapon))
	{
		const edict_t* HitEntity = UTIL_TraceEntity(Edict, EyePosition, EyePosition + (AimDir * GetMaxIdealWeaponRange(DesiredWeapon)));

		bWillHit = (HitEntity == Target);
	}

	if (bWillHit)
	{
		const AvHBasePlayerWeapon* WeaponRef = dynamic_cast<AvHBasePlayerWeapon*>(Player->m_pActiveItem);

		if (!WeaponRef) { return; }

		if (!WeaponRef->GetMustPressTriggerForEachShot() || WeaponRef->m_flNextPrimaryAttack <= 0.0f)
		{
			ButtonInputs |= IN_ATTACK;
		}
	}
}

void AvHAIPlayer::DEBUG_DrawPath(edict_t* OutputPlayer)
{
	AvHAIMoveTask* CurrentMoveTask = MoveComponent.GetCurrentMoveTask();

	if (!CurrentMoveTask || !CurrentMoveTask->HasPath()) { return; }

	AINAV_DrawPath(OutputPlayer, &CurrentMoveTask->TaskPath);
}

Vector AvHAIPlayer::GetCurrentMoveDestination() const
{
	if (MoveComponent.MovementTasks.size() > 0)
	{
		const AvHAIMoveTask& CoreTask = MoveComponent.MovementTasks.at(0);

		return CoreTask.CoreTaskDestination;
	}

	return ZERO_VECTOR;
}

void AvHAIPlayer::GuardArea(const Vector& GuardPosition, float MaxRadius)
{
	if (vIsZero(GuardPosition)) { return; }

	const bool bStayInPosition = (MaxRadius <= GetPlayerRadius());

	if (!vEquals(GuardPosition, GuardInfo.GuardLocation, 64.0f))
	{
		GuardInfo.Clear();
		GuardInfo.GuardLocation = GuardPosition;
	}

	if (gpGlobals->time > GuardInfo.ThisGuardStandTime)
	{
		GuardInfo.GuardMoveTask.Clear();
		GuardInfo.GuardStandPosition = GuardPosition;

		if (!bStayInPosition)
		{
			// We will only look for walk points, so the bot doesn't end up climbing ladders and using lifts while guarding this area
			const Vector NewStandPoint = AIMESH_GetRandomPointOnNavmeshInRadius(GetNavProfile(), GuardInfo.GuardLocation, MaxRadius, false, EAINavMovementFlag::NAV_FLAG_WALK);

			if (!vIsZero(NewStandPoint))
			{
				GuardInfo.GuardStandPosition = NewStandPoint;
				AINAV_AddMoveMovementTask(GetNavProfile(), GuardInfo.GuardLocation, NewStandPoint, nullptr, GuardInfo.GuardMoveTask);
			}
		}

		GuardInfo.ThisGuardStandTime = (bStayInPosition)
			? gpGlobals->time + 1000.0f
			: gpGlobals->time + frandrange(5.0f, 10.0f);

		GuardInfo.GuardPoints = UTIL_GenerateGuardWatchPoints(GuardInfo.GuardStandPosition);
		GuardInfo.NumGuardPoints = GuardInfo.GuardPoints.size();
	}

	if (gpGlobals->time > GuardInfo.ThisGuardLookTime)
	{
		if (GuardInfo.GuardPoints.size() == 0)
		{
			GuardInfo.GuardLookLocation = AIMESH_GetRandomPointOnNavmeshInRadius(GetNavProfile(), GetLocation(), UTIL_MetresToGoldSrcUnits(5.0f), true);
		}
		else
		{
			GuardInfo.GuardLookLocation = GuardInfo.GuardPoints[irandrange(0, GuardInfo.GuardPoints.size() - 1)];
		}

		GuardInfo.ThisGuardLookTime = gpGlobals->time + frandrange(2.0f, 5.0f);
	}

	if (!HasLookTarget() && !vIsZero(GuardInfo.GuardLookLocation))
	{
		LookAt(GuardInfo.GuardLookLocation);
	}

	if (GuardInfo.GuardMoveTask.IsValid())
	{
		if (!MoveComponent.IsMovementTaskComplete(&GuardInfo.GuardMoveTask))
		{
			MoveComponent.ProgressMoveTask(&GuardInfo.GuardMoveTask);
		}
	}
}

EAIAttackResult AvHAIPlayer::PerformAttackLOSCheck(const EAIWeaponId Weapon, const edict_t* Target)
{
	if (!UTIL_IsEdictActive(Target)) { return EAIAttackResult::ATTACK_INVALIDTARGET; }

	if (Weapon == EAIWeaponId::WEAPON_INVALID) { return EAIAttackResult::ATTACK_NOWEAPON; }

	// Don't need aiming or special LOS checks for primal scream as it's AoE buff
	if (Weapon == EAIWeaponId::WEAPON_LERK_PRIMALSCREAM)
	{
		return EAIAttackResult::ATTACK_SUCCESS;
	}

	const Vector BotLocation = GetLocation();
	const Vector EyePosition = GetEyePosition();
	const Vector TargetLocation = UTIL_GetClosestPointOnEntityToLocation(EyePosition, Target, 0.8f);

	// Add a LITTLE bit of give to avoid edge cases where the bot is a smidge out of range
	float MaxWeaponRange = GetMaxIdealWeaponRange(Weapon) - 5.0f;

	if (vDist3DSq(EyePosition, TargetLocation) > sqrf(MaxWeaponRange)) { return EAIAttackResult::ATTACK_OUTOFRANGE; }

	// Don't need aiming or special LOS checks for Xenocide as it's an AOE attack, just make sure we're close enough and don't have a wall in the way
	if (Weapon == EAIWeaponId::WEAPON_SKULK_XENOCIDE)
	{
		return (UTIL_QuickTrace(Edict, BotLocation, TargetLocation))
			? EAIAttackResult::ATTACK_SUCCESS
			: EAIAttackResult::ATTACK_BLOCKED;
	}

	if (Weapon == EAIWeaponId::WEAPON_ONOS_CHARGE)
	{
		const NavAgentProfile* OnosProfile = GetBaseAgentProfile(EAINavProfileIndex::NAV_PROFILE_ONOS);

		if (!OnosProfile) { return EAIAttackResult::ATTACK_SUCCESS; }

		const float PlayerRadius = GetPlayerRadius();

		return (AINAV_IsPointDirectlyReachable(OnosProfile, UTIL_GetFloorUnderEntity(Edict), UTIL_GetFloorUnderEntity(Target), Vector(PlayerRadius, PlayerRadius, 50.0f)))
			? EAIAttackResult::ATTACK_SUCCESS
			: EAIAttackResult::ATTACK_BLOCKED;
	}

	// For charge and stomp, we can go through stuff so don't need to check for being blocked
	if (Weapon == EAIWeaponId::WEAPON_ONOS_STOMP)
	{
		if (!UTIL_QuickTrace(Edict, GetLocation(), TargetLocation) || fabsf(BotLocation.z - TargetLocation.z) > 50.0f) { return EAIAttackResult::ATTACK_BLOCKED; }

		return EAIAttackResult::ATTACK_SUCCESS;
	}

	// We only check LOS against actual collision to determine if we can actually shoot their hitbox and not just the visual representation
	const Vector FoundTargetPoint = ViewComponent.GetPointOnEdictWithLOS(Target, /* Collision Only */ true);

	return (!vIsZero(FoundTargetPoint))
		? EAIAttackResult::ATTACK_SUCCESS
		: EAIAttackResult::ATTACK_BLOCKED;
}

void AvHAIPlayer::PrintDebugInfo(edict_t* OutputPlayer)
{
	char buf[511];
	char interbuf[164];

	sprintf(buf, "Bot: %s\n\n", Player->GetPlayerName().c_str());

	const Vector DestinationLocation = GetCurrentMoveDestination();

	const bool bHasDestination = !vIsZero(DestinationLocation);

	sprintf(interbuf, "Move Destination: %s\n", (bHasDestination) ? vToString(DestinationLocation) : "None");
	strcat(buf, interbuf);

	if (!bHasDestination)
	{
		UTIL_DrawHUDText(OutputPlayer, 0, 0.1f, 0.1f, 255, 255, 255, buf);
		return;
	}

	const AvHAIMoveTask* CurrentMoveTask = MoveComponent.GetCurrentMoveTask();


	sprintf(interbuf, "Current Move Task Type: %s\n", (CurrentMoveTask) ? UTIL_MovementTaskTypeToChar(CurrentMoveTask->TaskType) : "None");
	strcat(buf, interbuf);

	if (CurrentMoveTask && CurrentMoveTask->HasPath())
	{
		const AvHAIPathNode* CurrentPathNode = CurrentMoveTask->TaskPath.GetCurrentPathNode();

		if (CurrentPathNode)
		{
			char FlagName[64];
			GetFlagName(CurrentPathNode->MovementFlag, FlagName);

			sprintf(interbuf, "Current Path Node Type: %s\n", FlagName);
			strcat(buf, interbuf);
		}
	}

	UTIL_DrawHUDText(OutputPlayer, 0, 0.1f, 0.1f, 255, 255, 255, buf);
}
