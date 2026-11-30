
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
	BotNavInfo.OwningAIPlayer = this;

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
	return !vIsZero(BotNavInfo.NextFrameMovementInput.RequiredLookLocation) && !vIsZero(ViewInfo.DesiredLookTarget);
}

Vector AvHAIPlayer::GetLookTarget() const
{
	return !vIsZero(BotNavInfo.NextFrameMovementInput.RequiredLookLocation)
		? BotNavInfo.NextFrameMovementInput.RequiredLookLocation
		: ViewInfo.DesiredLookTarget;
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
	return BotNavInfo.MoveTo(DesiredLocation);
}

void AvHAIPlayer::InterruptReload()
{
	if (IsPlayerReloading(Player))
	{
		BotNavInfo.NextFrameMovementInput.Button |= IN_ATTACK;
	}
}

void AvHAIPlayer::Jump(bool bDuckJump)
{
	if (IsOnGround() || IsOnLadder())
	{
		if (gpGlobals->time - BotNavInfo.LandedTime >= 0.2f)
		{
			BotNavInfo.NextFrameMovementInput.Button |= IN_JUMP;
			BotNavInfo.bHasAttemptedJump = true;
		}
	}
	else
	{
		if (bDuckJump)
		{
			BotNavInfo.NextFrameMovementInput.Button |= IN_DUCK;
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

	return Vector(Edict->v.origin.x, Edict->v.origin.y, Edict->v.absmin.z);
}

Vector AvHAIPlayer::GetTopOfHitbox() const
{
	if (FNullEnt(Edict)) { return ZERO_VECTOR; }

	return Vector(Edict->v.origin.x, Edict->v.origin.y, Edict->v.absmax.z);
}

void AvHAIPlayer::DroneThink(float DeltaTime)
{
	if (!vIsZero(DebugDestination))
	{
		EAINavMoveResult MoveResult = MoveTo(DebugDestination);
		DEBUG_DrawPath();
		PrintDebugInfo();

		if (MoveResult == EAINavMoveResult::NAV_MOVE_CORE_PATH_COMPLETE)
		{
			DebugDestination = ZERO_VECTOR;
		}
	}
}

void AvHAIPlayer::TestNavThink(float DeltaTime)
{
	if (!vIsZero(DebugDestination))
	{
		UTIL_DrawLine(INDEXENT(1), GetLocation(), DebugDestination);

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
		if (BotNavInfo.AirTime > 0.0f || BotNavInfo.bHasAttemptedJump)
		{
			BotNavInfo.LandedTime = gpGlobals->time;
			BotNavInfo.AirTime = 0.0f;
			BotNavInfo.bHasAttemptedJump = false;
		}
	}
	else
	{
		BotNavInfo.AirTime += DeltaTime;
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

void AvHAIPlayer::UpdateView(float DeltaTime)
{
	BotUpdateDesiredViewRotation();
	InterpolateView(DeltaTime);
	UpdateViewFrustum();
}

void AvHAIPlayer::EndThink(float DeltaTime)
{
	BotNavInfo.GenerateMovementInputs(Edict->v.v_angle, Edict->v.maxspeed);

	const EAIWeaponId RequiredMovementWeapon = BotNavInfo.GetRequiredMoveWeapon();
	const Vector MovementVelocityOverride = BotNavInfo.GetVelocityOverride();
	const int MovementButtonInputs = BotNavInfo.GetMovementButtonInputs();

	const EAIWeaponId NewSwitchWeapon = (RequiredMovementWeapon != EAIWeaponId::WEAPON_INVALID)
		? RequiredMovementWeapon
		: RequiredCombatWeapon;

	if (NewSwitchWeapon != EAIWeaponId::WEAPON_INVALID && NewSwitchWeapon != GetCurrentWeapon())
	{
		SwitchToWeapon(NewSwitchWeapon);
	}

	UpdateView(DeltaTime);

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

	const int ThisFrameButtonInput = ButtonInputs | BotNavInfo.GetMovementButtonInputs();

	// Simulate PM_PlayerMove so client prediction and stuff can be executed correctly.
	RUN_AI_MOVE(Edict, Edict->v.v_angle, BotNavInfo.GetForwardInputAxis(),
		BotNavInfo.GetSideInputAxis(), BotNavInfo.GetVerticalInputAxis(), ThisFrameButtonInput, Impulse, (byte)AdjustedTimeMS);

	BotNavInfo.ClearMovementInputs();
	DesiredLookLocation = ZERO_VECTOR;
	bSnapView = false;
}

void AvHAIPlayer::BotUpdateDesiredViewRotation()
{
	const bool bSnapView = ViewInfo.bSnapView || BotNavInfo.NextFrameMovementInput.bSnapView;

	// If we are in the process of interpolating towards a current view target, don't interrupt and let it finish
	if (!vIsZero(ViewInfo.InterpolatingViewTarget) && !bSnapView) { return; }

	const Vector NewDesiredTargetView = GetLookTarget();

	if (vIsZero(NewDesiredTargetView)) { return; }

	const bool bIsMovementView = !vIsZero(BotNavInfo.NextFrameMovementInput.RequiredLookLocation);

	ViewInfo.ViewInterpStartedTime = gpGlobals->time;

	const Vector DesiredViewForwardVector = vGetNormalized(NewDesiredTargetView - GetEyePosition());

	ViewInfo.InterpolatingViewTarget = UTIL_VecToAngles(DesiredViewForwardVector);

	if (!vIsValid(ViewInfo.InterpolatingViewTarget))
	{
		ViewInfo.InterpolatingViewTarget = ZERO_VECTOR;
	}

	vClampViewAngles(ViewInfo.InterpolatingViewTarget);

	if (bSnapView)
	{
		return;
	}

	Vector ViewDelta = ViewInfo.InterpolatingViewTarget - ViewInfo.CurrentInterpolatedView;

	vClampViewAngles(ViewDelta);

	float MaxViewDelta = fmaxf(fabsf(ViewDelta.y), fabsf(ViewDelta.x));

	float motion_tracking_skill = (IsPlayerMarine(Edict)) ? BotSkillSettings.marine_bot_motion_tracking_skill : BotSkillSettings.alien_bot_motion_tracking_skill;
	float bot_view_speed = (IsPlayerMarine(Edict)) ? BotSkillSettings.marine_bot_view_speed : BotSkillSettings.alien_bot_view_speed;
	float bot_aim_skill = (IsPlayerMarine(Edict)) ? BotSkillSettings.marine_bot_aim_skill : BotSkillSettings.alien_bot_aim_skill;

	ViewInfo.ViewInterpolationSpeed = (MaxViewDelta >= 45.0f)
		? 350.0f
		: (MaxViewDelta >= 25.0f) ? 175.0f
			: (MaxViewDelta >= 5.0f) ? 50.0f : 35.0f;

	ViewInfo.ViewInterpolationSpeed *= bot_view_speed;

	// If this is not a look direction needed for movement, we can add some random offsets to make the bot's aim less perfect and more human-like
	// We don't do this for movement-required look directions because it could cause the bot to miss jumps, wall-climbs, ladder climbs etc.
	if (!bIsMovementView)
	{
		const float AimOffset = (MaxViewDelta >= 45.0f)
			? frandrange(10.0f, 20.0f)
			: (MaxViewDelta >= 25.0f)
				? frandrange(5.0f, 10.0f)
				: (MaxViewDelta >= 5.0f) ? frandrange(2.0f, 5.0f) : 0.0f;

		const float xOffset = AimOffset * (randbool()) ? -1.0f : 1.0f;
		const float yOffset = AimOffset * (randbool()) ? -1.0f : 1.0f;

		ViewInfo.InterpolatingViewTarget.x += xOffset;
		ViewInfo.InterpolatingViewTarget.y += yOffset;
	}

	// We once again clamp everything to valid values in case the offsets we applied above took us above that

	vClampViewAngles(ViewInfo.InterpolatingViewTarget);
}

void AvHAIPlayer::InterpolateView(float DeltaTime)
{
	if (vIsZero(ViewInfo.InterpolatingViewTarget)) { return; }

	const bool bSnapView = ViewInfo.bSnapView || BotNavInfo.NextFrameMovementInput.bSnapView;

	if (bSnapView)
	{
		ViewInfo.CurrentInterpolatedView.x = ViewInfo.InterpolatingViewTarget.x;
		ViewInfo.CurrentInterpolatedView.y = ViewInfo.InterpolatingViewTarget.y;

		ViewInfo.InterpolatingViewTarget = ZERO_VECTOR;
	}
	else
	{
		Vector ViewDelta = ViewInfo.InterpolatingViewTarget - ViewInfo.CurrentInterpolatedView;

		vClampViewAngles(ViewDelta);

		ViewInfo.CurrentInterpolatedView.x = fInterpConstantTo(ViewInfo.CurrentInterpolatedView.x, ViewInfo.InterpolatingViewTarget.x, DeltaTime, ViewInfo.ViewInterpolationSpeed);
		ViewInfo.CurrentInterpolatedView.y += fInterpConstantTo(0.0f, ViewDelta.y, DeltaTime, ViewInfo.ViewInterpolationSpeed);

		vClampViewAngles(ViewInfo.CurrentInterpolatedView);

		if (vEquals2D(ViewInfo.CurrentInterpolatedView, ViewInfo.InterpolatingViewTarget) || gpGlobals->time - ViewInfo.ViewInterpStartedTime > 2.0f)
		{
			ViewInfo.InterpolatingViewTarget = ZERO_VECTOR;
		}
	}

	Edict->v.v_angle.x = ViewInfo.CurrentInterpolatedView.x;
	Edict->v.v_angle.y = ViewInfo.CurrentInterpolatedView.y;

	// set the body angles to point the gun correctly
	Edict->v.angles.x = Edict->v.v_angle.x / 3;
	Edict->v.angles.y = Edict->v.v_angle.y;
	Edict->v.angles.z = 0;

	// adjust the view angle pitch to aim correctly (MUST be after body v.angles stuff)
	Edict->v.v_angle.x = -Edict->v.v_angle.x;
	// Paulo-La-Frite - END

	Edict->v.ideal_yaw = Edict->v.v_angle.y;

	if (Edict->v.ideal_yaw > 180)
		Edict->v.ideal_yaw -= 360;

	if (Edict->v.ideal_yaw < -180)
		Edict->v.ideal_yaw += 360;
}

void AvHAIPlayer::LookAt(const Vector& LocationTarget, bool bSnapView)
{
	ViewInfo.DesiredLookTarget = LocationTarget;
	ViewInfo.bSnapView = bSnapView;
}

void AvHAIPlayer::LookAt(const edict_t* Target, bool bSnapView)
{
	if (FNullEnt(Target)) { return; }

	ViewInfo.DesiredLookTarget = UTIL_GetCentreOfEntity(Target);
	ViewInfo.bSnapView = bSnapView;
}

void AvHAIPlayer::UpdateViewFrustum()
{
	MAKE_VECTORS(Edict->v.v_angle);
	Vector up = gpGlobals->v_up;
	Vector forward = gpGlobals->v_forward;
	Vector right = gpGlobals->v_right;

	Vector fc = (Edict->v.origin + Edict->v.view_ofs) + (forward * BOT_MAX_VIEW);

	Vector fbl = fc + (up * f_ffheight * 0.5f) - (right * f_ffwidth * 0.5f);
	Vector fbr = fc + (up * f_ffheight * 0.5f) + (right * f_ffwidth * 0.5f);
	Vector ftl = fc - (up * f_ffheight * 0.5f) - (right * f_ffwidth * 0.5f);
	Vector ftr = fc - (up * f_ffheight * 0.5f) + (right * f_ffwidth * 0.5f);

	Vector nc = (Edict->v.origin + Edict->v.view_ofs) + (forward * BOT_MIN_VIEW);

	Vector nbl = nc + (up * f_fnheight * 0.5f) - (right * f_fnwidth * 0.5f);
	Vector nbr = nc + (up * f_fnheight * 0.5f) + (right * f_fnwidth * 0.5f);
	Vector ntl = nc - (up * f_fnheight * 0.5f) - (right * f_fnwidth * 0.5f);
	Vector ntr = nc - (up * f_fnheight * 0.5f) + (right * f_fnwidth * 0.5f);

	UTIL_SetFrustumPlane(&ViewInfo.ViewFrustumPlanes[FRUSTUM_PLANE_TOP], ftl, ntl, ntr);
	UTIL_SetFrustumPlane(&ViewInfo.ViewFrustumPlanes[FRUSTUM_PLANE_BOTTOM], fbr, nbr, nbl);
	UTIL_SetFrustumPlane(&ViewInfo.ViewFrustumPlanes[FRUSTUM_PLANE_LEFT], fbl, nbl, ntl);
	UTIL_SetFrustumPlane(&ViewInfo.ViewFrustumPlanes[FRUSTUM_PLANE_RIGHT], ftr, ntr, nbr);
	UTIL_SetFrustumPlane(&ViewInfo.ViewFrustumPlanes[FRUSTUM_PLANE_NEAR], nbr, ntr, ntl);
	UTIL_SetFrustumPlane(&ViewInfo.ViewFrustumPlanes[FRUSTUM_PLANE_FAR], fbl, ftl, ftr);
}

bool AvHAIPlayer::IsObjectInFOV(const edict_t* Object) const
{
	if (!UTIL_IsEdictActive(Object) || (Object->v.effects & EF_NODRAW)) { return false; }

	if (IsEdictPlayer(Object) && !IsPlayerActiveInGame(Object)) { return false; }

	// To make things a little more accurate, we're going to treat players as cylinders rather than boxes
	for (int i = 0; i < 6; i++)
	{
		// Our cylinder must be inside all planes to be visible, otherwise return false
		if (!UTIL_CylinderInsidePlane(&ViewInfo.ViewFrustumPlanes[i], Object->v.origin - Vector(0.0f, 0.0f, 5.0f), 60.0f, 16.0f))
		{
			return false;
		}
	}

	return true;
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

	Vector AimDir = vGetForwardVector2D(Edict->v.v_angle);
	Vector TargetAimDir = vGetNormalized2D(AimPoint - GetEyePosition());

	float AimDot = vDotProduct2D(AimDir, TargetAimDir);

	if (AimDot >= 0.95f)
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

	Vector AimDir = vGetForwardVector(Edict->v.v_angle);
	Vector TargetAimDir = Vector(AimDir.x, AimDir.y, 0.0f);

	Vector LookLoc = GetEyePosition() + (TargetAimDir * 100.0f);

	LookAt(LookLoc);

	float AimDot = vDotProduct(AimDir, TargetAimDir);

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
	for (auto MoveTaskIt = BotNavInfo.MovementTasks.begin(); MoveTaskIt != BotNavInfo.MovementTasks.end(); MoveTaskIt++)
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
		BotNavInfo.NavProfile = *GetBaseAgentProfile(EAINavProfileIndex::NAV_PROFILE_MARINE);

		const EAINavMovementFlag PhaseGateFlag = (Player->GetTeam() == GetGameRules()->GetTeamANumber())
			? EAINavMovementFlag::NAV_FLAG_PHASEGATE_TEAM1
			: EAINavMovementFlag::NAV_FLAG_PHASEGATE_TEAM2;

		const EAINavMovementFlag IgnorePhaseGateFlag = (PhaseGateFlag == EAINavMovementFlag::NAV_FLAG_PHASEGATE_TEAM1)
			? EAINavMovementFlag::NAV_FLAG_PHASEGATE_TEAM2
			: EAINavMovementFlag::NAV_FLAG_PHASEGATE_TEAM1;

		const EAINavMovementFlag IgnoreBlockageFlag = (Player->GetTeam() == GetGameRules()->GetTeamANumber())
			? EAINavMovementFlag::NAV_FLAG_BLOCKAGE_TEAM1
			: EAINavMovementFlag::NAV_FLAG_BLOCKAGE_TEAM2;

		BotNavInfo.NavProfile.Filters.addIncludeFlags(static_cast<unsigned int>(PhaseGateFlag));
		BotNavInfo.NavProfile.Filters.addExcludeFlags(static_cast<unsigned int>(IgnorePhaseGateFlag));
		BotNavInfo.NavProfile.Filters.addExcludeFlags(static_cast<unsigned int>(IgnoreBlockageFlag));
		return;
	}

	if (IsPlayerSkulk(Edict))
	{
		BotNavInfo.NavProfile = *GetBaseAgentProfile(EAINavProfileIndex::NAV_PROFILE_SKULK);

		if (PlayerHasWeapon(Player, EAIWeaponId::WEAPON_SKULK_LEAP))
		{
			BotNavInfo.NavProfile.Filters.addIncludeFlags(static_cast<unsigned int>(EAINavMovementFlag::NAV_FLAG_LEAP));
		}
		else
		{
			BotNavInfo.NavProfile.Filters.addExcludeFlags(static_cast<unsigned int>(EAINavMovementFlag::NAV_FLAG_LEAP));
		}

		const EAINavMovementFlag IgnoreBlockageFlag = (Player->GetTeam() == GetGameRules()->GetTeamANumber())
			? EAINavMovementFlag::NAV_FLAG_BLOCKAGE_TEAM1
			: EAINavMovementFlag::NAV_FLAG_BLOCKAGE_TEAM2;

		BotNavInfo.NavProfile.Filters.addExcludeFlags(static_cast<unsigned int>(IgnoreBlockageFlag));

		return;
	}

	if (IsPlayerGorge(Edict))
	{
		BotNavInfo.NavProfile = *GetBaseAgentProfile(EAINavProfileIndex::NAV_PROFILE_GORGE);

		const EAINavMovementFlag IgnoreBlockageFlag = (Player->GetTeam() == GetGameRules()->GetTeamANumber())
			? EAINavMovementFlag::NAV_FLAG_BLOCKAGE_TEAM1
			: EAINavMovementFlag::NAV_FLAG_BLOCKAGE_TEAM2;

		BotNavInfo.NavProfile.Filters.addExcludeFlags(static_cast<unsigned int>(IgnoreBlockageFlag));

		return;
	}

	if (IsPlayerLerk(Edict))
	{
		BotNavInfo.NavProfile = *GetBaseAgentProfile(EAINavProfileIndex::NAV_PROFILE_LERK);

		const EAINavMovementFlag IgnoreBlockageFlag = (Player->GetTeam() == GetGameRules()->GetTeamANumber())
			? EAINavMovementFlag::NAV_FLAG_BLOCKAGE_TEAM1
			: EAINavMovementFlag::NAV_FLAG_BLOCKAGE_TEAM2;

		BotNavInfo.NavProfile.Filters.addExcludeFlags(static_cast<unsigned int>(IgnoreBlockageFlag));

		return;
	}

	if (IsPlayerFade(Edict))
	{
		BotNavInfo.NavProfile = *GetBaseAgentProfile(EAINavProfileIndex::NAV_PROFILE_FADE);

		const EAINavMovementFlag IgnoreBlockageFlag = (Player->GetTeam() == GetGameRules()->GetTeamANumber())
			? EAINavMovementFlag::NAV_FLAG_BLOCKAGE_TEAM1
			: EAINavMovementFlag::NAV_FLAG_BLOCKAGE_TEAM2;

		BotNavInfo.NavProfile.Filters.addExcludeFlags(static_cast<unsigned int>(IgnoreBlockageFlag));

		return;
	}

	if (IsPlayerOnos(Edict))
	{
		BotNavInfo.NavProfile = *GetBaseAgentProfile(EAINavProfileIndex::NAV_PROFILE_ONOS);

		const EAINavMovementFlag IgnoreBlockageFlag = (Player->GetTeam() == GetGameRules()->GetTeamANumber())
			? EAINavMovementFlag::NAV_FLAG_BLOCKAGE_TEAM1
			: EAINavMovementFlag::NAV_FLAG_BLOCKAGE_TEAM2;

		BotNavInfo.NavProfile.Filters.addExcludeFlags(static_cast<unsigned int>(IgnoreBlockageFlag));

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
		LookAt(Target);
		TargetAimDir = vGetNormalized(UTIL_GetCentreOfEntity(Target) - EyePosition);
	}

	const Vector AimDir = vGetForwardVector(Edict->v.v_angle);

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

void AvHAIPlayer::DEBUG_DrawPath()
{
	AvHAIMoveTask* CurrentMoveTask = BotNavInfo.GetCurrentMoveTask();

	if (!CurrentMoveTask || !CurrentMoveTask->HasPath()) { return; }

	AINAV_DrawPath(&CurrentMoveTask->TaskPath);
}

Vector AvHAIPlayer::GetCurrentMoveDestination() const
{
	if (BotNavInfo.MovementTasks.size() > 0)
	{
		const AvHAIMoveTask& CoreTask = BotNavInfo.MovementTasks.at(0);

		return CoreTask.CoreTaskDestination;
	}

	return ZERO_VECTOR;
}

void AvHAIPlayer::GuardArea(const Vector& GuardPosition, float MaxRadius)
{
	if (vIsZero(GuardPosition)) { return; }

	GuardInfo.GuardRadius = MaxRadius;

	if (!vEquals(GuardPosition, GuardInfo.GuardLocation))
	{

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
	const Vector TargetLocation = UTIL_GetClosestPointOnEntityToLocation(EyePosition, Target);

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

	TraceResult hit;

	Vector StartTrace = EyePosition;

	Vector AttackDir = vGetNormalized(TargetLocation - StartTrace);

	Vector EndTrace = TargetLocation + (AttackDir * 1.0f);

	UTIL_TraceLine(StartTrace, EndTrace, dont_ignore_monsters, dont_ignore_glass, Edict->v.pContainingEntity, &hit);

	if (FNullEnt(hit.pHit))
	{
		return (hit.flFraction >= 1.0f)
			? EAIAttackResult::ATTACK_SUCCESS
			: EAIAttackResult::ATTACK_BLOCKED;
	}

	if (hit.pHit != Target)
	{
		return EAIAttackResult::ATTACK_BLOCKED;
	}

	return EAIAttackResult::ATTACK_SUCCESS;
}

void AvHAIPlayer::PrintDebugInfo()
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
		UTIL_DrawHUDText(INDEXENT(1), 0, 0.1f, 0.1f, 255, 255, 255, buf);
		return;
	}

	const AvHAIMoveTask* CurrentMoveTask = BotNavInfo.GetCurrentMoveTask();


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

	UTIL_DrawHUDText(INDEXENT(1), 0, 0.1f, 0.1f, 255, 255, 255, buf);
}
