#include "AvHAIViewComponent.h"
#include "AvHAIPlayer.h"
#include "AvHAIPlayerUtil.h"

void AvHAIViewComponent::Initialize(AvHAIPlayer* NewOwningAIPlayer)
{
	OwningAIPlayer = NewOwningAIPlayer;
}

void AvHAIViewComponent::UpdateView(float DeltaTime)
{
	BotUpdateDesiredViewRotation();
	InterpolateView(DeltaTime);
	UpdateViewFrustum();
}

void AvHAIViewComponent::BotUpdateDesiredViewRotation()
{
	const bool bShouldSnapView = bSnapView || OwningAIPlayer->MoveComponent.RequiresSnapView();

	// If we are in the process of interpolating towards a current view target, don't interrupt and let it finish
	if (!vIsZero(InterpolatingViewTarget) && !bShouldSnapView) { return; }

	const Vector NewDesiredTargetView = OwningAIPlayer->GetLookTarget();

	if (vIsZero(NewDesiredTargetView)) { return; }

	const bool bIsMovementView = OwningAIPlayer->MoveComponent.HasRequiredLookTarget();

	ViewInterpStartedTime = gpGlobals->time;

	const Vector DesiredViewForwardVector = vGetNormalized(NewDesiredTargetView - OwningAIPlayer->GetEyePosition());

	InterpolatingViewTarget = UTIL_VecToAngles(DesiredViewForwardVector);

	if (!vIsValid(InterpolatingViewTarget))
	{
		InterpolatingViewTarget = ZERO_VECTOR;
	}

	vClampViewAngles(InterpolatingViewTarget);

	if (bShouldSnapView)
	{
		return;
	}

	const edict_t* Edict = OwningAIPlayer->Edict;

	Vector ViewDelta = InterpolatingViewTarget - CurrentInterpolatedView;

	vClampViewAngles(ViewDelta);

	const float MaxViewDelta = fmaxf(fabsf(ViewDelta.y), fabsf(ViewDelta.x));

	const bool bIsPlayerMarine = IsPlayerMarine(Edict);

	const float motion_tracking_skill = (bIsPlayerMarine) ? OwningAIPlayer->BotSkillSettings.marine_bot_motion_tracking_skill : OwningAIPlayer->BotSkillSettings.alien_bot_motion_tracking_skill;
	const float bot_view_speed = (bIsPlayerMarine) ? OwningAIPlayer->BotSkillSettings.marine_bot_view_speed : OwningAIPlayer->BotSkillSettings.alien_bot_view_speed;
	const float bot_aim_skill = (bIsPlayerMarine) ? OwningAIPlayer->BotSkillSettings.marine_bot_aim_skill : OwningAIPlayer->BotSkillSettings.alien_bot_aim_skill;

	ViewInterpolationSpeed = (MaxViewDelta >= 45.0f)
		? 350.0f
		: (MaxViewDelta >= 25.0f) ? 175.0f
		: (MaxViewDelta >= 5.0f) ? 50.0f : 35.0f;

	ViewInterpolationSpeed *= bot_view_speed;

	// If this is not a look direction needed for movement, we can add some random offsets to make the bot's aim less perfect and more human-like
	// We don't do this for movement-required look directions because it could cause the bot to miss jumps, wall-climbs, ladder climbs etc.
	if (!bIsMovementView)
	{
		const float AimOffset = (MaxViewDelta >= 45.0f)
			? frandrange(10.0f, 20.0f)
			: (MaxViewDelta >= 25.0f)
			? frandrange(5.0f, 10.0f)
			: (MaxViewDelta >= 5.0f) ? frandrange(2.0f, 5.0f) : 0.0f;

		const float xOffset = AimOffset * (randbool() ? -1.0f : 1.0f);
		const float yOffset = AimOffset * (randbool() ? -1.0f : 1.0f);

		InterpolatingViewTarget.x += xOffset;
		InterpolatingViewTarget.y += yOffset;
	}

	// We once again clamp everything to valid values in case the offsets we applied above took us above that

	vClampViewAngles(InterpolatingViewTarget);
}

void AvHAIViewComponent::InterpolateView(float DeltaTime)
{
	if (vIsZero(InterpolatingViewTarget)) { return; }

	edict_t* Edict = OwningAIPlayer->Edict;

	const bool bShouldSnapView = bSnapView || OwningAIPlayer->MoveComponent.RequiresSnapView();

	if (bShouldSnapView)
	{
		CurrentInterpolatedView.x = InterpolatingViewTarget.x;
		CurrentInterpolatedView.y = InterpolatingViewTarget.y;

		InterpolatingViewTarget = ZERO_VECTOR;
		DesiredLookTarget = ZERO_VECTOR;
		bSnapView = false;
	}
	else
	{
		Vector ViewDelta = InterpolatingViewTarget - CurrentInterpolatedView;

		vClampViewAngles(ViewDelta);

		CurrentInterpolatedView.x = fInterpConstantTo(CurrentInterpolatedView.x, InterpolatingViewTarget.x, DeltaTime, ViewInterpolationSpeed);
		CurrentInterpolatedView.y += fInterpConstantTo(0.0f, ViewDelta.y, DeltaTime, ViewInterpolationSpeed);

		vClampViewAngles(CurrentInterpolatedView);

		if (vEquals2D(CurrentInterpolatedView, InterpolatingViewTarget) || gpGlobals->time - ViewInterpStartedTime > 2.0f)
		{
			InterpolatingViewTarget = ZERO_VECTOR;
			DesiredLookTarget = ZERO_VECTOR;
			bSnapView = false;
		}
	}

	Edict->v.v_angle.x = CurrentInterpolatedView.x;
	Edict->v.v_angle.y = CurrentInterpolatedView.y;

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

void AvHAIViewComponent::UpdateViewFrustum()
{
	const edict_t* Edict = OwningAIPlayer->Edict;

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

	UTIL_SetFrustumPlane(&ViewFrustumPlanes[FRUSTUM_PLANE_TOP], ftl, ntl, ntr);
	UTIL_SetFrustumPlane(&ViewFrustumPlanes[FRUSTUM_PLANE_BOTTOM], fbr, nbr, nbl);
	UTIL_SetFrustumPlane(&ViewFrustumPlanes[FRUSTUM_PLANE_LEFT], fbl, nbl, ntl);
	UTIL_SetFrustumPlane(&ViewFrustumPlanes[FRUSTUM_PLANE_RIGHT], ftr, ntr, nbr);
	UTIL_SetFrustumPlane(&ViewFrustumPlanes[FRUSTUM_PLANE_NEAR], nbr, ntr, ntl);
	UTIL_SetFrustumPlane(&ViewFrustumPlanes[FRUSTUM_PLANE_FAR], fbl, ftl, ftr);
}

bool AvHAIViewComponent::IsObjectInFOV(const edict_t* Object) const
{
	if (!UTIL_IsEdictActive(Object) || (Object->v.effects & EF_NODRAW)) { return false; }

	if (IsEdictPlayer(Object) && !IsPlayerActiveInGame(Object)) { return false; }

	// To make things a little more accurate, we're going to treat players as cylinders rather than boxes
	for (int i = 0; i < 6; i++)
	{
		// Our cylinder must be inside all planes to be visible, otherwise return false
		if (!UTIL_CylinderInsidePlane(&ViewFrustumPlanes[i], Object->v.origin - Vector(0.0f, 0.0f, 5.0f), 60.0f, 16.0f))
		{
			return false;
		}
	}

	return true;
}

bool AvHAIViewComponent::CanSeeObject(const edict_t* Object) const
{
	if (!IsObjectInFOV(Object)) { return false; }

	return false;
}
