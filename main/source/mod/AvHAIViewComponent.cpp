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
	const Vector NewDesiredTargetView = OwningAIPlayer->GetLookTarget();

	if (vIsZero(NewDesiredTargetView))
	{
		bHasActiveViewTarget = false;
		return;
	}

	const bool bShouldSnapView = bSnapView || OwningAIPlayer->MoveComponent.RequiresSnapView();
	const bool bIsMovementView = OwningAIPlayer->MoveComponent.HasRequiredLookTarget();

	const edict_t* Edict = OwningAIPlayer->Edict;
	const bool bIsPlayerMarine = IsPlayerMarine(Edict);

	const float motion_tracking_skill = bIsPlayerMarine ? OwningAIPlayer->BotSkillSettings.marine_bot_motion_tracking_skill : OwningAIPlayer->BotSkillSettings.alien_bot_motion_tracking_skill;
	const float bot_aim_skill = bIsPlayerMarine ? OwningAIPlayer->BotSkillSettings.marine_bot_aim_skill : OwningAIPlayer->BotSkillSettings.alien_bot_aim_skill;

	const float ReactionInterval = fLerp(0.20f, 0.05f, motion_tracking_skill);
	if (bHasActiveViewTarget && !bShouldSnapView && !bIsMovementView && (gpGlobals->time - LastTargetTrackUpdate < ReactionInterval))
	{
		return;
	}

	const Vector DesiredViewForwardVector = vGetNormalized(NewDesiredTargetView - OwningAIPlayer->GetEyePosition());
	Vector NewTargetAngles = UTIL_VecToAngles(DesiredViewForwardVector);

	if (!vIsValid(NewTargetAngles))
	{
		NewTargetAngles = ZERO_VECTOR;
	}

	vClampViewAngles(NewTargetAngles);

	// Check how much the target itself moved since our last perception update
	Vector TargetShift = NewTargetAngles - PreviousTargetAngles;
	vClampViewAngles(TargetShift);
	const float MaxTargetShift = fmaxf(fabsf(TargetShift.x), fabsf(TargetShift.y));
	PreviousTargetAngles = NewTargetAngles;

	// Check how far we need to turn from our current view
	Vector ViewDelta = NewTargetAngles - CurrentInterpolatedView;
	vClampViewAngles(ViewDelta);
	const float MaxViewDelta = fmaxf(fabsf(ViewDelta.y), fabsf(ViewDelta.x));

	// Trigger sway only when the bot actually has to move its mouse (turning or tracking a moving target)
	if (!bShouldSnapView && !bIsMovementView && (MaxViewDelta > 1.5f || MaxTargetShift > 0.75f))
	{
		CurrentSwayIntensity = clampf(CurrentSwayIntensity + (MaxViewDelta / 25.0f) + (MaxTargetShift / 5.0f), 0.25f, 1.0f);
	}

	// Add flick under/overshoot only on larger turns when not navigating
	if (!bShouldSnapView && !bIsMovementView && MaxViewDelta > 15.0f)
	{
		const float MaxOvershoot = (MaxViewDelta / 90.0f) * fLerp(12.0f, 3.0f, bot_aim_skill);
		const float xOffset = frandrange(MaxOvershoot * 0.35f, MaxOvershoot) * (randbool() ? -1.0f : 1.0f);
		const float yOffset = frandrange(MaxOvershoot * 0.35f, MaxOvershoot) * (randbool() ? -1.0f : 1.0f);

		NewTargetAngles.x += xOffset;
		NewTargetAngles.y += yOffset;
		vClampViewAngles(NewTargetAngles);
	}

	InterpolatingViewTarget = NewTargetAngles;
	bHasActiveViewTarget = true;
	LastTargetTrackUpdate = gpGlobals->time;
	ViewInterpStartedTime = gpGlobals->time;
}

void AvHAIViewComponent::InterpolateView(float DeltaTime)
{
	if (!bHasActiveViewTarget) { return; }

	edict_t* Edict = OwningAIPlayer->Edict;
	const bool bIsPlayerMarine = IsPlayerMarine(Edict);

	const float bot_view_speed = bIsPlayerMarine ? OwningAIPlayer->BotSkillSettings.marine_bot_view_speed : OwningAIPlayer->BotSkillSettings.alien_bot_view_speed;
	const float bot_aim_skill = bIsPlayerMarine ? OwningAIPlayer->BotSkillSettings.marine_bot_aim_skill : OwningAIPlayer->BotSkillSettings.alien_bot_aim_skill;

	const bool bShouldSnapView = bSnapView || OwningAIPlayer->MoveComponent.RequiresSnapView();
	const bool bIsMovementView = OwningAIPlayer->MoveComponent.HasRequiredLookTarget();

	if (bShouldSnapView)
	{
		CurrentInterpolatedView.x = InterpolatingViewTarget.x;
		CurrentInterpolatedView.y = InterpolatingViewTarget.y;

		CurrentSwayIntensity = 0.0f;
		bHasActiveViewTarget = false;
		DesiredLookTarget = ZERO_VECTOR;
		bSnapView = false;
	}
	else
	{
		Vector RawDelta = InterpolatingViewTarget - CurrentInterpolatedView;
		vClampViewAngles(RawDelta);
		const float RawMaxDelta = fmaxf(fabsf(RawDelta.x), fabsf(RawDelta.y));

		// Ramp sway up if actively turning; decay smoothly to 0 once settled on target
		if (!bIsMovementView && RawMaxDelta > 1.25f)
		{
			CurrentSwayIntensity = clampf(CurrentSwayIntensity + DeltaTime * 3.0f, 0.0f, 1.0f);
		}
		else
		{
			CurrentSwayIntensity = clampf(CurrentSwayIntensity - DeltaTime * 2.8f, 0.0f, 1.0f);
		}

		Vector FinalTargetAngles = InterpolatingViewTarget;

		if (!bIsMovementView && CurrentSwayIntensity > 0.001f)
		{
			const float MaxSwayAmplitude = fLerp(2.0f, 0.4f, bot_aim_skill);
			const float ActiveSway = MaxSwayAmplitude * CurrentSwayIntensity;
			const float t = gpGlobals->time;

			// Lower frequencies prevent high-speed micro-vibration
			FinalTargetAngles.x += (sinf(t * 2.1f) * 0.65f + cosf(t * 4.3f) * 0.35f) * ActiveSway;
			FinalTargetAngles.y += (cosf(t * 1.9f) * 0.65f + sinf(t * 3.7f) * 0.35f) * ActiveSway;
			vClampViewAngles(FinalTargetAngles);
		}

		Vector ViewDelta = FinalTargetAngles - CurrentInterpolatedView;
		vClampViewAngles(ViewDelta);
		const float MaxViewDelta = fmaxf(fabsf(ViewDelta.y), fabsf(ViewDelta.x));

		// Smooth frame-rate-independent damping: eliminates judder on small corrections
		// while preserving fast turn speeds on large angles
		const float Sharpness = clampf(fLerp(14.0f, 7.0f, MaxViewDelta / 90.0f), 7.0f, 14.0f) * bot_view_speed;
		const float Alpha = 1.0f - expf(-Sharpness * DeltaTime);

		CurrentInterpolatedView.x += ViewDelta.x * Alpha;
		CurrentInterpolatedView.y += ViewDelta.y * Alpha;
		vClampViewAngles(CurrentInterpolatedView);

		if ((bIsMovementView && vEquals2D(CurrentInterpolatedView, FinalTargetAngles)) || (gpGlobals->time - ViewInterpStartedTime > 2.0f))
		{
			bHasActiveViewTarget = false;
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

bool AvHAIViewComponent::CanSeeObject(const edict_t* Object, bool bCollisionOnly)
{
	if (!IsObjectInFOV(Object)) { return false; }

	const Vector VisiblePoint = GetPointOnEdictWithLOS(Object, bCollisionOnly);

	return !vIsZero(VisiblePoint);
}

AvHAIAimPlane AvHAIViewComponent::GenerateTargetAimPlane(const edict_t* TargetEdict, bool bCollisionOnly, float Margin)
{
	AvHAIAimPlane Plane;

	if (!UTIL_IsEdictActive(TargetEdict)) { return Plane; }

	const Vector ViewerEyePos = OwningAIPlayer->GetEyePosition();

	Plane.Center = (TargetEdict->v.absmin + TargetEdict->v.absmax) * 0.5f;

	Vector ToViewer = ViewerEyePos - Plane.Center;

	const float Dist = ToViewer.Length();

	if (Dist < 1.0f)
	{
		return Plane;
	}

	ToViewer = ToViewer / Dist;

	// Use world up unless looking almost straight up or down (e.g. ceiling Skulk or overhead vent)
	Vector WorldUp(0.0f, 0.0f, 1.0f);

	if (fabsf(ToViewer.z) > 0.95f)
	{
		WorldUp = Vector(1.0f, 0.0f, 0.0f);
	}

	Plane.Right = CrossProduct(WorldUp, ToViewer).Normalize();
	Plane.Up = CrossProduct(ToViewer, Plane.Right).Normalize();

	if (bCollisionOnly)
	{
		// Project the target's 3D world-space collision AABB half-extents onto the 2D plane axes
		const Vector HalfExtents = (TargetEdict->v.absmax - TargetEdict->v.absmin) * 0.5f;

		Plane.HalfWidth = (fabsf(Plane.Right.x) * HalfExtents.x + fabsf(Plane.Right.y) * HalfExtents.y + fabsf(Plane.Right.z) * HalfExtents.z) * Margin;
		Plane.HalfHeight = (fabsf(Plane.Up.x) * HalfExtents.x + fabsf(Plane.Up.y) * HalfExtents.y + fabsf(Plane.Up.z) * HalfExtents.z) * Margin;

		Plane.bIsValid = true;

		return Plane;
	}

	// Approximate the visual model as an Oriented Bounding Box (OBB) aligned with the entity's facing direction
	Vector VisualHalfExtents = (TargetEdict->v.absmax - TargetEdict->v.absmin) * 0.5f;
	Vector VisualAngles = TargetEdict->v.angles;
	const bool bIsDucked = (TargetEdict->v.flags & FL_DUCKING) != 0;

	// In GoldSrc, player v.angles.x (pitch) is stored at 1/3 of view pitch; v_angle holds the true view pitch
	if (TargetEdict->v.flags & FL_CLIENT)
	{
		VisualAngles.x = TargetEdict->v.v_angle.x;
	}

	// Tailor visual OBB dimensions (Forward, Right, Up half-extents) for NS alien classes
	switch (TargetEdict->v.iuser3)
	{
		case AVH_USER3_ALIEN_PLAYER1: // Skulk (Collision hull: 16, 16, 18)
			VisualHalfExtents = Vector(34.0f, 16.0f, 16.0f);
			break;

		case AVH_USER3_ALIEN_PLAYER2: // Gorge (Collision hull: 16, 16, 18)
			VisualHalfExtents = Vector(24.0f, 20.0f, 18.0f);
			break;

		case AVH_USER3_ALIEN_PLAYER3: // Lerk (Collision hull: 16, 16, 18)
			VisualHalfExtents = Vector(26.0f, 36.0f, 16.0f);
			break;

		case AVH_USER3_ALIEN_PLAYER4: // Fade (Collision hull: 32, 32, 36 standing | 32, 32, 18 ducked)
		{
			// Scythes and hunched posture extend forward and slightly wider than the 64x64 hull
			VisualHalfExtents = Vector(42.0f, 38.0f, bIsDucked ? 24.0f : 40.0f);
			if (!bIsDucked)
			{
				Plane.Center.z += 4.0f;
			}

			break;
		}

		case AVH_USER3_ALIEN_PLAYER5: // Onos (Collision hull: 32, 32, 36 standing | 32, 32, 18 ducked)
			// Massive bulk: horn/head and tail extend well past 64 units; hump towers above the 72-unit hull
			VisualHalfExtents = Vector(64.0f, 44.0f, bIsDucked ? 32.0f : 52.0f);

			// Shift center up since the collision hull shares the floor (absmin.z) while the model grows upward
			Plane.Center.z += bIsDucked ? 14.0f : 16.0f;
			break;

		default:
			// Default fallback (Marines, structures, etc.): slightly pad for weapons/limbs sticking out
			VisualHalfExtents.x *= 1.15f;
			VisualHalfExtents.y *= 1.15f;
			break;
	}

	Vector Forward, Right, Up;
	UTIL_AnglesToVector(VisualAngles, &Forward, &Right, &Up);

	// Project the 3 oriented OBB axes onto the 2D aim plane's Right and Up vectors
	Plane.HalfWidth = (
		fabsf(DotProduct(Plane.Right, Forward)) * VisualHalfExtents.x +
		fabsf(DotProduct(Plane.Right, Right)) * VisualHalfExtents.y +
		fabsf(DotProduct(Plane.Right, Up)) * VisualHalfExtents.z
		) * Margin;

	Plane.HalfHeight = (
		fabsf(DotProduct(Plane.Up, Forward)) * VisualHalfExtents.x +
		fabsf(DotProduct(Plane.Up, Right)) * VisualHalfExtents.y +
		fabsf(DotProduct(Plane.Up, Up)) * VisualHalfExtents.z
		) * Margin;

	Plane.bIsValid = true;

	return Plane;
}

bool AvHAIViewComponent::HasLineOfSightToPoint(const edict_t* TargetEdict, const Vector& TestPoint)
{
	const Vector BotEyePos = OwningAIPlayer->GetEyePosition();
	const edict_t* BotEdict = OwningAIPlayer->Edict;

	TraceResult tr;
	UTIL_TraceLine(BotEyePos, TestPoint, dont_ignore_monsters, BotEdict->v.pContainingEntity, &tr);

	return (tr.pHit == TargetEdict || tr.flFraction >= 0.99f);
}

Vector AvHAIViewComponent::FindBestVisiblePointOnPlane(const edict_t* TargetEdict, const AvHAIAimPlane& Plane, AvHAIAimPointCache& Cache)
{
	if (!TargetEdict || !Plane.bIsValid) { return ZERO_VECTOR; }

	const edict_t* BotEdict = OwningAIPlayer->Edict;
	const Vector BotEyePos = OwningAIPlayer->GetEyePosition();

	// Stagger cache duration across bots (150ms - 195ms) to prevent 32-bot trace spikes on a single frame
	const float CacheDuration = 0.15f + (ENTINDEX(BotEdict) % 4) * 0.015f;

	// 1. Check existing cache first
	if (Cache.LastTarget == TargetEdict && (gpGlobals->time - Cache.LastUpdateTime < CacheDuration))
	{
		// Negative cache hit: target was fully occluded recently, wait before re-sampling
		if (vIsZero(Cache.CachedWorldPoint)) { return ZERO_VECTOR; }

		// Re-apply the cached local offset to the target's current center so moving targets stay tracked smoothly
		const Vector ReprojectedPoint = Plane.Center + Cache.CachedLocalOffset;

		if (HasLineOfSightToPoint(TargetEdict, ReprojectedPoint))
		{
			return ReprojectedPoint;
		}
	}

	// 2. Fast path: test the dead center first (1 trace when target is in the open)
	if (HasLineOfSightToPoint(TargetEdict, Plane.Center))
	{
		Cache.LastTarget = TargetEdict;
		Cache.CachedLocalOffset = g_vecZero;
		Cache.CachedWorldPoint = Plane.Center;
		Cache.LastUpdateTime = gpGlobals->time;
		return Plane.Center;
	}

	// 3. Centre-biased ring offsets (normalized -1..1 in plane space)
	// Inner cross catches partial body peeks; outer corners catch head-glitches, feet, or vent edges
	static const Vector2D SampleOffsets[] =
	{
		{  0.0f,  0.35f }, {  0.0f, -0.35f }, { -0.35f,  0.0f }, {  0.35f,  0.0f },
		{ -0.65f,  0.65f }, {  0.65f,  0.65f }, { -0.65f, -0.65f }, {  0.65f, -0.65f }
	};

	for (const Vector2D& Offset : SampleOffsets)
	{
		const Vector LocalOffset = (Plane.Right * (Offset.x * Plane.HalfWidth)) + (Plane.Up * (Offset.y * Plane.HalfHeight));
		const Vector CandidatePoint = Plane.Center + LocalOffset;

		if (HasLineOfSightToPoint(TargetEdict, CandidatePoint))
		{
			Cache.LastTarget = TargetEdict;
			Cache.CachedLocalOffset = LocalOffset;
			Cache.CachedWorldPoint = CandidatePoint;
			Cache.LastUpdateTime = gpGlobals->time;
			return CandidatePoint;
		}
	}

	// 4. Cache negative result so occluded targets don't trigger 9 traces every frame
	Cache.LastTarget = TargetEdict;
	Cache.CachedLocalOffset = ZERO_VECTOR;
	Cache.CachedWorldPoint = ZERO_VECTOR;
	Cache.LastUpdateTime = gpGlobals->time;

	return ZERO_VECTOR;
}

Vector AvHAIViewComponent::GetPointOnEdictWithLOS(const edict_t* TargetEdict, bool bCollisionOnly)
{
	AvHAIAimPlane AimPlane = GenerateTargetAimPlane(TargetEdict, bCollisionOnly);
	return FindBestVisiblePointOnPlane(TargetEdict, AimPlane, AimPointCache);
}
