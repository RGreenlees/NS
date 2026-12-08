//
// EvoBot - Neoptolemus' Natural Selection bot, based on Botman's HPB bot template
//
// AvHAIViewComponent.h
//
// Handles the bot's view logic, including field of view, view interpolation, and visibility checks
//

#pragma once

#ifndef AVH_AI_VIEW_COMPONENT_H
#define AVH_AI_VIEW_COMPONENT_H

#include "AvHAIMath.h"
#include <dlls/util.h>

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

// This is generated to determine which parts of a target's hitbox are visible to the bot.
// It is a plane that is perpendicular to the bot's view direction, and is centered on the target's hitbox center.
struct AvHAIAimPlane
{
	bool bIsValid = false;
	Vector Center = g_vecZero;
	Vector Right = g_vecZero;
	Vector Up = g_vecZero;
	float HalfWidth = 0.0f;
	float HalfHeight = 0.0f;
};

// This caches the last known aim point for a given target, so that the bot doesn't have to recalculate it every frame.
struct AvHAIAimPointCache
{
	const edict_t* LastTarget = nullptr;
	Vector CachedWorldPoint = g_vecZero;
	Vector CachedLocalOffset = g_vecZero; // Offset relative to TargetCenter
	float LastUpdateTime = 0.0f;
};

struct AvHAIViewComponent
{
	struct AvHAIPlayer* OwningAIPlayer = nullptr;

	Vector DesiredLookTarget = g_vecZero;
	bool bSnapView = false;
	bool bHasActiveViewTarget = false;

	Vector InterpolatingViewTarget = g_vecZero;
	Vector PreviousTargetAngles = g_vecZero;
	Vector CurrentInterpolatedView = g_vecZero;
	float LastTargetTrackUpdate = 0.0f; // Add a delay to how frequently a bot can track a target's movements
	float ViewInterpolationSpeed = 0.0f; // How fast should the bot turn its view for this interpolated movement? Depends on distance to turn
	float ViewInterpStartedTime = 0.0f; // Used for interpolation
	float CurrentSwayIntensity = 0.0f;

	float ViewUpdateRate = 0.2f; // How frequently the bot can react to new sightings of enemies etc.
	float LastViewUpdateTime = 0.0f; // Used to throttle view updates based on ViewUpdateRate

	AvHAIAimPointCache AimPointCache;
	AvHBotViewFrustumPlane ViewFrustumPlanes[6]; // Bot's view frustum. Essentially, their "screen" for determining visibility of stuff

	void Initialize(AvHAIPlayer* NewOwningAIPlayer);

	void UpdateView(float DeltaTime);
	void BotUpdateDesiredViewRotation();
	void InterpolateView(float DeltaTime);
	void UpdateViewFrustum();

	// Returns true if the object is within the FOV, but does not check LOS
	bool IsObjectInFOV(const edict_t* Object) const;

	// Returns true if the object is in the bot's FOV and there is a visible point with LOS
	bool CanSeeObject(const edict_t* Object, bool bCollisionOnly);

	bool HasLineOfSightToPoint(const edict_t* TargetEdict, const Vector& TestPoint);
	Vector FindBestVisiblePointOnPlane(const edict_t* TargetEdict, const AvHAIAimPlane& Plane, AvHAIAimPointCache& Cache);
	AvHAIAimPlane GenerateTargetAimPlane(const edict_t* TargetEdict, bool bCollisionOnly, float Margin = 0.85f);

	Vector GetPointOnEdictWithLOS(const edict_t* TargetEdict, bool bCollisionOnly);
};

#endif
