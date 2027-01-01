#include "AvHAIMoveComponent.h"
#include "AvHAIPlayer.h"
#include "AvHAIPlayerUtil.h"
#include "AvHAIMapData.h"
#include "AvHServerUtil.h"
#include "AvHMovementUtil.h"
#include "AvHWeldable.h"
#include "AvHAIPlayerManager.h"

static constexpr float kLeapImpulse = 500.0f; // Impulse applied to the skulk when leaping
static constexpr float kBlinkImpulse = 225.0f; // Impulse applied to the fade each time it blinks
static constexpr float kMaxBlockedByIdleObjectTime = 5.0f; // How long to be stuck behind an idle map object before activating it remotely. Must be less than the 10s it takes to suicide
static constexpr float kMaxBlockedByPreparingObjectTime = 20.0f; // As above, but for an object which has been triggered and hasn't moved yet
static constexpr float kMaxClimbAbortTime = 5.0f; // How long to wait to land after letting go of a wall, before giving up and finding a new path anyway

static constexpr float kPlatformClearance = 8.0f; // How much space to leave between us and a moving platform while we wait for it

// Settings for leaping and blinking to get around faster (see PerformTravelLeap)
static constexpr float kTravelJumpSpeed = 268.0f; // Upwards speed when jumping. Leaping and blinking off the ground also includes a jump
static constexpr float kTravelGravity = 800.0f; // Gravity that applies to players
static constexpr float kTravelMaxLandingSpeedFactor = 1.7f; // Jumping cuts our speed to this many times our max speed. Must match BUNNYJUMP_MAX_SPEED_FACTOR
static constexpr float kTravelMinHopSpeedFactor = 1.15f; // Keep hopping when we land if we're going at least this many times faster than our max speed
static constexpr float kTravelMinLeapSpeedFactor = 0.75f; // Get up to at least this much of our max speed before leaping. The leap adds to it, so a standing start is a waste
static constexpr float kTravelEnergyReserve = 0.5f; // How much energy to save for combat. Lower this to leap more, raise it to arrive with more energy
static constexpr float kTravelMinLeapTime = 0.4f; // Leaps which give us less than this many seconds of extra speed aren't worth the energy
static constexpr float kTravelMinHopTime = 0.25f; // Don't bother hopping if we'd land sooner than this (e.g. low ceilings)
static constexpr float kTravelMaxAirTime = 1.2f; // If we'd be in the air for longer than this then we're probably about to go off a ledge
static constexpr float kTravelCheckInterval = 0.1f; // How long to wait before checking again if there wasn't room to leap
static constexpr float kTravelTurnRate = 6.28f; // How sharply to turn in mid-air, in radians per second. Roughly what a good player can do by air strafing
static constexpr float kTravelBrakeRate = 2000.0f; // How quickly to slow down in mid-air if we're going too fast to make a turn
static constexpr float kTravelNodeRadius = 24.0f; // How close to get to each path node before heading for the next, when predicting where a leap will take us
static constexpr float kTravelMaxLandingOffset = 64.0f; // How far from the path we're allowed to land

// Settings for "blind" moving without the nav mesh (see MoveToWithoutNav)
static constexpr int kMaxBlindMoveTracesPerFrame = 450; // How many traces all bots can use between them each frame. Raise this to find routes faster, lower it if the frame rate suffers
static constexpr int kMaxBlindMoveTracesPerBot = 150; // How many of those traces can be used by a single bot, so everyone gets a turn
static constexpr int kMaxBlindMoveExpansions = 256; // How many places a bot will look at before giving up on finding a route
static constexpr float kBlindMoveHeuristicScale = 1.25f; // How much to favour getting closer to the destination over finding the shortest route
static constexpr float kBlindMoveStepSize = 24.0f; // How far apart each step in the route is
static constexpr float kBlindMoveDirectDistance = 144.0f; // How far ahead to check if we can just go in a straight line
static constexpr float kBlindMoveDirectCheckInterval = 0.05f; // How often to check if we can go in a straight line
static constexpr float kBlindMoveClearance = 8.0f; // How much space we'd like either side of us
static constexpr float kBlindMoveStructureRadius = 256.0f; // How far away to consider structures for each step
static constexpr float kBlindMoveRetryDelay = 1.0f; // How long to wait before searching again if there was no route
static constexpr float kMaxBlindMoveStepHeight = 18.0f; // Max height a player can walk up without jumping
static constexpr float kMaxBlindMoveDrop = 200.0f; // Max height we will drop down blind. Any more than this could really hurt
static constexpr float kMaxBlindMoveSafeDrop = 800.0f; // As above, but for those who don't take falling damage
static constexpr float kMaxBlindMoveClimb = 400.0f; // Max height a skulk or fade will try and climb blind
static constexpr float kMaxBlindMoveStartRaise = 4.0f; // How far to raise our feet to find a clear starting point, in case we've sunk into the floor slightly (e.g. on a lift)
static constexpr float kMaxBlindMoveStepTime = 2.0f; // How long to spend on a single step before deciding it can't be done
static constexpr float kMaxBlindMoveClimbTime = 6.0f; // As above, but for climbing
static constexpr float kMaxBlindMoveStillTime = 1.0f; // How long we can be stationary while going in a straight line before looking for a way around

// Shared by all bots, as they think one after the other
static constexpr int kMaxBlindMoveStructures = 32;
static AIMovementStructureCollision BlindMoveNodeStructures[kMaxBlindMoveStructures];
static int NumBlindMoveNodeStructures = 0;
static float BlindMoveBudgetTime = -1.0f; // We make this global in case multiple bots are moving blind, so we don't accidentally choke the system.
static int BlindMoveTracesThisFrame = 0; // Across all the bots currently trying to generate a "blind" path, how many traces have we done this frame? Keeps performance good.

// Computes the exact horizontal velocity needed to land on TargetPosition given current Z and Vz.
// Returns false if the current vertical trajectory will not reach TargetZ (needs another leap/blink).
static bool ComputeIdealAirVelocityXY(
	const Vector& Start,
	const Vector& CurrentVel,
	const Vector& TargetPosition,
	Vector& OutIdealVelXY,
	float& OutTimeToLand)
{
	const float DeltaZ = TargetPosition.z - Start.z;
	const float a = 0.5f * GOLDSRC_GRAVITY;
	const float b = -CurrentVel.z;
	const float c = DeltaZ;
	const float Disc = b * b - 4.0f * a * c;

	if (Disc < 0.0f)
	{
		return false;
	}

	const float t = (-b + sqrtf(Disc)) / (2.0f * a);
	if (t <= 0.02f)
	{
		return false;
	}

	OutTimeToLand = t;
	OutIdealVelXY.x = (TargetPosition.x - Start.x) / t;
	OutIdealVelXY.y = (TargetPosition.y - Start.y) / t;
	OutIdealVelXY.z = 0.0f;
	return true;
}

// Where should we start looking for a path from? Flying bots go from exactly where they are, and everyone else has to start from the ground
static Vector GetPathStartLocation(const AvHAIPlayer* AIPlayer, const NavAgentProfile* NavProfile)
{
	return (NavProfile && NavProfile->bFlyingProfile)
		? AIPlayer->GetLocation()
		: UTIL_GetFloorUnderEntity(AIPlayer->Edict);
}

// Finds an enemy structure which is completely blocking our way while flying, so has to be destroyed to get past. The flight graph only knows about the
// map itself, so it can take us through a gap which someone has since built in. Returns null if there's nothing there, or if there's space to go around it
static const AvHAIBuildableStructure* GetStructureBlockingFlight(const AvHAIPathNode* PathNode, const edict_t* AIPlayer, AvHTeamNumber Team)
{
	const edict_t* BlockingEdict = AITAC_GetStructureBlockingTrace(PathNode->FromLocation, PathNode->ToLocation, head_hull, AIPlayer);

	if (FNullEnt(BlockingEdict)) { return nullptr; }

	const AvHAIBuildableStructure* Structure = AITAC_GetStructureFromEdict(BlockingEdict);

	if (!Structure || Structure->Team == Team) { return nullptr; }

	const Vector StructureCentre = UTIL_GetCentreOfEntity(BlockingEdict);
	const Vector NearestPoint = vClosestPointOnLine(PathNode->FromLocation, PathNode->ToLocation, StructureCentre);
	const Vector Direction = vGetNormalized(PathNode->ToLocation - PathNode->FromLocation);

	// How far to stay from the structure so that we don't touch it. This is just over half of our own width
	const float BodyClearance = 16.0f;
	const Vector HalfSize = BlockingEdict->v.size * 0.5f;
	const float Clearance = vSize3D(HalfSize) + BodyClearance;

	// Only look at the part of the path which is next to the structure
	const Vector StartPoint = NearestPoint - (Direction * fminf(Clearance, vDist3D(NearestPoint, PathNode->FromLocation)));
	const Vector EndPoint = NearestPoint + (Direction * fminf(Clearance, vDist3D(NearestPoint, PathNode->ToLocation)));

	// If we're going straight up or down then any direction will do
	const Vector UpVector = Vector(0.0f, 0.0f, 1.0f);
	const Vector RightVector = (fabsf(Direction.z) > 0.95f)
		? Vector(1.0f, 0.0f, 0.0f)
		: vGetNormalized(vCrossProduct(Direction, UpVector));
	const Vector OverVector = vGetNormalized(vCrossProduct(RightVector, Direction));

	const Vector SideDirections[8] =
	{
		OverVector,
		RightVector,
		-RightVector,
		vGetNormalized(OverVector + RightVector),
		vGetNormalized(OverVector - RightVector),
		-OverVector,
		vGetNormalized(-OverVector + RightVector),
		vGetNormalized(-OverVector - RightVector)
	};

	for (const Vector& SideDirection : SideDirections)
	{
		// How far the structure sticks out on this side of the path
		const float SideSize = (fabsf(SideDirection.x) * HalfSize.x) + (fabsf(SideDirection.y) * HalfSize.y) + (fabsf(SideDirection.z) * HalfSize.z);
		const float SideDistance = fmaxf(vDotProduct(StructureCentre - NearestPoint, SideDirection) + SideSize + BodyClearance, 0.0f);

		const Vector SideStart = StartPoint + (SideDirection * SideDistance);
		const Vector SideEnd = EndPoint + (SideDirection * SideDistance);

		// See if we could move over to this side, go past the structure, and then come back again
		if (!UTIL_QuickHullTrace(AIPlayer, StartPoint, SideStart, head_hull)) { continue; }
		if (!UTIL_QuickHullTrace(AIPlayer, SideStart, SideEnd, head_hull)) { continue; }
		if (!UTIL_QuickHullTrace(AIPlayer, SideEnd, EndPoint, head_hull)) { continue; }
		if (!FNullEnt(AITAC_GetStructureBlockingTrace(SideStart, SideEnd, head_hull, AIPlayer))) { continue; }

		return nullptr;
	}

	return Structure;
}

void AvHAIMoveComponent::Initialize(AvHAIPlayer* NewOwningAIPlayer)
{
	OwningAIPlayer = NewOwningAIPlayer;
}

EAINavMoveResult AvHAIMoveComponent::FollowPath(AvHAIPath* Path)
{
	if (!OwningAIPlayer || !Path || !Path->IsValidPath()) { return EAINavMoveResult::NAV_MOVE_NOPATH; }

	if (!Path->bTriedGeneratingFlightPath)
	{
		Path->GenerateFlightPath(OwningAIPlayer->GetLocation());
	}

	// Something has opened or been sealed off since we worked out our flight path (e.g. a vent was welded shut), so we might need to go another way
	if (Path->bGeneratedFlightPath && Path->FlightObstacleRevision != AIFLIGHT_GetObstacleRevision())
	{
		if (!RegeneratePath(Path)) { return EAINavMoveResult::NAV_MOVE_NOPATH; }
	}

	const AvHAIPathNode* CurrentPathNode = Path->GetCurrentPathNode();
	const AvHAIPathNode* NextPathNode = Path->GetNextPathNode();

	if (!CurrentPathNode || !CurrentPathNode->IsValidMove()) { return EAINavMoveResult::NAV_MOVE_NOPATH; }

	const bool bHasNextPathNode = NextPathNode && NextPathNode->IsValidMove();

	const NavAgentProfile* NavProfile = OwningAIPlayer->GetNavProfile();
	const edict_t* Edict = OwningAIPlayer->Edict;

	if (ClimbAbortedTime > 0.0f)
	{
		return ProgressAbortedClimb(Path);
	}

	if (AINAV_IsPathPointComplete(NavProfile, OwningAIPlayer->Edict, CurrentPathNode, NextPathNode))
	{
		if (Path->bIsPendingTermination || !bHasNextPathNode)
		{
			Path->Clear();
			return EAINavMoveResult::NAV_MOVE_PATH_COMPLETE;
		}

		Path->OnPathNodeComplete();

		CurrentPathNode = Path->GetCurrentPathNode();
		NextPathNode = Path->GetNextPathNode();
	}

	const Vector FloorLocation = UTIL_GetFloorUnderEntity(OwningAIPlayer->Edict);

	const bool bHasReachedPlatform = AINAV_IsPointDirectlyReachable(OwningAIPlayer->GetNavProfile(), FloorLocation, CurrentPathNode->ToLocation, Vector(16.0f, 16.0f, 32.0f));

	if (IsPlayerStandingOnPlayer(OwningAIPlayer->Edict) && CurrentPathNode->MovementFlag != EAINavMovementFlag::NAV_FLAG_LADDER)
	{
		if (OwningAIPlayer->GetVelocity().Length2D() > 10.0f)
		{
			NextFrameMovementInput.DesiredMoveDirection = vGetNormalized2D(-Edict->v.groundentity->v.velocity);
			return EAINavMoveResult::NAV_MOVE_AVOID_PLAYER;
		}

		MoveToWithoutNav(CurrentPathNode->ToLocation);
		return EAINavMoveResult::NAV_MOVE_AVOID_PLAYER;
	}

	bool bIsFlightMove = CurrentPathNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_FLY | EAINavMovementFlag::NAV_FLAG_SWIM);

	// If we're flying or swimming then we don't care about any lifts underneath us, and can take off if we're standing on one
	if (!bIsFlightMove && !CurrentPathNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_PLATFORM))
	{
		const DynamicMapObjectHandle CurrentPlatformHandle = AIMAP_TraceForDynamicObject(Edict->v.origin + Vector(0.0f, 0.0f, 5.0f), Edict->v.origin - Vector(0.0f, 0.0f, 1000.0f));

		const DynamicMapObject* CurrentPlatform = CurrentPlatformHandle.GetObjectRef();

		if (CurrentPlatform && CurrentPlatform->State == EAIDynamicMapObjectState::OBJECTSTATE_MOVING)
		{
			const Vector DisembarkPoint = AIMAP_GetNearestPlatformDisembarkPoint(NavProfile, Edict->v.origin, CurrentPlatformHandle);

			if (!vIsZero(DisembarkPoint))
			{
				const Vector NearestPoint = UTIL_GetClosestPointOnEntityToLocation(DisembarkPoint, CurrentPlatform->Edict);

				const Vector ClosestNavigablePoint = AIMESH_TraceNavLine(NavProfile, DisembarkPoint, NearestPoint);

				if (vDist3DSq(ClosestNavigablePoint, DisembarkPoint) < sqrf(32.0f))
				{
					return MoveToWithoutNav(DisembarkPoint);
				}
			}

			const DynamicMapObjectStop* CurrentStop = CurrentPlatform->GetCurrentStop();
			const DynamicMapObjectStop* NextStop = CurrentPlatform->GetNextStop();

			const DynamicMapObjectStop* DisembarkStop = (CurrentStop)
				? CurrentStop
				: NextStop;

			if (!DisembarkStop) { return EAINavMoveResult::NAV_MOVE_STUCK; }

			const bool bMoveSuccess = NewRidePlatformMove(Path, CurrentPlatform->Edict, DisembarkStop->StopLocation);

			return (bMoveSuccess) ? EAINavMoveResult::NAV_MOVE_SUCCESS : EAINavMoveResult::NAV_MOVE_STUCK;
		}
	}

	if (AINAV_IsOffPathNode(NavProfile, Edict, CurrentPathNode))
	{
		if (!RegeneratePath(Path)) { return EAINavMoveResult::NAV_MOVE_NOPATH; }

		// The old path nodes no longer exist, so make sure we're using the new ones
		CurrentPathNode = Path->GetCurrentPathNode();
		NextPathNode = Path->GetNextPathNode();

		if (!CurrentPathNode || !CurrentPathNode->IsValidMove()) { return EAINavMoveResult::NAV_MOVE_NOPATH; }

		bIsFlightMove = CurrentPathNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_FLY | EAINavMovementFlag::NAV_FLAG_SWIM);
	}

	const bool bIsWallClimbing = CurrentPathNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_WALLCLIMB) && !OwningAIPlayer->IsOnGround();

	if (AIMAP_IsWallClimbClosing(Edict, CurrentPathNode))
	{
		if (bIsWallClimbing)
		{
			// Something is closing above us, so let go of the wall and think again once we've landed
			ClimbAbortedTime = gpGlobals->time;
			return ProgressAbortedClimb(Path);
		}

		// Haven't started climbing yet, so wait for it to finish moving. We can then see if we need to activate it again
		OwningAIPlayer->GuardArea(OwningAIPlayer->GetLocation(), 0.0f);
		return EAINavMoveResult::NAV_MOVE_SUCCESS;
	}

	AvHAIMoveTask NewMoveTask;

	if (CheckAndAddRequiredMovementTasks(Path, this->GetCurrentMoveTask(), NewMoveTask))
	{
		bool bHasExistingTask = false;

		for (auto TaskIt = MovementTasks.begin(); TaskIt != MovementTasks.end(); TaskIt++)
		{
			const AvHAIMoveTask* ThisTask = &(*TaskIt);
			if (!ThisTask || !ThisTask->IsValid()) { continue; }

			if (ThisTask->TaskType != NewMoveTask.TaskType) { continue; }

			switch (ThisTask->TaskType)
			{
			case EAIMovementTaskType::MOVE_TASK_WELD:
			case EAIMovementTaskType::MOVE_TASK_BREAK:
			case EAIMovementTaskType::MOVE_TASK_PICKUP:
			case EAIMovementTaskType::MOVE_TASK_USE:
			case EAIMovementTaskType::MOVE_TASK_TOUCH:
				bHasExistingTask = (ThisTask->TaskTarget == NewMoveTask.TaskTarget);
				break;
			case EAIMovementTaskType::MOVE_TASK_MOVE:
				bHasExistingTask = vEquals(ThisTask->TaskLocation, NewMoveTask.TaskLocation, 5.0f);
				break;
			}

			if (bHasExistingTask) { break; }
		}

		if (!bHasExistingTask)
		{
			AddMovementTask(NewMoveTask);
			return EAINavMoveResult::NAV_MOVE_SUCCESS;
		}
	}

	if (!CurrentPathNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_PLATFORM))
	{
		std::vector<DynamicMapObjectHandle> BlockingObjectHandles = AIMAP_FindAllObjectsBlockingPathPoint(CurrentPathNode);

		// If we're part-way through a climb or fall, then we don't care about anything we've already gone past
		for (auto it = BlockingObjectHandles.begin(); it != BlockingObjectHandles.end();)
		{
			if (AIMAP_HasPlayerPassedObject(Edict, it->GetObjectRef(), CurrentPathNode))
			{
				it = BlockingObjectHandles.erase(it);
			}
			else
			{
				it++;
			}
		}

		CheckBlockedByObjectAndReact(Path, BlockingObjectHandles);

		for (const DynamicMapObjectHandle& BlockingObjectHandle : BlockingObjectHandles)
		{
			const DynamicMapObject* BlockingObject = BlockingObjectHandle.GetObjectRef();

			// If we're already on the wall then anything still moving is getting out of our way, so keep climbing rather than stop and fall off
			if (!BlockingObject || bIsWallClimbing) { continue; }

			if (BlockingObject->State == EAIDynamicMapObjectState::OBJECTSTATE_PREPARING
				|| BlockingObject->State == EAIDynamicMapObjectState::OBJECTSTATE_MOVING)
			{
				OwningAIPlayer->GuardArea(OwningAIPlayer->GetLocation(), 0.0f);

				return EAINavMoveResult::NAV_MOVE_SUCCESS;
			}

			// Hover in front of it until it gets out of the way, rather than fly into it and think we're stuck. If nothing happens, CheckBlockedByObjectAndReact will step in
			if (bIsFlightMove && BlockingObject->GetNumTriggers() > 0
				&& BlockingObject->Type != EAIDynamicMapObjectType::TRIGGER_WELD
				&& vDist3DSq(OwningAIPlayer->GetLocation(), UTIL_GetClosestPointOnEntityToLocation(OwningAIPlayer->GetLocation(), BlockingObject->Edict)) < sqrf(64.0f))
			{
				OwningAIPlayer->GuardArea(OwningAIPlayer->GetLocation(), 0.0f);

				return EAINavMoveResult::NAV_MOVE_SUCCESS;
			}
		}
	}

	if (OwningAIPlayer->IsInWater())
	{
		NextSwimMove(Path);
	}
	else
	{
		NextMove(Path);
	}

	HandlePlayerAvoidance(CurrentPathNode);

	if (!OwningAIPlayer->HasLookTarget())
	{
		const Vector EyePosition = OwningAIPlayer->GetEyePosition();

		Vector FurthestView = AINAV_GetFurthestVisiblePointOnPath(EyePosition, NextFrameMovementInput.DesiredMoveDirection, Path);

		if (vIsZero(FurthestView) || vDist2DSq(FurthestView, EyePosition) < sqrf(200.0f))
		{
			FurthestView = CurrentPathNode->ToLocation;

			Vector LookNormal = vGetNormalized2D(FurthestView - EyePosition);

			FurthestView = FurthestView + (LookNormal * 1000.0f);
		}

		OwningAIPlayer->LookAt(FurthestView);
	}

	return EAINavMoveResult::NAV_MOVE_SUCCESS;
}

bool AvHAIMoveComponent::CheckAndAddRequiredMovementTasks(const AvHAIPath* Path, const AvHAIMoveTask* CurrentMoveTask, AvHAIMoveTask& Task)
{
	if (!Path || !Path->IsValidPath()) { return false; }

	const AvHAIPathNode* CurrentPathNode = Path->GetCurrentPathNode();
	const Vector BotLocation = OwningAIPlayer->GetLocation();
	const AvHTeamNumber Team = OwningAIPlayer->GetTeam();

	// If we are currently navigating a platform, don't run the checks in case we screw up our current move
	if (CurrentPathNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_PLATFORM)) { return false; }

	if (Path->HasRequiredFlag(EAINavMovementFlag::NAV_FLAG_WELD))
	{
		if (!PlayerHasWeapon(OwningAIPlayer->Player, EAIWeaponId::WEAPON_MARINE_WELDER))
		{
			// Obviously, it's no good searching for an armoury that needs a welder to access if we don't have one...
			NavAgentProfile WelderCheckNavProfile = NavProfile;
			WelderCheckNavProfile.Filters.removeIncludeFlags(static_cast<unsigned int>(EAINavMovementFlag::NAV_FLAG_WELD));
			WelderCheckNavProfile.Filters.addExcludeFlags(static_cast<unsigned int>(EAINavMovementFlag::NAV_FLAG_WELD));

			StructureSearchFilter WelderArmorySearchFilter;
			WelderArmorySearchFilter.DeployableTeam = Team;
			WelderArmorySearchFilter.DeployableTypes = EAIStructureType::ANY_MARINE_ARMORY;
			WelderArmorySearchFilter.IncludeStatusFlags = EAIStructureStatus::STRUCTURE_STATUS_COMPLETED;
			WelderArmorySearchFilter.ExcludeStatusFlags = EAIStructureStatus::STRUCTURE_STATUS_RECYCLING;
			WelderArmorySearchFilter.AgentProfile = &WelderCheckNavProfile;

			const AvHAIBuildableStructure* FoundArmory = AITAC_FindSingleMatchingStructure(BotLocation, &WelderArmorySearchFilter, EAIStructureSortType::FIND_STRUCTURE_NEAREST);

			if (FoundArmory)
			{
				return AINAV_AddObtainWeaponMovementTask(&NavProfile, BotLocation, FoundArmory->Edict, EAIWeaponId::WEAPON_MARINE_WELDER, nullptr, Task);
			}
		}
	}

	AvHAIPathNodeList FuturePathNodes = Path->GetCurrentPathNodeList();

	const NavAgentProfile* ActiveNavProfile = &NavProfile;
	edict_t* Edict = OwningAIPlayer->Edict;

	for (const AvHAIPathNode* FutureNode : FuturePathNodes)
	{
		if (!FutureNode || !FutureNode->IsValidMove()) { return false; }

		if (FutureNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_PLATFORM))
		{
			const DynamicMapObjectHandle PlatformObjectHandle = AIMAP_GetDynamicObjectByEdict(FutureNode->MovementObject);

			const DynamicMapObject* PlatformObject = PlatformObjectHandle.GetObjectRef();

			if (!PlatformObject) { continue; }

			return AINAV_CheckPlatformForMovementTasks(ActiveNavProfile, FutureNode, PlatformObject->Edict, Task);
		}

		if (FutureNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_BLOCKAGE_TEAM1 | EAINavMovementFlag::NAV_FLAG_BLOCKAGE_TEAM2))
		{
			const edict_t* BlockingStructure = AITAC_GetStructureBlockingTrace(FutureNode->FromLocation, FutureNode->ToLocation, point_hull, Edict);

			if (!FNullEnt(BlockingStructure))
			{
				const AvHAIBuildableStructure* Structure = AITAC_GetStructureFromEdict(BlockingStructure);

				if (Structure && Structure->Team != Team)
				{
					// TODO: Replace with attack task
					bool bSucceeded = AINAV_AddBreakMovementTask(ActiveNavProfile, FutureNode->FromLocation, BlockingStructure, nullptr, Task, CurrentPathNode);

					if (bSucceeded) { return true; }
				}
			}
		}

		// Nothing marks these on a flight path, so check for ourselves. Only look at where we are now and where we're going next, to keep it quick
		if (FutureNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_FLY) && (FutureNode == CurrentPathNode || FutureNode == Path->GetNextPathNode()))
		{
			const AvHAIBuildableStructure* BlockingStructure = GetStructureBlockingFlight(FutureNode, Edict, Team);

			// TODO: Replace with attack task
			if (BlockingStructure && AINAV_AddBreakMovementTask(ActiveNavProfile, FutureNode->FromLocation, BlockingStructure->Edict, nullptr, Task, CurrentPathNode)) { return true; }
		}

		const std::vector<DynamicMapObjectHandle> BlockingObjectHandles = AIMAP_FindAllObjectsBlockingPathPoint(FutureNode);

		for (const DynamicMapObjectHandle& BlockingObjectHandle : BlockingObjectHandles)
		{
			const DynamicMapObject* BlockingObject = BlockingObjectHandle.GetObjectRef();

			// Sometimes, weldable panels and things get incorrectly flagged as being in the way. If the path does not explicitly require a weld capability, ignore any blocking weldables.
			// If a weldable is truly in the way, it should have placed NAV_AREA_WELD obstacles or modified impacted off-mesh connections, so the path should acknowledge that.
			if (!BlockingObject || (!Path->HasRequiredFlag(EAINavMovementFlag::NAV_FLAG_WELD) && BlockingObject->Type == EAIDynamicMapObjectType::TRIGGER_WELD)) { continue; }

			// We're part-way through a climb or fall and have already gone past it, so it doesn't matter
			if (FutureNode == CurrentPathNode && AIMAP_HasPlayerPassedObject(Edict, BlockingObject, FutureNode)) { continue; }

			// If it's already moving (or about to), then let it finish. Either it will get out of the way by itself, or we can activate it once it has stopped
			if (BlockingObject->State != EAIDynamicMapObjectState::OBJECTSTATE_IDLE) { continue; }

			// Activating it won't get it out of our way, so don't bother (e.g. a lift which is in the way whether it's up or down)
			if (!AIMAP_WillNextStopClearPathPoint(BlockingObject, FutureNode)) { continue; }

			// If we can't reach a trigger from our side then just carry on and wait by the object. If it never moves, CheckBlockedByObjectAndReact will step in
			if (AINAV_CheckMapObjectForMovementTasks(ActiveNavProfile, FutureNode, BlockingObject->Edict, Task)) { return true; }

			if (!FutureNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_FLY | EAINavMovementFlag::NAV_FLAG_SWIM)) { return false; }

			// This move starts in mid-air, so we might not have been able to work out which triggers can be reached from there. Try again from where we are now
			AvHAIPathNode GroundedNode = *FutureNode;
			GroundedNode.FromLocation = UTIL_GetFloorUnderEntity(Edict);

			return AINAV_CheckMapObjectForMovementTasks(ActiveNavProfile, &GroundedNode, BlockingObject->Edict, Task);
		}
	}

	return false;
}

EAINavMoveResult AvHAIMoveComponent::ProgressAbortedClimb(AvHAIPath* Path)
{
	const bool bHasLanded = OwningAIPlayer->IsOnGround() || OwningAIPlayer->IsOnLadder() || OwningAIPlayer->IsInWater();

	// Time limit is just in case we get wedged somewhere and never land
	if (!bHasLanded && gpGlobals->time >= ClimbAbortedTime && gpGlobals->time - ClimbAbortedTime < kMaxClimbAbortTime)
	{
		// Skulks can't stick to walls while crouching, so this makes them let go
		NextFrameMovementInput.bShouldCrouch = true;
		return EAINavMoveResult::NAV_MOVE_SUCCESS;
	}

	ClimbAbortedTime = 0.0f;

	if (Path->bIsPendingTermination)
	{
		Path->Clear();
		return EAINavMoveResult::NAV_MOVE_PATH_COMPLETE;
	}

	return (RegeneratePath(Path)) ? EAINavMoveResult::NAV_MOVE_SUCCESS : EAINavMoveResult::NAV_MOVE_NOPATH;
}

bool AvHAIMoveComponent::RegeneratePath(AvHAIPath* Path)
{
	if (!Path || !Path->IsValidPath()) { return false; }

	const Vector FromLocation = GetPathStartLocation(OwningAIPlayer, OwningAIPlayer->GetNavProfile());

	if (!AINAV_FindPathClosestToPoint(OwningAIPlayer->GetNavProfile(), FromLocation, Path->GetFinalDestination(), Path, OwningAIPlayer->GetPlayerRadius())) { return false; }

	if (!Path->bTriedGeneratingFlightPath)
	{
		Path->GenerateFlightPath(OwningAIPlayer->GetLocation());
	}

	return true;
}

void AvHAIMoveComponent::CheckBlockedByObjectAndReact(const AvHAIPath* Path, const std::vector<DynamicMapObjectHandle>& BlockingObjectHandles)
{
	const DynamicMapObject* StuckObject = nullptr;

	for (const DynamicMapObjectHandle& BlockingObjectHandle : BlockingObjectHandles)
	{
		const DynamicMapObject* BlockingObject = BlockingObjectHandle.GetObjectRef();

		if (!BlockingObject || (!Path->HasRequiredFlag(EAINavMovementFlag::NAV_FLAG_WELD) && BlockingObject->Type == EAIDynamicMapObjectType::TRIGGER_WELD)) { continue; }

		// Something is happening, so be patient
		if (BlockingObject->State == EAIDynamicMapObjectState::OBJECTSTATE_MOVING)
		{
			StuckObject = nullptr;
			break;
		}

		if (!StuckObject)
		{
			StuckObject = BlockingObject;
		}
	}

	if (!StuckObject)
	{
		BlockedByObject = nullptr;
		return;
	}

	const Vector BotLocation = OwningAIPlayer->GetLocation();

	// Restart the clock if this is a new blockage, or we're still able to move around (e.g. we haven't reached the object yet)
	if (BlockedByObject != StuckObject->Edict
		|| gpGlobals->time < BlockedByObjectTime
		|| vDist3DSq(BotLocation, BlockedByObjectLocation) > sqrf(64.0f))
	{
		BlockedByObject = StuckObject->Edict;
		BlockedByObjectTime = gpGlobals->time;
		BlockedByObjectLocation = BotLocation;
		return;
	}

	// Give it much longer if the object says it is about to move, as it could be on a long delay
	const float MaxBlockedTime = (StuckObject->State == EAIDynamicMapObjectState::OBJECTSTATE_IDLE) ? kMaxBlockedByIdleObjectTime : kMaxBlockedByPreparingObjectTime;

	if (gpGlobals->time - BlockedByObjectTime < MaxBlockedTime) { return; }

	// We are hopelessly stuck and can't figure out how to get the object out of the way, so cheat and activate it remotely
	BlockedByObjectTime = gpGlobals->time;

	for (auto TriggerIt = StuckObject->Triggers.begin(); TriggerIt != StuckObject->Triggers.end(); TriggerIt++)
	{
		const DynamicMapObject* ThisTrigger = TriggerIt->GetObjectRef();

		if (ThisTrigger && ThisTrigger->IsValid() && ThisTrigger->bIsActive && ThisTrigger->State == EAIDynamicMapObjectState::OBJECTSTATE_IDLE)
		{
			AIMAP_ForceActivateTrigger(OwningAIPlayer, ThisTrigger);
			break;
		}
	}
}

void AvHAIMoveComponent::AddMovementTask(AvHAIMoveTask& NewTask)
{
	// Movement tasks are a stack handled as last-in-first-out, therefore we clear paths on other tasks because this new task
	// will likely take us away from our previous position, so it will ensure a fresh start on older tasks
	for (auto TaskIt = MovementTasks.begin(); TaskIt != MovementTasks.end(); TaskIt++)
	{
		TaskIt->ClearPath();
	}

	MovementTasks.push_back(NewTask);
}

bool AvHAIMoveComponent::NewFlightMove(AvHAIPath* Path)
{
	if (!Path || !Path->IsValidPath()) { return false; }

	FlyTowards(Path->GetCurrentPathNode()->ToLocation);

	return true;
}

void AvHAIMoveComponent::FlyTowards(const Vector& Destination)
{
	const Vector FlyDirection = vGetNormalized(Destination - OwningAIPlayer->GetLocation());

	// This just ensures we never stray off course, as when we're in the air this could result in us getting stuck in ways that are hard to escape
	const float CurrentSpeed = OwningAIPlayer->GetVelocity().Length();
	NextFrameMovementInput.VelocityOverride = FlyDirection * CurrentSpeed;

	// Make sure we're going at a decent speed, flap our wings if not, or glide if we are
	if (CurrentSpeed < 500.0f)
	{
		// To flap, we just release jump for a single frame and reapply it next frame. We flap 5x per second until we reach our desired speed
		if (gpGlobals->time - NextFrameMovementInput.LastFlapTime < 0.2f)
		{
			NextFrameMovementInput.Button |= IN_JUMP;
		}
		else
		{
			NextFrameMovementInput.LastFlapTime = gpGlobals->time;
		}
	}
	else
	{
		NextFrameMovementInput.Button |= IN_JUMP;
	}

	NextFrameMovementInput.DesiredMoveDirection = vGetNormalized2D(FlyDirection);
	NextFrameMovementInput.RequiredLookLocation = OwningAIPlayer->GetLocation() + (FlyDirection * 1000.0f);
}

bool AvHAIMoveComponent::NewSwimMove(AvHAIPath* Path)
{
	if (!Path || !Path->IsValidPath()) { return false; }

	const AvHAIPathNode* CurrentPathNode = Path->GetCurrentPathNode();
	const AvHAIPathNode* NextPathNode = Path->GetNextPathNode();

	const Vector BotLocation = OwningAIPlayer->GetLocation();

	NextFrameMovementInput.DesiredMoveDirection = vGetNormalized2D(CurrentPathNode->ToLocation - BotLocation);
	NextFrameMovementInput.RequiredLookLocation = CurrentPathNode->ToLocation;

	if (OwningAIPlayer->CanCrouch())
	{
		const bool bShouldCrouch = (CurrentPathNode->MovementArea == EAINavArea::NAV_AREA_CROUCH)
			|| (NextPathNode && NextPathNode->MovementArea == EAINavArea::NAV_AREA_CROUCH && vDist3DSq(BotLocation, NextPathNode->FromLocation) < sqrf(50.0f));

		NextFrameMovementInput.bShouldCrouch = bShouldCrouch;
	}

	return true;
}

bool AvHAIMoveComponent::PerformLeapMove(const Vector& TargetPoint)
{
	if (!OwningAIPlayer->CanLeap()) { return false; }

	const bool bIsSkulk = IsPlayerSkulk(OwningAIPlayer->Edict);
	const EAIWeaponId LeapWeaponId = bIsSkulk ? EAIWeaponId::WEAPON_SKULK_LEAP : EAIWeaponId::WEAPON_FADE_BLINK;

	NextFrameMovementInput.RequiredMovementWeapon = LeapWeaponId;

	if (OwningAIPlayer->GetCurrentWeapon() != LeapWeaponId) { return true; }

	const Vector Start = OwningAIPlayer->GetLocation();
	const Vector Target = TargetPoint;
	const Vector CurrentVelocity = OwningAIPlayer->GetVelocity();
	const bool bIsOnGround = OwningAIPlayer->IsOnGround();
	const float HorizontalDistance = vDist2D(Start, Target);

	// Crouch if we're in mid-air (shrinks hitbox for fade, avoids wall-sticking for skulk), but not if we're fade on the ground (to avoid killing speed before launch).
	NextFrameMovementInput.bShouldCrouch = bIsSkulk || !bIsOnGround;

	Vector FlatDir = vGetNormalized2D(Target - Start);

	if (vSize2D(FlatDir) <= 0.01f)
	{
		FlatDir = vGetNormalized2D(OwningAIPlayer->GetAimDirection());
	}

	// Check if we are safely over the destination platform (or right on top of the target)
	bool bHasReachedPlatform = false;

	if (!bIsOnGround)
	{
		const Vector FloorLocation = UTIL_GetFloorUnderEntity(OwningAIPlayer->Edict);
		const bool bFloorHighEnough = (FloorLocation.z >= Target.z - 24.0f);

		bHasReachedPlatform = bFloorHighEnough &&
			AINAV_IsPointDirectlyReachable(OwningAIPlayer->GetNavProfile(), FloorLocation, Target, Vector(16.0f, 16.0f, 32.0f))
			&& vDist2DSq(FloorLocation, Target) <= sqrf(64.0f);
	}

	// Check if we need to leap or blink
	Vector RequiredLeapDirection = ZERO_VECTOR;

	const bool bShouldLeap = !bHasReachedPlatform && EvaluateShouldLeap(Target, RequiredLeapDirection);

	if (bShouldLeap)
	{
		const Vector LeapDirection2D = vGetNormalized2D(RequiredLeapDirection);

		NextFrameMovementInput.DesiredMoveDirection = LeapDirection2D;
		NextFrameMovementInput.RequiredLookLocation = OwningAIPlayer->GetEyePosition() + (RequiredLeapDirection * 100.0f);

		if (vDotProduct(OwningAIPlayer->GetAimDirection(), RequiredLeapDirection) > 0.96f)
		{
			const Vector OldVelocity = OwningAIPlayer->GetVelocity();

			const float VelocitySize = OldVelocity.Length2D();
			const float VelocityZ = OldVelocity.z;

			Vector NewVelocity = LeapDirection2D * VelocitySize;
			NewVelocity.z = OldVelocity.z;

			NextFrameMovementInput.VelocityOverride = NewVelocity;

			const float LeapEnergyCost = bIsSkulk
				? BALANCE_VAR(kLeapEnergyCost)
				: BALANCE_VAR(kBlinkEnergyCost);

			const float CurrentEnergy = GetPlayerEnergy(OwningAIPlayer->Edict);

			if (CurrentEnergy < LeapEnergyCost)
			{
				OwningAIPlayer->Player->Energize((LeapEnergyCost - CurrentEnergy) + 0.01f);
			}

			OwningAIPlayer->ButtonInputs |= IN_ATTACK2;
		}

		return true;
	}

	// Ground movement
	if (bIsOnGround)
	{
		NextFrameMovementInput.DesiredMoveDirection = FlatDir;
		return true;
	}

	// We have cleared the gap and solid platform floor is underneath us.
	// Gently brake excess horizontal speed so we drop cleanly onto Target without overshooting.
	if (bHasReachedPlatform)
	{
		const float HorizontalSpeed = vSize2D(CurrentVelocity);
		if (HorizontalDistance <= 48.0f || HorizontalSpeed > 260.0f)
		{
			// Blend down toward a controlled landing speed (~180 u/s toward Target, or stop if already on it)
			const Vector DesiredLandingVel = (HorizontalDistance > 24.0f) ? (FlatDir * 180.0f) : ZERO_VECTOR;

			Vector GuidedVelocity;

			GuidedVelocity.x = CurrentVelocity.x + (DesiredLandingVel.x - CurrentVelocity.x) * 0.30f;
			GuidedVelocity.y = CurrentVelocity.y + (DesiredLandingVel.y - CurrentVelocity.y) * 0.30f;
			GuidedVelocity.z = CurrentVelocity.z;

			NextFrameMovementInput.VelocityOverride = GuidedVelocity;

			NextFrameMovementInput.DesiredMoveDirection = (HorizontalSpeed > 150.0f)
				? -vGetNormalized2D(CurrentVelocity)
				: ZERO_VECTOR;
		}
		else
		{
			NextFrameMovementInput.DesiredMoveDirection = FlatDir;
		}

		return true;
	}

	// We are over the gap, but not yet safely on the destination platform: Aim slightly PAST the target lip (intentional overshoot bias)
	// so we never clip the front edge of the platform before bHasReachedPlatform becomes true.
	const float OvershootPastLip = 36.0f;

	Vector GuidanceTarget = Target + (FlatDir * OvershootPastLip);

	if (Target.z > Start.z)
	{
		GuidanceTarget.z += 24.0f;
	}

	Vector IdealVelocityXY = ZERO_VECTOR;
	float TimeToLand = 0.0f;

	if (ComputeIdealAirVelocityXY(Start, CurrentVelocity, GuidanceTarget, IdealVelocityXY, TimeToLand))
	{
		// Keep a minimum forward speed over the gap so we don't stall short of the ledge lip
		const float MinGapSpeed = 280.0f;
		const float IdealSpeed = vSize2D(IdealVelocityXY);

		if (IdealSpeed > 1.0f && IdealSpeed < MinGapSpeed && HorizontalDistance > 48.0f)
		{
			IdealVelocityXY = (IdealVelocityXY / IdealSpeed) * MinGapSpeed;
		}

		const float BlendAlpha = 0.25f;

		Vector GuidedVelocity;

		GuidedVelocity.x = CurrentVelocity.x + (IdealVelocityXY.x - CurrentVelocity.x) * BlendAlpha;
		GuidedVelocity.y = CurrentVelocity.y + (IdealVelocityXY.y - CurrentVelocity.y) * BlendAlpha;
		GuidedVelocity.z = CurrentVelocity.z;

		// Subtle lip-clearance boost: if close to an elevated ledge and barely below lip height,
		// gently lift Z so the bot clears the edge cleanly instead of bumping its shins.
		if (HorizontalDistance < 110.0f && Start.z < Target.z + 12.0f && GuidedVelocity.z < 160.0f)
		{
			GuidedVelocity.z = fminf(160.0f, GuidedVelocity.z + 45.0f);
		}

		NextFrameMovementInput.VelocityOverride = GuidedVelocity;
		NextFrameMovementInput.DesiredMoveDirection = FlatDir;
	}
	else
	{
		// Still climbing toward Target point: maintain forward speed toward the overshoot point
		// Also lock velocity on a rail so we can't accidentally shoot off-target and end up somewhere undesireable
		const float HorizontalSpeed = fmaxf(vSize2D(CurrentVelocity), 300.0f);
		Vector AlignedVelocity = FlatDir * HorizontalSpeed;
		AlignedVelocity.z = CurrentVelocity.z;
		NextFrameMovementInput.VelocityOverride = AlignedVelocity;
		NextFrameMovementInput.DesiredMoveDirection = FlatDir;
	}

	return true;
}

// Turns the velocity towards the target after a leap, without losing any speed unless we're going too fast to make the turn
static Vector ComputeTravelLeapVelocity(const Vector& Location, const Vector& Velocity, const Vector& TargetPoint, float MaxSpeed, float DeltaTime)
{
	const float CurrentSpeed = vSize2D(Velocity);
	const float DistToTarget = vDist2D(Location, TargetPoint);

	if (CurrentSpeed < 1.0f || DistToTarget < 1.0f) { return Velocity; }

	const Vector CurrentDir = vGetNormalized2D(Velocity);
	const Vector TargetDir = vGetNormalized2D(TargetPoint - Location);

	const float CrossZ = (CurrentDir.x * TargetDir.y) - (CurrentDir.y * TargetDir.x);
	const float AngleToTarget = atan2f(CrossZ, vDotProduct2D(CurrentDir, TargetDir));

	const float MaxTurn = kTravelTurnRate * DeltaTime;
	const float TurnAngle = clampf(AngleToTarget, -MaxTurn, MaxTurn);

	// The faster we go, the wider we turn. If we'd end up circling around the target then slow down just enough to reach it
	const float TurnSharpness = (fabsf(AngleToTarget) < (MATH_PI * 0.5f)) ? fabsf(sinf(AngleToTarget)) : 1.0f;
	const float MaxTurningSpeed = (kTravelTurnRate * DistToTarget) / fmaxf(2.0f * TurnSharpness, 0.01f);

	float NewSpeed = CurrentSpeed;

	if (CurrentSpeed > MaxTurningSpeed)
	{
		const float MinSpeed = fminf(CurrentSpeed, MaxSpeed);
		NewSpeed = fmaxf(fmaxf(MaxTurningSpeed, MinSpeed), CurrentSpeed - (kTravelBrakeRate * DeltaTime));
	}

	Vector NewVelocity = ZERO_VECTOR;
	NewVelocity.x = ((CurrentDir.x * cosf(TurnAngle)) - (CurrentDir.y * sinf(TurnAngle))) * NewSpeed;
	NewVelocity.y = ((CurrentDir.x * sinf(TurnAngle)) + (CurrentDir.y * cosf(TurnAngle))) * NewSpeed;
	NewVelocity.z = Velocity.z;

	return NewVelocity;
}

int32 AvHAIMoveComponent::GetTravelLeapFinalNode(const AvHAIPath* Path) const
{
	int32 FinalNode = -1;

	for (int32 i = Path->CurrentNodeIndex; i < (int32)Path->PathNodes.size(); i++)
	{
		const AvHAIPathNode* ThisNode = &Path->PathNodes[i];

		if (!ThisNode->IsValidMove()) { break; }

		// We need to be on the ground and under control for anything which isn't a simple ground move
		if (ThisNode->MovementFlag != EAINavMovementFlag::NAV_FLAG_WALK && ThisNode->MovementFlag != EAINavMovementFlag::NAV_FLAG_CROUCH) { break; }

		// Fades need to slow down to enter a vent (but not to leave one), everyone else who can leap is small enough already
		if (IsPlayerFade(OwningAIPlayer->Edict) && i > Path->CurrentNodeIndex
			&& ThisNode->MovementArea == EAINavArea::NAV_AREA_CROUCH && Path->PathNodes[i - 1].MovementArea != EAINavArea::NAV_AREA_CROUCH) { break; }

		FinalNode = i;
	}

	return FinalNode;
}

float AvHAIMoveComponent::GetTravelLeapRunway(const AvHAIPath* Path) const
{
	const int32 FinalNode = GetTravelLeapFinalNode(Path);

	if (FinalNode < 0) { return 0.0f; }

	float Runway = vDist2D(OwningAIPlayer->GetLocation(), Path->PathNodes[Path->CurrentNodeIndex].ToLocation);

	for (int32 i = Path->CurrentNodeIndex + 1; i <= FinalNode; i++)
	{
		Runway += vDist2D(Path->PathNodes[i].FromLocation, Path->PathNodes[i].ToLocation);
	}

	return Runway;
}

bool AvHAIMoveComponent::FindTravelLeapLanding(const AvHAIPath* Path, const Vector& LaunchVelocity, bool bIsCrawling, float& OutAirTime, float& OutDistance) const
{
	OutAirTime = 0.0f;
	OutDistance = 0.0f;

	const int32 FinalNode = GetTravelLeapFinalNode(Path);

	if (FinalNode < 0) { return false; }

	const float TimeStep = 0.05f;
	const float MaxSpeed = OwningAIPlayer->Edict->v.maxspeed;

	int32 CurrentNode = Path->CurrentNodeIndex;
	Vector Location = OwningAIPlayer->GetLocation();
	Vector Velocity = LaunchVelocity;

	while (OutAirTime < kTravelMaxAirTime)
	{
		if (vDist2DSq(Location, Path->PathNodes[CurrentNode].ToLocation) < sqrf(kTravelNodeRadius))
		{
			// We'd reach the end, or something we need to be on the ground for, before we've landed.
			// Overshooting our destination doesn't matter in a vent, as there isn't far to go and it's still quicker than crawling
			if (CurrentNode >= FinalNode) { return bIsCrawling && FinalNode == (int32)Path->PathNodes.size() - 1; }

			CurrentNode++;
		}

		const AvHAIPathNode* ThisNode = &Path->PathNodes[CurrentNode];

		Velocity = ComputeTravelLeapVelocity(Location, Velocity, ThisNode->ToLocation, MaxSpeed, TimeStep);

		Vector NextLocation = Location + (Velocity * TimeStep);
		NextLocation.z -= 0.5f * kTravelGravity * sqrf(TimeStep);

		TraceResult HitResult;
		bool bHitStructure = false;

		// We're always crouched in mid-air, so everyone uses the small hull
		const bool bHitSomething = AINAV_TraceMovementSegment(Location, NextLocation, head_hull, OwningAIPlayer->Edict->v.pContainingEntity, HitResult, bHitStructure);

		if (bHitStructure || HitResult.fStartSolid || HitResult.fAllSolid) { return false; }

		OutDistance += vDist2D(Location, HitResult.vecEndPos);
		Location = HitResult.vecEndPos;

		if (!bHitSomething)
		{
			Velocity.z -= kTravelGravity * TimeStep;
			OutAirTime += TimeStep;
			continue;
		}

		OutAirTime += TimeStep * HitResult.flFraction;

		if (HitResult.vecPlaneNormal.z >= 0.7f)
		{
			// We've landed, make sure it's still somewhere on our path
			const Vector NearestPoint = vClosestPointOnLine(ThisNode->FromLocation, ThisNode->ToLocation, Location);

			return vDist2DSq(NearestPoint, Location) < sqrf(kTravelMaxLandingOffset) && fabsf(NearestPoint.z - Location.z) < kTravelMaxLandingOffset;
		}

		// Hit a wall, which would stop us dead. In a vent, the walls keep us on course and we'd only be crawling otherwise, so it's fine as long as we get somewhere first
		if (HitResult.vecPlaneNormal.z > -0.7f) { return bIsCrawling && OutDistance >= UTIL_MetresToGoldSrcUnits(1.0f); }

		// Bumped our head. This doesn't slow us down, but we'll land sooner
		Velocity.z = 0.0f;
		Location.z -= 1.0f;
		OutAirTime += 0.01f; // Makes sure we can't get stuck here
	}

	return false;
}

void AvHAIMoveComponent::PerformTravelLeap(const AvHAIPath* Path)
{
	if (!OwningAIPlayer->CanLeap() || OwningAIPlayer->IsOnLadder()) { return; }

	const AvHAIPathNode* CurrentPathNode = Path->GetCurrentPathNode();

	if (!CurrentPathNode) { return; }

	const edict_t* Edict = OwningAIPlayer->Edict;
	const bool bIsSkulk = IsPlayerSkulk(Edict);
	const bool bIsOnGround = OwningAIPlayer->IsOnGround();
	const bool bIsCrawling = !bIsSkulk && CurrentPathNode->MovementArea == EAINavArea::NAV_AREA_CROUCH;
	const EAIWeaponId LeapWeaponId = bIsSkulk ? EAIWeaponId::WEAPON_SKULK_LEAP : EAIWeaponId::WEAPON_FADE_BLINK;

	if (bIsOnGround && vSize2D(OwningAIPlayer->GetVelocity()) <= Edict->v.maxspeed * 1.05f)
	{
		bIsTravelLeaping = false;
	}

	if (bIsTravelLeaping)
	{
		// We do this on the ground too, as we can land fast enough to slide straight past a corner
		NextFrameMovementInput.VelocityOverride = ComputeTravelLeapVelocity(OwningAIPlayer->GetLocation(), OwningAIPlayer->GetVelocity(), CurrentPathNode->ToLocation, Edict->v.maxspeed, gpGlobals->frametime);
	}

	if (bIsTravelLeaping && !bIsOnGround)
	{
		// Shrinks the hitbox for a fade, and stops a skulk sticking to walls and losing their speed
		NextFrameMovementInput.bShouldCrouch = true;
		NextTravelLeapCheckTime = 0.0f;
	}

	const Vector vForward = vGetNormalized2D(CurrentPathNode->ToLocation - OwningAIPlayer->GetLocation());
	const Vector CurrentVelocity = OwningAIPlayer->GetVelocity();
	const float MaxSpeed = Edict->v.maxspeed;
	const float ForwardSpeed = vDotProduct2D(CurrentVelocity, vForward);

	// If we're mostly going the right way already then we can line up with the path without losing any speed
	const float CurrentSpeed = (ForwardSpeed > vSize2D(CurrentVelocity) * 0.7f) ? vSize2D(CurrentVelocity) : fmaxf(ForwardSpeed, 0.0f);

	// Both leaping and hopping count as a jump, which limits how much speed we can carry over from the last one
	const float JumpSpeed = fminf(CurrentSpeed, MaxSpeed * kTravelMaxLandingSpeedFactor);
	const float LeapImpulse = bIsSkulk ? kLeapImpulse : kBlinkImpulse;
	const float LeapSpeed = fminf(JumpSpeed + LeapImpulse, MaxSpeed * BALANCE_VAR(kAirspeedMultiplier));

	// Don't switch weapon or change where we're looking if we're nearly there already
	const float MinRunway = bIsCrawling ? UTIL_MetresToGoldSrcUnits(1.0f) : (LeapSpeed * kTravelMinLeapTime);

	const bool bWantsToLeap = GetPlayerEnergy(Edict) >= GetEnergyCostForWeapon(LeapWeaponId) + kTravelEnergyReserve
		&& GetTravelLeapRunway(Path) >= MinRunway;

	if (bWantsToLeap)
	{
		// Get ready while we're still in mid-air, so we can go again the moment we land. We look straight ahead so all of the speed takes us forwards
		NextFrameMovementInput.RequiredMovementWeapon = LeapWeaponId;
		NextFrameMovementInput.RequiredLookLocation = OwningAIPlayer->GetEyePosition() + (vForward * 1000.0f);
	}

	if (!bIsOnGround || gpGlobals->time < NextTravelLeapCheckTime) { return; }

	const Vector AimDirection = OwningAIPlayer->GetAimDirection();

	const bool bReadyToLeap = bWantsToLeap
		&& OwningAIPlayer->GetCurrentWeapon() == LeapWeaponId
		&& Edict->v.fuser4 == 0.0f // Still recovering from the last leap if not 0
		&& (bIsCrawling || CurrentSpeed >= MaxSpeed * kTravelMinLeapSpeedFactor)
		&& fabsf(AimDirection.z) < 0.2f
		&& vDotProduct2D(vGetNormalized2D(AimDirection), vForward) > 0.96f;

	const float MinHopSpeed = MaxSpeed * (bIsCrawling ? 0.5f : kTravelMinHopSpeedFactor);
	const bool bReadyToHop = CurrentSpeed >= MinHopSpeed;

	if (!bReadyToLeap && !bReadyToHop) { return; }

	float AirTime = 0.0f;
	float Distance = 0.0f;
	int TravelButton = 0;

	if (bReadyToLeap && FindTravelLeapLanding(Path, (vForward * LeapSpeed) + (UP_VECTOR * kTravelJumpSpeed), bIsCrawling, AirTime, Distance))
	{
		// Is it worth the energy? A leap only helps until we land, so we want to cover a good bit more ground than running would.
		// Vents are too low to spend much time in the air, but crawling is so slow that a fade should always blink if they have the energy
		const float ExtraDistance = Distance - (MaxSpeed * AirTime);

		if (ExtraDistance >= LeapImpulse * kTravelMinLeapTime || bIsCrawling)
		{
			TravelButton = IN_ATTACK2;
		}
	}

	if (TravelButton == 0 && bReadyToHop && FindTravelLeapLanding(Path, (vForward * JumpSpeed) + (UP_VECTOR * kTravelJumpSpeed), bIsCrawling, AirTime, Distance))
	{
		// Can't leap, but if we jump the moment we land then we don't lose our speed to friction
		if (bIsCrawling || (AirTime >= kTravelMinHopTime && Distance > MaxSpeed * AirTime))
		{
			TravelButton = IN_JUMP;
		}
	}

	if (TravelButton == 0)
	{
		// Not enough room, so just run for now
		NextTravelLeapCheckTime = gpGlobals->time + kTravelCheckInterval;
		return;
	}

	if (CurrentSpeed > 1.0f)
	{
		Vector NewVelocity = vForward * CurrentSpeed;
		NewVelocity.z = CurrentVelocity.z;
		NextFrameMovementInput.VelocityOverride = NewVelocity;
	}

	NextFrameMovementInput.Button |= TravelButton;
	NextFrameMovementInput.bShouldCrouch = true;
	bIsTravelLeaping = true;
}

bool AvHAIMoveComponent::NewLeapMove(AvHAIPath* Path)
{
	if (!Path || !Path->IsValidPath()) { return false; }

	const AvHAIPathNode* CurrentPathNode = Path->GetCurrentPathNode();

	if (!CurrentPathNode || !CurrentPathNode->IsValidMove()) { return false; }

	const bool bDidLeap = PerformLeapMove(CurrentPathNode->ToLocation);

	if (bDidLeap)
	{
		NextFrameMovementInput.bSnapView = true;
	}

	return bDidLeap;
}

bool AvHAIMoveComponent::NewPhaseGateMove(AvHAIPath* Path)
{
	if (!OwningAIPlayer || !Path || !Path->IsValidPath()) { return false; }

	if (OwningAIPlayer->IsOnLadder())
	{
		OwningAIPlayer->Jump(false);
	}

	const AvHAIPathNode* CurrentPathNode = Path->GetCurrentPathNode();

	if (!CurrentPathNode || !CurrentPathNode->IsValidMove()) { return false; }

	const AvHAIBuildableStructure* UsePhaseGate = AITAC_GetStructureFromEdict(CurrentPathNode->MovementObject);

	if (!UsePhaseGate || !UsePhaseGate->IsValid()) { return true; }

	if (IsPlayerInUseRange(OwningAIPlayer->Edict, UsePhaseGate->Edict))
	{
		NextFrameMovementInput.RequiredLookLocation = UsePhaseGate->Location;
		NextFrameMovementInput.DesiredMoveDirection = g_vecZero;
		OwningAIPlayer->UseObject(UsePhaseGate->Edict, false);

		if (vDist2DSq(OwningAIPlayer->GetLocation(), UsePhaseGate->Location) < sqrf(16.0f))
		{
			NextFrameMovementInput.DesiredMoveDirection = vGetForwardVector2D(OwningAIPlayer->Edict->v.angles);
		}

		return true;
	}
	else
	{
		NextFrameMovementInput.DesiredMoveDirection = vGetNormalized2D(UsePhaseGate->Location - OwningAIPlayer->GetLocation());
	}

	return true;
}

bool AvHAIMoveComponent::NewTeleportMove(AvHAIPath* Path)
{
	if (!OwningAIPlayer || !Path || !Path->IsValidPath()) { return false; }

	if (OwningAIPlayer->IsOnLadder())
	{
		OwningAIPlayer->Jump(false);
	}

	const AvHAIPathNode* CurrentPathNode = Path->GetCurrentPathNode();

	if (!CurrentPathNode || !CurrentPathNode->IsValidMove()) { return false; }

	// All we have to do is touch it, so keep going towards the entrance until we come out of the other side
	if (NavProfile.bFlyingProfile)
	{
		FlyTowards(CurrentPathNode->FromLocation);
		return true;
	}

	NextFrameMovementInput.DesiredMoveDirection = vGetNormalized2D(CurrentPathNode->FromLocation - OwningAIPlayer->GetLocation());

	if (UTIL_IsPointInSwimArea(OwningAIPlayer->GetLocation()))
	{
		NextFrameMovementInput.RequiredLookLocation = CurrentPathNode->FromLocation;
	}

	return true;
}

bool AvHAIMoveComponent::NextSwimMove(AvHAIPath* Path)
{
	if (!Path || !Path->IsValidPath()) { return false; }

	const AvHAIPathNode* CurrentPathNode = Path->GetCurrentPathNode();

	if (CurrentPathNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_SWIM))
	{
		return NewSwimMove(Path);
	}

	const AvHAIPathNode* NextPathNode = Path->GetNextPathNode();

	const Vector CurrentPosition = OwningAIPlayer->GetLocation();
	const Vector EyePosition = OwningAIPlayer->GetEyePosition();

	const bool bCanCrouch = OwningAIPlayer->CanCrouch();
	const bool bCurrentAreaIsCrouch = (CurrentPathNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_CROUCH) || CurrentPathNode->MovementArea == EAINavArea::NAV_AREA_CROUCH);
	const bool bNextAreaIsCrouch = NextPathNode && (NextPathNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_CROUCH) || NextPathNode->MovementArea == EAINavArea::NAV_AREA_CROUCH);

	if (bCanCrouch)
	{
		if (bCurrentAreaIsCrouch)
		{
			NextFrameMovementInput.bShouldCrouch = true;
		}
		else if (bNextAreaIsCrouch)
		{
			const float DistToNextPoint = vDist2DSq(CurrentPosition, NextPathNode->FromLocation);

			if (DistToNextPoint <= sqrf(100.0f))
			{
				NextFrameMovementInput.bShouldCrouch = true;
			}
		}
	}

	const bool TargetPointIsInWater = UTIL_IsPointInSwimArea(CurrentPathNode->ToLocation);
	const bool bHasNextPoint = NextPathNode != nullptr;
	const float DistanceToNextPointSq = vDist2DSq(CurrentPosition, CurrentPathNode->ToLocation);
	const bool bShouldSurface = (bHasNextPoint && !TargetPointIsInWater && DistanceToNextPointSq < sqrf(100.0f));

	if (TargetPointIsInWater && !bShouldSurface)
	{
		const float ZDiff = fabs(CurrentPosition.z - CurrentPathNode->ToLocation.z);
		const Vector DirectAheadView = EyePosition + (vGetNormalized2D(CurrentPathNode->ToLocation - EyePosition) * 100.0f);

		NextFrameMovementInput.RequiredLookLocation = CurrentPathNode->ToLocation;
		NextFrameMovementInput.DesiredMoveDirection = OwningAIPlayer->GetAimDirectionXY();

		const Vector TraceEnd = Vector(CurrentPathNode->ToLocation.x, CurrentPathNode->ToLocation.y, CurrentPosition.z);

		TraceResult HitResult;
		UTIL_TraceHull(CurrentPosition, TraceEnd, ignore_monsters, head_hull, OwningAIPlayer->Edict, &HitResult);

		const bool bMustFixHeight = (HitResult.flFraction < 0.1f || (DistanceToNextPointSq < sqrf(100.0f) && HitResult.flFraction < 0.99f));

		if (!bMustFixHeight) { return true; }

		if (CurrentPosition.z > CurrentPathNode->ToLocation.z)
		{
			NextFrameMovementInput.RequiredLookLocation = CurrentPathNode->ToLocation - Vector(0.0f, 0.0f, 500.0f);
		}
		else if (CurrentPosition.z < CurrentPathNode->ToLocation.z)
		{
			NextFrameMovementInput.RequiredLookLocation = CurrentPathNode->ToLocation - Vector(0.0f, 0.0f, -500.0f);
		}

		if (bCanCrouch)
		{
			if (!UTIL_QuickHullTrace(OwningAIPlayer->Edict, CurrentPosition, OwningAIPlayer->GetTopOfHitbox()))
			{
				NextFrameMovementInput.bShouldCrouch = true;
			}
		}

		return true;
	}

	if (CurrentPathNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_LADDER))
	{
		if (IsPlayerOnLadder(OwningAIPlayer->Edict))
		{
			return NewLadderMove(Path);
		}

		edict_t* MountLadder = UTIL_GetNearestLadderAtPoint(CurrentPathNode->FromLocation);

		if (!FNullEnt(MountLadder))
		{
			Vector LadderMountPoint = AINAV_GetLadderMountPoint(MountLadder, CurrentPathNode->FromLocation);
			Vector LadderNormal = vGetNormalized2D(LadderMountPoint - UTIL_GetCentreOfEntity(MountLadder));
			LadderMountPoint = LadderMountPoint + (LadderNormal * 48.0f);

			const Vector TopOfHitbox = OwningAIPlayer->GetTopOfHitbox();

			if (TopOfHitbox.z > MountLadder->v.absmin.z)
			{
				LadderMountPoint = UTIL_GetCentreOfEntity(MountLadder);
			}

			NextFrameMovementInput.RequiredLookLocation = LadderMountPoint;
			NextFrameMovementInput.DesiredMoveDirection = OwningAIPlayer->GetAimDirectionXY();

			return true;
		}
	}

	// Our target point is out of the water, so surface and try to get out of the water

	const float WaterLevel = UTIL_WaterLevel(CurrentPosition, CurrentPosition.z, CurrentPosition.z + 500.0f);

	const float WaterDiff = WaterLevel - CurrentPosition.z;

	// If we're below the waterline by a significant amount, then swim up to surface before we move on
	if (WaterDiff > 5.0f)
	{
		Vector MoveDir = vGetNormalized2D(CurrentPathNode->ToLocation - CurrentPosition);
		NextFrameMovementInput.DesiredMoveDirection = MoveDir;

		NextFrameMovementInput.RequiredLookLocation = (WaterDiff > 10.0f)
			? CurrentPosition + (MoveDir * 5.0f) + Vector(0.0f, 0.0f, 100.0f)
			: OwningAIPlayer->GetEyePosition() + (MoveDir * 50.0f) + Vector(0.0f, 0.0f, 50.0f);
	}
	else
	{
		return NextMove(Path);
	}

	return true;
}

bool AvHAIMoveComponent::NextMove(AvHAIPath* Path)
{
	if (!OwningAIPlayer || !Path || !Path->IsValidPath()) { return false; }

	AvHAIPathNode* CurrentPathNode = Path->GetCurrentPathNode_Mutable();

	bool bMadeMove = false;

	switch (CurrentPathNode->MovementFlag)
	{
		case EAINavMovementFlag::NAV_FLAG_WALK:
		case EAINavMovementFlag::NAV_FLAG_CROUCH:
			bMadeMove = NewGroundMove(Path);
			CheckGroundMoveStuckAndReact(Path);
			break;
		case EAINavMovementFlag::NAV_FLAG_FALL:
		case EAINavMovementFlag::NAV_FLAG_FATALFALL:
			bMadeMove = NewFallMove(Path);
			CheckFallMoveStuckAndReact(Path);
			break;
		case EAINavMovementFlag::NAV_FLAG_JUMP:
		case EAINavMovementFlag::NAV_FLAG_FATALJUMP:
			bMadeMove = NewJumpMove(Path);
			CheckJumpMoveStuckAndReact(Path);
			break;
		case EAINavMovementFlag::NAV_FLAG_LADDER:
			bMadeMove = NewLadderMove(Path);
			CheckLadderMoveStuckAndReact(Path);
			break;
		case EAINavMovementFlag::NAV_FLAG_WALLCLIMB:
			bMadeMove = NewWallClimbMove(Path);
			CheckWallClimbMoveStuckAndReact(Path);
			break;
		case EAINavMovementFlag::NAV_FLAG_PLATFORM:
			bMadeMove = NewPlatformMove(Path);
			break;
		case EAINavMovementFlag::NAV_FLAG_PHASEGATE_TEAM1:
		case EAINavMovementFlag::NAV_FLAG_PHASEGATE_TEAM2:
			bMadeMove = NewPhaseGateMove(Path);
			break;
		case EAINavMovementFlag::NAV_FLAG_TELEPORT:
			bMadeMove = NewTeleportMove(Path);
			break;
		case EAINavMovementFlag::NAV_FLAG_LEAP:
			bMadeMove = NewLeapMove(Path);
			break;
		case EAINavMovementFlag::NAV_FLAG_FLY:
			bMadeMove = NewFlightMove(Path);
			CheckFlightStuckAndReact(Path);
			break;
		case EAINavMovementFlag::NAV_FLAG_SWIM:
			bMadeMove = NewSwimMove(Path);
			CheckFlightStuckAndReact(Path);
			break;
		default:
			bMadeMove = NewGroundMove(Path);
			CheckGroundMoveStuckAndReact(Path);
			break;
	}

	const Vector CurrentPosition = OwningAIPlayer->GetLocation();

	if (vEquals(CurrentPosition, CurrentPathNode->LastRecordedPosition, 1.0f))
	{
		CurrentPathNode->TimeSinceMovement += gpGlobals->frametime;
	}
	else
	{
		CurrentPathNode->LastRecordedPosition = CurrentPosition;
		CurrentPathNode->TimeSinceMovement = 0.0f;
	}

	return bMadeMove;
}

void AvHAIMoveComponent::CheckFlightStuckAndReact(AvHAIPath* Path)
{
	if (!OwningAIPlayer || !Path || !Path->IsValidPath()) { return; }

	AvHAIPathNode* CurrentPathNode = Path->GetCurrentPathNode_Mutable();

	if (!CurrentPathNode || !CurrentPathNode->IsValidMove()) { return; }

	const Vector BotLocation = OwningAIPlayer->GetLocation();

	const float Progress = vDist3DSq(BotLocation, CurrentPathNode->ToLocation) / vDist3DSq(CurrentPathNode->FromLocation, CurrentPathNode->ToLocation);
	const float NewProgressPct = 1.0f - clampf(Progress, 0.0f, 1.0f);

	edict_t* Edict = OwningAIPlayer->Edict;

	if (NewProgressPct > CurrentPathNode->MovementProgress && !fNearlyEqual(NewProgressPct, CurrentPathNode->MovementProgress))
	{
		CurrentPathNode->MovementProgress = NewProgressPct;
		CurrentPathNode->TimeSinceProgressMade = 0.0f;
	}
	else
	{
		CurrentPathNode->TimeSinceProgressMade += gpGlobals->frametime;
	}

	// We are hopelessly stuck
	if (CurrentPathNode->TimeSinceProgressMade > 10.0f)
	{
		OwningAIPlayer->Suicide();
		return;
	}

	if (CurrentPathNode->TimeSinceProgressMade > 2.0f)
	{
		// Progress is how far we have left to go (squared), so convert it to how far along we are
		const float TeleportProgress = fminf((1.0f - sqrtf(clampf(Progress, 0.0f, 1.0f))) + 0.1f, 1.0f);

		const Vector vForward = CurrentPathNode->ToLocation - CurrentPathNode->FromLocation;
		OwningAIPlayer->Edict->v.origin = CurrentPathNode->FromLocation + (vForward * TeleportProgress);

		CurrentPathNode->TimeSinceProgressMade = 0.0f;

		return;
	}

	if (CurrentPathNode->TimeSinceProgressMade > 0.5f)
	{
		const Vector ClosestPointOnLine = vClosestPointOnLine(CurrentPathNode->FromLocation, CurrentPathNode->ToLocation, BotLocation);

		if (vDist3DSq(BotLocation, ClosestPointOnLine) > sqrf(2.0f))
		{
			OwningAIPlayer->Edict->v.origin = ClosestPointOnLine;

			CurrentPathNode->TimeSinceProgressMade = 0.0f;
		}
	}
}

void AvHAIMoveComponent::CheckGroundMoveStuckAndReact(AvHAIPath* Path)
{
	if (!OwningAIPlayer || !Path || !Path->IsValidPath()) { return; }

	AvHAIPathNode* CurrentPathNode = Path->GetCurrentPathNode_Mutable();

	if (!CurrentPathNode || !CurrentPathNode->IsValidMove()) { return; }

	const Vector BotLocation = OwningAIPlayer->GetLocation();

	const float Progress = vDist3DSq(BotLocation, CurrentPathNode->ToLocation) / vDist3DSq(CurrentPathNode->FromLocation, CurrentPathNode->ToLocation);
	const float NewProgressPct = 1.0f - clampf(Progress, 0.0f, 1.0f);

	const Vector vForward = vGetNormalized2D(CurrentPathNode->ToLocation - BotLocation);
	const Vector vRight = vCrossProduct(vForward, UP_VECTOR);

	edict_t* Edict = OwningAIPlayer->Edict;

	if (NewProgressPct > CurrentPathNode->MovementProgress && !fNearlyEqual(NewProgressPct, CurrentPathNode->MovementProgress))
	{
		CurrentPathNode->MovementProgress = NewProgressPct;
		CurrentPathNode->TimeSinceProgressMade = 0.0f;
	}
	else
	{
		CurrentPathNode->TimeSinceProgressMade += gpGlobals->frametime;
	}

	// We are hopelessly stuck
	if (CurrentPathNode->TimeSinceMovement > 10.0f)
	{
		OwningAIPlayer->Suicide();
		return;
	}

	if (CurrentPathNode->TimeSinceProgressMade > 0.33f && CurrentPathNode->TimeSinceProgressMade < 1.0f)
	{
		// Onos always get stuck on stuff because of its massive hitbox. Crouching reverts to regular human size, might help
		if (IsPlayerOnos(OwningAIPlayer->Edict))
		{
			NextFrameMovementInput.bShouldCrouch = true;

			if (CurrentPathNode->TimeSinceProgressMade > 0.5f)
			{
				OwningAIPlayer->Jump(true);
			}
		}

		int SideOfLine = vPointOnLine(CurrentPathNode->FromLocation, CurrentPathNode->ToLocation, BotLocation);

		if (SideOfLine < 0)
		{
			NextFrameMovementInput.DesiredMoveDirection = vGetNormalized2D(vForward + vRight);
		}

		if (SideOfLine > 0)
		{
			NextFrameMovementInput.DesiredMoveDirection = vGetNormalized2D(vForward - vRight);
		}

		return;
	}

	if (CurrentPathNode->TimeSinceProgressMade > 1.0f && CurrentPathNode->TimeSinceProgressMade < 2.0f)
	{
		TraceResult HitResult;

		UTIL_TraceHull(BotLocation, BotLocation + (vRight * 200.0f), dont_ignore_monsters, head_hull, Edict, &HitResult);

		const float HitDistRight = HitResult.flFraction;

		UTIL_TraceHull(BotLocation, BotLocation - (vRight * 200.0f), dont_ignore_monsters, head_hull, Edict, &HitResult);

		const float HitDistLeft = HitResult.flFraction;

		NextFrameMovementInput.DesiredMoveDirection = (HitDistRight > HitDistLeft)
			? vRight
			: -vRight;

		UTIL_TraceHull(BotLocation, BotLocation + (vForward * 100.0f), dont_ignore_monsters, head_hull, Edict, &HitResult);

		if (HitResult.flFraction > 0.1f)
		{
			NextFrameMovementInput.DesiredMoveDirection = vGetNormalized2D(NextFrameMovementInput.DesiredMoveDirection + vForward);
		}

		return;
	}

	const AvHAIPathNode* NextPathNode = Path->GetNextPathNode();

	if (!OwningAIPlayer->IsOnGround())
	{
		// Failing that, try and snap the bot back onto the path
		if (CurrentPathNode->TimeSinceProgressMade > 4.0f)
		{
			const Vector FloorPosition = UTIL_GetFloorUnderEntity(OwningAIPlayer->Edict) + Vector(0.0f, 0.0f, (OwningAIPlayer->GetPlayerHeight() + 1.0f));
			Vector PointOnPath = vClosestPointOnLine(CurrentPathNode->FromLocation, CurrentPathNode->ToLocation, FloorPosition);

			if (AvHSUGetIsEnoughRoomForHull(PointOnPath, AvHMUGetHull(OwningAIPlayer->IsCrouching(), OwningAIPlayer->Edict->v.iuser3), OwningAIPlayer->Edict->v.pContainingEntity))
			{
				Edict->v.origin = PointOnPath;
				CurrentPathNode->TimeSinceProgressMade = 0.0f;
				return;
			}

			const Vector TravelDir = vGetNormalized(CurrentPathNode->ToLocation - CurrentPathNode->FromLocation);
			const float TeleportDistance = (Edict->v.absmax - Edict->v.absmin).Length2D();

			PointOnPath = PointOnPath + (TravelDir * TeleportDistance);

			if (AvHSUGetIsEnoughRoomForHull(PointOnPath, AvHMUGetHull(OwningAIPlayer->IsCrouching(), Edict->v.iuser3), Edict->v.pContainingEntity))
			{
				Edict->v.origin = PointOnPath;
				CurrentPathNode->TimeSinceProgressMade = 0.0f;
				return;
			}

			PointOnPath = PointOnPath + (TravelDir * TeleportDistance);

			if (AvHSUGetIsEnoughRoomForHull(PointOnPath, AvHMUGetHull(OwningAIPlayer->IsCrouching(), Edict->v.iuser3), Edict->v.pContainingEntity))
			{
				Edict->v.origin = PointOnPath;
				CurrentPathNode->TimeSinceProgressMade = 0.0f;
				return;
			}

			return;
		}

		// First, stop movement to see if we can unstick that way
		if (CurrentPathNode->TimeSinceProgressMade > 2.0f)
		{
			NextFrameMovementInput.Clear();
			NextFrameMovementInput.bShouldCrouch = true;

			const Vector CheckPoint = BotLocation + Vector(0.0f, 0.0f, 50.0f);
			if (AvHSUGetIsEnoughRoomForHull(CheckPoint, AvHMUGetHull(OwningAIPlayer->IsCrouching(), OwningAIPlayer->Edict->v.iuser3), OwningAIPlayer->Edict->v.pContainingEntity))
			{
				OwningAIPlayer->Edict->v.origin = CheckPoint;
				CurrentPathNode->TimeSinceProgressMade = 0.0f;
			}

			return;
		}

		return;
	}

	if (CurrentPathNode->TimeSinceProgressMade > 1.0f)
	{
		NextFrameMovementInput.DesiredMoveDirection = vForward;

		if (gpGlobals->time - LandedTime > 1.0f)
		{
			OwningAIPlayer->Jump(true);
		}
		else
		{
			NextFrameMovementInput.bShouldCrouch = true;
		}

		return;
	}

	const bool bIsCrouching = OwningAIPlayer->IsCrouching();

	// We are on the ground, check if we're stuck
	if (CurrentPathNode->TimeSinceProgressMade > 4.0f)
	{
		Vector PointOnPath = vClosestPointOnLine(CurrentPathNode->FromLocation, CurrentPathNode->ToLocation, BotLocation);
		PointOnPath.z = OwningAIPlayer->Edict->v.origin.z;

		const Vector TravelDir = vGetNormalized(CurrentPathNode->ToLocation - CurrentPathNode->FromLocation);
		const float TeleportDistance = (Edict->v.absmax - Edict->v.absmin).Length2D();

		PointOnPath = PointOnPath + (TravelDir * TeleportDistance);
		float HeightOffset = 0.0f;

		while (HeightOffset < 20.0f)
		{
			const Vector CheckPointOnPath = PointOnPath + Vector(0.0f, 0.0f, HeightOffset);
			if (AvHSUGetIsEnoughRoomForHull(CheckPointOnPath, AvHMUGetHull(bIsCrouching, Edict->v.iuser3), Edict->v.pContainingEntity))
			{
				Edict->v.origin = CheckPointOnPath;
				return;
			}

			HeightOffset += 2.0f;
		}

		HeightOffset = 0.0f;

		PointOnPath = PointOnPath + (TravelDir * TeleportDistance);

		while (HeightOffset < 20.0f)
		{
			const Vector CheckPointOnPath = PointOnPath + Vector(0.0f, 0.0f, HeightOffset);
			if (AvHSUGetIsEnoughRoomForHull(CheckPointOnPath, AvHMUGetHull(bIsCrouching, Edict->v.iuser3), Edict->v.pContainingEntity))
			{
				Edict->v.origin = CheckPointOnPath;
				return;
			}

			HeightOffset += 2.0f;
		}

		HeightOffset = 0.0f;

		PointOnPath = PointOnPath + (TravelDir * TeleportDistance);

		while (HeightOffset < 20.0f)
		{
			const Vector CheckPointOnPath = PointOnPath + Vector(0.0f, 0.0f, HeightOffset);
			if (AvHSUGetIsEnoughRoomForHull(CheckPointOnPath, AvHMUGetHull(bIsCrouching, Edict->v.iuser3), Edict->v.pContainingEntity))
			{
				Edict->v.origin = CheckPointOnPath;
				return;
			}

			HeightOffset += 2.0f;
		}

		return;
	}
}

void AvHAIMoveComponent::CheckFallMoveStuckAndReact(AvHAIPath* Path)
{
	if (!Path || !Path->IsValidPath()) { return; }

	AvHAIPathNode* CurrentPathNode = Path->GetCurrentPathNode_Mutable();
	edict_t* Edict = OwningAIPlayer->Edict;

	if (!CurrentPathNode || !CurrentPathNode->IsValidMove()) { return; }

	if (CurrentPathNode->TimeSinceMovement < 2.0f) { return; }

	if (IsPlayerOnos(Edict))
	{
		NextFrameMovementInput.bShouldCrouch = true;
	}

	// We are hopelessly stuck
	if (CurrentPathNode->TimeSinceMovement > 10.0f)
	{
		OwningAIPlayer->Suicide();
		return;
	}

	// Onos always get stuck on stuff because of its massive hitbox. Crouching reverts to regular human size, might help
	if (IsPlayerOnos(Edict))
	{
		NextFrameMovementInput.bShouldCrouch = true;
	}

	const AvHAIPathNode* NextPathNode = Path->GetNextPathNode();

	const Vector BotLocation = OwningAIPlayer->GetLocation();

	if (!OwningAIPlayer->IsOnGround())
	{
		const int HullIndex = AvHMUGetHull(true, Edict->v.iuser3);

		// Failing that, try and snap the bot back onto the path
		if (CurrentPathNode->TimeSinceMovement > 3.0f)
		{
			Vector PointOnPath = vClosestPointOnLine(CurrentPathNode->FromLocation, CurrentPathNode->ToLocation, BotLocation);

			if (AvHSUGetIsEnoughRoomForHull(PointOnPath, HullIndex, Edict->v.pContainingEntity))
			{
				NextFrameMovementInput.bShouldCrouch = true;
				Edict->v.origin = PointOnPath;
				return;
			}

			Vector RaisedPoint = BotLocation + Vector(0.0f, 0.0f, 50.0f);

			if (AvHSUGetIsEnoughRoomForHull(RaisedPoint, HullIndex, Edict->v.pContainingEntity))
			{
				NextFrameMovementInput.bShouldCrouch = true;
				Edict->v.origin = RaisedPoint;
				return;
			}
		}

		if (CurrentPathNode->TimeSinceMovement > 5.0f)
		{
			if (vDist3DSq(BotLocation, CurrentPathNode->ToLocation) < sqrf(200.0f))
			{
				float HeightOffset = 0.0f;

				for (int32 i = 0; i < 8; i++)
				{
					const Vector TeleportDestination = CurrentPathNode->ToLocation + Vector(0.0f, 0.0f, HeightOffset);

					if (AvHSUGetIsEnoughRoomForHull(TeleportDestination, HullIndex, Edict->v.pContainingEntity))
					{
						NextFrameMovementInput.bShouldCrouch = true;
						Edict->v.origin = TeleportDestination;
						return;
					}

					HeightOffset += 2.0f;
				}
			}
		}

		return;
	}

	// Bot is standing on something, like another player

	const Vector vForward = vGetNormalized2D(CurrentPathNode->ToLocation - CurrentPathNode->FromLocation);
	const float PlayerRadius = OwningAIPlayer->GetPlayerRadius();

	if (OwningAIPlayer->QuickMovementTrace(EAIMovementTraceType::LOWER_CENTER, vForward, false, PlayerRadius * 2.0f))
	{
		NextFrameMovementInput.DesiredMoveDirection = vForward;
		return;
	}

	if (OwningAIPlayer->QuickMovementTrace(EAIMovementTraceType::LOWER_CENTER, -vForward, false, PlayerRadius * 2.0f))
	{
		NextFrameMovementInput.DesiredMoveDirection = -vForward;
		return;
	}

	const Vector vRight = vCrossProduct(vForward, UP_VECTOR);

	if (OwningAIPlayer->QuickMovementTrace(EAIMovementTraceType::LOWER_CENTER, vRight, false, PlayerRadius * 2.0f))
	{
		NextFrameMovementInput.DesiredMoveDirection = vRight;
		return;
	}

	if (OwningAIPlayer->QuickMovementTrace(EAIMovementTraceType::LOWER_CENTER, -vRight, false, PlayerRadius * 2.0f))
	{
		NextFrameMovementInput.DesiredMoveDirection = -vRight;
		return;
	}

	// Completely stuck

	if (CurrentPathNode->TimeSinceMovement > 3.0f)
	{
		const int HullIndex = AvHMUGetHull(true, Edict->v.iuser3);

		if (vDist3DSq(BotLocation, CurrentPathNode->ToLocation) < sqrf(200.0f))
		{
			float HeightOffset = 0.0f;

			for (int32 i = 0; i < 8; i++)
			{
				const Vector TeleportDestination = CurrentPathNode->ToLocation + Vector(0.0f, 0.0f, HeightOffset);

				if (AvHSUGetIsEnoughRoomForHull(TeleportDestination, HullIndex, Edict->v.pContainingEntity))
				{
					NextFrameMovementInput.bShouldCrouch = true;
					Edict->v.origin = TeleportDestination;
					return;
				}

				HeightOffset += 2.0f;
			}
		}
	}

	if (CurrentPathNode->TimeSinceMovement > 5.0f)
	{
		// We have nowhere to move, goal now is to go to the last space where we had some room to manoeuvre.
		if (!vIsZero(LastOpenSpace) && !vEquals(Path->DesiredDestination, LastOpenSpace))
		{
			AvHAIMoveTask NewBackUpTask;
			if (AINAV_AddMoveMovementTask(&NavProfile, BotLocation, LastOpenSpace, nullptr, NewBackUpTask, CurrentPathNode))
			{
				AddMovementTask(NewBackUpTask);
				return;
			}
		}
	}
}

void AvHAIMoveComponent::CheckJumpMoveStuckAndReact(AvHAIPath* Path)
{

}

void AvHAIMoveComponent::CheckLadderMoveStuckAndReact(AvHAIPath* Path)
{
	if (!Path || !Path->IsValidPath()) { return; }

	AvHAIPathNode* CurrentPathNode = Path->GetCurrentPathNode_Mutable();

	if (!CurrentPathNode || !CurrentPathNode->IsValidMove()) { return; }

	if (CurrentPathNode->TimeSinceMovement < 2.0f) { return; }

	edict_t* Edict = OwningAIPlayer->Edict;

	if (IsPlayerOnos(Edict))
	{
		NextFrameMovementInput.bShouldCrouch = true;
	}

	// We are hopelessly stuck
	if (CurrentPathNode->TimeSinceMovement > 10.0f)
	{
		OwningAIPlayer->Suicide();
		return;
	}

	const Vector BotLocation = OwningAIPlayer->GetLocation();

	if (CurrentPathNode->TimeSinceMovement > 4.0f)
	{
		NextFrameMovementInput.bShouldCrouch = true;

		const bool bGoingUpLadder = (CurrentPathNode->ToLocation.z > CurrentPathNode->FromLocation.z);

		const float ClimbedHeight = (bGoingUpLadder)
			? fmaxf(BotLocation.z - CurrentPathNode->FromLocation.z, 0.0f)
			: fmaxf(CurrentPathNode->FromLocation.z - BotLocation.z, 0.0f);

		const float DesiredClimbHeight = (bGoingUpLadder)
			? CurrentPathNode->ToLocation.z - CurrentPathNode->FromLocation.z
			: CurrentPathNode->FromLocation.z - CurrentPathNode->ToLocation.z;

		const float ClimbProgress = (ClimbedHeight / DesiredClimbHeight);
		const bool bIsCrouching = OwningAIPlayer->IsCrouching();

		if (ClimbProgress < 0.25f)
		{
			const edict_t* MountLadder = UTIL_GetNearestLadderAtPoint(CurrentPathNode->FromLocation);
			const Vector LadderNormal = UTIL_GetLadderNormal(CurrentPathNode->FromLocation, MountLadder);

			if (UTIL_IsEdictActive(MountLadder))
			{
				const Vector LadderMount = AINAV_GetLadderMountPoint(MountLadder, CurrentPathNode->FromLocation);

				if (!vIsZero(LadderMount))
				{
					float Offset = 0.0f;

					while (Offset < 20.0f)
					{
						const Vector CheckPointOnLadder = (bGoingUpLadder)
							? LadderMount + ((LadderNormal * Offset) + Vector(0.0f, 0.0f, Offset))
							: LadderMount + ((LadderNormal * Offset) - Vector(0.0f, 0.0f, Offset));

						if (AvHSUGetIsEnoughRoomForHull(CheckPointOnLadder, AvHMUGetHull(bIsCrouching, Edict->v.iuser3), Edict->v.pContainingEntity))
						{
							Edict->v.origin = CheckPointOnLadder;
							return;
						}

						Offset += 2.0f;
					}
				}
			}
		}
		else if (ClimbProgress > 0.75f)
		{
			if (vDist3DSq(BotLocation, CurrentPathNode->ToLocation) < sqrf(100.0f))
			{
				float Offset = 0.0f;

				while (Offset < 20.0f)
				{
					const Vector Checkpoint = CurrentPathNode->ToLocation + Vector(0.0f, 0.0f, Offset);

					if (AvHSUGetIsEnoughRoomForHull(Checkpoint, AvHMUGetHull(bIsCrouching, Edict->v.iuser3), Edict->v.pContainingEntity))
					{
						Edict->v.origin = Checkpoint;
						return;
					}

					Offset += 2.0f;
				}
			}
		}
		else
		{
			if (OwningAIPlayer->IsOnLadder())
			{
				OwningAIPlayer->Jump(true);
			}
		}
	}
}

void AvHAIMoveComponent::CheckWallClimbMoveStuckAndReact(AvHAIPath* Path)
{
	if (!Path || !Path->IsValidPath()) { return; }

	AvHAIPathNode* CurrentPathNode = Path->GetCurrentPathNode_Mutable();

	if (!CurrentPathNode || !CurrentPathNode->IsValidMove()) { return; }

	if (CurrentPathNode->TimeSinceMovement < 3.0f) { return; }

	// We are hopelessly stuck
	if (CurrentPathNode->TimeSinceMovement > 10.0f)
	{
		OwningAIPlayer->Suicide();
		return;
	}

	const Vector BotLocation = OwningAIPlayer->GetLocation();
	edict_t* Edict = OwningAIPlayer->Edict;

	if (!OwningAIPlayer->IsOnGround())
	{
		const int HullIndex = AvHMUGetHull(true, Edict->v.iuser3);

		// Failing that, try and snap the bot back onto the path
		if (CurrentPathNode->TimeSinceMovement > 3.0f)
		{
			const bool bIsWallSticking = OwningAIPlayer->IsWallSticking();

			Vector PointOnPath = vClosestPointOnLine(CurrentPathNode->FromLocation, CurrentPathNode->ToLocation, BotLocation);

			if (AvHSUGetIsEnoughRoomForHull(PointOnPath, HullIndex, Edict->v.pContainingEntity))
			{
				NextFrameMovementInput.bShouldCrouch = !bIsWallSticking;

				Edict->v.origin = PointOnPath;
				return;
			}

			Vector RaisedPoint = BotLocation + Vector(0.0f, 0.0f, 50.0f);

			if (AvHSUGetIsEnoughRoomForHull(RaisedPoint, HullIndex, Edict->v.pContainingEntity))
			{
				NextFrameMovementInput.bShouldCrouch = !bIsWallSticking;
				Edict->v.origin = RaisedPoint;
				return;
			}

			return;
		}

		NextFrameMovementInput.Clear();
		NextFrameMovementInput.bShouldCrouch = true;

		return;
	}

	// Bot is on the ground

	const Vector vForward = vGetNormalized2D(CurrentPathNode->ToLocation - CurrentPathNode->FromLocation);
	const float PlayerRadius = OwningAIPlayer->GetPlayerRadius();

	if (OwningAIPlayer->QuickMovementTrace(EAIMovementTraceType::LOWER_CENTER, vForward, false, PlayerRadius * 2.0f))
	{
		NextFrameMovementInput.DesiredMoveDirection = vForward;
		return;
	}

	if (OwningAIPlayer->QuickMovementTrace(EAIMovementTraceType::LOWER_CENTER, -vForward, false, PlayerRadius * 2.0f))
	{
		NextFrameMovementInput.DesiredMoveDirection = -vForward;
		return;
	}

	const Vector vRight = vCrossProduct(vForward, UP_VECTOR);

	if (OwningAIPlayer->QuickMovementTrace(EAIMovementTraceType::LOWER_CENTER, vRight, false, PlayerRadius * 2.0f))
	{
		NextFrameMovementInput.DesiredMoveDirection = vRight;
		return;
	}

	if (OwningAIPlayer->QuickMovementTrace(EAIMovementTraceType::LOWER_CENTER, -vRight, false, PlayerRadius * 2.0f))
	{
		NextFrameMovementInput.DesiredMoveDirection = -vRight;
		return;
	}

	// Completely stuck

	// We have nowhere to move, goal now is to go to the last space where we had some room to manoeuvre.
	if (!vIsZero(LastOpenSpace) && !vEquals(Path->DesiredDestination, LastOpenSpace))
	{
		AvHAIMoveTask NewBackUpTask;
		if (AINAV_AddMoveMovementTask(&NavProfile, BotLocation, LastOpenSpace, nullptr, NewBackUpTask, CurrentPathNode))
		{
			AddMovementTask(NewBackUpTask);
			return;
		}
	}
}

bool AvHAIMoveComponent::NewGroundMove(AvHAIPath* Path)
{
	if (!Path || !Path->IsValidPath()) { return false; }

	if (OwningAIPlayer->IsOnLadder())
	{
		OwningAIPlayer->Jump(false);
	}

	AvHAIPathNode* CurrentPathNode = Path->GetCurrentPathNode_Mutable();
	const AvHAIPathNode* NextPathNode = Path->GetNextPathNode();

	const Vector CurrentPos = OwningAIPlayer->GetLocation();

	const Vector vForward = vGetNormalized2D(CurrentPathNode->ToLocation - CurrentPos);

	NextFrameMovementInput.DesiredMoveDirection = vForward;

	// Same goes for the right vector, might not be the same as the bot's right
	const Vector vRight = vGetNormalized(vCrossProduct(vForward, UP_VECTOR));
	const float PlayerRadius = OwningAIPlayer->GetPlayerRadius();
	edict_t* Edict = OwningAIPlayer->Edict;

	const bool bCanMoveRight = OwningAIPlayer->QuickMovementTrace(EAIMovementTraceType::LOWER_CENTER, vRight, false, PlayerRadius * 2.0f);
	const bool bCanMoveLeft = OwningAIPlayer->QuickMovementTrace(EAIMovementTraceType::LOWER_CENTER, -vRight, false, PlayerRadius * 2.0f);

	if (bCanMoveRight && bCanMoveLeft)
	{
		LastOpenSpace = UTIL_GetFloorUnderEntity(Edict);
	}

	if (OwningAIPlayer->CanCrouch())
	{
		if (CurrentPathNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_CROUCH))
		{
			NextFrameMovementInput.bShouldCrouch = true;
		}
		else
		{
			if (NextPathNode && NextPathNode->MovementArea == EAINavArea::NAV_AREA_CROUCH)
			{
				const float DistToNextPoint = vDist2DSq(CurrentPos, NextPathNode->FromLocation);
				const float DesiredCrouchDistance = vSize2DSq(Edict->v.velocity);

				if (DistToNextPoint <= DesiredCrouchDistance)
				{
					NextFrameMovementInput.bShouldCrouch = true;
				}
			}
			else
			{
				const bool bHeadBlocked = !OwningAIPlayer->QuickMovementTrace(EAIMovementTraceType::HEAD_CENTER, vForward, /* Point trace? */ true);

				if (bHeadBlocked)
				{
					NextFrameMovementInput.bShouldCrouch = true;
				}
			}
		}
	}

	const bool bMovementBlocked = !OwningAIPlayer->QuickMovementTrace(EAIMovementTraceType::LOWER_CENTER, vForward, /* Point trace? */ false);

	// If we're already in mid-air then always keep control of it, even if we're brushing against something
	if (!bMovementBlocked || bIsTravelLeaping)
	{
		PerformTravelLeap(Path);
	}

	if (!bMovementBlocked) { return true; }

	const Vector BottomOfHitbox = OwningAIPlayer->GetBottomOfHitbox();

	Vector LeftStartTrace = ((BottomOfHitbox + Vector(0.0f, 0.0f, 20.0f)) - (vRight * PlayerRadius));
	Vector LeftEndTrace = LeftStartTrace + (vForward * (PlayerRadius * 2.0f));

	const edict_t* HitStructureLeft = AITAC_GetStructureBlockingTrace(LeftStartTrace, LeftEndTrace, point_hull, Edict->v.pContainingEntity);

	bool bBumpLeft = !FNullEnt(HitStructureLeft);

	if (bBumpLeft)
	{
		OwningAIPlayer->Jump(true);
		return true;
	}

	Vector RightStartTrace = ((BottomOfHitbox + Vector(0.0f, 0.0f, 20.0f)) + (vRight * PlayerRadius));
	Vector RightEndTrace = RightStartTrace + (vForward * (PlayerRadius * 2.0f));

	const edict_t* HitStructureRight = AITAC_GetStructureBlockingTrace(RightStartTrace, RightEndTrace, point_hull, Edict->v.pContainingEntity);

	bool bBumpRight = !FNullEnt(HitStructureRight);

	if (bBumpRight)
	{
		OwningAIPlayer->Jump(true);
		return true;
	}

	TraceResult HitResult;

	UTIL_TraceHull(LeftStartTrace, LeftEndTrace, ignore_monsters, point_hull, Edict->v.pContainingEntity, &HitResult);

	if (HitResult.fStartSolid || HitResult.fAllSolid)
	{
		bBumpLeft = true;
	}
	else if (HitResult.flFraction < 0.99f)
	{
		if (vDotProduct2D(vForward, HitResult.vecPlaneNormal) < -0.5f)
		{
			bBumpLeft = true;
		}
	}

	UTIL_TraceHull(RightStartTrace, RightEndTrace, ignore_monsters, point_hull, Edict->v.pContainingEntity, &HitResult);

	if (HitResult.fStartSolid || HitResult.fAllSolid)
	{
		bBumpLeft = true;
	}
	else if (HitResult.flFraction < 0.99f)
	{
		if (vDotProduct2D(vForward, HitResult.vecPlaneNormal) < -0.5f)
		{
			bBumpRight = true;
		}
	}

	if (bBumpRight && !bBumpLeft)
	{
		NextFrameMovementInput.DesiredMoveDirection = NextFrameMovementInput.DesiredMoveDirection - vRight;
		NextFrameMovementInput.DesiredMoveDirection = vGetNormalized2D(NextFrameMovementInput.DesiredMoveDirection);
		return true;
	}

	if (bBumpLeft && !bBumpRight)
	{
		NextFrameMovementInput.DesiredMoveDirection = NextFrameMovementInput.DesiredMoveDirection + vRight;
		NextFrameMovementInput.DesiredMoveDirection = vGetNormalized2D(NextFrameMovementInput.DesiredMoveDirection);
		return true;
	}

	return true;
}

bool AvHAIMoveComponent::NewFallMove(AvHAIPath* Path)
{
	if (!Path || !Path->IsValidPath()) { return false; }

	if (OwningAIPlayer->IsOnLadder())
	{
		OwningAIPlayer->Jump(false);
	}

	const AvHAIPathNode* CurrentPathNode = Path->GetCurrentPathNode();

	const NavAgentProfile* NavProfile = OwningAIPlayer->GetNavProfile();
	const Vector AIPlayerLocation = OwningAIPlayer->GetLocation();
	const Vector vBotOrientation = vGetNormalized2D(CurrentPathNode->ToLocation - AIPlayerLocation);
	const Vector vForward = vGetNormalized2D(CurrentPathNode->ToLocation - CurrentPathNode->FromLocation);
	edict_t* Edict = OwningAIPlayer->Edict;

	if (!OwningAIPlayer->IsOnGround())
	{
		if (OwningAIPlayer->CanCrouch())
		{
			const EAINavArea TargetNavArea = AIMESH_GetNavAreaAtLocation(NavProfile, CurrentPathNode->ToNavMeshLocation);
			NextFrameMovementInput.bShouldCrouch = (TargetNavArea == EAINavArea::NAV_AREA_CROUCH);
		}

		NextFrameMovementInput.DesiredMoveDirection = vBotOrientation;
		return true;
	}

	if (vDist2DSq(AIPlayerLocation, CurrentPathNode->ToLocation) > sqrf(OwningAIPlayer->GetPlayerRadius()))
	{
		NextFrameMovementInput.DesiredMoveDirection = vBotOrientation;
	}
	else
	{
		NextFrameMovementInput.DesiredMoveDirection = vForward;
	}

	if (!OwningAIPlayer->CanCrouch()) { return true; }

	const Vector HeadLocation = GetPlayerTopOfCollisionHull(Edict, false);

	if (!UTIL_QuickTrace(Edict, HeadLocation, (HeadLocation + (NextFrameMovementInput.DesiredMoveDirection * 50.0f))))
	{
		NextFrameMovementInput.bShouldCrouch = true;
	}

	return true;
}

bool AvHAIMoveComponent::NewJumpMove(AvHAIPath* Path)
{
	if (!Path || !Path->IsValidPath()) { return false; }

	if (OwningAIPlayer->IsOnLadder())
	{
		OwningAIPlayer->Jump(false);
		return true;
	}

	const NavAgentProfile* NavProfile = OwningAIPlayer->GetNavProfile();
	const AvHAIPathNode* CurrentPathNode = Path->GetCurrentPathNode();
	const AvHAIPathNode* NextPathNode = Path->GetNextPathNode();
	edict_t* Edict = OwningAIPlayer->Edict;

	Vector vForward = vGetNormalized2D(CurrentPathNode->ToLocation - OwningAIPlayer->GetLocation());

	if (vIsZero(vForward))
	{
		vForward = vGetNormalized2D(CurrentPathNode->ToLocation - CurrentPathNode->FromLocation);
	}

	const Vector CurrentVelocity = OwningAIPlayer->GetVelocity();
	const Vector CurrentVelocity2D = vGetNormalized2D(CurrentVelocity);

	NextFrameMovementInput.DesiredMoveDirection = vForward;

	// Yes, this is cheating

	const float MoveSpeed = fmaxf(vSize2D(OwningAIPlayer->GetVelocity()), 100.0f);
	Vector NewVelocity = vForward * fmaxf(MoveSpeed, OwningAIPlayer->GetDesiredMovementSpeed(false));
	NewVelocity.z = CurrentVelocity.z;

	NextFrameMovementInput.VelocityOverride = NewVelocity;

	OwningAIPlayer->Jump(true);

	if (!OwningAIPlayer->CanCrouch()) { return true; }

	if (AIMESH_GetNavAreaAtLocation(NavProfile, CurrentPathNode->ToNavMeshLocation) == EAINavArea::NAV_AREA_CROUCH)
	{
		NextFrameMovementInput.bShouldCrouch = true;
		return true;
	}

	Vector HeadLocation = GetPlayerTopOfCollisionHull(Edict, false);

	if (!UTIL_QuickTrace(Edict, HeadLocation, (HeadLocation + (NextFrameMovementInput.DesiredMoveDirection * 50.0f))))
	{
		NextFrameMovementInput.bShouldCrouch = true;
	}

	return true;
}

bool AvHAIMoveComponent::NewLadderMove(AvHAIPath* Path)
{
	if (!Path || !Path->IsValidPath()) { return false; }

	const AvHAIPathNode* CurrentPathNode = Path->GetCurrentPathNode();

	if (!CurrentPathNode || !CurrentPathNode->IsValidMove()) { return false; }

	const bool bIsUpwardsLadderMove = (CurrentPathNode->FromLocation.z < CurrentPathNode->ToLocation.z);

	if (bIsUpwardsLadderMove)
	{
		return NewClimbUpLadderMove(Path);
	}
	else
	{
		return NewClimbDownLadderMove(Path);
	}
}

bool AvHAIMoveComponent::NewClimbUpLadderMove(AvHAIPath* Path)
{
	if (!Path || !Path->IsValidPath()) { return false; }

	const AvHAIPathNode* CurrentPathNode = Path->GetCurrentPathNode();
	const AvHAIPathNode* NextPathNode = Path->GetNextPathNode();

	if (!CurrentPathNode || !CurrentPathNode->IsValidMove()) { return false; }

	edict_t* Edict = OwningAIPlayer->Edict;
	const bool bHasNextPathNode = NextPathNode && NextPathNode->IsValidMove();
	const bool bPlayerIsSkulk = IsPlayerSkulk(Edict);
	const bool bCanCrouch = OwningAIPlayer->CanCrouch();

	const Vector BotLocation = OwningAIPlayer->GetLocation();
	const Vector CollisionTopLocation = OwningAIPlayer->GetTopOfHitbox();
	const Vector CollisionBottomLocation = OwningAIPlayer->GetBottomOfHitbox();

	edict_t* CurrentLadder = UTIL_GetNearestLadderAtPoint(BotLocation);

	if (FNullEnt(CurrentLadder))
	{
		return MoveToWithoutNav(CurrentPathNode->ToLocation) == EAINavMoveResult::NAV_MOVE_SUCCESS;
	}

	const Vector LadderCentre = UTIL_GetCentreOfEntity(CurrentLadder);
	Vector LadderTop = LadderCentre;
	LadderTop.z = CurrentLadder->v.absmax.z;

	if (bPlayerIsSkulk)
	{
		NextFrameMovementInput.bShouldCrouch = false;
	}

	if (bCanCrouch && !UTIL_QuickHullTrace(Edict, BotLocation, CollisionTopLocation, OwningAIPlayer->GetPlayerHull(false)))
	{
		NextFrameMovementInput.bShouldCrouch = true;
	}

	bool bIsOnLadder = OwningAIPlayer->IsOnLadder();

	if (bPlayerIsSkulk && OwningAIPlayer->IsWallSticking())
	{
		if (Edict->v.absmin.z < CurrentLadder->v.absmax.z && Edict->v.absmax.z > CurrentLadder->v.absmin.z)
		{
			Vector NearestPointOnLadder = UTIL_GetClosestPointOnEntityToLocation(BotLocation, CurrentLadder);
			Vector NearestPointOnPlayer = UTIL_GetClosestPointOnEntityToLocation(NearestPointOnLadder, Edict);

			bIsOnLadder = vDist3DSq(NearestPointOnLadder, NearestPointOnPlayer) <= sqrf(5.0f);
		}
	}

	// We always "snap" the view for skulks (instant view turn) because they move fast and can often end up flying off the ladder if
	// their view angles aren't precise.

	if (!bIsOnLadder)
	{
		if (OwningAIPlayer->IsOnGround())
		{
			if (AINAV_IsPointDirectlyReachable(&NavProfile, CollisionBottomLocation, CurrentPathNode->ToLocation))
			{
				NextFrameMovementInput.DesiredMoveDirection = vGetNormalized2D(CurrentPathNode->ToLocation - BotLocation);

				if (bHasNextPathNode && NextPathNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_CROUCH))
				{
					NextFrameMovementInput.bShouldCrouch = !bPlayerIsSkulk;
				}

				return true;
			}

			return NewMountLadderMove(Path);
		}

		if (BotLocation.z >= CurrentPathNode->ToLocation.z)
		{
			NextFrameMovementInput.DesiredMoveDirection = vGetNormalized2D(CurrentPathNode->ToLocation - BotLocation);
			NextFrameMovementInput.RequiredLookLocation = CurrentPathNode->ToLocation;

			if (bPlayerIsSkulk)
			{
				const Vector FloorPos = UTIL_GetFloorUnderEntity(Edict);

				NextFrameMovementInput.bShouldCrouch = (AINAV_IsPointDirectlyReachable(&NavProfile, FloorPos, CurrentPathNode->ToNavMeshLocation));
			}
			else if (bHasNextPathNode && OwningAIPlayer->CanCrouch() && NextPathNode->MovementArea == EAINavArea::NAV_AREA_CROUCH)
			{
				NextFrameMovementInput.bShouldCrouch = true;
			}

			return true;
		}

		NextFrameMovementInput.DesiredMoveDirection = vGetNormalized2D(LadderTop - BotLocation);
		NextFrameMovementInput.RequiredLookLocation = LadderTop;
		NextFrameMovementInput.bSnapView = bPlayerIsSkulk;

		return true;
	}

	// We're on the ladder and actively climbing

	const Vector LadderClimbPoint = AINAV_GetLadderMountPoint(CurrentLadder, CurrentPathNode->FromLocation);
	Vector CurrentLadderNormal = UTIL_GetNearestLadderNormal(LadderClimbPoint);

	if (vIsZero(CurrentLadderNormal))
	{
		CurrentLadderNormal = vGetNormalized2D(BotLocation - LadderCentre);
	}

	const Vector LadderRightNormal = vGetNormalized(vCrossProduct(CurrentLadderNormal, UP_VECTOR));

	const Vector ClimbRightNormal = -LadderRightNormal;
	const Vector ClimbDir = -CurrentLadderNormal;

	const Vector DisembarkDir = vGetNormalized2D(CurrentPathNode->ToLocation - BotLocation);
	const float DisembarkDot = vDotProduct2D(CurrentLadderNormal, DisembarkDir);

	float DesiredClimbHeight = CurrentPathNode->RequiredClimbZ;

	if (DisembarkDot > 0.75f)
	{
		float JumpDist = vDist2DSq(BotLocation, CurrentPathNode->ToLocation);

		float ExtraClimbHeight = (JumpDist > sqrf(2.0f)) ? 100.0f : 50.0f;

		DesiredClimbHeight = fminf((CurrentPathNode->RequiredClimbZ + ExtraClimbHeight), LadderTop.z);
	}

	// We've reached the end of the ladder, try and make it to the disembark point if we can
	if (LadderTop.z - CollisionBottomLocation.z <= 2.0f || BotLocation.z >= DesiredClimbHeight)
	{
		if (!bPlayerIsSkulk && OwningAIPlayer->CanCrouch() && bHasNextPathNode && NextPathNode->MovementArea == EAINavArea::NAV_AREA_CROUCH)
		{
			NextFrameMovementInput.bShouldCrouch = true;
		}

		if (DisembarkDot > 0.75f)
		{
			bool bShouldJump = true;

			if (bPlayerIsSkulk)
			{
				NextFrameMovementInput.RequiredLookLocation = (OwningAIPlayer->GetEyePosition() + (DisembarkDir * 50.0f)) + Vector(0.0f, 0.0f, 50.0f);
				NextFrameMovementInput.bSnapView = true;

				bShouldJump = vDotProduct2D(vGetForwardVector2D(Edict->v.v_angle), DisembarkDir) > 0.7f;
			}

			if (bShouldJump)
			{
				OwningAIPlayer->Jump(true);
			}

			return true;
		}

		NextFrameMovementInput.DesiredMoveDirection = vGetNormalized2D(CurrentPathNode->ToLocation - BotLocation);
		NextFrameMovementInput.RequiredLookLocation = (OwningAIPlayer->GetEyePosition() + (DisembarkDir * 50.0f)) + Vector(0.0f, 0.0f, 50.0f);
		NextFrameMovementInput.bSnapView = bPlayerIsSkulk;

		return true;
	}

	// Still climbing

	Vector TraceStartPosition = CollisionTopLocation;
	const float PlayerRadius = OwningAIPlayer->GetPlayerRadius();

	Vector StartLeftTrace = TraceStartPosition - (ClimbRightNormal * PlayerRadius);
	Vector StartRightTrace = TraceStartPosition + (ClimbRightNormal * PlayerRadius);

	Vector EndLeftTrace = StartLeftTrace + Vector(0.0f, 0.0f, 2.0f);
	Vector EndRightTrace = StartRightTrace + Vector(0.0f, 0.0f, 2.0f);

	bool bBlockedLeft = !UTIL_QuickTrace(Edict, StartLeftTrace, EndLeftTrace);
	bool bBlockedRight = !UTIL_QuickTrace(Edict, StartRightTrace, EndRightTrace);

	// Look up at the top of the ladder

	// If we are blocked going up the ladder, face the ladder and slide left/right to avoid blockage
	if (bBlockedLeft && !bBlockedRight)
	{
		Vector LookLocation = BotLocation - (CurrentLadderNormal * 50.0f);
		LookLocation.z = DesiredClimbHeight + 100.0f;
		NextFrameMovementInput.RequiredLookLocation = LookLocation;
		NextFrameMovementInput.DesiredMoveDirection = ClimbRightNormal;
		NextFrameMovementInput.bSnapView = bPlayerIsSkulk;
		return true;
	}

	if (bBlockedRight && !bBlockedLeft)
	{
		Vector LookLocation = BotLocation - (CurrentLadderNormal * 50.0f);
		LookLocation.z = DesiredClimbHeight + 100.0f;
		NextFrameMovementInput.RequiredLookLocation = LookLocation;
		NextFrameMovementInput.DesiredMoveDirection = -ClimbRightNormal;
		NextFrameMovementInput.bSnapView = bPlayerIsSkulk;
		return true;
	}

	// Zero out sideways movement

	if (vDist2DSq(BotLocation, LadderClimbPoint) < sqrf(8.0f))
	{
		const float VelocitySideDot = vDotProduct2D(Edict->v.velocity, ClimbRightNormal);
		Edict->v.velocity = Edict->v.velocity - (ClimbRightNormal * VelocitySideDot);
	}

	NextFrameMovementInput.DesiredMoveDirection = ClimbDir;

	Vector LookTarget = LadderTop + (ClimbDir * 100.0f);
	LookTarget.z = fmaxf(LadderTop.z, CollisionTopLocation.z + 200.0f);

	NextFrameMovementInput.RequiredLookLocation = LookTarget;
	NextFrameMovementInput.bSnapView = bPlayerIsSkulk;

	return true;
}

bool AvHAIMoveComponent::NewClimbDownLadderMove(AvHAIPath* Path)
{
	if (!Path || !Path->IsValidPath()) { return false; }

	const AvHAIPathNode* CurrentPathNode = Path->GetCurrentPathNode();

	if (!CurrentPathNode || !CurrentPathNode->IsValidMove()) { return false; }

	const AvHAIPathNode* NextPathNode = Path->GetNextPathNode();

	edict_t* Edict = OwningAIPlayer->Edict;

	// Skulks can't use ladders, so they have to climb down the ladder like a wall, which needs its own logic
	if (IsPlayerSkulk(Edict))
	{
		return NewSkulkClimbDownLadderMove(Path);
	}

	const bool bHasNextPathNode = NextPathNode && NextPathNode->IsValidMove();
	const Vector BotLocation = OwningAIPlayer->GetLocation();
	const Vector CollisionTopLocation = OwningAIPlayer->GetTopOfHitbox();
	const Vector CollisionBottomLocation = OwningAIPlayer->GetBottomOfHitbox();
	const float PlayerRadius = OwningAIPlayer->GetPlayerRadius();

	edict_t* CurrentLadder = UTIL_GetNearestLadderAtPoint(BotLocation);

	if (FNullEnt(CurrentLadder))
	{
		return MoveToWithoutNav(CurrentPathNode->ToLocation) == EAINavMoveResult::NAV_MOVE_SUCCESS;
	}

	const Vector LadderCentre = UTIL_GetCentreOfEntity(CurrentLadder);
	Vector LadderBottom = LadderCentre;
	LadderBottom.z = CurrentLadder->v.absmin.z;

	const bool bIsOnLadder = OwningAIPlayer->IsOnLadder();

	if (!bIsOnLadder)
	{
		if (OwningAIPlayer->IsOnGround())
		{
			// If we're already at the bottom then never try to mount the ladder again, even if we've landed slightly off the nav mesh (e.g. right up against the ladder)
			const bool bIsAtBottom = (CurrentPathNode->FromLocation.z - CurrentPathNode->ToLocation.z > max_ai_jump_height)
				&& (fabsf(CollisionBottomLocation.z - CurrentPathNode->ToFloorLocation.z) <= 18.0f);

			if (bIsAtBottom || AINAV_IsPointDirectlyReachable(&NavProfile, CollisionBottomLocation, CurrentPathNode->ToLocation))
			{
				NextFrameMovementInput.DesiredMoveDirection = vGetNormalized2D(CurrentPathNode->ToLocation - BotLocation);

				if (bHasNextPathNode && NextPathNode->MovementArea == EAINavArea::NAV_AREA_CROUCH)
				{
					NextFrameMovementInput.bShouldCrouch = true;
				}

				return true;
			}

			return NewMountLadderMove(Path);
		}

		if (BotLocation.z >= CurrentPathNode->RequiredClimbZ)
		{
			NextFrameMovementInput.DesiredMoveDirection = vGetNormalized2D(CurrentPathNode->ToLocation - BotLocation);

			if (bHasNextPathNode && NextPathNode->MovementArea == EAINavArea::NAV_AREA_CROUCH)
			{
				NextFrameMovementInput.bShouldCrouch = true;
			}

			return true;
		}

		NextFrameMovementInput.DesiredMoveDirection = vGetNormalized2D(LadderBottom - BotLocation);
		NextFrameMovementInput.RequiredLookLocation = LadderBottom;

		return true;
	}

	// We're on the ladder and actively climbing

	Vector LadderNormalCheck = CollisionBottomLocation + Vector(0.0f, 0.0f, 18.0f);
	LadderNormalCheck = LadderNormalCheck + vGetNormalized2D(LadderNormalCheck - LadderBottom);

	Vector CurrentLadderNormal = UTIL_GetNearestLadderNormal(LadderNormalCheck);

	CurrentLadderNormal = vGetNormalized2D(CurrentLadderNormal);

	if (vIsZero(CurrentLadderNormal))
	{
		CurrentLadderNormal = vGetNormalized2D(CurrentPathNode->FromLocation - CurrentPathNode->ToLocation);
	}

	const Vector LadderRightNormal = vGetNormalized(vCrossProduct(CurrentLadderNormal, UP_VECTOR));

	Vector ClimbRightNormal = LadderRightNormal;
	Vector ClimbDir = CurrentLadderNormal;

	Vector DisembarkDir = vGetNormalized2D(CurrentPathNode->ToLocation - BotLocation);
	float DisembarkDot = vDotProduct2D(CurrentLadderNormal, DisembarkDir);

	float DesiredClimbHeight = CurrentPathNode->RequiredClimbZ;

	if (DisembarkDot > 0.75f)
	{
		float JumpDist = vDist2DSq(BotLocation, CurrentPathNode->ToLocation);

		float ExtraClimbHeight = (JumpDist > sqrf(2.0f)) ? 100.0f : 50.0f;

		DesiredClimbHeight = fmaxf((CurrentPathNode->RequiredClimbZ + ExtraClimbHeight), LadderBottom.z + GetPlayerOriginOffsetFromFloor(Edict, true).z);
	}

	if (bHasNextPathNode)
	{
		if (BotLocation.z <= DesiredClimbHeight || (CollisionBottomLocation.z - NextPathNode->ToLocation.z < 100.0f) || fabsf(CollisionBottomLocation.z - LadderBottom.z) <= 2.0f)
		{
			// We're close enough to the end that we can jump off the ladder
			if (UTIL_QuickTrace(Edict, CollisionTopLocation, NextPathNode->ToLocation))
			{
				NextFrameMovementInput.DesiredMoveDirection = vGetNormalized2D(CurrentPathNode->ToLocation - BotLocation);
				OwningAIPlayer->Jump(true);
				return true;
			}
		}
	}

	// Still climbing

	Vector TraceStartPosition = CollisionBottomLocation;

	Vector StartLeftTrace = TraceStartPosition - (ClimbRightNormal * PlayerRadius);
	Vector StartRightTrace = TraceStartPosition + (ClimbRightNormal * PlayerRadius);

	Vector EndLeftTrace = StartLeftTrace - Vector(0.0f, 0.0f, 2.0f);
	Vector EndRightTrace = StartRightTrace - Vector(0.0f, 0.0f, 2.0f);

	bool bBlockedLeft = !UTIL_QuickTrace(Edict, StartLeftTrace, EndLeftTrace);
	bool bBlockedRight = !UTIL_QuickTrace(Edict, StartRightTrace, EndRightTrace);

	// Look up at the top of the ladder

	// If we are blocked going up the ladder, face the ladder and slide left/right to avoid blockage
	if (bBlockedLeft && !bBlockedRight)
	{
		Vector LookLocation = BotLocation - (CurrentLadderNormal * 50.0f);
		LookLocation.z = DesiredClimbHeight + 100.0f;
		NextFrameMovementInput.RequiredLookLocation = LookLocation;
		NextFrameMovementInput.DesiredMoveDirection = ClimbRightNormal;
		return true;
	}

	if (bBlockedRight && !bBlockedLeft)
	{
		Vector LookLocation = BotLocation - (CurrentLadderNormal * 50.0f);
		LookLocation.z = DesiredClimbHeight + 100.0f;
		NextFrameMovementInput.RequiredLookLocation = LookLocation;
		NextFrameMovementInput.DesiredMoveDirection = -ClimbRightNormal;
		return true;
	}

	NextFrameMovementInput.DesiredMoveDirection = ClimbDir;
	NextFrameMovementInput.RequiredLookLocation = CurrentPathNode->ToLocation;

	return true;
}

bool AvHAIMoveComponent::NewSkulkClimbDownLadderMove(AvHAIPath* Path)
{
	if (!Path || !Path->IsValidPath()) { return false; }

	const AvHAIPathNode* CurrentPathNode = Path->GetCurrentPathNode();

	if (!CurrentPathNode || !CurrentPathNode->IsValidMove()) { return false; }

	// It's a straight drop to the bottom, so no need to mess around with the ladder at all. Skulks don't take fall damage so we don't care about the fall at all.
	if (AINAV_CanFallDownLadder(CurrentPathNode))
	{
		const bool bFallSuccess = NewFallMove(Path);

		// Ensure wall-sticking is disabled so we just drop
		NextFrameMovementInput.bShouldCrouch = true;

		return bFallSuccess;
	}

	// Below logic is for ladders that require a lateral move to get on/off, we can't just drop direct to the bottom.

	edict_t* Edict = OwningAIPlayer->Edict;

	const edict_t* Ladder = UTIL_GetNearestLadderAtPoint(CurrentPathNode->FromLocation);

	if (FNullEnt(Ladder))
	{
		return MoveToWithoutNav(CurrentPathNode->ToLocation) == EAINavMoveResult::NAV_MOVE_SUCCESS;
	}

	const Vector BotLocation = OwningAIPlayer->GetLocation();
	const Vector EyePosition = OwningAIPlayer->GetEyePosition();
	const Vector CollisionBottomLocation = OwningAIPlayer->GetBottomOfHitbox();
	const Vector EndLocation = CurrentPathNode->ToLocation;

	const Vector DescentPoint = AINAV_GetLadderDescentPoint(Ladder, CurrentPathNode);
	const bool bUseXAxis = (Ladder->v.size.x < Ladder->v.size.y);

	Vector LadderDir = UTIL_GetCentreOfEntity(Ladder) - DescentPoint;
	LadderDir = (bUseXAxis) ? Vector(LadderDir.x, 0.0f, 0.0f) : Vector(0.0f, LadderDir.y, 0.0f);
	LadderDir = vGetNormalized2D(LadderDir);

	const Vector EndDir = vGetNormalized2D(EndLocation - BotLocation);

	const bool bIsOnGround = OwningAIPlayer->IsOnGround();

	if (bIsOnGround)
	{
		const float FloorHeightDiff = CollisionBottomLocation.z - CurrentPathNode->ToFloorLocation.z;

		// We've made it to the bottom, so just head to the end point
		if (fabsf(FloorHeightDiff) <= 24.0f || AINAV_IsPointDirectlyReachable(&NavProfile, CollisionBottomLocation, EndLocation))
		{
			NextFrameMovementInput.DesiredMoveDirection = EndDir;
			return true;
		}
	}

	// We always crouch as skulk in NextMove, so we reverse it here so we can wall-stick
	NextFrameMovementInput.bShouldCrouch = false;
	NextFrameMovementInput.bSnapView = true;

	const float HeightAboveEnd = BotLocation.z - EndLocation.z;

	// We're level with the end point and nothing is in the way, so slide off the ladder
	if (HeightAboveEnd >= 0.0f && HeightAboveEnd <= max_ai_jump_height)
	{
		const Vector DisembarkPoint = Vector(EndLocation.x, EndLocation.y, BotLocation.z);

		if (HeightAboveEnd <= 5.0f || UTIL_QuickHullTrace(Edict, BotLocation, DisembarkPoint, head_hull))
		{
			NextFrameMovementInput.DesiredMoveDirection = EndDir;
			NextFrameMovementInput.RequiredLookLocation = EyePosition + (EndDir * 50.0f);

			// Once there is floor beneath us, let go of the wall and drop down to it
			const Vector FloorCheck = Vector(BotLocation.x, BotLocation.y, EndLocation.z - 10.0f);

			NextFrameMovementInput.bShouldCrouch = !UTIL_QuickHullTrace(Edict, BotLocation, FloorCheck, head_hull);

			return true;
		}
	}

	// We're not below the top of the ladder yet, so move in front of it until we go over the edge and drop down far enough to grab the wall.
	// If we turn towards the ladder any sooner, then we can end up straight back on the ledge we've just stepped off
	if (HeightAboveEnd > 0.0f && (bIsOnGround || BotLocation.z > CurrentPathNode->FromLocation.z - 24.0f))
	{
		const float DescentPointDist = vDist2D(BotLocation, DescentPoint);
		const Vector MountDir = (DescentPointDist > 1.0f) ? vGetNormalized2D(DescentPoint - BotLocation) : LadderDir;

		// Once we're close, face the ladder and stay facing it, otherwise we'll spin around if we overshoot
		const Vector LookDir = (DescentPointDist > 32.0f) ? MountDir : LadderDir;

		NextFrameMovementInput.bShouldCrouch = true;
		NextFrameMovementInput.bShouldWalk = true;
		NextFrameMovementInput.RequiredLookLocation = EyePosition + (LookDir * 50.0f);

		if (DescentPointDist > 32.0f || (bIsOnGround && DescentPointDist <= 1.0f))
		{
			NextFrameMovementInput.DesiredMoveDirection = MountDir;
		}
		else
		{
			// Slow down as we get there so we stop in the right place, as there might not be much room to fit through
			Vector NewVelocity = MountDir * clampf(DescentPointDist * 10.0f, 30.0f, 100.0f);
			NewVelocity.z = OwningAIPlayer->GetVelocity().z;

			NextFrameMovementInput.VelocityOverride = NewVelocity;
		}

		return true;
	}

	// Still climbing. Push into the ladder while looking up or down, and keep in line with the middle of it so we don't catch on any ledges to the side
	Vector SideOffset = DescentPoint - BotLocation;
	SideOffset = (bUseXAxis) ? Vector(0.0f, SideOffset.y, 0.0f) : Vector(SideOffset.x, 0.0f, 0.0f);

	Vector ClimbDir = LadderDir;

	if (SideOffset.Length2D() > 8.0f)
	{
		ClimbDir = vGetNormalized2D(LadderDir + vGetNormalized2D(SideOffset));
	}

	NextFrameMovementInput.DesiredMoveDirection = ClimbDir;
	NextFrameMovementInput.RequiredLookLocation = EyePosition + (ClimbDir * 50.0f);

	// Look up/down depending on whether we need to move up or down the ladder
	const float LookZOffset = (HeightAboveEnd > 0.0f) ? -100.0f : 100.0f;
	NextFrameMovementInput.RequiredLookLocation.z += LookZOffset;

	return true;
}

bool AvHAIMoveComponent::NewMountLadderMove(AvHAIPath* Path)
{
	if (!Path || !Path->IsValidPath()) { return false; }

	const AvHAIPathNode* CurrentPathNode = Path->GetCurrentPathNode();

	edict_t* MountLadder = UTIL_GetNearestLadderAtPoint(CurrentPathNode->FromLocation);

	if (FNullEnt(MountLadder))
	{
		return MoveToWithoutNav(CurrentPathNode->ToLocation) == EAINavMoveResult::NAV_MOVE_SUCCESS;
	}

	const Vector BotCurrentLocation = OwningAIPlayer->GetLocation();
	const Vector LadderCentre = UTIL_GetCentreOfEntity(MountLadder);
	Vector MountPoint = AINAV_GetLadderMountPoint(MountLadder, CurrentPathNode->FromLocation);

	bool bMountingFromTop = BotCurrentLocation.z > MountLadder->v.absmax.z;

	if (!vEquals(MountPoint, LadderCentre) && !bMountingFromTop)
	{
		Vector AnglePlayerToLadder = vGetNormalized2D(LadderCentre - BotCurrentLocation);
		Vector AngleMountPointToLadder = vGetNormalized2D(LadderCentre - MountPoint);

		if (vDotProduct2D(AnglePlayerToLadder, AngleMountPointToLadder) > 0.9f)
		{
			MountPoint = LadderCentre;
		}
	}

	if (bMountingFromTop && !OwningAIPlayer->IsCrouching())
	{
		NextFrameMovementInput.bShouldWalk = true;
	}

	const Vector MountMoveDirectionXY = vGetNormalized2D(MountPoint - BotCurrentLocation);

	NextFrameMovementInput.RequiredLookLocation = (bMountingFromTop)
		? CurrentPathNode->ToLocation + (vGetNormalized2D(CurrentPathNode->ToLocation - BotCurrentLocation) * 100.0f)
		: Vector(LadderCentre.x, LadderCentre.y, MountLadder->v.absmax.z);

	NextFrameMovementInput.DesiredMoveDirection = MountMoveDirectionXY;

	const Vector CurrentMoveDir = vGetNormalized2D(OwningAIPlayer->GetVelocity());

	// If we are moving off-course, just nudge us back in the correct direction
	// Helps with very tight movement so we hit the ladder correctly at awkward angles
	if (vDotProduct2D(CurrentMoveDir, MountMoveDirectionXY) < 0.7f)
	{
		const Vector OldVelocity = OwningAIPlayer->GetVelocity();

		const float VelocitySize = OldVelocity.Length2D();
		const float VelocityZ = OldVelocity.z;

		Vector NewVelocity = MountMoveDirectionXY * VelocitySize;
		NewVelocity.z = OldVelocity.z;

		NextFrameMovementInput.VelocityOverride = NewVelocity;
	}

	return true;
}

bool AvHAIMoveComponent::NewPlatformMove(AvHAIPath* Path)
{
	if (!Path || !Path->IsValidPath()) { return false; }

	if (OwningAIPlayer->IsOnLadder())
	{
		OwningAIPlayer->Jump(false);
	}

	const AvHAIPathNode* CurrentPathNode = Path->GetCurrentPathNode();

	if (!CurrentPathNode || !CurrentPathNode->IsValidMove()) { return false; }

	const NavAgentProfile* ActiveNavProfile = &NavProfile;
	edict_t* Edict = OwningAIPlayer->Edict;

	DynamicMapObjectHandle PlatformHandle = DynamicMapObjectHandle();

	if (!FNullEnt(Edict->v.groundentity))
	{
		PlatformHandle = AIMAP_GetDynamicObjectByEdict(Edict->v.groundentity);
	}

	if (!PlatformHandle.IsValid())
	{
		PlatformHandle = AIMAP_GetDynamicObjectByEdict(CurrentPathNode->MovementObject);
	}

	const DynamicMapObject* Platform = PlatformHandle.GetObjectRef();

	if (!Platform)
	{
		PlatformHandle = AIMAP_GetClosestPlatformToPoints(ActiveNavProfile, CurrentPathNode->FromLocation, CurrentPathNode->ToLocation);

		Platform = PlatformHandle.GetObjectRef();

		if (!Platform)
		{
			return NewGroundMove(Path);
		}

		AvHAIPathNode* CurrentPathNodeMutable = Path->GetCurrentPathNode_Mutable();

		CurrentPathNodeMutable->MovementObject = Platform->Edict;
	}

	const Vector BotLocation = OwningAIPlayer->GetLocation();
	const Vector PlatformPosition = UTIL_GetCentreOfEntity(Platform->Edict);

	DynamicMapObjectStop DesiredStartStop;
	DynamicMapObjectStop DesiredEndStop;

	const bool bFoundStops = AIMAP_GetDesiredPlatformStops(PlatformHandle, CurrentPathNode->FromLocation, CurrentPathNode->ToLocation, DesiredStartStop, DesiredEndStop);

	if (!bFoundStops)
	{
		return false;
	}

	// We are on the lift
	if (Edict->v.groundentity == Platform->Edict)
	{
		return NewRidePlatformMove(Path, Platform->Edict, DesiredEndStop.StopLocation);
	}

	const Vector CollisionBottomLocation = OwningAIPlayer->GetBottomOfHitbox();

	// We have disembarked and just need to head to the end point
	if (AINAV_IsPointDirectlyReachable(ActiveNavProfile, CollisionBottomLocation, CurrentPathNode->ToLocation) || vDist3DSq(CollisionBottomLocation, CurrentPathNode->ToLocation) < sqrf(100.0f))
	{
		return MoveToWithoutNav(CurrentPathNode->ToLocation) == EAINavMoveResult::NAV_MOVE_SUCCESS;
	}

	// Platform will not need to be triggered again, either because it is at our current stop and about to depart, or it will
	// pass by our desired stop and we have to get on as it passes by. In either case, we can just move to the platform and board it.
	if (!AIMAP_PlatformNeedsActivating(ActiveNavProfile, PlatformHandle, CurrentPathNode->FromLocation, CurrentPathNode->ToLocation))
	{
		if (AIMAP_CanBoardPlatform(ActiveNavProfile, Platform, CurrentPathNode->FromNavMeshLocation, DesiredStartStop.StopLocation))
		{
			return NewBoardPlatformMove(Path, Platform->Edict);
		}
		else
		{
			return WaitForPlatformMove(Path, Platform);
		}
	}

	// Platform will need to be triggered again at some point before we can embark.

	const DynamicMapObjectStop* CurrentStop = Platform->GetCurrentStop();

	// Platform is stopped at our desired embark stop. Check if there is a trigger we can activate while on the platform
	if (CurrentStop && vEquals(CurrentStop->StopLocation, DesiredStartStop.StopLocation))
	{
		const DynamicMapObjectHandle PlatTriggerHandle = AIMAP_GetTriggerReachableFromPlatform(PlatformHandle, CurrentPathNode->FromLocation.z + 32.0f, DesiredStartStop.StopLocation);

		const DynamicMapObject* PlatTrigger = PlatTriggerHandle.GetObjectRef();

		if (PlatTrigger)
		{
			return NewBoardPlatformMove(Path, Platform->Edict);
		}
	}

	// Platform is NOT stopped at our desired embark stop. It could be stopped elsewhere, or moving to our desired stop or a different one.
	// Either way, we will need to trigger it again before we can get on board.

	const DynamicMapObjectHandle BestTriggerHandle = AIMAP_GetBestTriggerForObject(ActiveNavProfile, PlatformHandle, BotLocation);

	const DynamicMapObject* BestTrigger = BestTriggerHandle.GetObjectRef();

	if (BestTrigger)
	{
		const DynamicMapObjectStop* NextStop = Platform->GetNextStop();

		// We may have ended up in the way of the platform after activating it, so get clear before doing anything else
		if (IsInPlatformPath(Platform, CollisionBottomLocation, OwningAIPlayer->GetPlayerRadius() + kPlatformClearance))
		{
			return WaitForPlatformMove(Path, Platform);
		}

		// We need to do a check to ensure that standing by the trigger won't cause us to block the platform.
		if (NextStop && Platform->State == EAIDynamicMapObjectState::OBJECTSTATE_MOVING)
		{
			const Vector TriggerLocation = AIMAP_GetButtonFloorLocation(ActiveNavProfile, UTIL_GetFloorUnderEntity(Edict), BestTrigger->Edict);

			if (!vIsZero(TriggerLocation))
			{
				const Vector PlatformMinPosition = NextStop->StopLocation - (Platform->Edict->v.size * 0.5f);
				const Vector PlatformMaxPosition = NextStop->StopLocation + (Platform->Edict->v.size * 0.5f);

				const bool bInTheWay = vPointOverlaps2D(TriggerLocation, PlatformMinPosition, PlatformMaxPosition)
					|| IsInPlatformPath(Platform, TriggerLocation, OwningAIPlayer->GetPlayerRadius() + kPlatformClearance);

				if (bInTheWay)
				{
					return WaitForPlatformMove(Path, Platform);
				}
			}
		}

		AvHAIMoveTask NewDestinationTask;

		const bool bSuccess = AINAV_AddTriggerMovementTask(ActiveNavProfile, UTIL_GetFloorUnderEntity(Edict), CurrentPathNode->ToLocation, BestTrigger->Edict, Platform->Edict, NewDestinationTask);

		if (bSuccess)
		{
			AddMovementTask(NewDestinationTask);
		}

		return bSuccess;
	}

	if (Platform->State == EAIDynamicMapObjectState::OBJECTSTATE_IDLE)
	{
		for (auto it = Platform->Triggers.begin(); it != Platform->Triggers.end(); it++)
		{
			DynamicMapObjectHandle ThisTriggerHandle = *it;

			const DynamicMapObject* ThisTrigger = ThisTriggerHandle.GetObjectRef();

			if (ThisTrigger && ThisTrigger->IsValid() && ThisTrigger->bIsActive && ThisTrigger->State == EAIDynamicMapObjectState::OBJECTSTATE_IDLE)
			{
				AIMAP_ForceActivateTrigger(OwningAIPlayer, ThisTrigger);
				return true;
			}
		}
	}
	else
	{
		return WaitForPlatformMove(Path, Platform);
	}

	return false;
}

bool AvHAIMoveComponent::IsInPlatformPath(const DynamicMapObject* Platform, const Vector& FootLocation, float Clearance) const
{
	if (!Platform || !Platform->IsValid() || Platform->State != EAIDynamicMapObjectState::OBJECTSTATE_MOVING) { return false; }

	const DynamicMapObjectStop* NextStop = Platform->GetNextStop();

	if (!NextStop) { return false; }

	// Checking if the platform's centre will pass through a box which is the size of the platform and ourselves combined is the same as checking if we will touch
	const Vector HalfPlatformSize = Platform->Edict->v.size * 0.5f;

	// Start slightly above the floor, otherwise we will think a platform which stops flush with the floor will hit us
	const Vector BoxMin = FootLocation + Vector(-Clearance, -Clearance, 2.0f) - HalfPlatformSize;
	const Vector BoxMax = FootLocation + Vector(Clearance, Clearance, GetPlayerHeight(OwningAIPlayer->Edict, false)) + HalfPlatformSize;

	return vAISegmentIntersectsAABB(UTIL_GetCentreOfEntity(Platform->Edict), NextStop->StopLocation, BoxMin, BoxMax);
}

Vector AvHAIMoveComponent::GetPlatformWaitLocation(const DynamicMapObject* Platform, const Vector& EmbarkLocation) const
{
	static const float SearchAngles[8] = { 0.0f, 45.0f, -45.0f, 90.0f, -90.0f, 135.0f, -135.0f, 180.0f };

	const float PlayerRadius = OwningAIPlayer->GetPlayerRadius();

	// We're considered to be at a location if any part of us is touching it, so we could be stood up to our own radius closer to the platform than this
	const float RequiredClearance = (PlayerRadius * 2.0f) + kPlatformClearance;

	if (!IsInPlatformPath(Platform, EmbarkLocation, RequiredClearance)) { return EmbarkLocation; }

	const Vector StopLocation = Platform->GetNextStop()->StopLocation;
	const Vector HalfPlatformSize = Platform->Edict->v.size * 0.5f;

	// Ideally back straight away from the nearest edge of the platform
	Vector BackUpDirection = vGetNormalized2D(EmbarkLocation - vClosestPointOnBB2D(EmbarkLocation, StopLocation - HalfPlatformSize, StopLocation + HalfPlatformSize));

	if (vIsZero(BackUpDirection))
	{
		BackUpDirection = vGetNormalized2D(EmbarkLocation - StopLocation);
	}

	const float MaxBackUpDistance = RequiredClearance * 3.0f;

	for (float BackUpDistance = 16.0f; BackUpDistance <= MaxBackUpDistance; BackUpDistance += 16.0f)
	{
		for (int i = 0; i < 8; i++)
		{
			const float Angle = SearchAngles[i] * (M_PI / 180.0f);
			const Vector CheckDirection = Vector((BackUpDirection.x * cosf(Angle)) - (BackUpDirection.y * sinf(Angle)), (BackUpDirection.x * sinf(Angle)) + (BackUpDirection.y * cosf(Angle)), 0.0f);
			const Vector CheckLocation = EmbarkLocation + (CheckDirection * BackUpDistance);

			if (IsInPlatformPath(Platform, CheckLocation, RequiredClearance)) { continue; }

			// Make sure we can actually walk there
			const Vector NavLocation = AIMESH_TraceNavLine(&NavProfile, EmbarkLocation, CheckLocation);

			if (!vIsZero(NavLocation) && vDist2DSq(NavLocation, CheckLocation) < sqrf(4.0f)) { return NavLocation; }
		}
	}

	// Nowhere to back up to, so this will have to do
	return EmbarkLocation;
}

bool AvHAIMoveComponent::WaitForPlatformMove(AvHAIPath* Path, const DynamicMapObject* Platform)
{
	if (!Path || !Path->IsValidPath() || !Platform || !Platform->IsValid()) { return false; }

	const AvHAIPathNode* CurrentPathNode = Path->GetCurrentPathNode();

	if (!CurrentPathNode || !CurrentPathNode->IsValidMove()) { return false; }

	const bool bInTheWay = IsInPlatformPath(Platform, OwningAIPlayer->GetBottomOfHitbox(), OwningAIPlayer->GetPlayerRadius() + kPlatformClearance);

	// This could be a little way back from the embark point, if standing there would put us in the way of the platform
	const Vector WaitLocation = GetPlatformWaitLocation(Platform, CurrentPathNode->FromLocation);

	if (OwningAIPlayer->IsAtLocation(WaitLocation) || (!bInTheWay && OwningAIPlayer->IsAtLocation(CurrentPathNode->FromLocation)))
	{
		OwningAIPlayer->GuardArea(OwningAIPlayer->GetLocation(), 0.0f);
		return true;
	}

	AvHAIMoveTask NewDestinationTask;

	const bool bSuccess = AINAV_AddMoveMovementTask(&NavProfile, UTIL_GetFloorUnderEntity(OwningAIPlayer->Edict), WaitLocation, nullptr, NewDestinationTask, CurrentPathNode);

	if (bSuccess)
	{
		AddMovementTask(NewDestinationTask);
		return true;
	}

	// We could be hanging over the edge and not on the nav mesh, so don't just stand there and get squished
	if (bInTheWay)
	{
		return MoveToWithoutNav(WaitLocation) == EAINavMoveResult::NAV_MOVE_SUCCESS;
	}

	return false;
}

bool AvHAIMoveComponent::NewBoardPlatformMove(AvHAIPath* Path, const edict_t* Platform)
{
	if (!Path || !Path->IsValidPath() || !UTIL_IsEdictActive(Platform)) { return false; }

	const AvHAIPathNode* CurrentPathNode = Path->GetCurrentPathNode();

	if (!CurrentPathNode || !CurrentPathNode->IsValidMove()) { return false; }

	const Vector BotLocation = OwningAIPlayer->GetLocation();
	edict_t* Edict = OwningAIPlayer->Edict;

	Vector ClosestPointOnLift = UTIL_GetClosestPointOnEntityToLocation(CurrentPathNode->FromLocation, Platform);

	Vector ClosestPointOnLine = vClosestPointOnLine2D(CurrentPathNode->FromLocation, ClosestPointOnLift, BotLocation);

	if (vEquals2D(ClosestPointOnLine, CurrentPathNode->FromLocation) && vDist2DSq(BotLocation, CurrentPathNode->FromLocation) > sqrf(32.0f))
	{
		const bool bIsWaitingToBoard = OwningAIPlayer->IsAtLocation(CurrentPathNode->FromLocation);

		if (bIsWaitingToBoard)
		{
			OwningAIPlayer->GuardArea(OwningAIPlayer->GetLocation(), 0.0f);
			return true;
		}

		AvHAIMoveTask NewDestinationTask;

		const Vector FromLocation = UTIL_GetFloorUnderEntity(Edict);

		const bool bSuccess = AINAV_AddMoveMovementTask(&NavProfile, FromLocation, CurrentPathNode->FromLocation, nullptr, NewDestinationTask, CurrentPathNode);

		if (bSuccess)
		{
			AddMovementTask(NewDestinationTask);
		}

		return bSuccess;
	}
	else
	{
		return MoveToWithoutNav(GetPlatformStandLocation(Platform)) == EAINavMoveResult::NAV_MOVE_SUCCESS;
	}
}

bool AvHAIMoveComponent::NewRidePlatformMove(AvHAIPath* Path, const edict_t* Platform, const Vector& DesiredStop)
{
	if (!Path || !Path->IsValidPath()) { return false; }
	if (!UTIL_IsEdictActive(Platform)) { return false; }

	Vector LiftPosition = UTIL_GetCentreOfEntity(Platform);

	bool bLiftHasReachedDestination = false;

	DynamicMapObjectHandle PlatformRefHandle = AIMAP_GetDynamicObjectByEdict(Platform);

	const DynamicMapObject* PlatformRef = PlatformRefHandle.GetObjectRef();

	if (!PlatformRef) { return false; }

	const NavAgentProfile* ActiveNavProfile = &NavProfile;

	const DynamicMapObjectStop* CurrentLiftStop = PlatformRef->GetCurrentStop();
	const DynamicMapObjectStop* PreviousLiftStop = PlatformRef->GetPreviousStop();

	const AvHAIPathNode* CurrentPathNode = Path->GetCurrentPathNode();

	const Vector BotLocation = OwningAIPlayer->GetLocation();
	const float PlayerRadius = OwningAIPlayer->GetPlayerRadius();
	edict_t* Edict = OwningAIPlayer->Edict;

	// Lift isn't stopped anywhere
	if (!CurrentLiftStop)
	{
		// Handle cases where the lift doesn't actually stop at the desired disembark position but passes by. Bot needs to time their disembark.
		if (CurrentPathNode && CurrentPathNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_PLATFORM))
		{
			const Vector CollisionBottom = OwningAIPlayer->GetBottomOfHitbox();
			const Vector ClosestLiftPoint = UTIL_GetClosestPointOnEntityToLocation(CurrentPathNode->ToLocation, Platform);

			Vector ClosestPointOnNavMesh = AIMESH_TraceNavLine(ActiveNavProfile, CurrentPathNode->ToLocation, ClosestLiftPoint, nullptr);

			if (!vIsZero(ClosestPointOnNavMesh))
			{
				if (vDist3DSq(ClosestLiftPoint, ClosestPointOnNavMesh) < sqrf(32.0f) && fabsf(CollisionBottom.z - ClosestPointOnNavMesh.z) < 50.0f)
				{
					return MoveToWithoutNav(CurrentPathNode->ToLocation) == EAINavMoveResult::NAV_MOVE_SUCCESS;
				}
			}
		}

		float DistToCentre = vDist2DSq(BotLocation, LiftPosition);
		// Check we're not already in the middle, we might be on a really small moving platform
		if (DistToCentre > sqrf(8.0f))
		{
			Vector NearestEdgePoint = vClampPointToAABBEdge2D(BotLocation, Platform->v.absmin, Platform->v.absmax);
			float DistToEdge = vDist2DSq(NearestEdgePoint, BotLocation);
			// We're a little too close to the edge of the lift, we might fall off. Move to the centre a bit
			if (DistToEdge < sqrf(PlayerRadius))
			{
				return MoveToWithoutNav(GetPlatformStandLocation(Platform)) == EAINavMoveResult::NAV_MOVE_SUCCESS;
			}
		}

		OwningAIPlayer->GuardArea(OwningAIPlayer->GetLocation(), 0.0f);

		return true;
	}

	const bool bCurrentStopIsDisembarkStop = vEquals(CurrentLiftStop->StopLocation, DesiredStop, 5.0f);
	const bool bPreviousStopIsDisembarkStop = PreviousLiftStop && vEquals(PreviousLiftStop->StopLocation, DesiredStop, 5.0f);

	// Check if we should get off the platform now
	if (bCurrentStopIsDisembarkStop || bPreviousStopIsDisembarkStop)
	{
		const DynamicMapObjectStop* DisembarkStop = bCurrentStopIsDisembarkStop ? CurrentLiftStop : PreviousLiftStop;

		bool bLiftHasReachedDestination = (vDist3DSq(LiftPosition, DisembarkStop->StopLocation) < sqrf(32.0f));

		if (bLiftHasReachedDestination)
		{
			return MoveToWithoutNav(CurrentPathNode->ToLocation) == EAINavMoveResult::NAV_MOVE_SUCCESS;
		}
	}

	// We are riding a moving platform, stay away from the edges so we don't get clipped by something and fall off
	if (PlatformRef->State == EAIDynamicMapObjectState::OBJECTSTATE_MOVING || PlatformRef->State == EAIDynamicMapObjectState::OBJECTSTATE_PREPARING)
	{
		const float DistToCentre = vDist2DSq(BotLocation, LiftPosition);
		// Check we're not already in the middle, we might be on a really small moving platform
		if (DistToCentre > sqrf(8.0f))
		{
			const Vector NearestEdgePoint = vClampPointToAABBEdge2D(BotLocation, Platform->v.absmin, Platform->v.absmax);
			const float DistToEdge = vDist2DSq(NearestEdgePoint, BotLocation);
			// We're a little too close to the edge of the lift or are past it, we might fall off. Move to the centre a bit
			if (DistToCentre > vDist2DSq(NearestEdgePoint, LiftPosition) || DistToEdge < sqrf(PlayerRadius * 2.0f))
			{
				return MoveToWithoutNav(GetPlatformStandLocation(Platform)) == EAINavMoveResult::NAV_MOVE_SUCCESS;
			}
		}

		return true;
	}

	// Lift is stopped, we need to reactivate it

	DynamicMapObjectHandle TriggerHandle = AIMAP_GetTriggerReachableFromPlatform(PlatformRefHandle, BotLocation.z, LiftPosition);

	const DynamicMapObject* Trigger = TriggerHandle.GetObjectRef();

	if (Trigger)
	{
		// Self-activated platform, move to the centre
		if (Trigger == PlatformRef)
		{
			NextFrameMovementInput.DesiredMoveDirection = vGetNormalized2D(LiftPosition - BotLocation);
			return true;
		}

		if (IsPlayerInUseRange(Edict, Trigger->Edict))
		{
			NextFrameMovementInput.RequiredLookLocation = UTIL_GetCentreOfEntity(Trigger->Edict);
			OwningAIPlayer->UseObject(Trigger->Edict, false);
			return true;
		}

		MoveToWithoutNav(UTIL_GetCentreOfEntity(Trigger->Edict));

		return true;
	}

	const Vector DisembarkPoint = AIMAP_GetNearestPlatformDisembarkPoint(ActiveNavProfile, BotLocation, PlatformRefHandle);

	if (!vIsZero(DisembarkPoint))
	{
		DynamicMapObjectHandle DisembarkTrigger = AIMAP_GetBestTriggerForObject(ActiveNavProfile, PlatformRefHandle, DisembarkPoint);

		if (DisembarkTrigger.IsValid())
		{
			MoveToWithoutNav(DisembarkPoint);
			return true;
		}
	}

	// We couldn't find a trigger within reach and have nowhere to get off. Use our telepathic powers to re-activate it so we're not trapped forever
	for (auto it = PlatformRef->Triggers.begin(); it != PlatformRef->Triggers.end(); it++)
	{
		DynamicMapObjectHandle ThisTriggerHandle = *it;

		const DynamicMapObject* ThisTrigger = ThisTriggerHandle.GetObjectRef();

		if (!ThisTrigger || !ThisTrigger->IsValid()) { continue; }

		if (ThisTrigger->bIsActive && ThisTrigger->State == EAIDynamicMapObjectState::OBJECTSTATE_IDLE)
		{
			AIMAP_ForceActivateTrigger(OwningAIPlayer, ThisTrigger);
			return true;
		}
	}

	return false;
}

bool AvHAIMoveComponent::NewBlinkClimbMove(AvHAIPath* Path)
{
	NextFrameMovementInput.RequiredMovementWeapon = EAIWeaponId::WEAPON_FADE_BLINK;

	if (OwningAIPlayer->GetCurrentWeapon() != EAIWeaponId::WEAPON_FADE_BLINK) { return true; }

	const AvHAIPathNode* CurrentPathNode = Path->GetCurrentPathNode();
	edict_t* Edict = OwningAIPlayer->Edict;
	const Vector CurrentFloorPosition = UTIL_GetFloorUnderEntity(Edict);
	const Vector BottomOfHitbox = OwningAIPlayer->GetBottomOfHitbox();
	const Vector TopOfHitbox = OwningAIPlayer->GetTopOfHitbox();
	const Vector CurrentPosition = OwningAIPlayer->GetLocation();
	const Vector EyePosition = OwningAIPlayer->GetEyePosition();

	NextFrameMovementInput.bShouldCrouch = true;

	Vector vForward = vGetNormalized2D(CurrentPathNode->ToLocation - CurrentPathNode->FromLocation);
	const Vector AdjustedTargetLocation = CurrentPathNode->ToLocation + (vGetNormalized2D(CurrentPathNode->ToLocation - CurrentPathNode->FromLocation) * 1000.0f);

	Vector LookLocation = g_vecZero;

	const float ZDiff = fabs(CurrentPosition.z - CurrentPathNode->RequiredClimbZ);
	const Vector DirectAheadView = EyePosition + (vGetNormalized2D(AdjustedTargetLocation - EyePosition) * 100.0f);

	if (ZDiff < 16.0f)
	{
		Vector TraceCheckEnd = CurrentPathNode->ToLocation;
		TraceCheckEnd.z = CurrentPosition.z;

		if (UTIL_QuickHullTrace(Edict, CurrentPosition, TraceCheckEnd))
		{
			if (AvHAIPathNode* CurrentPathNodeMutable = Path->GetCurrentPathNode_Mutable())
			{
				CurrentPathNodeMutable->RequiredClimbZ = CurrentPosition.z;
			}

			Edict->v.velocity.z = 0.0f;
			LookLocation = DirectAheadView;
			NextFrameMovementInput.DesiredMoveDirection = vForward;
			NextFrameMovementInput.RequiredLookLocation = LookLocation;
			NextFrameMovementInput.Button |= IN_ATTACK2;
			return true;
		}
	}

	if (CurrentPosition.z > CurrentPathNode->RequiredClimbZ)
	{
		const Vector NearestPointOnLine = vClosestPointOnLine2D(CurrentPosition, CurrentPathNode->FromLocation, CurrentPathNode->ToLocation);

		NextFrameMovementInput.DesiredMoveDirection = vGetNormalized2D(NearestPointOnLine - CurrentPosition);
		NextFrameMovementInput.RequiredLookLocation = CurrentPathNode->ToLocation;
		return true;
	}

	const Vector CurrVelocity = vGetNormalized2D(Edict->v.velocity);
	const Vector FaceDir = vGetForwardVector2D(Edict->v.angles);
	const float Dot = vDotProduct2D(vForward, CurrVelocity);
	const float FaceDot = vDotProduct2D(FaceDir, vForward);

	// Yes this is cheating, but the fades were struggling with zipping off-target when trying to blink
	// Better this than fades getting constantly chewed up by marines because they can't escape properly
	if (FaceDot < 0.95f)
	{
		float MoveSpeed = vSize2D(Edict->v.velocity);

		if (MoveSpeed < 20.0f)
		{
			MoveSpeed = 100.0f;
		}

		Vector NewVelocity = vForward * MoveSpeed;
		NewVelocity.z = Edict->v.velocity.z;

		Edict->v.velocity = NewVelocity;
	}

	if (ZDiff < 0.0f)
	{
		NextFrameMovementInput.DesiredMoveDirection = vForward;
		NextFrameMovementInput.RequiredLookLocation = CurrentPathNode->ToLocation;
		return true;
	}

	const float TotalClimbHeight = CurrentPathNode->RequiredClimbZ - CurrentPathNode->FromLocation.z;

	const float ClimbHeightProgress = (TotalClimbHeight > 0.0f)
		? fmaxf((CurrentPosition.z - CurrentPathNode->FromLocation.z) / fminf((CurrentPathNode->RequiredClimbZ - CurrentPathNode->FromLocation.z), 1.0f), 0.0f)
		: 1.0f;

	if (ClimbHeightProgress > 0.5f)
	{
		NextFrameMovementInput.DesiredMoveDirection = vForward;
	}
	else
	{
		Edict->v.velocity.x = 0.0f;
		Edict->v.velocity.y = 0.0f;
	}

	// We don't want to blast off like a rocket, so only apply enough blink until our upwards velocity is enough to carry us to the desired height
	const float DesiredZVelocity = sqrtf(2.0f * GOLDSRC_GRAVITY * (ZDiff + 10.0f));

	if (Edict->v.velocity.z < DesiredZVelocity)
	{
		// We're going to cheat and give the bot the necessary energy to make the move. Better the fade cheats a bit than gets stuck somewhere
		if (GetPlayerEnergy(Edict) < 0.1f)
		{
			OwningAIPlayer->Player->Energize(0.1f);
		}

		NextFrameMovementInput.RequiredLookLocation = (ClimbHeightProgress > 0.5f)
			? TopOfHitbox + (vGetNormalized(vForward + Vector(0.0f, 0.0f, 10.0f)) * 100.0f)
			: TopOfHitbox + (vGetNormalized(vForward + (UP_VECTOR * 1000.0f)) * 100.0f);

		NextFrameMovementInput.bSnapView = true;

		NextFrameMovementInput.Button |= IN_ATTACK2;
	}

	return true;
}

bool AvHAIMoveComponent::NewWallClimbMove(AvHAIPath* Path)
{
	if (!Path || !Path->IsValidPath()) { return false; }

	edict_t* Edict = OwningAIPlayer->Edict;

	if (IsPlayerFade(Edict))
	{
		return NewBlinkClimbMove(Path);
	}

	const AvHAIPathNode* CurrentPathNode = Path->GetCurrentPathNode();
	const Vector CurrentFloorPosition = UTIL_GetFloorUnderEntity(Edict);
	const Vector BottomOfHitbox = OwningAIPlayer->GetBottomOfHitbox();
	const Vector TopOfHitbox = OwningAIPlayer->GetTopOfHitbox();
	const Vector CurrentPosition = OwningAIPlayer->GetLocation();
	const Vector EyePosition = OwningAIPlayer->GetEyePosition();

	if (IsPlayerSkulk(Edict))
	{
		// We always crouch as skulk in NextMove, so we reverse it here so we can wall-stick
		NextFrameMovementInput.bShouldCrouch = false;
	}

	Vector vForward = vGetNormalized2D(CurrentPathNode->ToLocation - CurrentPathNode->FromLocation);
	const Vector AdjustedTargetLocation = CurrentPathNode->ToLocation + (vGetNormalized2D(CurrentPathNode->ToLocation - CurrentPathNode->FromLocation) * 1000.0f);

	Vector LookLocation = g_vecZero;

	const float ZDiff = fabs(CurrentPosition.z - CurrentPathNode->RequiredClimbZ);
	const Vector DirectAheadView = EyePosition + (vGetNormalized2D(AdjustedTargetLocation - EyePosition) * 100.0f);

	if (ZDiff < 16.0f)
	{
		Vector TraceCheckEnd = CurrentPathNode->ToLocation;
		TraceCheckEnd.z = CurrentPosition.z;

		if (UTIL_QuickHullTrace(Edict, CurrentPosition, TraceCheckEnd))
		{
			if (AvHAIPathNode* CurrentPathNodeMutable = Path->GetCurrentPathNode_Mutable())
			{
				CurrentPathNodeMutable->RequiredClimbZ = CurrentPosition.z;
			}

			Edict->v.velocity.z = 0.0f;
			LookLocation = DirectAheadView;
			NextFrameMovementInput.DesiredMoveDirection = vForward;
			return true;
		}
	}

	Vector ClimbAngle = vGetNormalized(Vector(CurrentPathNode->ToLocation.x, CurrentPathNode->ToLocation.y, CurrentPathNode->RequiredClimbZ) - CurrentPosition);

	TraceResult SurfaceCheck;

	UTIL_TraceHull(CurrentPosition, CurrentPosition + Vector(0.0f, 0.0f, 5.0f), ignore_monsters, GetPlayerHullIndex(Edict, OwningAIPlayer->IsCrouching()), Edict->v.pContainingEntity, &SurfaceCheck);

	const Vector CeilNormal = SurfaceCheck.vecPlaneNormal;

	bool bIsUnderClimbing = false;
	const bool IsOnGround = OwningAIPlayer->IsOnGround();

	bool bClimbingUnderway = !IsOnGround && OwningAIPlayer->IsWallSticking();

	if (CurrentPosition.z < (CurrentPathNode->RequiredClimbZ - 10.0f) && !IsOnGround && bClimbingUnderway)
	{
		if (SurfaceCheck.flFraction < 1.0f)
		{
			const float ForwardDot = vDotProduct(UP_VECTOR, SurfaceCheck.vecPlaneNormal);

			bIsUnderClimbing = ForwardDot < -0.5f;
		}
	}

	if (bIsUnderClimbing)
	{
		if (AvHAIPathNode* CurrentPathNodeMutable = Path->GetCurrentPathNode_Mutable())
		{
			CurrentPathNodeMutable->LastUnderClimbTime = gpGlobals->time;
		}

		const Vector NewClimbDir = vProjectOnPlane(UP_VECTOR, CeilNormal);

		vForward = (!vIsZero(NewClimbDir)) ? vGetNormalized2D(NewClimbDir) : -vForward;

		NextFrameMovementInput.RequiredLookLocation = (bIsUnderClimbing)
			? CurrentPosition + (vGetNormalized(vForward + Vector(0.0f, 0.0f, 0.5f)) * 100.0f)
			: CurrentPosition + (vGetNormalized(vForward + Vector(0.0f, 0.0f, 10.0f)) * 100.0f);
	}

	if (bIsUnderClimbing || gpGlobals->time - CurrentPathNode->LastUnderClimbTime < 1.0f)
	{
		NextFrameMovementInput.bShouldWalk = true;
		NextFrameMovementInput.bSnapView = true;
	}

	const Vector vRight = vGetNormalized(vCrossProduct(vForward, UP_VECTOR));

	const float PlayerRadius = OwningAIPlayer->GetPlayerRadius();

	NextFrameMovementInput.DesiredMoveDirection = vForward;

	const Vector CheckLine = CurrentPathNode->FromLocation + (vForward * 1000.0f);

	const float DistFromLine = vDistanceFromLine2D(CurrentPathNode->FromLocation, CheckLine, CurrentPosition);

	// Draw an imaginary 2D line between from and to movement, and make sure we're aligned. If we've drifted off to one side, readjust.
	if (DistFromLine > PlayerRadius)
	{
		float modifier = (float)vPointOnLine(CurrentPathNode->FromLocation, CheckLine, CurrentPosition);

		NextFrameMovementInput.DesiredMoveDirection = vGetNormalized2D(NextFrameMovementInput.DesiredMoveDirection + (vRight * modifier));
	}

	if (bIsUnderClimbing) { return true; }

	if (ZDiff < 1.0f)
	{
		LookLocation = DirectAheadView;
	}
	else
	{
		// Don't look up/down quite so much as we reach the desired height so we slow down a bit, reduces the chance of over-shooting and climbing right over a vent
		if (CurrentPosition.z > CurrentPathNode->RequiredClimbZ)
		{
			if (ZDiff > 8.0f)
			{
				ClimbAngle = ClimbAngle - (2.0f * (vDotProduct(ClimbAngle, UP_VECTOR) * ClimbAngle));
				LookLocation = EyePosition + (ClimbAngle * 100.0f);
			}
			else
			{
				LookLocation = DirectAheadView - Vector(0.0f, 0.0f, 20.0f);
			}
		}
		else
		{
			if (bClimbingUnderway)
			{
				LookLocation = EyePosition + (vForward * 100.0f);
				LookLocation.z += 1000.0f;
			}
			else
			{
				LookLocation = EyePosition + vForward;
				LookLocation.z = CurrentPathNode->RequiredClimbZ;
			}
		}

		NextFrameMovementInput.RequiredLookLocation = LookLocation;
	}

	if (OwningAIPlayer->IsWallSticking())
	{
		Vector RightDir = vCrossProduct(vForward, UP_VECTOR);

		Vector LeftCheckStart = CurrentPosition - (RightDir * (PlayerRadius + 2.0f));
		Vector LeftCheckEnd = LeftCheckStart + Vector(0.0f, 0.0f, 50.0f);

		Vector RightCheckStart = CurrentPosition + (RightDir * (PlayerRadius + 2.0f));
		Vector RightCheckEnd = RightCheckStart + Vector(0.0f, 0.0f, 50.0f);

		if (!UTIL_QuickTrace(Edict, LeftCheckStart, LeftCheckEnd))
		{
			if (UTIL_QuickTrace(Edict, RightCheckStart, RightCheckEnd))
			{
				NextFrameMovementInput.DesiredMoveDirection = vGetNormalized2D(vForward + RightDir);
			}
		}
		else if (!UTIL_QuickTrace(Edict, RightCheckStart, RightCheckEnd))
		{
			NextFrameMovementInput.DesiredMoveDirection = vGetNormalized2D(vForward - RightDir);
		}
	}

	return true;
}

void AvHAIMoveComponent::GenerateMovementInputs(const Vector& CurrentViewAngles, float MaxSpeed)
{
	NextFrameMovementInput.GenerateMovementOutputs(CurrentViewAngles, MaxSpeed);
}

void AvHAIMoveComponent::ClearMovementInputs()
{
	NextFrameMovementInput.Clear();
}

bool AvHAIMoveComponent::CanAbortCurrentMove()
{
	AvHAIMoveTask* CurrentMoveTask = GetCurrentMoveTask();

	if (!CurrentMoveTask || !CurrentMoveTask->HasPath()) { return true; }

	const AvHAIPathNode* CurrentPathNode = CurrentMoveTask->TaskPath.GetCurrentPathNode();

	if (!CurrentPathNode || !CurrentPathNode->IsValidMove()) { return true; }

	switch (CurrentPathNode->MovementFlag)
	{
	case EAINavMovementFlag::NAV_FLAG_TELEPORT:
	case EAINavMovementFlag::NAV_FLAG_PHASEGATE_TEAM1:
	case EAINavMovementFlag::NAV_FLAG_PHASEGATE_TEAM2:
	case EAINavMovementFlag::NAV_FLAG_BLOCKAGE_TEAM1:
	case EAINavMovementFlag::NAV_FLAG_BLOCKAGE_TEAM2:
	case EAINavMovementFlag::NAV_FLAG_WALK:
	case EAINavMovementFlag::NAV_FLAG_WELD:
	case EAINavMovementFlag::NAV_FLAG_FLY:
	case EAINavMovementFlag::NAV_FLAG_SWIM:
		return true;
	case EAINavMovementFlag::NAV_FLAG_WALLCLIMB:
	case EAINavMovementFlag::NAV_FLAG_LADDER:
		return OwningAIPlayer->IsOnGround();
	default:
		return false;
	}
}

EAINavMoveResult AvHAIMoveComponent::MoveTo(const Vector& DesiredLocation)
{
	const float PlayerHalfRadius = OwningAIPlayer->GetPlayerRadius() * 0.5f;
	const float PlayerHalfHeight = OwningAIPlayer->GetPlayerHeight() * 0.5f;

	const edict_t* Edict = OwningAIPlayer->Edict;

	const Vector BotTouchingOffset = Vector(PlayerHalfRadius, PlayerHalfHeight, PlayerHalfRadius);
	const Vector BotLocation = OwningAIPlayer->GetLocation();

	// Give ourselves a little extra "reach" when determining if we're at the destination, in case we're on a slope or something
	if (vPointOverlaps3D(DesiredLocation, Edict->v.absmin - BotTouchingOffset, Edict->v.absmax + BotTouchingOffset))
	{
		return EAINavMoveResult::NAV_MOVE_CORE_PATH_COMPLETE;
	}

	if (IsPlayerSkulk(Edict))
	{
		NextFrameMovementInput.bShouldCrouch = true;
	}

	// If the destination is close enough to our core movement task, then we are continuing with our existing movement tasks
	if (MovementTasks.size() > 0)
	{
		AvHAIMoveTask& CoreTask = MovementTasks.at(0);

		if (vEquals(CoreTask.CoreTaskDestination, DesiredLocation, 18.0f))
		{
			return ProgressMovementTasks();
		}

		AvHAIMoveTask* CurrentTask = this->GetCurrentMoveTask();

		if (!CanAbortCurrentMove())
		{
			CurrentTask->TaskPath.bIsPendingTermination = true;
			return ProgressMovementTasks();
		}
	}

	// This is a brand new destination

	const NavAgentProfile* ActiveNavProfile = &NavProfile;

	ClearPath();

	AvHAIMoveTask NewDestinationTask;

	const Vector FloorLocation = UTIL_GetFloorUnderEntity(Edict);

	const bool bAddedCoreMovementTask = AINAV_AddMoveMovementTask(ActiveNavProfile, FloorLocation, DesiredLocation, nullptr, NewDestinationTask);

	if (bAddedCoreMovementTask)
	{
		NewDestinationTask.CoreTaskDestination = DesiredLocation;
		MovementTasks.push_back(NewDestinationTask);
		return EAINavMoveResult::NAV_MOVE_SUCCESS;
	}

	AvHAIPath TestPath;
	const bool bFoundPath = AINAV_FindPathClosestToPoint(ActiveNavProfile, DesiredLocation, FloorLocation, &TestPath, 200.0f);

	if (bFoundPath)
	{
		Vector PathEndPoint = TestPath.GetFinalDestination();

		if (vDist2DSq(PathEndPoint, FloorLocation) < sqrf(5.0f))
		{
			const AvHAIPathNode* PenultimatePathNode = TestPath.GetNodeAtIndex(TestPath.GetPathSize() - 1);

			if (PenultimatePathNode)
			{
				PathEndPoint = PenultimatePathNode->FromLocation;
			}
		}

		MoveToWithoutNav(PathEndPoint);
	}

	return (bFoundPath) ? EAINavMoveResult::NAV_MOVE_OFFPATH : EAINavMoveResult::NAV_MOVE_NOPATH;
}

// Returns the location of a blind move step in the world right now, as steps on top of a lift or train travel with it
static Vector GetBlindMoveWorldLocation(const AvHAIBlindMoveInfo& Info, const Vector& Location, bool bIsOnBase)
{
	return (bIsOnBase && !FNullEnt(Info.BaseEdict)) ? Location + (Info.BaseEdict->v.origin - Info.BaseOrigin) : Location;
}

int AvHAIMoveComponent::GetRemainingBlindMoveTraces() const
{
	if (BlindMoveBudgetTime != gpGlobals->time)
	{
		BlindMoveBudgetTime = gpGlobals->time;
		BlindMoveTracesThisFrame = 0;
	}

	const int BotTracesThisFrame = (BlindMove.LastTraceTime == gpGlobals->time) ? BlindMove.TracesThisFrame : 0;

	return imini(kMaxBlindMoveTracesPerFrame - BlindMoveTracesThisFrame, kMaxBlindMoveTracesPerBot - BotTracesThisFrame);
}

bool AvHAIMoveComponent::BlindMoveTrace(const Vector& FromFeet, const Vector& ToFeet, bool bCrouching, bool bCheckStructures, TraceResult& HitResult)
{
	edict_t* Edict = OwningAIPlayer->Edict;

	if (BlindMove.LastTraceTime != gpGlobals->time)
	{
		BlindMove.LastTraceTime = gpGlobals->time;
		BlindMove.TracesThisFrame = 0;
	}

	BlindMove.TracesThisFrame++;
	BlindMove.TotalTraces++;
	BlindMoveTracesThisFrame++;

	if (bCheckStructures)
	{
		// Structures use their own collision sizes, which are checked against the lower half of the player like in QuickMovementTrace
		const Vector StructureOffset = Vector(0.0f, 0.0f, 19.0f);

		for (int i = 0; i < NumBlindMoveNodeStructures; i++)
		{
			if (AITAC_DoesStructureBlockTrace(BlindMoveNodeStructures[i], FromFeet + StructureOffset, ToFeet + StructureOffset, head_hull, Edict)) { return false; }
		}
	}

	const Vector HullOffset = GetPlayerOriginOffsetFromFloor(Edict, bCrouching);
	const enum_hull Hull = static_cast<enum_hull>(GetPlayerHullIndex(Edict, bCrouching));

	UTIL_TraceHull(FromFeet + HullOffset, ToFeet + HullOffset, ignore_monsters, Hull, Edict->v.pContainingEntity, &HitResult);

	if (HitResult.flFraction >= 1.0f && !HitResult.fStartSolid && !HitResult.fAllSolid) { return true; }

	if (bCheckStructures && !FNullEnt(HitResult.pHit))
	{
		vec3_t CustomMins;
		vec3_t CustomMaxs;

		// The engine uses the wrong size for structures, so have another go using the slower trace which can see past them
		if (UTIL_GetStructureCollisionSizeForUser3((AvHUser3)HitResult.pHit->v.iuser3, CustomMins, CustomMaxs))
		{
			bool bHitStructure = false;
			return !AINAV_TraceMovementSegment(FromFeet + HullOffset, ToFeet + HullOffset, Hull, Edict->v.pContainingEntity, HitResult, bHitStructure);
		}
	}

	return false;
}

bool AvHAIMoveComponent::BlindMoveFindFloor(const Vector& Feet, float MaxDrop, bool bCrouching, AvHAIBlindMoveStep& OutStep)
{
	TraceResult HitResult;

	if (BlindMoveTrace(Feet, Feet - Vector(0.0f, 0.0f, MaxDrop), bCrouching, false, HitResult)) { return false; }

	if (HitResult.fStartSolid || HitResult.fAllSolid || HitResult.vecPlaneNormal.z < 0.7f) { return false; }

	OutStep.Location = HitResult.vecEndPos - GetPlayerOriginOffsetFromFloor(OwningAIPlayer->Edict, bCrouching);
	OutStep.bIsOnBase = !FNullEnt(BlindMove.BaseEdict) && HitResult.pHit == BlindMove.BaseEdict;

	return true;
}

bool AvHAIMoveComponent::BlindMoveOverObstacle(const Vector& FromFeet, const Vector& MoveDelta, float RaiseHeight, float MaxDrop, bool bCrouching, AvHAIBlindMoveStep& OutStep)
{
	TraceResult HitResult;

	Vector RaisedFeet = FromFeet + Vector(0.0f, 0.0f, RaiseHeight);

	// Go up as far as we can, forward over the obstacle, and then down to see where we'd land. That way we don't have to scan for the top of the obstacle.
	if (!BlindMoveTrace(FromFeet, RaisedFeet, bCrouching, false, HitResult))
	{
		if (HitResult.fStartSolid || HitResult.fAllSolid) { return false; }

		RaisedFeet = HitResult.vecEndPos - GetPlayerOriginOffsetFromFloor(OwningAIPlayer->Edict, bCrouching);
	}

	if (!BlindMoveTrace(RaisedFeet, RaisedFeet + MoveDelta, bCrouching, true, HitResult)) { return false; }

	return BlindMoveFindFloor(RaisedFeet + MoveDelta, (RaisedFeet.z - FromFeet.z) + MaxDrop, bCrouching, OutStep);
}

bool AvHAIMoveComponent::EvaluateBlindMoveStep(const Vector& FromFeet, const Vector& MoveDir, float MoveDistance, bool bGroundMovesOnly, AvHAIBlindMoveStep& OutStep, float& OutCost)
{
	const Vector MoveDelta = MoveDir * MoveDistance;
	edict_t* Edict = OwningAIPlayer->Edict;

	// These lifeforms don't take any falling damage
	const float MaxDrop = (IsPlayerSkulk(Edict) || IsPlayerLerk(Edict) || IsPlayerFade(Edict)) ? kMaxBlindMoveSafeDrop : kMaxBlindMoveDrop;

	TraceResult HitResult;

	OutStep.MoveType = EAIBlindMoveType::BLIND_MOVE_WALK;

	if (BlindMoveTrace(FromFeet, FromFeet + MoveDelta, false, true, HitResult))
	{
		// If there is nowhere to land then jumping or climbing isn't going to help
		if (!BlindMoveFindFloor(FromFeet + MoveDelta, MaxDrop, false, OutStep)) { return false; }

		const float DropHeight = FromFeet.z - OutStep.Location.z;

		if (DropHeight > kMaxBlindMoveStepHeight * 2.0f)
		{
			OutStep.MoveType = EAIBlindMoveType::BLIND_MOVE_FALL;
		}

		OutCost = MoveDistance + (fmaxf(DropHeight, 0.0f) * 0.5f);
		return true;
	}

	const bool bIsSlope = !HitResult.fStartSolid && HitResult.vecPlaneNormal.z >= 0.7f;
	const float StepHeight = (bIsSlope) ? fmaxf(kMaxBlindMoveStepHeight, MoveDistance * 1.05f) : kMaxBlindMoveStepHeight;

	if (BlindMoveOverObstacle(FromFeet, MoveDelta, StepHeight, MaxDrop, false, OutStep))
	{
		OutCost = MoveDistance;
		return true;
	}

	const bool bCanCrouch = OwningAIPlayer->CanCrouch();

	if (bCanCrouch)
	{
		OutStep.MoveType = EAIBlindMoveType::BLIND_MOVE_CROUCH;
		OutCost = MoveDistance * 1.5f;

		if (BlindMoveOverObstacle(FromFeet, MoveDelta, 1.0f, kMaxBlindMoveStepHeight * 2.0f, true, OutStep)) { return true; }
		if (BlindMoveOverObstacle(FromFeet, MoveDelta, kMaxBlindMoveStepHeight, kMaxBlindMoveStepHeight * 2.0f, true, OutStep)) { return true; }
	}

	if (bGroundMovesOnly) { return false; }

	OutStep.MoveType = EAIBlindMoveType::BLIND_MOVE_JUMP;
	OutCost = MoveDistance + 60.0f;

	if (BlindMoveOverObstacle(FromFeet, MoveDelta, max_player_normaljump_height, kMaxBlindMoveStepHeight, false, OutStep)) { return true; }

	if (bCanCrouch)
	{
		OutCost = MoveDistance + 80.0f;

		if (BlindMoveOverObstacle(FromFeet, MoveDelta, max_player_crouchjump_height, kMaxBlindMoveStepHeight, true, OutStep)) { return true; }
	}

	// Lerks and jetpackers have a proper flight path-finder, so we only climb the hard way as a skulk or fade
	if (IsPlayerSkulk(Edict) || IsPlayerFade(Edict))
	{
		OutStep.MoveType = EAIBlindMoveType::BLIND_MOVE_CLIMB;

		if (BlindMoveOverObstacle(FromFeet, MoveDelta, kMaxBlindMoveClimb, kMaxBlindMoveStepHeight, false, OutStep))
		{
			OutCost = MoveDistance + 40.0f + fmaxf(OutStep.Location.z - FromFeet.z, 0.0f);
			return true;
		}
	}

	return false;
}

void AvHAIMoveComponent::GatherBlindMoveStructures(const Vector& Location)
{
	NumBlindMoveNodeStructures = AITAC_GetMovementStructuresNearLocation(Location, kBlindMoveStructureRadius, BlindMoveNodeStructures, kMaxBlindMoveStructures);
}

bool AvHAIMoveComponent::IsAtBlindMoveDestination(const Vector& Feet, const Vector& Destination, float MaxDistance) const
{
	const float ZDiff = Destination.z - Feet.z;

	// Destination could be at floor level or at the height of a player's origin, depending on who asked
	return vDist2DSq(Feet, Destination) <= sqrf(MaxDistance) && ZDiff > -36.0f && ZDiff < GetPlayerHeight(OwningAIPlayer->Edict, false) + kMaxBlindMoveStepHeight;
}

bool AvHAIMoveComponent::FindBlindMoveStart(Vector& Feet)
{
	const bool bIsCrouching = OwningAIPlayer->IsCrouching();

	for (float RaiseHeight = 0.0f; RaiseHeight <= kMaxBlindMoveStartRaise; RaiseHeight += 1.0f)
	{
		const Vector CheckLocation = Feet + Vector(0.0f, 0.0f, RaiseHeight);
		TraceResult HitResult;

		BlindMoveTrace(CheckLocation, CheckLocation + Vector(0.0f, 0.0f, 0.1f), bIsCrouching, false, HitResult);

		if (!HitResult.fStartSolid && !HitResult.fAllSolid)
		{
			Feet = CheckLocation;
			return true;
		}
	}

	return false;
}

void AvHAIMoveComponent::CheckDirectBlindMove(const Vector& FootLocation, const Vector& Destination)
{
	const Vector MoveDir = vGetNormalized2D(Destination - FootLocation);
	const float TotalDistance = vDist2D(FootLocation, Destination);
	const float CheckDistance = fminf(TotalDistance, kBlindMoveDirectDistance);

	BlindMove.LastDirectCheckTime = gpGlobals->time;
	BlindMove.bDirectMoveClear = false;
	BlindMove.bDirectMoveStarts = false;
	BlindMove.bDirectMoveCrouch = false;

	GatherBlindMoveStructures(FootLocation);

	Vector CurrentFeet = FootLocation;
	float DistanceChecked = 0.0f;

	while (DistanceChecked < CheckDistance - 1.0f)
	{
		AvHAIBlindMoveStep NextStep;
		float StepCost = 0.0f;
		const float StepDistance = fminf(kBlindMoveStepSize, CheckDistance - DistanceChecked);

		if (!EvaluateBlindMoveStep(CurrentFeet, MoveDir, StepDistance, true, NextStep, StepCost)) { return; }

		// Don't hop off a ledge unless the destination is down there
		if (NextStep.MoveType == EAIBlindMoveType::BLIND_MOVE_FALL && NextStep.Location.z < Destination.z - 72.0f) { return; }

		if (NextStep.MoveType == EAIBlindMoveType::BLIND_MOVE_CROUCH && DistanceChecked <= kBlindMoveStepSize)
		{
			BlindMove.bDirectMoveCrouch = true;
		}

		BlindMove.bDirectMoveStarts = true;
		CurrentFeet = NextStep.Location;
		DistanceChecked += StepDistance;
	}

	// If this gets us all the way there, then make sure we're not going to be stood above or beneath it
	BlindMove.bDirectMoveClear = (TotalDistance > kBlindMoveDirectDistance) || IsAtBlindMoveDestination(CurrentFeet, Destination, kBlindMoveStepSize);
}

void AvHAIMoveComponent::StartBlindMoveSearch(const Vector& FootLocation)
{
	BlindMove.State = EAIBlindMoveState::BLIND_STATE_SEARCHING;
	BlindMove.NumSteps = 0;
	BlindMove.CurrentStep = 0;
	BlindMove.NumExpanded = 0;
	BlindMove.BestNode = 0;
	BlindMove.ExpandingNode = -1;
	BlindMove.ExpandingDirection = 0;
	BlindMove.TotalTraces = 0;
	BlindMove.SearchFrames = 0;
	BlindMove.BaseEdict = OwningAIPlayer->Edict->v.groundentity;
	BlindMove.BaseOrigin = (!FNullEnt(BlindMove.BaseEdict)) ? BlindMove.BaseEdict->v.origin : ZERO_VECTOR;

	AvHAIBlindMoveNode& StartNode = BlindMove.Nodes[0];
	StartNode = AvHAIBlindMoveNode();
	StartNode.Step.Location = FootLocation;
	StartNode.Step.bIsOnBase = !FNullEnt(BlindMove.BaseEdict);
	StartNode.Heuristic = GetBlindMoveHeuristic(FootLocation, BlindMove.Destination);

	BlindMove.NumNodes = 1;
}

float AvHAIMoveComponent::GetBlindMoveHeuristic(const Vector& FootLocation, const Vector& Destination) const
{
	return vDist2D(FootLocation, Destination) + (fmaxf(fabsf(Destination.z - FootLocation.z) - 36.0f, 0.0f) * 0.5f);
}

void AvHAIMoveComponent::ProgressBlindMoveSearch()
{
	static const Vector SearchDirections[8] = {
		Vector(1.0f, 0.0f, 0.0f), Vector(0.7071f, 0.7071f, 0.0f), Vector(0.0f, 1.0f, 0.0f), Vector(-0.7071f, 0.7071f, 0.0f),
		Vector(-1.0f, 0.0f, 0.0f), Vector(-0.7071f, -0.7071f, 0.0f), Vector(0.0f, -1.0f, 0.0f), Vector(0.7071f, -0.7071f, 0.0f)
	};

	static const int DirectionX[8] = { 1, 1, 0, -1, -1, -1, 0, 1 };
	static const int DirectionY[8] = { 0, 1, 1, 1, 0, -1, -1, -1 };

	bool bIsFinished = false;
	bool bReachedDestination = false;

	BlindMove.SearchFrames++;

	while (!bIsFinished && GetRemainingBlindMoveTraces() > 0)
	{
		int CurrentIndex = -1;

		// Part-way through a node from last frame, so pick up where we left off
		if (BlindMove.ExpandingNode >= 0)
		{
			CurrentIndex = BlindMove.ExpandingNode;
		}
		else
		{
			float LowestCost = 0.0f;

			for (int i = 0; i < BlindMove.NumNodes; i++)
			{
				const AvHAIBlindMoveNode& ThisNode = BlindMove.Nodes[i];

				if (ThisNode.bIsClosed) { continue; }

				// Favour getting closer over finding the perfect route, so we don't waste time looking at everything behind us
				const float ThisCost = ThisNode.Cost + (ThisNode.Heuristic * kBlindMoveHeuristicScale);

				if (CurrentIndex < 0 || ThisCost < LowestCost)
				{
					CurrentIndex = i;
					LowestCost = ThisCost;
				}
			}

			if (CurrentIndex < 0 || BlindMove.NumExpanded >= kMaxBlindMoveExpansions)
			{
				bIsFinished = true;
				break;
			}

			BlindMove.NumExpanded++;
			BlindMove.ExpandingNode = CurrentIndex;
			BlindMove.ExpandingDirection = 0;
			BlindMove.Nodes[CurrentIndex].bIsClosed = true;

			if (BlindMove.Nodes[CurrentIndex].Heuristic < BlindMove.Nodes[BlindMove.BestNode].Heuristic - 1.0f)
			{
				BlindMove.BestNode = CurrentIndex;
			}
		}

		const AvHAIBlindMoveNode CurrentNode = BlindMove.Nodes[CurrentIndex];
		const Vector CurrentFeet = GetBlindMoveWorldLocation(BlindMove, CurrentNode.Step.Location, CurrentNode.Step.bIsOnBase);

		if (IsAtBlindMoveDestination(CurrentFeet, BlindMove.Destination, kBlindMoveStepSize))
		{
			BlindMove.BestNode = CurrentIndex;
			bReachedDestination = true;
			bIsFinished = true;
			break;
		}

		GatherBlindMoveStructures(CurrentFeet);

		while (BlindMove.ExpandingDirection < 8 && GetRemainingBlindMoveTraces() > 0)
		{
			const int DirIndex = BlindMove.ExpandingDirection++;
			const int NewGridX = CurrentNode.GridX + DirectionX[DirIndex];
			const int NewGridY = CurrentNode.GridY + DirectionY[DirIndex];
			bool bAlreadyVisited = false;

			// Most neighbours will be ones we've already been through, so rule those out before spending any traces on them
			for (int i = 0; i < BlindMove.NumNodes; i++)
			{
				const AvHAIBlindMoveNode& ThisNode = BlindMove.Nodes[i];

				if (ThisNode.GridX == NewGridX && ThisNode.GridY == NewGridY && ThisNode.bIsClosed && fabsf(ThisNode.Step.Location.z - CurrentNode.Step.Location.z) < kMaxBlindMoveStepHeight)
				{
					bAlreadyVisited = true;
					break;
				}
			}

			if (bAlreadyVisited) { continue; }

			const Vector& MoveDir = SearchDirections[DirIndex];
			const float MoveDistance = (DirIndex % 2 == 0) ? kBlindMoveStepSize : kBlindMoveStepSize * 1.4142f;

			AvHAIBlindMoveStep NewStep;
			float NewCost = 0.0f;

			if (!EvaluateBlindMoveStep(CurrentFeet, MoveDir, MoveDistance, false, NewStep, NewCost)) { continue; }

			if (IsBlindMoveStepBlocked(NewStep)) { continue; }

			// Discourage hugging the corners of things, as larger players like Onos will get caught on them
			const Vector ClearanceStart = NewStep.Location + Vector(0.0f, 0.0f, kMaxBlindMoveStepHeight);
			const Vector ClearanceOffset = Vector(-MoveDir.y, MoveDir.x, 0.0f) * kBlindMoveClearance;
			const bool bIsCrouchStep = NewStep.MoveType == EAIBlindMoveType::BLIND_MOVE_CROUCH;
			TraceResult HitResult;

			if (!BlindMoveTrace(ClearanceStart, ClearanceStart + ClearanceOffset, bIsCrouchStep, true, HitResult)) { NewCost += kBlindMoveStepSize; }
			if (!BlindMoveTrace(ClearanceStart, ClearanceStart - ClearanceOffset, bIsCrouchStep, true, HitResult)) { NewCost += kBlindMoveStepSize; }

			// If we are on a moving platform, store the location relative to where it was when we began, so the whole route moves along with it
			const Vector WorldLocation = NewStep.Location;

			if (NewStep.bIsOnBase)
			{
				NewStep.Location = NewStep.Location - (BlindMove.BaseEdict->v.origin - BlindMove.BaseOrigin);
			}

			const float NewTotalCost = CurrentNode.Cost + NewCost;
			int NodeIndex = -1;

			for (int i = 0; i < BlindMove.NumNodes; i++)
			{
				const AvHAIBlindMoveNode& ThisNode = BlindMove.Nodes[i];

				if (ThisNode.GridX == NewGridX && ThisNode.GridY == NewGridY && fabsf(ThisNode.Step.Location.z - NewStep.Location.z) < kMaxBlindMoveStepHeight)
				{
					NodeIndex = i;
					break;
				}
			}

			if (NodeIndex >= 0)
			{
				if (BlindMove.Nodes[NodeIndex].bIsClosed || BlindMove.Nodes[NodeIndex].Cost <= NewTotalCost) { continue; }
			}
			else
			{
				if (BlindMove.NumNodes >= kMaxBlindMoveNodes) { continue; }

				NodeIndex = BlindMove.NumNodes++;
			}

			AvHAIBlindMoveNode& NewNode = BlindMove.Nodes[NodeIndex];
			NewNode.Step = NewStep;
			NewNode.GridX = NewGridX;
			NewNode.GridY = NewGridY;
			NewNode.Parent = CurrentIndex;
			NewNode.Cost = NewTotalCost;
			NewNode.Heuristic = GetBlindMoveHeuristic(WorldLocation, BlindMove.Destination);
			NewNode.bIsClosed = false;
		}

		if (BlindMove.ExpandingDirection >= 8)
		{
			BlindMove.ExpandingNode = -1;
		}
	}

	if (bIsFinished)
	{
		FinishBlindMoveSearch(bReachedDestination);
	}
}

void AvHAIMoveComponent::FinishBlindMoveSearch(bool bReachedDestination)
{
	BlindMove.ExpandingNode = -1;
	BlindMove.NumSteps = 0;
	BlindMove.CurrentStep = 0;

	// If we can't get there then get as close as we can, but don't bother shuffling about if we're not going to be any better off
	const bool bIsWorthMoving = bReachedDestination || BlindMove.Nodes[BlindMove.BestNode].Heuristic < BlindMove.Nodes[0].Heuristic - kBlindMoveStepSize;

	if (bIsWorthMoving)
	{
		int NumRouteSteps = 0;

		for (int i = BlindMove.BestNode; i > 0; i = BlindMove.Nodes[i].Parent) { NumRouteSteps++; }

		// Excessively long routes are cut short. We will search again when we reach the end
		int StepIndex = NumRouteSteps - 1;

		for (int i = BlindMove.BestNode; i > 0; i = BlindMove.Nodes[i].Parent)
		{
			if (StepIndex < kMaxBlindMoveSteps)
			{
				BlindMove.Steps[StepIndex] = BlindMove.Nodes[i].Step;
			}

			StepIndex--;
		}

		BlindMove.NumSteps = imini(NumRouteSteps, kMaxBlindMoveSteps);
	}

	if (BlindMove.NumSteps > 0)
	{
		BlindMove.State = EAIBlindMoveState::BLIND_STATE_FOLLOWING;
		StartNextBlindMoveStep(0);
	}
	else
	{
		BlindMove.State = EAIBlindMoveState::BLIND_STATE_NOROUTE;
		BlindMove.RetryTime = gpGlobals->time + kBlindMoveRetryDelay;
	}
}

bool AvHAIMoveComponent::IsBlindMoveStepBlocked(const AvHAIBlindMoveStep& Step) const
{
	const int NumStored = imini(BlindMove.NumBlockedSteps, kMaxBlockedBlindMoveSteps);

	for (int i = 0; i < NumStored; i++)
	{
		const AvHAIBlindMoveStep& BlockedStep = BlindMove.BlockedSteps[i];

		if (BlockedStep.MoveType == Step.MoveType && vEquals(BlockedStep.Location, Step.Location, kBlindMoveStepSize * 0.5f)) { return true; }
	}

	return false;
}

void AvHAIMoveComponent::StartNextBlindMoveStep(int StepIndex)
{
	BlindMove.CurrentStep = StepIndex;
	BlindMove.StepStartTime = gpGlobals->time;
	BlindMove.ClimbPath.Clear();

	if (StepIndex >= BlindMove.NumSteps)
	{
		BlindMove.State = EAIBlindMoveState::BLIND_STATE_DIRECT;
		return;
	}

	const AvHAIBlindMoveStep& NewStep = BlindMove.Steps[StepIndex];

	BlindMove.StepFromLocation = OwningAIPlayer->GetBottomOfHitbox();

	if (NewStep.MoveType != EAIBlindMoveType::BLIND_MOVE_CLIMB) { return; }

	// Use the regular wall climbing logic for this, as it already knows how to handle skulks and fades
	const Vector StepLocation = GetBlindMoveWorldLocation(BlindMove, NewStep.Location, NewStep.bIsOnBase);
	const Vector HullOffset = GetPlayerOriginOffsetFromFloor(OwningAIPlayer->Edict, false);

	AvHAIPathNode ClimbNode;
	ClimbNode.FromLocation = OwningAIPlayer->GetLocation();
	ClimbNode.ToLocation = StepLocation + HullOffset;
	ClimbNode.RequiredClimbZ = StepLocation.z + HullOffset.z + 4.0f;
	ClimbNode.MovementArea = EAINavArea::NAV_AREA_WALK;
	ClimbNode.MovementFlag = EAINavMovementFlag::NAV_FLAG_WALLCLIMB;

	BlindMove.ClimbPath.PathNodes.push_back(ClimbNode);
	BlindMove.ClimbPath.DesiredDestination = ClimbNode.ToLocation;
	BlindMove.ClimbPath.UsedNavMesh = NavProfile.MeshIndex;
}

bool AvHAIMoveComponent::HasReachedBlindMoveStep(const AvHAIBlindMoveStep& Step, const Vector& StepLocation) const
{
	const Vector CollisionBottom = OwningAIPlayer->GetBottomOfHitbox();

	const bool bIsVerticalMove = Step.MoveType == EAIBlindMoveType::BLIND_MOVE_JUMP || Step.MoveType == EAIBlindMoveType::BLIND_MOVE_CLIMB;

	// Make sure we actually made it up there, and haven't just hit our head on it
	if (bIsVerticalMove && CollisionBottom.z < StepLocation.z - 2.0f) { return false; }

	const float DistanceFromStep = vDist2DSq(CollisionBottom, StepLocation);

	// The faster we're going (or lower the frame rate), the more likely we are to go straight past it
	const float ReachDistance = fmaxf(8.0f, OwningAIPlayer->GetVelocity().Length2D() * gpGlobals->frametime);

	if (DistanceFromStep <= sqrf(ReachDistance)) { return true; }

	const Vector StepDirection = StepLocation - BlindMove.StepFromLocation;

	return DistanceFromStep <= sqrf(kBlindMoveStepSize) && vDotProduct2D(StepDirection, StepLocation - CollisionBottom) <= 0.0f;
}

void AvHAIMoveComponent::FollowBlindMoveRoute()
{
	const Vector CollisionBottom = OwningAIPlayer->GetBottomOfHitbox();

	AvHAIBlindMoveStep CurrentStep = BlindMove.Steps[BlindMove.CurrentStep];
	Vector StepLocation = GetBlindMoveWorldLocation(BlindMove, CurrentStep.Location, CurrentStep.bIsOnBase);

	while (HasReachedBlindMoveStep(CurrentStep, StepLocation))
	{
		StartNextBlindMoveStep(BlindMove.CurrentStep + 1);

		if (BlindMove.State != EAIBlindMoveState::BLIND_STATE_FOLLOWING) { return; }

		CurrentStep = BlindMove.Steps[BlindMove.CurrentStep];
		StepLocation = GetBlindMoveWorldLocation(BlindMove, CurrentStep.Location, CurrentStep.bIsOnBase);
	}

	const bool bIsClimbing = CurrentStep.MoveType == EAIBlindMoveType::BLIND_MOVE_CLIMB;
	const float MaxStepTime = (bIsClimbing) ? kMaxBlindMoveClimbTime : kMaxBlindMoveStepTime;
	const float DistFromStep = vDistanceFromLine2D(BlindMove.StepFromLocation, StepLocation, CollisionBottom);
	const bool bHasFallenOff = OwningAIPlayer->IsOnGround() && StepLocation.z - CollisionBottom.z > max_player_crouchjump_height && !bIsClimbing;

	if (gpGlobals->time - BlindMove.StepStartTime > MaxStepTime)
	{
		// The trace said we could do this, but clearly we can't. Remember that so the next search finds another way
		const int BlockedIndex = BlindMove.NumBlockedSteps % kMaxBlockedBlindMoveSteps;
		BlindMove.BlockedSteps[BlockedIndex] = CurrentStep;
		BlindMove.BlockedSteps[BlockedIndex].Location = StepLocation;
		BlindMove.NumBlockedSteps++;
		BlindMove.State = EAIBlindMoveState::BLIND_STATE_DIRECT;
		BlindMove.bNeedsSearch = true;
		return;
	}

	if (DistFromStep > kBlindMoveStepSize * 2.0f || bHasFallenOff)
	{
		BlindMove.State = EAIBlindMoveState::BLIND_STATE_DIRECT;
		BlindMove.bNeedsSearch = true;
		return;
	}

	const Vector MoveDirection = vGetNormalized2D(StepLocation - CollisionBottom);

	NextFrameMovementInput.DesiredMoveDirection = MoveDirection;

	switch (CurrentStep.MoveType)
	{
		case EAIBlindMoveType::BLIND_MOVE_CLIMB:
			NewWallClimbMove(&BlindMove.ClimbPath);
			break;
		case EAIBlindMoveType::BLIND_MOVE_JUMP:
		{
			OwningAIPlayer->Jump(true);

			// Same cheat as NewJumpMove, otherwise we lose all our speed against the obstacle and never make it over
			if (!OwningAIPlayer->IsOnGround())
			{
				const Vector CurrentVelocity = OwningAIPlayer->GetVelocity();

				Vector NewVelocity = MoveDirection * fmaxf(vSize2D(CurrentVelocity), OwningAIPlayer->GetDesiredMovementSpeed(false));
				NewVelocity.z = CurrentVelocity.z;

				NextFrameMovementInput.VelocityOverride = NewVelocity;
			}
			break;
		}
		case EAIBlindMoveType::BLIND_MOVE_CROUCH:
			NextFrameMovementInput.bShouldCrouch = true;
			break;
		default:
			break;
	}

	// Get down in good time if we're about to go under something
	if (OwningAIPlayer->CanCrouch() && BlindMove.CurrentStep + 1 < BlindMove.NumSteps && BlindMove.Steps[BlindMove.CurrentStep + 1].MoveType == EAIBlindMoveType::BLIND_MOVE_CROUCH)
	{
		NextFrameMovementInput.bShouldCrouch = true;
	}
}

EAINavMoveResult AvHAIMoveComponent::MoveToWithoutNav(const Vector& DesiredLocation)
{
	// So, the way this works is that the bot first checks if it can walk straight towards the destination (looking up to kBlindMoveDirectDistance ahead). If it can, it just does that.
	// If not, it "feels" a path out towards the destination by growing a grid of points (AvHAIBlindMoveNode) outwards from its position, only adding points it can actually reach.
	// It uses traces to check reachability, and an A* type heuristic to pick which point to explore from next. This can be spread over several frames.
	// Once it reaches the destination (or runs out of places to look, in which case it uses the closest point it found), the chain of points leading there
	// gets resolved into a list of AvHAIBlindMoveSteps, which is the generated path.

	// Once a path is found, it will simply follow that, unless a "fresh" call to MoveToWithoutNav is run, which is currently determined as either the destination has
	// changed significantly, or there has been a significant enough gap in time since the last time it was called (Default 0.5s).
	// It will also find a new path if it strays too far from the current one, takes too long over a step, or a lift it's on moves too far.

	// Since this process is not cheap, there is a cap on how many reachability traces can be done in a single frame, both for each bot and for all bots combined.
	// This means that there could be several frames delay between calling this and the path being ready, depending on how complex the geometry to pass through is,
	// and how many bots are doing it simultaneously. In the meantime, the bot keeps heading straight for the destination if the way immediately ahead is clear, otherwise it waits.

	const Vector CurrentLocation = OwningAIPlayer->GetLocation();
	const Vector CollisionBottom = OwningAIPlayer->GetBottomOfHitbox();

	// First check if this is a fresh attempt to move somewhere "blind"
	const bool bIsNewMove = gpGlobals->time < BlindMove.LastMoveTime || gpGlobals->time - BlindMove.LastMoveTime > 0.5f
		|| vDist2DSq(DesiredLocation, BlindMove.Destination) > sqrf(32.0f) || fabsf(DesiredLocation.z - BlindMove.Destination.z) > 64.0f;

	if (bIsNewMove)
	{
		// Clears any in-progress or completed blind path finding
		BlindMove.Reset();
		BlindMove.Destination = DesiredLocation;
	}

	BlindMove.LastMoveTime = gpGlobals->time;

	NextFrameMovementInput.DesiredMoveDirection = vGetNormalized2D(DesiredLocation - CurrentLocation);

	const bool bIsOnGround = OwningAIPlayer->IsOnGround();

	// If we are on a lift, and it has moved a fair way since we worked out our route, then what's around us has probably changed
	if (BlindMove.State != EAIBlindMoveState::BLIND_STATE_DIRECT && !FNullEnt(BlindMove.BaseEdict)
		&& vDist3DSq(BlindMove.BaseEdict->v.origin, BlindMove.BaseOrigin) > sqrf(32.0f) && bIsOnGround)
	{
		BlindMove.State = EAIBlindMoveState::BLIND_STATE_DIRECT;
	}

	// We have a path generated, just follow it.
	if (BlindMove.State == EAIBlindMoveState::BLIND_STATE_FOLLOWING)
	{
		FollowBlindMoveRoute();

		// We might have just reached the end of the route, or given up on it, so make sure we're still following it
		if (BlindMove.State == EAIBlindMoveState::BLIND_STATE_FOLLOWING)
		{
			const AvHAIBlindMoveStep& CurrentStep = BlindMove.Steps[BlindMove.CurrentStep];
			const bool bIsGroundMove = CurrentStep.MoveType == EAIBlindMoveType::BLIND_MOVE_WALK || CurrentStep.MoveType == EAIBlindMoveType::BLIND_MOVE_CROUCH;

			ApplyBlindMoveLookAndAvoidance(DesiredLocation, GetBlindMoveWorldLocation(BlindMove, CurrentStep.Location, CurrentStep.bIsOnBase), bIsGroundMove);
			return EAINavMoveResult::NAV_MOVE_SUCCESS;
		}
	}

	// We can't feel our way around while in the air, on a ladder or swimming, and don't need to if we're already there. Just keep heading for the destination
	if (!bIsOnGround || OwningAIPlayer->IsOnLadder() || OwningAIPlayer->IsInWater() || IsAtBlindMoveDestination(CollisionBottom, DesiredLocation, 4.0f))
	{
		ApplyBlindMoveLookAndAvoidance(DesiredLocation, DesiredLocation, true);
		return EAINavMoveResult::NAV_MOVE_SUCCESS;
	}

	UpdateBlindMoveRoute(CollisionBottom, DesiredLocation);

	if (BlindMove.bDirectMoveCrouch && OwningAIPlayer->CanCrouch())
	{
		NextFrameMovementInput.bShouldCrouch = true;
	}

	// Keep going while we're thinking about it, unless it means running into a wall or off a ledge
	if (!BlindMove.bDirectMoveClear && !BlindMove.bDirectMoveStarts)
	{
		NextFrameMovementInput.DesiredMoveDirection = ZERO_VECTOR;
	}

	ApplyBlindMoveLookAndAvoidance(DesiredLocation, DesiredLocation, true);

	const bool bIsStuck = BlindMove.State == EAIBlindMoveState::BLIND_STATE_NOROUTE && !BlindMove.bDirectMoveClear;

	return (bIsStuck) ? EAINavMoveResult::NAV_MOVE_STUCK : EAINavMoveResult::NAV_MOVE_SUCCESS;
}

void AvHAIMoveComponent::UpdateBlindMoveRoute(const Vector& FootLocation, const Vector& Destination)
{
	if (BlindMove.State == EAIBlindMoveState::BLIND_STATE_NOROUTE && gpGlobals->time >= BlindMove.RetryTime)
	{
		// Something may have moved out of the way since, or we may have been wrong about what we can't do
		BlindMove.State = EAIBlindMoveState::BLIND_STATE_DIRECT;
		BlindMove.NumBlockedSteps = 0;
	}

	// It looked like we could go straight there, but we're not getting anywhere
	if (vDist2DSq(FootLocation, BlindMove.LastProgressLocation) > sqrf(16.0f))
	{
		BlindMove.LastProgressLocation = FootLocation;
		BlindMove.LastProgressTime = gpGlobals->time;
	}
	else if (gpGlobals->time - BlindMove.LastProgressTime > kMaxBlindMoveStillTime)
	{
		BlindMove.LastProgressTime = gpGlobals->time;
		BlindMove.bNeedsSearch = true;
	}

	// Already looking for a route, so carry on from where we left off last frame
	if (BlindMove.State == EAIBlindMoveState::BLIND_STATE_SEARCHING)
	{
		ProgressBlindMoveSearch();
		return;
	}

	if (GetRemainingBlindMoveTraces() <= 0) { return; }

	// Checked too recently to bother doing it again
	if (gpGlobals->time >= BlindMove.LastDirectCheckTime && gpGlobals->time - BlindMove.LastDirectCheckTime < kBlindMoveDirectCheckInterval) { return; }

	Vector StartLocation = FootLocation;

	if (!FindBlindMoveStart(StartLocation))
	{
		// We're wedged inside something so traces are no use to us. Just push towards the destination and hope we pop out
		BlindMove.LastDirectCheckTime = gpGlobals->time;
		BlindMove.bDirectMoveClear = false;
		BlindMove.bDirectMoveStarts = true;
		BlindMove.bDirectMoveCrouch = false;
		return;
	}

	CheckDirectBlindMove(StartLocation, Destination);

	// There was no route last time we looked, so wait a bit before trying again
	if (BlindMove.State != EAIBlindMoveState::BLIND_STATE_DIRECT) { return; }

	// We can just go straight there
	if (BlindMove.bDirectMoveClear && !BlindMove.bNeedsSearch) { return; }

	BlindMove.bNeedsSearch = false;
	StartBlindMoveSearch(StartLocation);
	ProgressBlindMoveSearch();
}

void AvHAIMoveComponent::ApplyBlindMoveLookAndAvoidance(const Vector& Destination, const Vector& CurrentMoveTarget, bool bIsGroundMove)
{
	const Vector CurrentLocation = OwningAIPlayer->GetLocation();

	if (!OwningAIPlayer->HasLookTarget())
	{
		Vector LookTarget = Destination;

		if (vDist2DSq(CurrentLocation, Destination) < sqrf(200.0f))
		{
			Vector LookNormal = vGetNormalized2D(LookTarget - OwningAIPlayer->GetEyePosition());

			LookTarget = LookTarget + (LookNormal * 1000.0f);
		}

		OwningAIPlayer->LookAt(LookTarget);
	}

	// Don't let other players put us off part-way through a jump or climb
	if (!bIsGroundMove || vIsZero(NextFrameMovementInput.DesiredMoveDirection)) { return; }

	AvHAIPathNode TempNode;
	TempNode.FromLocation = CurrentLocation;
	TempNode.ToLocation = CurrentMoveTarget;
	TempNode.MovementArea = EAINavArea::NAV_AREA_WALK;
	TempNode.MovementFlag = EAINavMovementFlag::NAV_FLAG_WALK;

	HandlePlayerAvoidance(&TempNode);
}

Vector AvHAIMoveComponent::GetPlatformStandLocation(const edict_t* Platform) const
{
	const Vector PlatformCentre = UTIL_GetCentreOfEntity(Platform);
	const Vector BotLocation = OwningAIPlayer->GetLocation();
	edict_t* Edict = OwningAIPlayer->Edict;

	// Check at our own height, as the platform could have railings or a roof which throw off its centre point
	const Vector StandLocation = Vector(PlatformCentre.x, PlatformCentre.y, BotLocation.z + kMaxBlindMoveStepHeight);

	TraceResult HitResult;
	UTIL_TraceHull(StandLocation, StandLocation + Vector(0.0f, 0.0f, 1.0f), ignore_monsters, GetPlayerHullIndex(Edict, OwningAIPlayer->IsCrouching()), Edict->v.pContainingEntity, &HitResult);

	if (!HitResult.fStartSolid && !HitResult.fAllSolid) { return PlatformCentre; }

	// Something is in the middle of the platform (e.g. the pillar for the quadlift in ns_nothing), so just get a comfortable distance from the edge
	const Vector ClosestPoint = vClosestPointOnBB2D(BotLocation, Platform->v.absmin, Platform->v.absmax);
	const float EdgeDistance = OwningAIPlayer->GetPlayerRadius() * 2.5f;
	const float MaxInsetX = fminf(EdgeDistance, Platform->v.size.x * 0.5f);
	const float MaxInsetY = fminf(EdgeDistance, Platform->v.size.y * 0.5f);

	return Vector(clampf(ClosestPoint.x, Platform->v.absmin.x + MaxInsetX, Platform->v.absmax.x - MaxInsetX),
		clampf(ClosestPoint.y, Platform->v.absmin.y + MaxInsetY, Platform->v.absmax.y - MaxInsetY),
		BotLocation.z);
}

AvHAIMoveTask* AvHAIMoveComponent::GetCurrentMoveTask()
{
	if (MovementTasks.size() == 0)
	{
		return nullptr;
	}

	return &MovementTasks.at(MovementTasks.size() - 1);
}

EAINavMoveResult AvHAIMoveComponent::ProgressWeldTask(AvHAIMoveTask* MoveTask)
{
	if (!MoveTask || !MoveTask->IsValid()) { return EAINavMoveResult::NAV_MOVE_NOTASK; }

	if (!UTIL_IsEdictActive(MoveTask->TaskTarget)) { return EAINavMoveResult::NAV_MOVE_INVALIDTASK; }

	const Vector BotLocation = OwningAIPlayer->GetLocation();
	const edict_t* Edict = OwningAIPlayer->Edict;
	const NavAgentProfile* ActiveNavProfile = &NavProfile;
	const AvHTeamNumber Team = OwningAIPlayer->GetTeam();

	if (!PlayerHasWeapon(OwningAIPlayer->Player, EAIWeaponId::WEAPON_MARINE_WELDER))
	{
		AvHAIMoveTask NewMoveTask;

		// Obviously, it's no good searching for an armoury that needs a welder to access if we don't have one...
		NavAgentProfile WelderCheckNavProfile = NavProfile;
		WelderCheckNavProfile.Filters.removeIncludeFlags(static_cast<unsigned int>(EAINavMovementFlag::NAV_FLAG_WELD));
		WelderCheckNavProfile.Filters.addExcludeFlags(static_cast<unsigned int>(EAINavMovementFlag::NAV_FLAG_WELD));

		DroppedItemSearchFilter WelderSearchFilter;
		WelderSearchFilter.DeployableTeam = Team;
		WelderSearchFilter.DeployableTypes = EAIDeployableItemType::DEPLOYABLE_ITEM_WELDER;
		WelderSearchFilter.AgentProfile = &WelderCheckNavProfile;

		const AvHAIDroppedItem* FoundItem = AITAC_FindClosestItemToLocation(BotLocation, &WelderSearchFilter);

		if (FoundItem)
		{
			const bool bAddedTask = AINAV_AddPickupMovementTask(ActiveNavProfile, BotLocation, FoundItem->Edict, nullptr, NewMoveTask);

			return (bAddedTask) ? EAINavMoveResult::NAV_MOVE_SUCCESS : EAINavMoveResult::NAV_MOVE_NOTASK;
		}

		StructureSearchFilter WelderArmorySearchFilter;
		WelderArmorySearchFilter.DeployableTeam = Team;
		WelderArmorySearchFilter.DeployableTypes = EAIStructureType::ANY_MARINE_ARMORY;
		WelderArmorySearchFilter.IncludeStatusFlags = EAIStructureStatus::STRUCTURE_STATUS_COMPLETED;
		WelderArmorySearchFilter.ExcludeStatusFlags = EAIStructureStatus::STRUCTURE_STATUS_RECYCLING;
		WelderArmorySearchFilter.AgentProfile = &WelderCheckNavProfile;

		const AvHAIBuildableStructure* FoundArmory = AITAC_FindSingleMatchingStructure(BotLocation, &WelderArmorySearchFilter, EAIStructureSortType::FIND_STRUCTURE_NEAREST);

		if (FoundArmory)
		{
			const bool bAddedTask = AINAV_AddObtainWeaponMovementTask(ActiveNavProfile, BotLocation, FoundArmory->Edict, EAIWeaponId::WEAPON_MARINE_WELDER, nullptr, NewMoveTask);

			return (bAddedTask) ? EAINavMoveResult::NAV_MOVE_SUCCESS : EAINavMoveResult::NAV_MOVE_NOTASK;
		}
	}

	EAIAttackResult WeldResult = OwningAIPlayer->PerformAttackLOSCheck(EAIWeaponId::WEAPON_MARINE_WELDER, MoveTask->TaskTarget);

	if (WeldResult == EAIAttackResult::ATTACK_SUCCESS)
	{
		NextFrameMovementInput.RequiredMovementWeapon = EAIWeaponId::WEAPON_MARINE_WELDER;
		OwningAIPlayer->ShootTarget(MoveTask->TaskTarget, EAIWeaponId::WEAPON_MARINE_WELDER);

		return EAINavMoveResult::NAV_MOVE_SUCCESS;
	}

	if (!MoveTask->HasPath() || MoveTask->TaskPath.UsedNavMesh != ActiveNavProfile->MeshIndex)
	{
		const Vector ClosestPoint = UTIL_GetClosestPointOnEntityToLocation(OwningAIPlayer->GetEyePosition(), MoveTask->TaskTarget);

		const Vector FromLocation = GetPathStartLocation(OwningAIPlayer, ActiveNavProfile);

		const bool bSuccess = AINAV_FindPathClosestToPoint(ActiveNavProfile, FromLocation, ClosestPoint, &MoveTask->TaskPath, max_ai_use_reach);

		if (!bSuccess)
		{
			return EAINavMoveResult::NAV_MOVE_NOPATH;
		}
	}

	return FollowPath(&MoveTask->TaskPath);
}

EAINavMoveResult AvHAIMoveComponent::ProgressObtainWeaponTask(AvHAIMoveTask* MoveTask)
{
	if (!MoveTask || !MoveTask->IsValid()) { return EAINavMoveResult::NAV_MOVE_NOTASK; }

	const AvHAIBuildableStructure* Armory = AITAC_GetStructureFromEdict(MoveTask->TaskTarget);

	if (!Armory || !Armory->IsValid()) { return EAINavMoveResult::NAV_MOVE_INVALIDTASK; }

	NavAgentProfile CheckNavProfile = NavProfile;
	const Vector BotLocation = OwningAIPlayer->GetLocation();
	const edict_t* Edict = OwningAIPlayer->Edict;

	// If we are trying to obtain a welder, we obviously don't want to use a path that requires welding to get there.
	if (MoveTask->WeaponToObtain == EAIWeaponId::WEAPON_MARINE_WELDER)
	{
		CheckNavProfile.Filters.removeIncludeFlags(static_cast<unsigned int>(EAINavMovementFlag::NAV_FLAG_WELD));
		CheckNavProfile.Filters.addExcludeFlags(static_cast<unsigned int>(EAINavMovementFlag::NAV_FLAG_WELD));
	}

	const bool bHasWeaponPickup = UTIL_IsEdictActive(MoveTask->SecondaryTarget);

	if (!bHasWeaponPickup)
	{
		const EAIDeployableItemType WeaponDeployableType = UTIL_GetDeployableTypeFromWeaponId(MoveTask->WeaponToObtain);

		DroppedItemSearchFilter ItemSearchFilter;
		ItemSearchFilter.DeployableTypes = WeaponDeployableType;
		ItemSearchFilter.MaxSearchRadius = UTIL_MetresToGoldSrcUnits(10.0f);
		ItemSearchFilter.bConsiderPhaseDistance = false;
		ItemSearchFilter.AgentProfile = &CheckNavProfile;

		const AvHAIDroppedItem* NearbyItem = AITAC_FindClosestItemToLocation(BotLocation, &ItemSearchFilter);

		// Replace this task with a pickup task if there is a welder nearby. This will allow the bot to pick up the welder instead of going all the way to the armory.
		if (NearbyItem)
		{
			MoveTask->SecondaryTarget = NearbyItem->Edict;
			MoveTask->ClearPath();
		}
	}

	if (!bHasWeaponPickup && vDist2DSq(BotLocation, Armory->Location) < sqrf(kArmoryBuildDistance))
	{

		return EAINavMoveResult::NAV_MOVE_SUCCESS;
	}

	const edict_t* TargetObject = (bHasWeaponPickup)
		? MoveTask->SecondaryTarget
		: MoveTask->TaskTarget;

	if (!MoveTask->HasPath() || MoveTask->TaskPath.UsedNavMesh != CheckNavProfile.MeshIndex)
	{
		const Vector ClosestPoint = UTIL_GetClosestPointOnEntityToLocation(BotLocation, TargetObject);

		const Vector FromLocation = GetPathStartLocation(OwningAIPlayer, &CheckNavProfile);

		const bool bSuccess = AINAV_FindPathClosestToPoint(&CheckNavProfile, FromLocation, ClosestPoint, &MoveTask->TaskPath, kArmoryBuildDistance);

		if (!bSuccess)
		{
			return EAINavMoveResult::NAV_MOVE_NOPATH;
		}
	}

	if (!OwningAIPlayer->HasLookTarget())
	{
		if (UTIL_PlayerHasLOSToEntity(Edict, TargetObject, UTIL_GoldSrcUnitsToMetres(10.0f), false))
		{
			OwningAIPlayer->LookAt(TargetObject);
		}
	}

	return FollowPath(&MoveTask->TaskPath);
}

EAIWeaponId AvHAIMoveComponent::GetMarineBestWeaponForBreakTask(const AvHAIMoveTask* BreakTask) const
{
	if (!BreakTask || !BreakTask->IsValid()) { return EAIWeaponId::WEAPON_INVALID; }

	if (!UTIL_IsEdictActive(BreakTask->TaskTarget)) { return EAIWeaponId::WEAPON_INVALID; }

	const Vector EyePosition = OwningAIPlayer->GetEyePosition();
	const Vector ClosestPointOnTarget = UTIL_GetClosestPointOnEntityToLocation(EyePosition, BreakTask->TaskTarget);

	const float DistToTarget = vDist3DSq(EyePosition, ClosestPointOnTarget);
	bool bCanMelee = DistToTarget <= sqrf(GetMaxIdealWeaponRange(EAIWeaponId::WEAPON_MARINE_KNIFE));

	if (bCanMelee)
	{
		return EAIWeaponId::WEAPON_MARINE_KNIFE;
	}

	// Check if we can ever melee the target, to see if our path will get us close enough.
	if (BreakTask->HasPath())
	{
		const Vector ClosestPoint = BreakTask->TaskPath.GetFinalDestination() + OwningAIPlayer->Edict->v.view_ofs;

		bCanMelee = vDist3DSq(ClosestPoint, ClosestPointOnTarget) <= sqrf(GetMaxIdealWeaponRange(EAIWeaponId::WEAPON_MARINE_KNIFE));
	}

	if (bCanMelee && DistToTarget < sqrf(UTIL_MetresToGoldSrcUnits(3.0f)))
	{
		return EAIWeaponId::WEAPON_MARINE_KNIFE;
	}

	const EAIWeaponId PrimaryWeapon = UTIL_GetPlayerPrimaryWeapon(OwningAIPlayer->Player);
	const EAIWeaponId SecondaryWeapon = UTIL_GetPlayerSecondaryWeapon(OwningAIPlayer->Player);

	if (PrimaryWeapon != EAIWeaponId::WEAPON_MARINE_GL && UTIL_GetPlayerPrimaryWeaponClipAmmo(OwningAIPlayer->Player) > 0)
	{
		return PrimaryWeapon;
	}

	return SecondaryWeapon;
}

EAIWeaponId AvHAIMoveComponent::GetSkulkBestWeaponForBreakTask(const AvHAIMoveTask* BreakTask) const
{
	if (!BreakTask || !BreakTask->IsValid()) { return EAIWeaponId::WEAPON_INVALID; }

	if (!UTIL_IsEdictActive(BreakTask->TaskTarget)) { return EAIWeaponId::WEAPON_INVALID; }

	const Vector EyePosition = OwningAIPlayer->GetEyePosition();
	const Vector ClosestPointOnTarget = UTIL_GetClosestPointOnEntityToLocation(EyePosition, BreakTask->TaskTarget);

	const float DistToTarget = vDist3DSq(EyePosition, ClosestPointOnTarget);
	bool bCanMelee = DistToTarget <= sqrf(GetMaxIdealWeaponRange(EAIWeaponId::WEAPON_SKULK_BITE));

	if (bCanMelee)
	{
		return EAIWeaponId::WEAPON_SKULK_BITE;
	}

	// Check if we can ever melee the target, to see if our path will get us close enough.
	if (BreakTask->HasPath())
	{
		const Vector ClosestPoint = BreakTask->TaskPath.GetFinalDestination() + OwningAIPlayer->Edict->v.view_ofs;

		bCanMelee = vDist3DSq(ClosestPoint, ClosestPointOnTarget) <= sqrf(GetMaxIdealWeaponRange(EAIWeaponId::WEAPON_SKULK_BITE));
	}

	if (bCanMelee && DistToTarget < sqrf(UTIL_MetresToGoldSrcUnits(3.0f)))
	{
		return EAIWeaponId::WEAPON_SKULK_BITE;
	}

	if (BreakTask->TaskTarget->v.health < 50)
	{
		return EAIWeaponId::WEAPON_SKULK_PARASITE;
	}

	return (bCanMelee) ? EAIWeaponId::WEAPON_SKULK_BITE : EAIWeaponId::WEAPON_SKULK_PARASITE;
}

EAIWeaponId AvHAIMoveComponent::GetFadeBestWeaponForBreakTask(const AvHAIMoveTask* BreakTask) const
{
	if (!BreakTask || !BreakTask->IsValid()) { return EAIWeaponId::WEAPON_INVALID; }

	if (!UTIL_IsEdictActive(BreakTask->TaskTarget)) { return EAIWeaponId::WEAPON_INVALID; }

	if (!OwningAIPlayer->HasWeapon(EAIWeaponId::WEAPON_FADE_ACIDROCKET))
	{
		return EAIWeaponId::WEAPON_FADE_SWIPE;
	}

	const Vector EyePosition = OwningAIPlayer->GetEyePosition();
	const Vector ClosestPointOnTarget = UTIL_GetClosestPointOnEntityToLocation(EyePosition, BreakTask->TaskTarget);

	const float DistToTarget = vDist3DSq(EyePosition, ClosestPointOnTarget);
	bool bCanMelee = DistToTarget <= sqrf(GetMaxIdealWeaponRange(EAIWeaponId::WEAPON_FADE_SWIPE));

	if (bCanMelee)
	{
		return EAIWeaponId::WEAPON_FADE_SWIPE;
	}

	// Check if we can ever melee the target, to see if our path will get us close enough.
	if (BreakTask->HasPath())
	{
		const Vector ClosestPoint = BreakTask->TaskPath.GetFinalDestination() + OwningAIPlayer->Edict->v.view_ofs;

		bCanMelee = vDist3DSq(ClosestPoint, ClosestPointOnTarget) <= sqrf(GetMaxIdealWeaponRange(EAIWeaponId::WEAPON_FADE_SWIPE));
	}

	if (bCanMelee && DistToTarget < sqrf(UTIL_MetresToGoldSrcUnits(3.0f)))
	{
		return EAIWeaponId::WEAPON_FADE_SWIPE;
	}

	return EAIWeaponId::WEAPON_FADE_ACIDROCKET;
}

EAIWeaponId AvHAIMoveComponent::GetBestWeaponForBreakTask(const AvHAIMoveTask* BreakTask) const
{
	if (IsPlayerMarine(OwningAIPlayer->Edict))
	{
		return GetMarineBestWeaponForBreakTask(BreakTask);
	}

	if (IsPlayerSkulk(OwningAIPlayer->Edict))
	{
		return GetSkulkBestWeaponForBreakTask(BreakTask);
	}

	if (IsPlayerGorge(OwningAIPlayer->Edict))
	{
		return EAIWeaponId::WEAPON_GORGE_SPIT;
	}

	if (IsPlayerLerk(OwningAIPlayer->Edict))
	{
		return EAIWeaponId::WEAPON_LERK_BITE;
	}

	if (IsPlayerFade(OwningAIPlayer->Edict))
	{
		return GetFadeBestWeaponForBreakTask(BreakTask);
	}

	if (IsPlayerOnos(OwningAIPlayer->Edict))
	{
		return EAIWeaponId::WEAPON_ONOS_GORE;
	}

	return OwningAIPlayer->GetCurrentWeapon();
}

EAINavMoveResult AvHAIMoveComponent::ProgressBreakTask(AvHAIMoveTask* MoveTask)
{
	if (!MoveTask || !MoveTask->IsValid()) { return EAINavMoveResult::NAV_MOVE_NOTASK; }

	edict_t* Edict = OwningAIPlayer->Edict;
	const NavAgentProfile* ActiveNavProfile = &NavProfile;

	// TODO: Replace with a function to retrieve the most suitable weapon for the job
	const EAIWeaponId DesiredWeapon = GetBestWeaponForBreakTask(MoveTask);

	const EAIAttackResult AttackResult = OwningAIPlayer->PerformAttackLOSCheck(DesiredWeapon, MoveTask->TaskTarget);

	if (AttackResult == EAIAttackResult::ATTACK_SUCCESS)
	{
		OwningAIPlayer->ShootTarget(MoveTask->TaskTarget, DesiredWeapon);

		// We will stop moving to break the target if it is in order to activate a trigger of some kind.
		// This means that if the breakable is actually just blocking our path, we will keep moving while attacking
		if (IsMeleeWeapon(DesiredWeapon) || (!FNullEnt(MoveTask->TriggerToActivate) && MoveTask->TaskTarget != MoveTask->TriggerToActivate))
		{
			return EAINavMoveResult::NAV_MOVE_SUCCESS;
		}
	}

	if (!MoveTask->HasPath() || MoveTask->TaskPath.UsedNavMesh != ActiveNavProfile->MeshIndex)
	{
		const Vector ClosestPoint = UTIL_GetClosestPointOnEntityToLocation(OwningAIPlayer->GetEyePosition(), MoveTask->TaskTarget);

		const Vector FromLocation = GetPathStartLocation(OwningAIPlayer, ActiveNavProfile);

		const bool bSuccess = AINAV_FindPathClosestToPoint(ActiveNavProfile, FromLocation, ClosestPoint, &MoveTask->TaskPath, GetMaxIdealWeaponRange(DesiredWeapon));

		if (!bSuccess)
		{
			return EAINavMoveResult::NAV_MOVE_NOPATH;
		}
	}

	return FollowPath(&MoveTask->TaskPath);
}

EAINavMoveResult AvHAIMoveComponent::ProgressMovementTasks()
{
	AvHAIMoveTask* CurrentMoveTask = GetCurrentMoveTask();

	if (!CurrentMoveTask || !CurrentMoveTask->IsValid())
	{
		return EAINavMoveResult::NAV_MOVE_INVALIDTASK;
	}

	EAINavMoveResult MoveResult = EAINavMoveResult::NAV_MOVE_SUCCESS;

	switch (CurrentMoveTask->TaskType)
	{
	case EAIMovementTaskType::MOVE_TASK_MOVE:
		MoveResult = ProgressMoveTask(CurrentMoveTask);
		break;
	case EAIMovementTaskType::MOVE_TASK_BREAK:
		MoveResult = ProgressBreakTask(CurrentMoveTask);
		break;
	case EAIMovementTaskType::MOVE_TASK_USE:
		MoveResult = ProgressUseTask(CurrentMoveTask);
		break;
	case EAIMovementTaskType::MOVE_TASK_WELD:
		MoveResult = ProgressWeldTask(CurrentMoveTask);
		break;
	case EAIMovementTaskType::MOVE_TASK_OBTAIN_WEAPON:
		MoveResult = ProgressObtainWeaponTask(CurrentMoveTask);
		break;
	default:
		MoveResult = EAINavMoveResult::NAV_MOVE_NOPATH;
		break;
	}

	if (IsMovementTaskComplete(CurrentMoveTask))
	{
		RemoveMovementTask(CurrentMoveTask);
	}

	return MoveResult;
}

void AvHAIMoveComponent::HandlePlayerAvoidance(const AvHAIPathNode* CurrentPathNode)
{
	if (!CurrentPathNode || !CurrentPathNode->IsValidMove()) { return; }

	PlayerListType ActivePlayerList = AIMGR_GetAllActivePlayers();

	if (ActivePlayerList.empty()) { return; }

	switch (CurrentPathNode->MovementFlag)
	{
	case EAINavMovementFlag::NAV_FLAG_LADDER:
		HandleLadderPlayerAvoidance(CurrentPathNode);
		break;
	case EAINavMovementFlag::NAV_FLAG_WALK:
	case EAINavMovementFlag::NAV_FLAG_CROUCH:
		HandleGroundPlayerAvoidance(CurrentPathNode);
		break;
	default:
		break;
	}
}

void AvHAIMoveComponent::HandleGroundPlayerAvoidance(const AvHAIPathNode* CurrentPathNode)
{
	PlayerListType ActivePlayerList = AIMGR_GetAllActivePlayers();

	if (ActivePlayerList.empty()) { return; }

	const Vector BotLocation = OwningAIPlayer->GetLocation();
	edict_t* Edict = OwningAIPlayer->Edict;
	const NavAgentProfile* ActiveNavProfile = &NavProfile;

	for (AvHPlayer* OtherPlayer : ActivePlayerList)
	{
		if (OtherPlayer == OwningAIPlayer->Player) { continue; }

		const edict_t* OtherPlayerEdict = OtherPlayer->edict();
		const float PlayerRadius = OwningAIPlayer->GetPlayerRadius();

		if (FNullEnt(OtherPlayerEdict)) { continue; }

		// Other player is not too close to us, we're good
		if (vDist2DSq(UTIL_GetClosestPointOnEntityToLocation(BotLocation, OtherPlayerEdict), BotLocation) > sqrf(PlayerRadius * 2.0f))
		{
			continue;
		}

		// Player is above or below us
		if (OtherPlayerEdict->v.absmax.z < OwningAIPlayer->GetBottomOfHitbox().z || OtherPlayerEdict->v.absmin.z > OwningAIPlayer->GetTopOfHitbox().z) { continue; }

		// Other player is further away from our destination than us, probably not in the way
		if (vDist2DSq(OtherPlayerEdict->v.origin, CurrentPathNode->ToLocation) > vDist2DSq(BotLocation, CurrentPathNode->ToLocation))
		{
			continue;
		}

		// Other player is definitely not in our way
		if (!vBoxIntersectsAABB(CurrentPathNode->FromLocation, CurrentPathNode->ToLocation, Vector(16.0f, 16.0f, 18.0f), OtherPlayerEdict->v.absmin, OtherPlayerEdict->v.absmax))
		{
			continue;
		}

		const Vector DesiredMoveDirection = vGetNormalized2D(CurrentPathNode->ToLocation - BotLocation);
		const Vector OtherPlayerMoveDirection = vGetNormalized2D(OtherPlayerEdict->v.velocity);
		const float OtherPlayerMoveDot = vDotProduct2D(OtherPlayerMoveDirection, DesiredMoveDirection);

		// Player is trying to move away from us
		if (OtherPlayerMoveDot > 0.0f) { continue; }

		const Vector OtherPlayerDesiredDirection = GetPlayerAttemptedMoveDirection(OtherPlayerEdict);

		if (!vIsZero(OtherPlayerDesiredDirection))
		{
			const float OtherPlayerDesiredMoveDot = vDotProduct2D(OtherPlayerDesiredDirection, DesiredMoveDirection);

			// Player is wants to move away from us
			if (OtherPlayerMoveDot > 0.0f) { continue; }
		}

		// Ok, player is trying to move in the other direction to us.

		const Vector RightMoveDir = vGetNormalized2D(vCrossProduct(DesiredMoveDirection, UP_VECTOR));
		const float MoveTraceDistance = PlayerRadius * 2.0f;

		const bool bPreferMoveLeft = (vDotProduct2D(OtherPlayerMoveDirection, RightMoveDir) >= 0.0f);

		const bool bCanMoveLeft = OwningAIPlayer->QuickMovementTrace(EAIMovementTraceType::LOWER_CENTER, -RightMoveDir, false, MoveTraceDistance);
		const bool bCanMoveRight = OwningAIPlayer->QuickMovementTrace(EAIMovementTraceType::LOWER_CENTER, RightMoveDir, false, MoveTraceDistance);

		if (bCanMoveLeft && (bPreferMoveLeft || !bCanMoveRight))
		{
			NextFrameMovementInput.DesiredMoveDirection = -RightMoveDir;
			return;
		}

		if (bCanMoveRight)
		{
			NextFrameMovementInput.DesiredMoveDirection = RightMoveDir;
			return;
		}

		if (!OwningAIPlayer->IsOnGround())
		{
			OwningAIPlayer->Jump(true);
			NextFrameMovementInput.DesiredMoveDirection = DesiredMoveDirection;
			return;
		}

		// We have little room for manoeuvre here...

		if (!IsPlayerOnGround(OtherPlayerEdict))
		{
			NextFrameMovementInput.bShouldCrouch = true;
			return;
		}

		const Vector CheckPoint = BotLocation + Vector(0.0f, 0.0f, 50.0f);
		if (AvHSUGetIsEnoughRoomForHull(CheckPoint, AvHMUGetHull(OwningAIPlayer->IsCrouching(), Edict->v.iuser3), Edict->v.pContainingEntity))
		{
			OwningAIPlayer->Jump(true);
			return;
		}

		const bool bIsHeadingToLastSpace = GetCurrentMoveTask() && vEquals(GetCurrentMoveTask()->TaskLocation, LastOpenSpace, 5.0f);

		// We have nowhere to move, goal now is to go to the last space where we had some room to manoeuvre.
		if (!vIsZero(LastOpenSpace) && !bIsHeadingToLastSpace)
		{
			AvHAIMoveTask NewBackUpTask;
			if (AINAV_AddMoveMovementTask(ActiveNavProfile, BotLocation, LastOpenSpace, nullptr, NewBackUpTask, CurrentPathNode))
			{
				AddMovementTask(NewBackUpTask);
				return;
			}
		}
	}
}

void AvHAIMoveComponent::HandleLadderPlayerAvoidance(const AvHAIPathNode* CurrentPathNode)
{
	PlayerListType ActivePlayerList = AIMGR_GetAllActivePlayers();

	if (ActivePlayerList.empty()) { return; }

	const edict_t* MyLadder = UTIL_GetNearestLadderAtPoint(CurrentPathNode->FromLocation);
	edict_t* Edict = OwningAIPlayer->Edict;

	if (FNullEnt(MyLadder)) { return; }

	for (AvHPlayer* OtherPlayer : ActivePlayerList)
	{
		if (OtherPlayer == OwningAIPlayer->Player) { continue; }

		const edict_t* OtherPlayerEdict = OtherPlayer->edict();

		if (FNullEnt(OtherPlayerEdict)) { continue; }

		if (!IsPlayerOnLadder(OtherPlayerEdict)) { continue; }

		edict_t* OtherPlayerLadder = UTIL_GetNearestLadderAtPoint(OtherPlayerEdict->v.origin);

		if (FNullEnt(OtherPlayerLadder) || OtherPlayerLadder != MyLadder) { continue; }

		const bool bIsGoingUpLadder = (CurrentPathNode->FromLocation.z < CurrentPathNode->ToLocation.z);

		const bool bIsOtherPlayerInWay = (bIsGoingUpLadder)
			? OtherPlayerEdict->v.origin.z > Edict->v.origin.z
			: OtherPlayerEdict->v.origin.z < Edict->v.origin.z;

		if (!bIsOtherPlayerInWay) { continue; }

		// Check if the player is trying to climb in the opposite direction to us, ignore if they're going in the same direction
		if (!vIsNearlyZero(OtherPlayerEdict->v.velocity, 5.0f))
		{
			const Vector OtherClimbDirectionNormal = vGetNormalized(OtherPlayerEdict->v.velocity);

			const float ClimbDot = vDotProduct(OtherClimbDirectionNormal, (bIsGoingUpLadder) ? UP_VECTOR : DOWN_VECTOR);

			// Other player is not trying to climb in the opposite direction as us if their climb angle is not acute enough
			if (ClimbDot > -0.5f) { continue; }
		}

		if (!bIsGoingUpLadder && Edict->v.origin.z - CurrentPathNode->ToLocation.z < 200.0f)
		{
			if (OwningAIPlayer->IsOnLadder())
			{
				OwningAIPlayer->Jump(true);
			}

			NextFrameMovementInput.DesiredMoveDirection = vGetNormalized2D(CurrentPathNode->ToLocation - UTIL_GetCentreOfEntity(MyLadder));

			return;
		}

		const NavAgentProfile* ActiveNavProfile = &NavProfile;

		if (!OwningAIPlayer->IsOnLadder())
		{
			if (AINAV_IsPointDirectlyReachable(ActiveNavProfile, Edict->v.origin, CurrentPathNode->ToLocation))
			{
				return;
			}
		}
		else
		{
			if (AINAV_IsPointDirectlyReachable(ActiveNavProfile, Edict->v.origin, CurrentPathNode->FromLocation))
			{
				NextFrameMovementInput.DesiredMoveDirection = vGetNormalized2D(CurrentPathNode->FromLocation - Edict->v.origin);
				return;
			}
		}

		const bool bIsWaitingToBoard = OwningAIPlayer->IsAtLocation(CurrentPathNode->FromLocation);

		if (bIsWaitingToBoard)
		{
			OwningAIPlayer->GuardArea(CurrentPathNode->FromLocation, 0.0f);
			return;
		}

		AvHAIMoveTask NewMoveTask;
		const bool bAddedMoveTask = AINAV_AddMoveMovementTask(ActiveNavProfile, OwningAIPlayer->GetBottomOfHitbox(), CurrentPathNode->FromLocation, nullptr, NewMoveTask, CurrentPathNode);

		if (bAddedMoveTask)
		{
			AddMovementTask(NewMoveTask);
			return;
		}
	}
}

void AvHAIMoveComponent::RemoveMovementTask(const AvHAIMoveTask* Task)
{
	if (!Task) { return; }

	for (auto TaskIt = MovementTasks.begin(); TaskIt != MovementTasks.end();)
	{
		const AvHAIMoveTask* ThisTask = &(*TaskIt);

		if (!ThisTask || !ThisTask->IsValid())
		{
			TaskIt = MovementTasks.erase(TaskIt);
			continue;
		}

		if (ThisTask == Task)
		{
			MovementTasks.erase(TaskIt);
			return;
		}

		TaskIt++;
	}
}

EAINavMoveResult AvHAIMoveComponent::ProgressMoveTask(AvHAIMoveTask* MoveTask)
{
	if (!MoveTask || !MoveTask->IsValid()) { return EAINavMoveResult::NAV_MOVE_NOTASK; }

	const NavAgentProfile* ActiveNavProfile = &NavProfile;

	if (!ActiveNavProfile->IsValid()) { return EAINavMoveResult::NAV_MOVE_NOPATH; }

	edict_t* Edict = OwningAIPlayer->Edict;

	if (!MoveTask->HasPath() || MoveTask->TaskPath.UsedNavMesh != ActiveNavProfile->MeshIndex)
	{
		const Vector FromLocation = GetPathStartLocation(OwningAIPlayer, ActiveNavProfile);

		const bool bSuccess = AINAV_FindPathClosestToPoint(ActiveNavProfile, FromLocation, MoveTask->TaskLocation, &MoveTask->TaskPath, OwningAIPlayer->GetPlayerRadius());

		if (!bSuccess)
		{
			AvHAIPath TestPath;
			const bool bFoundPath = AINAV_FindPathClosestToPoint(ActiveNavProfile, MoveTask->TaskLocation, FromLocation, &TestPath, 200.0f);

			if (bFoundPath)
			{
				Vector PathEndPoint = TestPath.GetFinalDestination();

				if (vDist2DSq(PathEndPoint, FromLocation) < sqrf(5.0f))
				{
					const AvHAIPathNode* PenultimatePathNode = TestPath.GetNodeAtIndex(TestPath.GetPathSize() - 1);

					if (PenultimatePathNode)
					{
						PathEndPoint = PenultimatePathNode->FromLocation;
					}
				}

				MoveToWithoutNav(PathEndPoint);
			}

			return (bFoundPath) ? EAINavMoveResult::NAV_MOVE_OFFPATH : EAINavMoveResult::NAV_MOVE_NOPATH;
		}
	}

	return FollowPath(&MoveTask->TaskPath);
}

EAINavMoveResult AvHAIMoveComponent::ProgressUseTask(AvHAIMoveTask* MoveTask)
{
	if (!MoveTask || !MoveTask->IsValid()) { return EAINavMoveResult::NAV_MOVE_NOTASK; }

	if (!UTIL_IsEdictActive(MoveTask->TaskTarget)) { return EAINavMoveResult::NAV_MOVE_INVALIDTASK; }

	edict_t* Edict = OwningAIPlayer->Edict;

	const DynamicMapObjectHandle TriggerHandle = AIMAP_GetDynamicObjectByEdict(MoveTask->TaskTarget);
	const DynamicMapObject* Trigger = TriggerHandle.GetObjectRef();

	const DynamicMapObjectHandle TriggerTargetHandle = AIMAP_GetDynamicObjectByEdict(MoveTask->TriggerToActivate);
	const DynamicMapObject* TriggerTarget = TriggerTargetHandle.GetObjectRef();

	const bool bTriggerIsIdle = Trigger && Trigger->State == EAIDynamicMapObjectState::OBJECTSTATE_IDLE;
	const bool bTargetIsIdle = TriggerTarget && TriggerTarget->State == EAIDynamicMapObjectState::OBJECTSTATE_IDLE;

	if (IsPlayerInUseRange(Edict, MoveTask->TaskTarget))
	{
		if (!bTriggerIsIdle || !bTargetIsIdle)
		{
			OwningAIPlayer->GuardArea(OwningAIPlayer->GetLocation(), 0.0f);
			return EAINavMoveResult::NAV_MOVE_SUCCESS;
		}

		edict_t* NonConstRef = INDEXENT(ENTINDEX(MoveTask->TaskTarget));
		NextFrameMovementInput.RequiredLookLocation = UTIL_GetCentreOfEntity(MoveTask->TaskTarget);
		OwningAIPlayer->UseObject(NonConstRef, false);

		return EAINavMoveResult::NAV_MOVE_SUCCESS;
	}

	if (!MoveTask->HasPath() || MoveTask->TaskPath.UsedNavMesh != NavProfile.MeshIndex)
	{
		const Vector ClosestPoint = UTIL_GetClosestPointOnEntityToLocation(OwningAIPlayer->GetEyePosition(), MoveTask->TaskTarget);

		const Vector FromLocation = GetPathStartLocation(OwningAIPlayer, &NavProfile);

		const bool bSuccess = AINAV_FindPathClosestToPoint(&NavProfile, FromLocation, ClosestPoint, &MoveTask->TaskPath, max_ai_use_reach);

		if (!bSuccess)
		{
			if (bTriggerIsIdle && bTargetIsIdle)
			{
				AIMAP_ForceActivateTrigger(OwningAIPlayer, Trigger);
			}

			return EAINavMoveResult::NAV_MOVE_NOPATH;
		}
	}

	EAINavMoveResult MoveResult = FollowPath(&MoveTask->TaskPath);

	if (MoveResult == EAINavMoveResult::NAV_MOVE_NOPATH)
	{
		if (bTriggerIsIdle && bTargetIsIdle)
		{
			AIMAP_ForceActivateTrigger(OwningAIPlayer, Trigger);
		}
	}

	return MoveResult;
}

bool AvHAIMoveComponent::IsMovementTaskComplete(const AvHAIMoveTask* Task)
{
	if (!Task || !Task->IsValid() || Task->bTaskComplete) { return true; }

	if (Task->RelatedPathData.IsValidMove())
	{
		if (Task->RelatedPathData.HasMovementFlag(EAINavMovementFlag::NAV_FLAG_PLATFORM))
		{
			const DynamicMapObjectHandle PlatformHandle = AIMAP_GetDynamicObjectByEdict(Task->TriggerToActivate);

			const DynamicMapObject* PlatformRef = PlatformHandle.GetObjectRef();

			if (PlatformRef)
			{
				if (!AIMAP_PlatformNeedsActivating(Task->NavProfile, PlatformHandle, Task->RelatedPathData.FromLocation, Task->RelatedPathData.ToLocation))
				{
					return true;
				}

				const DynamicMapObjectStop* NextStop = PlatformRef->GetNextStop();

				// We need to do a check to ensure that standing by the trigger won't cause us to block the platform. Abort the task if we are going to get squished by it.
				if (NextStop && PlatformRef->State == EAIDynamicMapObjectState::OBJECTSTATE_MOVING)
				{
					const Vector PlatformMinPosition = NextStop->StopLocation - (PlatformRef->Edict->v.size * 0.5f);
					const Vector PlatformMaxPosition = NextStop->StopLocation + (PlatformRef->Edict->v.size * 0.5f);

					const bool bInTheWay = vPointOverlaps2D(Task->TaskLocation, PlatformMinPosition, PlatformMaxPosition)
						|| IsInPlatformPath(PlatformRef, Task->TaskLocation, OwningAIPlayer->GetPlayerRadius() + kPlatformClearance);

					if (bInTheWay)
					{
						return true;
					}
				}
			}
		}
	}

	switch (Task->TaskType)
	{
	case EAIMovementTaskType::MOVE_TASK_MOVE:
		return IsMoveMovementTaskComplete(Task);
	case EAIMovementTaskType::MOVE_TASK_WELD:
		return IsWeldMovementTaskComplete(Task);
	case EAIMovementTaskType::MOVE_TASK_USE:
		return IsUseMovementTaskComplete(Task);
	case EAIMovementTaskType::MOVE_TASK_PICKUP:
		return IsPickupMovementTaskComplete(Task);
	case EAIMovementTaskType::MOVE_TASK_TOUCH:
		return IsTouchMovementTaskComplete(Task);
	case EAIMovementTaskType::MOVE_TASK_BREAK:
		return IsBreakMovementTaskComplete(Task);
	case EAIMovementTaskType::MOVE_TASK_OBTAIN_WEAPON:
		return IsObtainWeaponMovementTaskComplete(Task);
	default:
		return true;
	}
}

bool AvHAIMoveComponent::IsMoveMovementTaskComplete(const AvHAIMoveTask* Task)
{
	if (!Task || !Task->IsValid()) { return true; }

	edict_t* Edict = OwningAIPlayer->Edict;

	return vPointOverlaps3D(Task->TaskLocation, Edict->v.absmin, Edict->v.absmax);
}

bool AvHAIMoveComponent::IsPickupMovementTaskComplete(const AvHAIMoveTask* Task)
{
	if (!Task || !Task->IsValid()) { return true; }

	if (!UTIL_IsEdictActive(Task->TaskTarget)) { return true; }

	EAIDeployableItemType ItemType = UTIL_GetItemTypeFromEdict(Task->TaskTarget);

	switch (ItemType)
	{
	case EAIDeployableItemType::DEPLOYABLE_ITEM_AMMO:
		return false;
	case EAIDeployableItemType::DEPLOYABLE_ITEM_HEALTHPACK:
		return OwningAIPlayer->Edict->v.health >= kMarineHealth;
	case EAIDeployableItemType::DEPLOYABLE_ITEM_HEAVYARMOR:
		return PlayerHasHeavyArmor(OwningAIPlayer->Edict);
	case EAIDeployableItemType::DEPLOYABLE_ITEM_SHOTGUN:
	case EAIDeployableItemType::DEPLOYABLE_ITEM_LMG:
	case EAIDeployableItemType::DEPLOYABLE_ITEM_HMG:
	case EAIDeployableItemType::DEPLOYABLE_ITEM_WELDER:
	case EAIDeployableItemType::DEPLOYABLE_ITEM_GRENADELAUNCHER:
		return PlayerHasWeapon(OwningAIPlayer->Player, UTIL_GetWeaponTypeFromEdict(Task->TaskTarget));
	default:
		return false;
	}
}

bool AvHAIMoveComponent::IsTouchMovementTaskComplete(const AvHAIMoveTask* Task)
{
	if (!Task || !Task->IsValid()) { return true; }

	if (!UTIL_IsEdictActive(Task->TaskTarget)) { return true; }

	const edict_t* Edict = OwningAIPlayer->Edict;

	return vBBOverlaps(Edict->v.absmin, Edict->v.absmax, Task->TaskTarget->v.absmin, Task->TaskTarget->v.absmax);
}

bool AvHAIMoveComponent::IsUseMovementTaskComplete(const AvHAIMoveTask* Task)
{
	if (!Task || !Task->IsValid()) { return true; }

	if (!UTIL_IsEdictActive(Task->TaskTarget)) { return true; }

	const DynamicMapObjectHandle TriggerTargetObjectHandle = AIMAP_GetDynamicObjectByEdict(Task->TriggerToActivate);

	const DynamicMapObject* TriggerTargetObject = TriggerTargetObjectHandle.GetObjectRef();

	if (TriggerTargetObject)
	{
		if (Task->RelatedPathData.IsValidMove())
		{
			// For platforms, we have special logic to determine if we still need to trigger it, and whether a better option is available to us (e.g. a trigger on the platform itself)
			if (Task->RelatedPathData.HasMovementFlag(EAINavMovementFlag::NAV_FLAG_PLATFORM))
			{
				if (!AIMAP_PlatformNeedsActivating(Task->NavProfile, TriggerTargetObjectHandle, Task->RelatedPathData.FromLocation, Task->RelatedPathData.ToLocation))
				{
					return true;
				}

				// Check now if we have a more suitable trigger to work with
				const DynamicMapObjectStop* CurrentStop = TriggerTargetObject->GetCurrentStop();

				if (!CurrentStop) { return false; }

				DynamicMapObjectStop EmbarkStop;
				DynamicMapObjectStop DisembarkStop;

				const bool bFoundStops = AIMAP_GetDesiredPlatformStops(TriggerTargetObjectHandle, Task->RelatedPathData.FromLocation, Task->RelatedPathData.ToLocation, EmbarkStop, DisembarkStop);

				if (!bFoundStops) { return false; }

				if (vDist3DSq(CurrentStop->StopLocation, EmbarkStop.StopLocation) > sqrf(10.0f)) { return false; }

				const DynamicMapObjectHandle CurrentTriggerHandle = AIMAP_GetDynamicObjectByEdict(Task->TaskTarget);

				const DynamicMapObject* CurrentTriggerRef = CurrentTriggerHandle.GetObjectRef();

				if (!CurrentTriggerRef) { return false; }

				const DynamicMapObjectHandle NewTrigger = AIMAP_GetTriggerReachableFromPlatform(TriggerTargetObjectHandle, Task->RelatedPathData.FromLocation.z + 32.0f, EmbarkStop.StopLocation);

				const DynamicMapObject* NewTriggerRef = NewTrigger.GetObjectRef();

				return (NewTriggerRef && NewTriggerRef != CurrentTriggerRef);
			}
		}

		if (TriggerTargetObject->State != EAIDynamicMapObjectState::OBJECTSTATE_IDLE) { return true; }
	}

	const DynamicMapObjectHandle TriggerObjectHandle = AIMAP_GetDynamicObjectByEdict(Task->TaskTarget);

	const DynamicMapObject* TriggerObject = TriggerObjectHandle.GetObjectRef();

	if (TriggerObject && TriggerObject->State != EAIDynamicMapObjectState::OBJECTSTATE_IDLE)
	{
		return true;
	}

	return false;
}

bool AvHAIMoveComponent::IsBreakMovementTaskComplete(const AvHAIMoveTask* Task)
{
	if (!Task || !Task->IsValid()) { return true; }


	return !UTIL_IsEdictActive(Task->TaskTarget);
}

bool AvHAIMoveComponent::IsObtainWeaponMovementTaskComplete(const AvHAIMoveTask* Task)
{
	if (!Task || !Task->IsValid()) { return true; }

	if (Task->WeaponToObtain == EAIWeaponId::WEAPON_INVALID) { return true; }

	if (PlayerHasWeapon(OwningAIPlayer->Player, Task->WeaponToObtain)) { return true; }

	const AvHAIBuildableStructure* ArmoryRef = AITAC_GetStructureFromEdict(Task->TaskTarget);

	if (!ArmoryRef || !ArmoryRef->IsValid() || !ArmoryRef->IsCompleted() || ArmoryRef->IsRecycling()) { return true; }

	return false;
}

bool AvHAIMoveComponent::IsWeldMovementTaskComplete(const AvHAIMoveTask* Task)
{
	if (!Task || !Task->IsValid()) { return true; }

	if (!UTIL_IsEdictActive(Task->TaskTarget)) { return true; }

	const AvHWeldable* WeldableRef = dynamic_cast<const AvHWeldable*>((const CBaseEntity*)Task->TaskTarget->pvPrivateData);

	return (!WeldableRef || WeldableRef->GetIsWelded());
}

void AvHAIMovementInput::GenerateMovementOutputs(const Vector& CurrentViewAngles, float MaxSpeed)
{
	ClearMovementOutputs();

	if (bShouldCrouch)
	{
		Button |= IN_DUCK;
	}

	float BotSpeed = MaxSpeed;

	if (bShouldWalk)
	{
		BotSpeed *= 0.4f;
		Button |= IN_WALK;
	}

	if (vIsZero(DesiredMoveDirection)) { return; }

	vNormalizeVector2D(&DesiredMoveDirection);

	float CurrentYaw = CurrentViewAngles.y;
	float MoveDelta = UTIL_VecToAngles(DesiredMoveDirection).y;
	float AngleDelta = CurrentYaw - MoveDelta;

	if (AngleDelta < -180.0f)
	{
		AngleDelta += 360.0f;
	}
	else if (AngleDelta > 180.0f)
	{
		AngleDelta -= 360.0f;
	}

	if (AngleDelta >= -22.5f && AngleDelta < 22.5f)
	{
		ForwardMove = BotSpeed;
		SideMove = 0.0f;
		Button |= IN_FORWARD;
	}
	else if (AngleDelta >= 22.5f && AngleDelta < 67.5f)
	{
		ForwardMove = BotSpeed;
		SideMove = BotSpeed;
		Button |= IN_FORWARD;
		Button |= IN_MOVERIGHT;
	}
	else if (AngleDelta >= 67.5f && AngleDelta < 112.5f)
	{
		ForwardMove = 0.0f;
		SideMove = BotSpeed;
		Button |= IN_MOVERIGHT;
	}
	else if (AngleDelta >= 112.5f && AngleDelta < 157.5f)
	{
		ForwardMove = -BotSpeed;
		SideMove = BotSpeed;
		Button |= IN_BACK;
		Button |= IN_MOVERIGHT;
	}
	else if (AngleDelta >= 157.5f || AngleDelta <= -157.5f)
	{
		ForwardMove = -BotSpeed;
		SideMove = 0.0f;
		Button |= IN_BACK;
	}
	else if (AngleDelta >= -157.5f && AngleDelta < -112.5f)
	{
		ForwardMove = -BotSpeed;
		SideMove = -BotSpeed;
		Button |= IN_BACK;
		Button |= IN_MOVELEFT;
	}
	else if (AngleDelta >= -112.5f && AngleDelta < -67.5f)
	{
		ForwardMove = 0.0f;
		SideMove = -BotSpeed;
		Button |= IN_MOVELEFT;
	}
	else if (AngleDelta >= -67.5f && AngleDelta < -22.5f)
	{
		ForwardMove = BotSpeed;
		SideMove = -BotSpeed;
		Button |= IN_FORWARD;
		Button |= IN_MOVELEFT;
	}
}

bool AvHAIMoveComponent::EvaluateShouldLeap(const Vector& TargetPosition, Vector& OutAimDirection)
{
	const Vector Start = OwningAIPlayer->GetLocation();
	const Vector CurrentVel = OwningAIPlayer->GetVelocity();
	const Vector MoveDelta = TargetPosition - Start;

	const float HorizDist = vDist2D(Start, TargetPosition);
	const bool bIsOnGround = OwningAIPlayer->IsOnGround();

	const bool bIsFadeBlink = IsPlayerFade(OwningAIPlayer->Edict);

	Vector FlatDir = vGetNormalized2D(MoveDelta);
	if (vSize2D(FlatDir) <= 0.01f)
	{
		FlatDir = vGetNormalized2D(OwningAIPlayer->GetAimDirection());
	}

	// Aim slightly past the target point on launch so the initial arc clears the platform lip
	const Vector LaunchTarget = TargetPosition + (FlatDir * 36.0f) + Vector(0.0f, 0.0f, (MoveDelta.z > 0.0f) ? 24.0f : 0.0f);

	// 1. ON THE GROUND: Always launch with a clean, shallow arc (unless already standing on target)
	if (bIsOnGround)
	{
		if (HorizDist <= 32.0f && fabsf(MoveDelta.z) <= 32.0f)
		{
			return false;
		}

		float PitchZ = 0.30f;
		if (MoveDelta.z > 64.0f)
		{
			PitchZ = 0.48f; // Slightly higher initial climb for elevated platforms
		}
		else if (MoveDelta.z < -64.0f)
		{
			PitchZ = 0.22f;
		}

		OutAimDirection = FlatDir + (UP_VECTOR * PitchZ);
		vNormalizeVector(&OutAimDirection);
		return true;
	}

	// 2. IN MID-AIR: Only trigger a second Leap/Blink if LaunchTarget is out of natural ballistic reach
	Vector IdealVelXY = ZERO_VECTOR;
	float TimeToLand = 0.0f;
	const bool bCanReachHeight = ComputeIdealAirVelocityXY(Start, CurrentVel, LaunchTarget, IdealVelXY, TimeToLand);

	const float MaxNaturalAirSpeed = bIsFadeBlink ? 650.0f : 600.0f;
	const bool bWithinNaturalReach = bCanReachHeight && (vSize2D(IdealVelXY) <= MaxNaturalAirSpeed);

	if (bWithinNaturalReach)
	{
		return false;
	}

	if (!bIsFadeBlink && CurrentVel.z > 90.0f)
	{
		return false;
	}

	const float PitchZ = (MoveDelta.z > 24.0f) ? 0.52f : 0.28f;
	OutAimDirection = FlatDir + (UP_VECTOR * PitchZ);
	vNormalizeVector(&OutAimDirection);
	return true;
}
