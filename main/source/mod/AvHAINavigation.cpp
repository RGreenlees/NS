//
// EvoBot - Neoptolemus' Natural Selection bot, based on Botman's HPB bot template
//
// bot_navigation.cpp
//
// Handles all bot path finding and movement
//

#include "AvHAINavigation.h"
#include "AvHAIMath.h"
#include "AvHAIPlayerUtil.h"
#include "AvHAIHelper.h"
#include "AvHAIPlayerManager.h"
#include "AvHAITactical.h"
#include "AvHAITask.h"
#include "AvHAIWeaponHelper.h"
#include "AvHAIConfig.h"
#include "AvHAIFlightNav.h"

#include "AvHWeldable.h"
#include "AvHServerUtil.h"
#include "AvHGamerules.h"

#include "../../dlls/triggers.h"

#include <stdlib.h>
#include <math.h>

#include "../../dlls/plats.h"

#include "DetourNavMesh.h"
#include "DetourCommon.h"
#include "DetourTileCache.h"
#include "DetourTileCacheBuilder.h"
#include "DetourNavMeshBuilder.h"
#include "fastlz/fastlz.h"
#include "DetourAlloc.h"

#include <cfloat>
#include <cstring>

std::vector<NavAgentProfile> BaseAgentProfiles;

// How far from the destination a flight path is allowed to end
static constexpr float kMaxFlightPathShortfall = 16.0f;

static bool AINAV_AppendFlightPath(const NavAgentProfile& NavProfile, const Vector& FromLocation, const Vector& ToLocation, AvHAIPathList& OutPath);

// Should we find our way around using only the flight graph? This is always true for anything which can fly, unless the flight graph failed to load
static bool AINAV_ShouldUseFlightGraph(const NavAgentProfile* NavProfile)
{
	return NavProfile && NavProfile->bFlyingProfile && AIFLIGHT_IsLoaded();
}

// Finds the nearest place to ToLocation where we'd actually fit when flying. Returns false if we can't fly, or if there's nowhere close enough
static bool AINAV_GetFlightDestination(const NavAgentProfile* NavProfile, const Vector& ToLocation, float MaxAcceptableDistance, Vector& OutLocation)
{
	if (!NavProfile || !NavProfile->bFlyingProfile) { return false; }

	// The locations are usually on the floor, but the flight graph uses the middle of the hull
	const float MaxDistance = MaxAcceptableDistance + UTIL_GetHullOffsetFromFloor(NavProfile->AgentCrouchHullIndex).z;

	return AIFLIGHT_FindNearestOpenPoint(ToLocation, *NavProfile, MaxDistance, OutLocation);
}

// Checks if we can fly between two points, and finds the nearest place to ToLocation where we'd actually fit
static bool AINAV_IsPointReachableByFlying(const NavAgentProfile* NavProfile, const Vector& FromLocation, const Vector& ToLocation, float MaxAcceptableDistance, Vector& OutLocation)
{
	if (!AINAV_GetFlightDestination(NavProfile, ToLocation, MaxAcceptableDistance, OutLocation)) { return false; }

	return AIFLIGHT_IsPointReachable(FromLocation, OutLocation, *NavProfile, kMaxFlightPathShortfall);
}

static bool AINAV_IsPointReachableOnFoot(const NavAgentProfile* NavProfile, const Vector& FromLocation, const Vector& ToLocation, float MaxAcceptableDistance, Vector* ClosestPoint)
{
	if (ClosestPoint)
	{
		*ClosestPoint = ZERO_VECTOR;
	}

	if (!NavProfile) { return false; }

	NavMesh* FoundMesh = AIMESH_GetNavMeshAtIndex(NavProfile->MeshIndex);

	if (!FoundMesh) { return false; }

	const dtQueryFilter* m_navFilter = &NavProfile->Filters;

	bool bStartInWater = UTIL_IsPointInSwimArea(FromLocation);
	bool bEndInWater = UTIL_IsPointInSwimArea(ToLocation);

	if (bStartInWater && bEndInWater)
	{
		if (UTIL_QuickHullTrace(nullptr, FromLocation, ToLocation))
		{
			if (ClosestPoint)
			{
				*ClosestPoint = ToLocation;
			}

			return true;
		}
	}

	float dtStartPos[3];
	float dtEndPos[3];

	UTIL_VecGoldSrcToDetour(FromLocation, dtStartPos);
	UTIL_VecGoldSrcToDetour(ToLocation, dtEndPos);

	if (bStartInWater)
	{
		TraceResult Hit;
		UTIL_TraceLine(FromLocation, FromLocation - Vector(0.0f, 0.0f, 1000.0f), ignore_monsters, nullptr, &Hit);

		if (Hit.flFraction < 1.0f)
		{
			UTIL_VecGoldSrcToDetour(Hit.vecEndPos, dtStartPos);
		}
	}

	if (bEndInWater)
	{
		TraceResult Hit;
		UTIL_TraceLine(ToLocation, ToLocation - Vector(0.0f, 0.0f, 1000.0f), ignore_monsters, nullptr, &Hit);

		if (Hit.flFraction < 1.0f)
		{
			UTIL_VecGoldSrcToDetour(Hit.vecEndPos, dtEndPos);
		}
	}

	dtStatus status = 0;
	dtPolyRef StartPoly = 0;
	float dtStartNearest[3] = { 0.0f, 0.0f, 0.0f };
	dtPolyRef EndPoly = 0;
	float dtEndNearest[3] = { 0.0f, 0.0f, 0.0f };
	dtPolyRef PolyPath[MAX_PATH_POLY];
	int nPathCount = 0;

	float searchExtents[3] = { MaxAcceptableDistance, MaxAcceptableDistance, MaxAcceptableDistance };

	// find the start polygon
	status = FoundMesh->NavQueryRef->findNearestPoly(dtStartPos, searchExtents, m_navFilter, &StartPoly, dtStartNearest);
	if (dtStatusFailed(status))
	{
		return false; // couldn't find a polygon
	}

	// find the end polygon
	status = FoundMesh->NavQueryRef->findNearestPoly(dtEndPos, searchExtents, m_navFilter, &EndPoly, dtEndNearest);
	if (dtStatusFailed(status))
	{
		return false; // couldn't find a polygon
	}

	status = FoundMesh->NavQueryRef->findPath(StartPoly, EndPoly, dtStartNearest, dtEndNearest, m_navFilter, PolyPath, &nPathCount, MAX_PATH_POLY);

	if (nPathCount == 0)
	{
		return false; // couldn't find a path
	}

	if (PolyPath[nPathCount - 1] != EndPoly)
	{
		float dtEndPoint[3];
		dtVcopy(dtEndPoint, dtEndNearest);

		FoundMesh->NavQueryRef->closestPointOnPoly(PolyPath[nPathCount - 1], dtEndPoint, dtEndNearest, 0);

		if (dtVdistSqr(dtEndNearest, dtEndPoint) <= sqrf(MaxAcceptableDistance))
		{
			if (ClosestPoint)
			{
				*ClosestPoint = UTIL_VecDetourToGoldSrc(dtEndNearest);
			}

			return true;
		}
		else
		{
			Vector FinalEndPosition = UTIL_VecDetourToGoldSrc(dtEndPoint);

			if (UTIL_IsPointInSwimArea(FinalEndPosition) && UTIL_IsPointInSwimArea(ToLocation))
			{
				if (UTIL_QuickHullTrace(nullptr, FinalEndPosition, ToLocation))
				{
					if (ClosestPoint)
					{
						*ClosestPoint = ToLocation;
					}

					return true;
				}
			}
		}

		return false;
	}

	if (ClosestPoint)
	{
		*ClosestPoint = UTIL_VecDetourToGoldSrc(dtEndNearest);
	}

	return true;
}

bool AINAV_IsPointReachable(const NavAgentProfile* NavProfile, const Vector& FromLocation, const Vector& ToLocation, float MaxAcceptableDistance, Vector* ClosestPoint)
{
	if (!AINAV_ShouldUseFlightGraph(NavProfile)) { return AINAV_IsPointReachableOnFoot(NavProfile, FromLocation, ToLocation, MaxAcceptableDistance, ClosestPoint); }

	// The nav mesh doesn't matter if we can fly. It could be missing, or cut off from the rest of the map (e.g. very narrow vents)
	Vector FlightDestination = ZERO_VECTOR;
	const bool bIsReachable = AINAV_IsPointReachableByFlying(NavProfile, FromLocation, ToLocation, MaxAcceptableDistance, FlightDestination);

	if (ClosestPoint)
	{
		*ClosestPoint = (bIsReachable) ? FlightDestination : ZERO_VECTOR;
	}

	return bIsReachable;
}

bool AINAV_IsPointDirectlyReachable(const NavAgentProfile* NavProfile, const Vector& FromLocation, const Vector& ToLocation, Vector MaxAcceptableExtents)
{
	return AIMESH_QuickTraceNavLine(NavProfile, FromLocation, ToLocation, MaxAcceptableExtents);
}

Vector AINAV_FindClosestNavigablePointTo(const NavAgentProfile* NavProfile, const Vector& FromLocation, const Vector& ToLocation)
{
	if (!NavProfile) { return FromLocation; }

	NavMesh* FoundMesh = AIMESH_GetNavMeshAtIndex(NavProfile->MeshIndex);

	if (!FoundMesh) { return FromLocation; }

	const dtQueryFilter* m_navFilter = &NavProfile->Filters;

	bool bStartInWater = UTIL_IsPointInSwimArea(FromLocation);
	bool bEndInWater = UTIL_IsPointInSwimArea(ToLocation);

	if (bStartInWater && bEndInWater)
	{
		if (UTIL_QuickHullTrace(nullptr, FromLocation, ToLocation)) { return ToLocation; }
	}

	float dtStartPos[3];
	float dtEndPos[3];

	UTIL_VecGoldSrcToDetour(FromLocation, dtStartPos);
	UTIL_VecGoldSrcToDetour(ToLocation, dtEndPos);

	if (bStartInWater)
	{
		TraceResult Hit;
		UTIL_TraceLine(FromLocation, FromLocation - Vector(0.0f, 0.0f, 1000.0f), ignore_monsters, nullptr, &Hit);

		if (Hit.flFraction < 1.0f)
		{
			UTIL_VecGoldSrcToDetour(Hit.vecEndPos, dtStartPos);
		}
	}

	if (bEndInWater)
	{
		TraceResult Hit;
		UTIL_TraceLine(ToLocation, ToLocation - Vector(0.0f, 0.0f, 1000.0f), ignore_monsters, nullptr, &Hit);

		if (Hit.flFraction < 1.0f)
		{
			UTIL_VecGoldSrcToDetour(Hit.vecEndPos, dtEndPos);
		}
	}

	dtStatus status;
	dtPolyRef StartPoly;
	float dtStartNearest[3];
	dtPolyRef EndPoly;
	float dtEndNearest[3];
	dtPolyRef PolyPath[MAX_PATH_POLY];
	int nPathCount = 0;

	float dtSearchExtents[3] = { 400.0f, 400.0f, 400.0f };

	// find the start polygon
	status = FoundMesh->NavQueryRef->findNearestPoly(dtStartPos, dtSearchExtents, m_navFilter, &StartPoly, dtStartNearest);
	if (!dtStatusSucceed(status))
	{
		return FromLocation; // couldn't find a polygon
	}

	// find the end polygon
	status = FoundMesh->NavQueryRef->findNearestPoly(dtEndPos, dtSearchExtents, m_navFilter, &EndPoly, dtEndNearest);
	if (!dtStatusSucceed(status))
	{
		return FromLocation; // couldn't find a polygon
	}

	status = FoundMesh->NavQueryRef->findPath(StartPoly, EndPoly, dtStartNearest, dtEndNearest, m_navFilter, PolyPath, &nPathCount, MAX_PATH_POLY);

	if (nPathCount == 0)
	{
		return FromLocation; // couldn't find a path
	}

	return UTIL_VecDetourToGoldSrc(dtEndNearest);
}

Vector AINAV_AdjustPointForPathfinding(const NavAgentProfile* NavProfile, const Vector& Point)
{
	const Vector ProjectedPoint = AIMESH_ProjectPointToNavmesh(NavProfile, Point);

	if (vIsZero(ProjectedPoint)) { return Point; }

	int PointContents = UTIL_PointContents(ProjectedPoint);

	if (PointContents == CONTENTS_SOLID)
	{
		int PointContents = UTIL_PointContents(ProjectedPoint + Vector(0.0f, 0.0f, 32.0f));

		if (PointContents != CONTENTS_SOLID && PointContents != CONTENTS_LADDER)
		{
			Vector TraceStart = ProjectedPoint + Vector(0.0f, 0.0f, 32.0f);
			Vector TraceEnd = TraceStart - Vector(0.0f, 0.0f, 50.0f);
			Vector NewPoint = UTIL_GetHullTraceHitLocation(TraceStart, TraceEnd, point_hull);

			if (!vIsZero(NewPoint)) { return NewPoint; }
		}
	}
	else
	{
		Vector TraceStart = ProjectedPoint + Vector(0.0f, 0.0f, 5.0f);
		Vector TraceEnd = TraceStart - Vector(0.0f, 0.0f, 32.0f);
		Vector NewPoint = UTIL_GetHullTraceHitLocation(TraceStart, TraceEnd, point_hull);

		if (!vIsZero(NewPoint)) { return NewPoint; }
	}

	return ProjectedPoint;
}

bool AINAV_FindFlightPathClosestToPoint(const NavAgentProfile* NavProfile, const Vector FromLocation, const Vector ToLocation, AvHAIPath* ResultPath, float MaxAcceptableDistance)
{
	ResultPath->ClearFlightData();

	if (!NavProfile || !NavProfile->IsValid()) { return false; }

	if (vEquals(FromLocation, ToLocation)) { return false; }

	std::vector<FlightPathNode> FlightNodes;

	const bool bFoundFlight = AIFLIGHT_FindPath(FromLocation, ToLocation, *NavProfile, MaxAcceptableDistance, FlightNodes);

	if (!bFoundFlight) { return false; }

	for (const FlightPathNode& FlightNode : FlightNodes)
	{
		AvHAIPathNode NewNode;

		NewNode.FromLocation = FlightNode.FromLocation;
		NewNode.FromNavMeshLocation = FlightNode.FromLocation;
		NewNode.FromFloorLocation = UTIL_FindFloor(FlightNode.FromLocation);
		NewNode.ToFloorLocation = UTIL_FindFloor(FlightNode.ToLocation);
		NewNode.ToLocation = FlightNode.ToLocation;
		NewNode.ToNavMeshLocation = FlightNode.ToLocation;
		NewNode.MovementArea = (FlightNode.bCrouch)
			? EAINavArea::NAV_AREA_CROUCH
			: EAINavArea::NAV_AREA_WALK;
		NewNode.MovementFlag = UTIL_IsPointInSwimArea(NewNode.ToLocation)
			? EAINavMovementFlag::NAV_FLAG_SWIM
			: EAINavMovementFlag::NAV_FLAG_FLY;

		if (FlightNode.IsLink())
		{
			NewNode.MovementFlag = FlightNode.LinkFlags;
			NewNode.MovementObject = AINAV_GetMovementObjectForPathNode(NavProfile, &NewNode);
		}

		ResultPath->FlightPathNodes.push_back(NewNode);
	}

	return true;
}

int32 AINAV_FindCoarsePathClosestToPoint(const NavAgentProfile* NavProfile, const Vector FromLocation, const Vector ToLocation, dtPolyRef* PolyPath, int32 MaxPathSize)
{
	if (!PolyPath || !NavProfile || !NavProfile->IsValid()) { return false; }

	if (vEquals(FromLocation, ToLocation)) { return false; }

	NavMesh* FoundMesh = AIMESH_GetNavMeshAtIndex(NavProfile->MeshIndex);

	if (!FoundMesh) { return false; }

	const dtQueryFilter* m_navFilter = &NavProfile->Filters;

	Vector FromFloorLocation = AINAV_AdjustPointForPathfinding(NavProfile, FromLocation);
	Vector ToFloorLocation = AINAV_AdjustPointForPathfinding(NavProfile, ToLocation);

	float dtStartPos[3];
	UTIL_VecGoldSrcToDetour(FromFloorLocation, dtStartPos);

	float dtEndPos[3];
	UTIL_VecGoldSrcToDetour(ToFloorLocation, dtEndPos);

	dtStatus status = DT_FAILURE;
	dtPolyRef dtStartPoly = 0;
	float dtStartNearest[3] = { 0.0f, 0.0f, 0.0f };
	dtPolyRef dtEndPoly = 0;
	float dtEndNearest[3] = { 0.0f, 0.0f, 0.0f };
	int nPathCount = 0;

	// find the start polygon
	status = FoundMesh->NavQueryRef->findNearestPoly(dtStartPos, dtDefaultProjectionExtents, m_navFilter, &dtStartPoly, dtStartNearest);

	if (dtStatusFailed(status))
	{
		return 0; // couldn't find a polygon
	}

	// find the end polygon
	status = FoundMesh->NavQueryRef->findNearestPoly(dtEndPos, dtDefaultProjectionExtents, m_navFilter, &dtEndPoly, dtEndNearest);

	if (dtStatusFailed(status))
	{
		return 0; // couldn't find a polygon
	}

	status = FoundMesh->NavQueryRef->findPath(dtStartPoly, dtEndPoly, dtStartNearest, dtEndNearest, m_navFilter, PolyPath, &nPathCount, MaxPathSize);

	if (dtStatusFailed(status) || nPathCount == 0)
	{
		return 0; // couldn't find a polygon
	}

	return nPathCount;
}

static bool AINAV_FindGroundPathClosestToPoint(const NavAgentProfile* NavProfile, const Vector FromLocation, const Vector ToLocation, AvHAIPath* ResultPath, float MaxAcceptableDistance)
{
	ResultPath->Clear();

	if (!NavProfile || !NavProfile->IsValid()) { return false; }

	if (vEquals(FromLocation, ToLocation)) { return false; }

	// First check: if we're swimming, see if we can just swim directly to it!
	if (UTIL_IsPointInSwimArea(FromLocation) && UTIL_IsPointInSwimArea(ToLocation))
	{
		TraceResult Hit;

		UTIL_TraceHull(FromLocation, ToLocation, ignore_monsters, head_hull, nullptr, &Hit);

		if (!Hit.fStartSolid && !Hit.fAllSolid)
		{
			if (Hit.flFraction >= 1.0f || vDist3DSq(Hit.vecEndPos, ToLocation) < sqrf(MaxAcceptableDistance))
			{
				AvHAIPathNode StartPoint;
				StartPoint.FromLocation = FromLocation;
				StartPoint.FromFloorLocation = UTIL_FindFloor(FromLocation);
				StartPoint.ToLocation = ToLocation;
				StartPoint.ToFloorLocation = UTIL_FindFloor(ToLocation);
				StartPoint.MovementArea = EAINavArea::NAV_AREA_WALK;
				StartPoint.MovementFlag = EAINavMovementFlag::NAV_FLAG_SWIM;

				ResultPath->PathNodes.push_back(StartPoint);
				ResultPath->DesiredDestination = ToLocation;
				ResultPath->UsedNavMesh = NavProfile->MeshIndex;
				ResultPath->GeneratedWithProfile = *NavProfile;

				return true;
			}
		}
	}

	NavMesh* FoundMesh = AIMESH_GetNavMeshAtIndex(NavProfile->MeshIndex);

	if (!FoundMesh) { return false; }

	const dtQueryFilter* m_navFilter = &NavProfile->Filters;

	Vector FromFloorLocation = AINAV_FindNewPathStartPoint(NavProfile, ResultPath, FromLocation, ToLocation);

	Vector ToFloorLocation = AINAV_AdjustPointForPathfinding(NavProfile, ToLocation);

	if (UTIL_IsPointInSwimArea(ToLocation))
	{
		TraceResult Hit;

		UTIL_TraceLine(ToLocation, ToLocation - Vector(0.0f, 0.0f, 1000.0f), ignore_monsters, nullptr, &Hit);

		if (Hit.flFraction < 1.0f)
		{
			ToFloorLocation = Hit.vecEndPos;
		}
	}

	float dtStartPos[3] = { 0.0f, 0.0f, 0.0f };
	UTIL_VecGoldSrcToDetour(FromFloorLocation, dtStartPos);

	float dtEndPos[3] = { 0.0f, 0.0f, 0.0f };
	UTIL_VecGoldSrcToDetour(ToFloorLocation, dtEndPos);

	dtStatus status = DT_FAILURE;
	dtPolyRef dtStartPoly = 0;
	float dtStartNearest[3] = { 0.0f, 0.0f, 0.0f };
	dtPolyRef dtEndPoly = 0;
	float dtEndNearest[3] = { 0.0f, 0.0f, 0.0f };
	dtPolyRef dtPolyPath[MAX_PATH_POLY];
	dtPolyRef dtStraightPolyPath[MAX_AI_PATH_SIZE];
	int nPathCount = 0;
	float dtStraightPath[MAX_AI_PATH_SIZE * 3];
	unsigned char dtStraightPathFlags[MAX_AI_PATH_SIZE];
	std::memset(dtStraightPathFlags, 0, sizeof(dtStraightPathFlags));
	int nVertCount = 0;

	// find the start polygon
	status = FoundMesh->NavQueryRef->findNearestPoly(dtStartPos, dtDefaultProjectionExtents, m_navFilter, &dtStartPoly, dtStartNearest);
	if (dtStatusFailed(status))
	{
		return false; // couldn't find a polygon
	}

	// find the end polygon
	status = FoundMesh->NavQueryRef->findNearestPoly(dtEndPos, dtDefaultProjectionExtents, m_navFilter, &dtEndPoly, dtEndNearest);
	if (dtStatusFailed(status))
	{
		return false; // couldn't find a polygon
	}

	status = FoundMesh->NavQueryRef->findPath(dtStartPoly, dtEndPoly, dtStartNearest, dtEndNearest, m_navFilter, dtPolyPath, &nPathCount, MAX_PATH_POLY);

	if (dtStatusFailed(status) || nPathCount == 0)
	{
		return false; // couldn't find a polygon
	}

	if (dtPolyPath[nPathCount - 1] != dtEndPoly)
	{
		float epos[3] = { 0.0f, 0.0f, 0.0f };
		dtVcopy(epos, dtEndNearest);

		FoundMesh->NavQueryRef->closestPointOnPoly(dtPolyPath[nPathCount - 1], dtEndNearest, epos, 0);

		if (dtVdistSqr(dtEndNearest, epos) > sqrf(MaxAcceptableDistance))
		{
			if (!UTIL_IsPointInSwimArea(ToLocation))
			{
				return false;
			}
			else
			{
				TraceResult Hit;
				Vector StartTrace = Vector(epos[0], -epos[2], epos[1] + 5.0f);
				UTIL_TraceLine(StartTrace, ToLocation, ignore_monsters, nullptr, &Hit);

				if (Hit.fAllSolid || (Hit.flFraction < 1.0f && vDist3DSq(Hit.vecEndPos, ToLocation) > sqrf(MaxAcceptableDistance)))
				{
					return false;
				}
				else
				{
					dtVcopy(dtEndNearest, epos);
				}
			}
		}
		else
		{
			dtVcopy(dtEndNearest, epos);
		}
	}

	status = FoundMesh->NavQueryRef->findStraightPath(dtStartNearest, dtEndNearest, dtPolyPath, nPathCount, dtStraightPath, dtStraightPathFlags, dtStraightPolyPath, &nVertCount, MAX_AI_PATH_SIZE, DT_STRAIGHTPATH_AREA_CROSSINGS);

	if (dtStatusFailed(status))
	{
		return false; // couldn't create a path
	}

	if (nVertCount == 0)
	{
		return false; // couldn't find a path
	}

	unsigned int dtCurrPoly = dtStartPoly;
	unsigned int dtCurrFlags = 0;
	unsigned char dtCurrArea = 0;

	FoundMesh->NavMeshRef->getPolyFlags(dtStraightPolyPath[0], &dtCurrFlags);
	FoundMesh->NavMeshRef->getPolyArea(dtStraightPolyPath[0], &dtCurrArea);

	EAINavMovementFlag CurrFlags = static_cast<EAINavMovementFlag>(dtCurrFlags);
	EAINavArea CurrArea = static_cast<EAINavArea>(dtCurrArea);

	// At this point we have our path.  Copy it to the path store
	int nIndex = 0;
	TraceResult hit;

	ResultPath->RequiredMoveFlags = EAINavMovementFlag::NAV_FLAG_NONE;

	const Vector StandingOffset = UTIL_GetHullOffsetFromFloor(NavProfile->AgentStandHullIndex);
	const Vector CrouchingOffset = UTIL_GetHullOffsetFromFloor(NavProfile->AgentCrouchHullIndex);

	Vector NodeFromNavLocation = FromFloorLocation;
	Vector NodeFromFloorLocation = UTIL_FindFloor(NodeFromNavLocation);
	Vector NodeFromLocation = (EnumHasAnyFlags(CurrFlags, EAINavMovementFlag::NAV_FLAG_CROUCH))
		? NodeFromFloorLocation + CrouchingOffset
		: NodeFromFloorLocation + StandingOffset;

	for (int nVert = 0; nVert < nVertCount; nVert++)
	{
		AvHAIPathNode NextPathNode;

		NextPathNode.FromNavMeshLocation = NodeFromNavLocation;
		NextPathNode.FromFloorLocation = NodeFromFloorLocation;
		NextPathNode.FromLocation = NodeFromLocation;

		NextPathNode.ToNavMeshLocation.x = dtStraightPath[nIndex++];
		NextPathNode.ToNavMeshLocation.z = dtStraightPath[nIndex++];
		NextPathNode.ToNavMeshLocation.y = -dtStraightPath[nIndex++];

		NextPathNode.ToFloorLocation = UTIL_FindFloor(NextPathNode.ToNavMeshLocation);

		dtPolyRef NearestPoly = AIMESH_GetNearestPolyOnNavMesh(NavProfile, NextPathNode.ToNavMeshLocation);
		EAINavArea GeneralMoveArea = CurrArea;

		if (NearestPoly > 0)
		{
			unsigned char dtFoundArea = 0;
			FoundMesh->NavMeshRef->getPolyArea(NearestPoly, &dtFoundArea);

			GeneralMoveArea = static_cast<EAINavArea>(dtFoundArea);
		}

		NextPathNode.ToLocation = (GeneralMoveArea == EAINavArea::NAV_AREA_CROUCH)
			? NextPathNode.ToFloorLocation + CrouchingOffset
			: NextPathNode.ToFloorLocation + StandingOffset;

		EnumAddFlags(ResultPath->RequiredMoveFlags, CurrFlags);

		// End alignment to floor

		// For ladders and wall climbing, calculate the climb height needed to complete the move.
		// This what allows bots to climb over railings without having to explicitly place nav points on the railing itself
		NextPathNode.RequiredClimbZ = NextPathNode.ToLocation.z;

		if (EnumHasAnyFlags(CurrFlags, EAINavMovementFlag::NAV_FLAG_LADDER) || EnumHasAnyFlags(CurrFlags, EAINavMovementFlag::NAV_FLAG_WALLCLIMB))
		{
			const Vector FromLocation = (ResultPath->PathNodes.size() > 0) ? ResultPath->PathNodes.back().ToLocation : NodeFromLocation;
			const float NewRequiredZ = AINAV_FindZHeightForClimb(FromLocation, NextPathNode.ToLocation, head_hull);

			NextPathNode.RequiredClimbZ = fmaxf(NewRequiredZ, NextPathNode.ToLocation.z);

			if (EnumHasAnyFlags(CurrFlags, EAINavMovementFlag::NAV_FLAG_LADDER))
			{
				NextPathNode.RequiredClimbZ += 5.0f;
			}
		}
		else
		{
			NextPathNode.RequiredClimbZ = NextPathNode.ToLocation.z;
		}

		NextPathNode.MovementFlag = CurrFlags;
		NextPathNode.MovementArea = CurrArea;
		NextPathNode.FromMeshPoly = dtCurrPoly;
		NextPathNode.ToMeshPoly = dtStraightPolyPath[nVert];

		FoundMesh->NavMeshRef->getPolyFlags(dtStraightPolyPath[nVert], &dtCurrFlags);
		FoundMesh->NavMeshRef->getPolyArea(dtStraightPolyPath[nVert], &dtCurrArea);

		dtCurrPoly = NextPathNode.ToMeshPoly;
		CurrFlags = static_cast<EAINavMovementFlag>(dtCurrFlags);
		CurrArea = static_cast<EAINavArea>(dtCurrArea);

		NodeFromLocation = NextPathNode.ToLocation;

		NodeFromNavLocation = NextPathNode.ToNavMeshLocation;
		NodeFromLocation = NextPathNode.ToLocation;
		NodeFromFloorLocation = NextPathNode.ToFloorLocation;

		NextPathNode.MovementObject = AINAV_GetMovementObjectForPathNode(NavProfile, &NextPathNode);

		ResultPath->PathNodes.push_back(NextPathNode);
	}

	if (UTIL_IsPointInSwimArea(ToLocation))
	{
		AvHAIPathNode FinalSwimBit;
		FinalSwimBit.MovementArea = EAINavArea::NAV_AREA_WALK;
		FinalSwimBit.MovementFlag = EAINavMovementFlag::NAV_FLAG_SWIM;
		FinalSwimBit.FromLocation = ResultPath->PathNodes.back().ToLocation;
		FinalSwimBit.ToLocation = ToLocation;
		FinalSwimBit.FromFloorLocation = UTIL_FindFloor(FinalSwimBit.FromLocation);
		FinalSwimBit.ToFloorLocation = UTIL_FindFloor(FinalSwimBit.ToLocation);

		ResultPath->PathNodes.push_back(FinalSwimBit);
	}

	for (int32 i = 0; i < ResultPath->GetPathSize() - 1; i++)
	{
		AvHAIPathNode* CurrentNode = ResultPath->GetNodeAtIndex_Mutable(i);
		AvHAIPathNode* NextNode = ResultPath->GetNodeAtIndex_Mutable(i + 1);

		const EAINavMovementFlag AdjustFlags = (EAINavMovementFlag::NAV_FLAG_WALK | EAINavMovementFlag::NAV_FLAG_CROUCH);

		if (!CurrentNode->HasMovementFlag(AdjustFlags)) { continue; }
		if (!NextNode || !NextNode->HasMovementFlag(AdjustFlags)) { continue; }

		const float CurrentZ = CurrentNode->ToLocation.z;
		CurrentNode->ToLocation = AIMESH_AdjustPointAwayFromNavWall(NavProfile, CurrentNode->ToLocation, NextNode->ToLocation, 56.0f);

		CurrentNode->ToLocation.z = CurrentZ;
		NextNode->FromLocation = CurrentNode->ToLocation;
	}

	ResultPath->DesiredDestination = ToLocation;
	ResultPath->UsedNavMesh = NavProfile->MeshIndex;
	ResultPath->GeneratedWithProfile = *NavProfile;

	return true;
}

// Finds a path which flies the whole way, without needing the nav mesh. ResultPath isn't changed if there isn't one
static bool AINAV_FindDirectFlightPath(const NavAgentProfile* NavProfile, const Vector& FromLocation, const Vector& ToLocation, AvHAIPath* ResultPath, float MaxAcceptableDistance)
{
	if (vEquals(FromLocation, ToLocation)) { return false; }

	Vector FlightDestination = ZERO_VECTOR;

	if (!AINAV_GetFlightDestination(NavProfile, ToLocation, MaxAcceptableDistance, FlightDestination)) { return false; }

	AvHAIPathList FlightNodes;

	if (!AINAV_AppendFlightPath(*NavProfile, FromLocation, FlightDestination, FlightNodes) || FlightNodes.empty()) { return false; }

	ResultPath->Clear();
	ResultPath->PathNodes = std::move(FlightNodes);
	ResultPath->DesiredDestination = ToLocation;
	ResultPath->UsedNavMesh = NavProfile->MeshIndex;
	ResultPath->GeneratedWithProfile = *NavProfile;

	// This is already a flight path, so there's no need for GenerateFlightPath to do it again
	ResultPath->bTriedGeneratingFlightPath = true;
	ResultPath->bGeneratedFlightPath = true;
	ResultPath->FlightObstacleRevision = AIFLIGHT_GetObstacleRevision();

	return true;
}

bool AINAV_FindPathClosestToPoint(const NavAgentProfile* NavProfile, const Vector FromLocation, const Vector ToLocation, AvHAIPath* ResultPath, float MaxAcceptableDistance)
{
	if (!AINAV_ShouldUseFlightGraph(NavProfile)) { return AINAV_FindGroundPathClosestToPoint(NavProfile, FromLocation, ToLocation, ResultPath, MaxAcceptableDistance); }

	if (AINAV_FindDirectFlightPath(NavProfile, FromLocation, ToLocation, ResultPath, MaxAcceptableDistance)) { return true; }

	// Don't leave the old path behind, in case someone tries to follow it
	ResultPath->Clear();
	return false;
}

// Finds the highest valid aerial position above TargetPoint (up to MaxHeight)
// that has clear ceiling space and clean head_hull LOS from TraceFrom.
Vector AINAV_FindHighestSuccessfulTracePoint(
	const Vector& TraceFrom,
	const Vector& TargetPoint,
	const Vector& NextPoint,
	const float IterationStep = 10.0f,
	const float MinIdealHeight = 50.0f,
	const float MaxHeight = 200.0f)
{
	Vector CurrentHighest = ZERO_VECTOR;
	bool bFoundInitialPoint = false;

	int NumIterations = static_cast<int>(ceilf(MaxHeight / IterationStep));
	Vector CurrentTarget = TargetPoint;

	// Nudge the upward ceiling check slightly off the floor so it doesn't start in solid
	Vector CeilingTraceStart = TargetPoint + Vector(0.0f, 0.0f, 2.0f);

	for (int i = 0; i <= NumIterations; ++i)
	{
		const float AddedHeight = CurrentTarget.z - TargetPoint.z;

		// 1. Ensure there is no solid ceiling/brush between the floor node and CurrentTarget
		if (i > 0 && !UTIL_QuickTrace(nullptr, CeilingTraceStart, CurrentTarget))
		{
			break;
		}

		// 2. Check if the Lerk's hull can fly directly from TraceFrom to CurrentTarget
		if (!UTIL_QuickHullTrace(nullptr, TraceFrom, CurrentTarget, head_hull, false))
		{
			// If we already found a valid height earlier and just hit a doorframe/ceiling overhang, stop climbing
			if (bFoundInitialPoint)
			{
				break;
			}
		}
		else
		{
			bFoundInitialPoint = true;

			// Prefer points that also maintain clean LOS to the following segment (NextPoint),
			// or accept if we've reached at least MinIdealHeight and no NextPoint constraint fails.
			bool bClearToNext = vIsZero(NextPoint) || UTIL_QuickHullTrace(nullptr, CurrentTarget, NextPoint, head_hull, false);

			if (bClearToNext || AddedHeight >= MinIdealHeight)
			{
				CurrentHighest = CurrentTarget;
			}
		}

		CurrentTarget.z += IterationStep;
	}

	return CurrentHighest;
}

void AINAV_AdjustPathForFlight(AvHAIPath* Path)
{
	if (!Path || Path->PathNodes.size() <= 1) { return; }

	AvHAIPathList& InputPath = Path->PathNodes;

	AvHAIPathList RefinedPath;
	RefinedPath.reserve(InputPath.size());

	Vector PrevLoc = InputPath.front().FromLocation;

	for (size_t i = 0; i < InputPath.size(); ++i)
	{
		const AvHAIPathNode& CurrNode = InputPath[i];

		// Do not elevate or shortcut across crouch segments (vents/low ducts) or the final destination segment
		bool bIsCrouch = (CurrNode.HasMovementFlag(EAINavMovementFlag::NAV_FLAG_CROUCH));
		bool bIsLastNode = (i + 1 >= InputPath.size());

		if (bIsCrouch || bIsLastNode)
		{
			AvHAIPathNode NewNode = CurrNode;
			NewNode.FromLocation = PrevLoc;
			PrevLoc = NewNode.ToLocation;
			NewNode.MovementFlag = EAINavMovementFlag::NAV_FLAG_FLY;
			RefinedPath.push_back(NewNode);
			continue;
		}

		Vector SegDelta = CurrNode.ToLocation - PrevLoc;
		float Dist = SegDelta.Length();
		Vector Dir = (Dist > 0.01f) ? (SegDelta / Dist) : ZERO_VECTOR;
		float StepSize = Dist * 0.1f;

		// Find the furthest look-ahead node (up to MaxLookAheadNodes) before hitting a crouch/vent section or end of path
		size_t MaxLookAheadIdx = i + 1;
		int NodesLookedAhead = 0;

		while (NodesLookedAhead < 10 && (MaxLookAheadIdx + 1) < InputPath.size())
		{
			// Stop look-ahead before entering a crouch/vent segment so we don't skip past the vent entrance
			if (InputPath[MaxLookAheadIdx].MovementFlag == EAINavMovementFlag::NAV_FLAG_CROUCH ||
				InputPath[MaxLookAheadIdx + 1].MovementFlag == EAINavMovementFlag::NAV_FLAG_CROUCH)
			{
				break;
			}

			MaxLookAheadIdx++;
			NodesLookedAhead++;
		}

		bool bSkippedAhead = false;

		// Work backwards from the furthest look-ahead node to take the longest safe shortcut
		for (size_t TargetIdx = MaxLookAheadIdx; TargetIdx > i + 1; --TargetIdx)
		{
			const AvHAIPathNode& TargetNode = InputPath[TargetIdx];

			Vector TracePoint = ZERO_VECTOR;
			Vector TraceFrom = PrevLoc;
			int BestStep = 0;

			// Slide along the current segment (0% to 90%) to find the earliest takeoff point with clear LOS
			for (int CurrStep = 0; CurrStep < 10; ++CurrStep)
			{
				// Nudge +10 units in Z so head_hull doesn't scrape the floor at takeoff
				TraceFrom = (PrevLoc + Vector(0.0f, 0.0f, 10.0f)) + (Dir * (StepSize * CurrStep));

				TracePoint = AINAV_FindHighestSuccessfulTracePoint(
					TraceFrom,
					TargetNode.FromLocation,
					TargetNode.ToLocation,
					10.0f,          // IterationStep (10 units is 2x faster than 5 units with same accuracy)
					50.0f          // MinIdealHeight
				);

				if (!vIsZero(TracePoint))
				{
					BestStep = CurrStep;
					break;
				}
			}

			if (!vIsZero(TracePoint))
			{
				// Only emit a takeoff stub segment if we actually moved forward along the current segment
				if (BestStep > 0 && vDist3D(PrevLoc, TraceFrom) > 8.0f)
				{
					AvHAIPathNode StubNode = CurrNode;
					StubNode.FromLocation = PrevLoc;
					StubNode.ToLocation = TraceFrom;
					StubNode.MovementFlag = EAINavMovementFlag::NAV_FLAG_WALK;
					PrevLoc = StubNode.ToLocation;
					StubNode.MovementFlag = EAINavMovementFlag::NAV_FLAG_FLY;
					RefinedPath.push_back(StubNode);
				}

				// Emit the elevated shortcut flight segment directly to TracePoint
				AvHAIPathNode ShortcutNode = CurrNode;
				ShortcutNode.FromLocation = PrevLoc;
				ShortcutNode.ToLocation = TracePoint;
				ShortcutNode.ToFloorLocation = TargetNode.FromFloorLocation;
				ShortcutNode.ToNavMeshLocation = TargetNode.FromNavMeshLocation;
				ShortcutNode.ToMeshPoly = TargetNode.FromMeshPoly;
				ShortcutNode.MovementFlag = EAINavMovementFlag::NAV_FLAG_WALK;
				ShortcutNode.RequiredClimbZ = 0.0f;

				PrevLoc = ShortcutNode.ToLocation;
				ShortcutNode.MovementFlag = EAINavMovementFlag::NAV_FLAG_FLY;
				RefinedPath.push_back(ShortcutNode);

				// Advance outer loop so the next iteration processes TargetNode starting from TracePoint
				i = TargetIdx - 1;
				bSkippedAhead = true;
				break;
			}
		}

		// If no multi-node shortcut was possible, still try to elevate the end of the current single segment
		if (!bSkippedAhead)
		{
			Vector NextPt = (i + 1 < InputPath.size()) ? InputPath[i + 1].ToLocation : ZERO_VECTOR;
			Vector ElevatedTo = AINAV_FindHighestSuccessfulTracePoint(
				PrevLoc + Vector(0.0f, 0.0f, 10.0f),
				CurrNode.ToLocation,
				NextPt,
				10.0f,
				30.0f
			);

			AvHAIPathNode NewNode = CurrNode;
			NewNode.FromLocation = PrevLoc;
			if (!vIsZero(ElevatedTo))
			{
				NewNode.ToLocation = ElevatedTo;
				NewNode.MovementFlag = EAINavMovementFlag::NAV_FLAG_WALK;
				NewNode.RequiredClimbZ = 0.0f;
			}

			PrevLoc = NewNode.ToLocation;
			NewNode.MovementFlag = EAINavMovementFlag::NAV_FLAG_FLY;
			RefinedPath.push_back(NewNode);
		}
	}

	Path->PathNodes = std::move(RefinedPath);
	Path->CurrentNodeIndex = 0;
}

edict_t* AINAV_GetMovementObjectForPathNode(const NavAgentProfile* NavProfile, AvHAIPathNode* PathNode)
{
	if (!NavProfile || !PathNode || !PathNode->IsValidMove()) { return nullptr; }

	switch (PathNode->MovementFlag)
	{
		case EAINavMovementFlag::NAV_FLAG_PLATFORM:
		{
			const DynamicMapObjectHandle PlatformHandle = AIMAP_GetClosestPlatformToPoints(NavProfile, PathNode->FromLocation, PathNode->ToLocation);

			const DynamicMapObject* Platform = PlatformHandle.GetObjectRef();

			return (Platform) ? Platform->Edict : nullptr;
		}
		break;

		case EAINavMovementFlag::NAV_FLAG_PHASEGATE_TEAM1:
		case EAINavMovementFlag::NAV_FLAG_PHASEGATE_TEAM2:
		{
			const AvHTeamNumber StructureTeam = (PathNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_PHASEGATE_TEAM1))
				? GetGameRules()->GetTeamA()->GetTeamNumber()
				: GetGameRules()->GetTeamB()->GetTeamNumber();

			StructureSearchFilter PGFilter;
			PGFilter.DeployableTeam = StructureTeam;
			PGFilter.DeployableTypes = EAIStructureType::STRUCTURE_MARINE_PHASEGATE;
			PGFilter.IncludeStatusFlags = EAIStructureStatus::STRUCTURE_STATUS_COMPLETED;
			PGFilter.ExcludeStatusFlags = EAIStructureStatus::STRUCTURE_STATUS_RECYCLING;
			PGFilter.MaxSearchRadius = UTIL_MetresToGoldSrcUnits(5.0f);

			const AvHAIBuildableStructure* MatchingPhaseGate = AITAC_FindSingleMatchingStructure(PathNode->FromLocation, &PGFilter, EAIStructureSortType::FIND_STRUCTURE_NEAREST);

			return (MatchingPhaseGate && MatchingPhaseGate->IsValid()) ? MatchingPhaseGate->Edict : nullptr;
		}
		break;

		default:
			return nullptr;
	}
}

Vector AINAV_FindNewPathStartPoint(const NavAgentProfile* NavProfile, const AvHAIPath* ExistingPath, const Vector& DesiredStartPoint, const Vector& Destination)
{
	if (!NavProfile || !NavProfile->IsValid()) { return ZERO_VECTOR; }

	const Vector FloorLocation = UTIL_FindFloor(DesiredStartPoint);

	if (UTIL_IsPointInSwimArea(DesiredStartPoint))
	{
		return FloorLocation;
	}

	Vector Result = AINAV_AdjustPointForPathfinding(NavProfile, FloorLocation);

	// If the bot currently has a path, then let's calculate the navigation from the "from" point rather than our exact position right now
	if (ExistingPath && ExistingPath->IsValidPath())
	{
		const AvHAIPathNode* CurrentPathNode = ExistingPath->GetCurrentPathNode();

		if (CurrentPathNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_WALK))
		{
			bool bFromReachable = AINAV_IsPointDirectlyReachable(NavProfile, FloorLocation, CurrentPathNode->ToLocation);
			bool bToReachable = AINAV_IsPointDirectlyReachable(NavProfile, FloorLocation, CurrentPathNode->FromLocation);

			if (bFromReachable && bToReachable)
			{
				return FloorLocation;
			}
			else if (bFromReachable)
			{
				return CurrentPathNode->FromLocation;
			}
			else if (bToReachable)
			{
				return CurrentPathNode->ToLocation;
			}
		}
	}

	// Add a slight bias towards trying to move forward if on a railing or other narrow bit of navigable terrain
	// rather than potentially dropping back off it the wrong way
	Vector GeneralDir = vGetNormalized2D(Destination - FloorLocation);
	Vector CheckLocation = Result + (GeneralDir * 16.0f);

	Vector AdjustedCheckLocation = AINAV_AdjustPointForPathfinding(NavProfile, CheckLocation);

	if (!vIsZero(AdjustedCheckLocation))
	{
		Result = AdjustedCheckLocation;
	}

	return Result;
}

float AINAV_FindZHeightForClimb(const Vector ClimbStart, const Vector ClimbEnd, const int HullNum)
{
	TraceResult hit;

	Vector StartTrace = ClimbEnd;
	Vector EndTrace = ClimbStart;
	EndTrace.z = StartTrace.z;

	Vector CurrTraceStart = StartTrace;

	UTIL_TraceHull(StartTrace, EndTrace, ignore_monsters, HullNum, nullptr, &hit);

	if (hit.flFraction >= 1.0f && !hit.fAllSolid && !hit.fStartSolid)
	{
		return StartTrace.z;
	}

	const int32 maxTests = 100;
	int32 testCount = 0;

	while ((hit.flFraction < 1.0f || hit.fStartSolid || hit.fAllSolid) && testCount < maxTests)
	{
		CurrTraceStart.z += 1.0f;
		EndTrace.z = CurrTraceStart.z;
		UTIL_TraceHull(CurrTraceStart, EndTrace, ignore_monsters, HullNum, nullptr, &hit);
		testCount++;
	}

	if (hit.flFraction >= 1.0f && !hit.fStartSolid)
	{
		return CurrTraceStart.z;
	}
	else
	{
		return ClimbEnd.z;
	}
}

bool AINAV_IsOffPathNode(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* PathNode)
{
	if (!NavProfile || !UTIL_IsEdictActive(AIPlayer) || !PathNode || !PathNode->IsValidMove()) { return false; }

	switch (PathNode->MovementFlag)
	{
		case EAINavMovementFlag::NAV_FLAG_WALK:
			return AINAV_IsOffWalkNode(NavProfile, AIPlayer, PathNode);
		case EAINavMovementFlag::NAV_FLAG_LADDER:
			return AINAV_IsOffLadderNode(NavProfile, AIPlayer, PathNode);
		case EAINavMovementFlag::NAV_FLAG_WALLCLIMB:
			return AINAV_IsOffWallClimbNode(NavProfile, AIPlayer, PathNode);
		case EAINavMovementFlag::NAV_FLAG_FALL:
		case EAINavMovementFlag::NAV_FLAG_FATALFALL:
			return AINAV_IsOffFallNode(NavProfile, AIPlayer, PathNode);
		case EAINavMovementFlag::NAV_FLAG_JUMP:
		case EAINavMovementFlag::NAV_FLAG_FATALJUMP:
			return AINAV_IsOffJumpNode(NavProfile, AIPlayer, PathNode);
		case EAINavMovementFlag::NAV_FLAG_PLATFORM:
			return AINAV_IsOffPlatformNode(NavProfile, AIPlayer, PathNode);
		case EAINavMovementFlag::NAV_FLAG_PHASEGATE_TEAM1:
		case EAINavMovementFlag::NAV_FLAG_PHASEGATE_TEAM2:
			return AINAV_IsOffPhaseGateNode(NavProfile, AIPlayer, PathNode);
		case EAINavMovementFlag::NAV_FLAG_TELEPORT:
			return AINAV_IsOffTeleportNode(NavProfile, AIPlayer, PathNode);
		case EAINavMovementFlag::NAV_FLAG_FLY:
		case EAINavMovementFlag::NAV_FLAG_SWIM:
			return AINAV_IsOffFlyNode(NavProfile, AIPlayer, PathNode);
		default:
			return AINAV_IsOffWalkNode(NavProfile, AIPlayer, PathNode);
	}
}

bool AINAV_IsOffWalkNode(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* PathNode)
{
	if (!NavProfile || !UTIL_IsEdictActive(AIPlayer) || !PathNode || !PathNode->IsValidMove()) { return true; }

	if (!IsPlayerOnGround(AIPlayer)) { return false; }

	if (AINAV_IsPointDirectlyReachable(NavProfile, GetPlayerBottomOfCollisionHull(AIPlayer), PathNode->ToLocation)) { return false; }

	Vector NearestPointOnLine = vClosestPointOnLine(PathNode->FromLocation, PathNode->ToLocation, AIPlayer->v.origin);

	if (vPointOverlaps3D(NearestPointOnLine, AIPlayer->v.absmin, AIPlayer->v.absmax)) { return false; }

	if (vDist2DSq(AIPlayer->v.origin, NearestPointOnLine) > sqrf(GetPlayerRadius(AIPlayer) * 3.0f)) { return true; }

	const Vector FloorLocation = UTIL_GetFloorUnderEntity(AIPlayer);

	if (vEquals2D(NearestPointOnLine, PathNode->FromLocation) && !AINAV_IsPointDirectlyReachable(NavProfile, FloorLocation, PathNode->FromLocation)) { return true; }
	if (vEquals2D(NearestPointOnLine, PathNode->ToLocation) && !AINAV_IsPointDirectlyReachable(NavProfile, FloorLocation, PathNode->ToLocation)) { return true; }

	return false;
}

bool AINAV_IsOffFlyNode(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* PathNode)
{
	if (!NavProfile || !UTIL_IsEdictActive(AIPlayer) || !PathNode || !PathNode->IsValidMove()) { return true; }

	const Vector BotLocation = AIPlayer->v.origin;
	const Vector NearestPointOnLine = vClosestPointOnLine(PathNode->FromLocation, PathNode->ToLocation, BotLocation);

	if (vDist3DSq(BotLocation, NearestPointOnLine) < sqrf(32.0f)) { return false; }

	// We've been knocked away from the path, but that doesn't matter if we can still go straight to the end of this move
	TraceResult Hit;
	UTIL_TraceHull(BotLocation, PathNode->ToLocation, ignore_monsters, head_hull, AIPlayer->v.pContainingEntity, &Hit);

	if (!Hit.fStartSolid && Hit.flFraction >= 1.0f) { return false; }

	// A door or lift is only temporarily in the way, so we handle those separately
	const DynamicMapObjectHandle HitObjectHandle = AIMAP_GetDynamicObjectByEdict(Hit.pHit);

	return !HitObjectHandle.IsValid();
}

bool AINAV_IsOffLadderNode(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* PathNode)
{
	if (!NavProfile || !UTIL_IsEdictActive(AIPlayer) || !PathNode || !PathNode->IsValidMove()) { return true; }

	if (IsPlayerOnLadder(AIPlayer)) { return false; }

	if (IsPlayerOnGround(AIPlayer))
	{
		const Vector BotFloorPosition = GetPlayerBottomOfCollisionHull(AIPlayer);

		if (!AINAV_IsPointDirectlyReachable(NavProfile, BotFloorPosition, PathNode->FromLocation)
			&& !AINAV_IsPointDirectlyReachable(NavProfile, BotFloorPosition, PathNode->ToLocation))
		{
			return true;
		}
	}

	return false;
}

// Is this a door, lift etc. which is only temporarily in the way of our fall? If so then we're not off the path, we just need to move the object or wait for it
static bool AINAV_IsTemporaryFallBlockage(const edict_t* HitEdict, const AvHAIPathNode* PathNode)
{
	if (FNullEnt(HitEdict)) { return false; }

	const DynamicMapObjectHandle ObjectHandle = AIMAP_GetDynamicObjectByEdict(HitEdict);

	const DynamicMapObject* Object = ObjectHandle.GetObjectRef();

	if (!Object) { return false; }

	if (Object->State == EAIDynamicMapObjectState::OBJECTSTATE_MOVING || Object->State == EAIDynamicMapObjectState::OBJECTSTATE_PREPARING) { return true; }

	return AIMAP_DoesObjectBlockPathPoint(Object, UTIL_GetCentreOfEntity(Object->Edict), PathNode);
}

bool AINAV_CanContinueFall(const edict_t* AIPlayer, const AvHAIPathNode* PathNode)
{
	if (!UTIL_IsEdictActive(AIPlayer) || !PathNode || !PathNode->IsValidMove()) { return false; }

	const float StepHeight = 18.0f;
	const float FeetHeight = GetPlayerBottomOfCollisionHull(AIPlayer).z;
	const float EndHeight = PathNode->ToFloorLocation.z;

	// We've ended up below where we wanted to land, and we can't fall upwards
	if (FeetHeight < EndHeight - StepHeight) { return false; }

	const Vector BotLocation = AIPlayer->v.origin;
	const Vector MoveDir = vGetNormalized2D(PathNode->ToLocation - BotLocation);
	const float TotalDist = vDist2D(BotLocation, PathNode->ToLocation);

	bool bFoundValidStart = false;

	// Try walking straight towards the end point, since that is what the fall move will do. If that fails, see if we can get further by stepping up
	const float StartOffsets[2] = { 2.0f, StepHeight };

	for (int32 i = 0; i < 2; i++)
	{
		const Vector Start = BotLocation + Vector(0.0f, 0.0f, StartOffsets[i]);

		TraceResult Hit;
		UTIL_TraceHull(Start, Vector(PathNode->ToLocation.x, PathNode->ToLocation.y, Start.z), ignore_monsters, head_hull, AIPlayer->v.pContainingEntity, &Hit);

		if (Hit.fStartSolid) { continue; }

		bFoundValidStart = true;

		if (Hit.flFraction < 1.0f && AINAV_IsTemporaryFallBlockage(Hit.pHit, PathNode)) { return true; }

		const float MaxDist = TotalDist * Hit.flFraction;

		// We're already down at the bottom, so we only need to be able to walk the rest of the way
		if (FeetHeight <= EndHeight + max_ai_jump_height)
		{
			if (TotalDist - MaxDist <= GetPlayerRadius(AIPlayer)) { return true; }

			continue;
		}

		// We're on a ledge or something, or haven't dropped yet. See if there is anywhere ahead of us where we can drop further down
		for (float Dist = 0.0f; Dist <= MaxDist; Dist += 8.0f)
		{
			const Vector DropStart = Start + (MoveDir * Dist);
			const Vector DropEnd = Vector(DropStart.x, DropStart.y, EndHeight + StepHeight);

			UTIL_TraceHull(DropStart, DropEnd, ignore_monsters, head_hull, AIPlayer->v.pContainingEntity, &Hit);

			if (Hit.fStartSolid) { continue; }

			// Offset the head hull size to get the floor height where we'd land. We don't have to make it all the way down, as long as we're making progress
			const float LandingHeight = Hit.vecEndPos.z - 18.0f;

			if (LandingHeight < FeetHeight - StepHeight) { return true; }

			if (Hit.flFraction < 1.0f && AINAV_IsTemporaryFallBlockage(Hit.pHit, PathNode)) { return true; }
		}
	}

	// If we're stuck inside something then a new path isn't going to help, so leave it to the stuck detection to get us out
	return !bFoundValidStart;
}

bool AINAV_IsOffFallNode(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* PathNode)
{
	if (!NavProfile || !UTIL_IsEdictActive(AIPlayer) || !PathNode || !PathNode->IsValidMove()) { return true; }

	// Still falling, so wait and see where we land
	if (!IsPlayerOnGround(AIPlayer)) { return false; }

	// Haven't set off yet, or have just arrived
	if (vPointOverlaps3D(PathNode->FromLocation, AIPlayer->v.absmin, AIPlayer->v.absmax)
		|| vPointOverlaps3D(PathNode->ToLocation, AIPlayer->v.absmin, AIPlayer->v.absmax))
	{
		return false;
	}

	// We're standing on a lift or something that we want to drop past, so let the movement code deal with it
	if (AINAV_IsTemporaryFallBlockage(AIPlayer->v.groundentity, PathNode)) { return false; }

	// Use where our feet actually are rather than tracing for the floor, so we don't confuse the floor underneath a lift with the lift we're standing on
	const Vector FeetLocation = GetPlayerBottomOfCollisionHull(AIPlayer);

	if (AINAV_IsPointDirectlyReachable(NavProfile, FeetLocation, PathNode->FromLocation)
		|| AINAV_IsPointDirectlyReachable(NavProfile, FeetLocation, PathNode->ToLocation))
	{
		return false;
	}

	// We're somewhere we didn't expect, such as on a ledge or on top of a lift. That's only a problem if we can't carry on down from here
	return !AINAV_CanContinueFall(AIPlayer, PathNode);
}

bool AINAV_IsOffJumpNode(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* PathNode)
{
	if (!NavProfile || !UTIL_IsEdictActive(AIPlayer) || !PathNode || !PathNode->IsValidMove()) { return true; }

	if (!IsPlayerOnGround(AIPlayer)) { return false; }

	Vector ClosestPointOnLine = vClosestPointOnLine2D(PathNode->FromLocation, PathNode->ToLocation, AIPlayer->v.origin);

	const Vector BottomOfHull = GetPlayerBottomOfCollisionHull(AIPlayer);

	if (vEquals2D(ClosestPointOnLine, PathNode->FromLocation) || vEquals2D(ClosestPointOnLine, PathNode->ToLocation))
	{
		return (!AINAV_IsPointDirectlyReachable(NavProfile, BottomOfHull, PathNode->FromLocation)
			&& !AINAV_IsPointDirectlyReachable(NavProfile, BottomOfHull, PathNode->ToLocation));
	}

	if (vDist2DSq(AIPlayer->v.origin, ClosestPointOnLine) > sqrf(GetPlayerRadius(AIPlayer) * 2.0f)) { return true; }

	if ((PathNode->ToLocation.z - AIPlayer->v.origin.z) < max_ai_jump_height) { return false; }

	const Vector MoveDir3D = (PathNode->ToLocation - BottomOfHull);

	const Vector MoveDir = Vector(MoveDir3D.x, MoveDir3D.y, 0.0f).Normalize();
	const Vector JustInFrontOfBot = BottomOfHull + (MoveDir * 16.0f);

	if (AINAV_IsPointDirectlyReachable(NavProfile, BottomOfHull, JustInFrontOfBot)) { return true; }

	// TODO: Add a check to see if they are up against a wall which cannot be jumped over
	const Vector NavMeshCheckPoint = Vector(PathNode->ToLocation.x, PathNode->ToLocation.y, AIPlayer->v.origin.z + max_ai_jump_height);

	const Vector ProjectedPoint = AIMESH_ProjectPointToNavmesh(NavProfile, NavMeshCheckPoint, Vector(16.0f, 16.0f, max_ai_jump_height));

	if (vIsZero(ProjectedPoint)) { return false; }

	return (ProjectedPoint.z - AIPlayer->v.origin.z) > max_ai_jump_height;
}

bool AINAV_IsOffPlatformNode(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* PathNode)
{
	if (!NavProfile || !UTIL_IsEdictActive(AIPlayer) || !PathNode || !PathNode->IsValidMove()) { return true; }

	// TODO: Fill this in
	return false;
}

bool AINAV_IsOffPhaseGateNode(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* PathNode)
{
	if (!NavProfile || !UTIL_IsEdictActive(AIPlayer) || !PathNode || !PathNode->IsValidMove()) { return true; }

	if (FNullEnt(PathNode->MovementObject)) { return true; }

	const AvHAIBuildableStructure* StartingPhaseGate = AITAC_GetStructureFromEdict(PathNode->MovementObject);

	if (!StartingPhaseGate || !StartingPhaseGate->IsValid() || StartingPhaseGate->StructureType != EAIStructureType::STRUCTURE_MARINE_PHASEGATE) { return true; }

	if (StartingPhaseGate->Team != (AvHTeamNumber)AIPlayer->v.team) { return true; }

	return StartingPhaseGate->IsRecycling() || !StartingPhaseGate->IsCompleted();
}

bool AINAV_IsOffTeleportNode(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* PathNode)
{
	if (!NavProfile || !UTIL_IsEdictActive(AIPlayer) || !PathNode || !PathNode->IsValidMove()) { return true; }

	// We should always be at one end of the teleporter or the other, and never anywhere in between
	const float MaxDistance = 128.0f;

	return vDist3DSq(AIPlayer->v.origin, PathNode->FromLocation) > sqrf(MaxDistance)
		&& vDist3DSq(AIPlayer->v.origin, PathNode->ToLocation) > sqrf(MaxDistance);
}

bool AINAV_IsOffWallClimbNode(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* PathNode)
{
	if (!NavProfile || !UTIL_IsEdictActive(AIPlayer) || !PathNode || !PathNode->IsValidMove()) { return true; }

	const Vector BotLocation = AIPlayer->v.origin;

	const Vector ClosestPointOnLine = vClosestPointOnLine(PathNode->FromLocation, PathNode->ToLocation, BotLocation);

	// Check if we have somehow overshot the climb and ended up going way past it. This is only if we are at or above the required height for the climb,
	// so under-climbing doesn't result in us flagging a false positive for losing our way
	if (vEquals(ClosestPointOnLine, PathNode->ToLocation))
	{
		if (BotLocation.z >= PathNode->ToLocation.z && vDist3DSq(BotLocation, ClosestPointOnLine) > sqrf(16.0f))
		{
			return true;
		}
	}

	return false;
}

bool AINAV_CheckMapObjectForMovementTasks(const NavAgentProfile* NavProfile, const AvHAIPathNode* ImpactedPathNode, const edict_t* ImpactingObject, AvHAIMoveTask& NewMoveTask)
{
	if (!NavProfile || !NavProfile->IsValid()) { return false; }
	if (!ImpactedPathNode || !ImpactedPathNode->IsValidMove()) { return false; }
	if (!UTIL_IsEdictActive(ImpactingObject)) { return false; }

	const DynamicMapObjectHandle ImpactingObjectRefHandle = AIMAP_GetDynamicObjectByEdict(ImpactingObject);

	const DynamicMapObject* ImpactingObjectRef = ImpactingObjectRefHandle.GetObjectRef();

	if (!ImpactingObjectRef) { return false; }

	if (ImpactedPathNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_PLATFORM))
	{
		return AINAV_CheckPlatformForMovementTasks(NavProfile, ImpactedPathNode, ImpactingObject, NewMoveTask);
	}

	switch (ImpactingObjectRef->Type)
	{
		case EAIDynamicMapObjectType::TRIGGER_BREAK:
		case EAIDynamicMapObjectType::TRIGGER_SHOOT:
			return AINAV_AddBreakMovementTask(NavProfile, ImpactedPathNode->FromLocation, ImpactingObject, ImpactingObject, NewMoveTask, ImpactedPathNode);
		case EAIDynamicMapObjectType::TRIGGER_WELD:
			return AINAV_AddWeldMovementTask(NavProfile, ImpactedPathNode->FromLocation, ImpactingObject, ImpactingObject, NewMoveTask, ImpactedPathNode);
		default:
			break;
	}

	if (ImpactingObjectRef->State != EAIDynamicMapObjectState::OBJECTSTATE_IDLE) { return false; }

	const DynamicMapObjectHandle TriggerHandle = AIMAP_GetBestTriggerForObject(NavProfile, ImpactingObjectRefHandle, ImpactedPathNode->FromLocation);

	const DynamicMapObject* Trigger = TriggerHandle.GetObjectRef();

	if (!Trigger) { return false; }

	return AINAV_AddTriggerMovementTask(NavProfile, ImpactedPathNode->FromLocation, ImpactedPathNode->ToLocation, Trigger->Edict, ImpactingObject, NewMoveTask);
}

bool AINAV_CheckPlatformForMovementTasks(const NavAgentProfile* NavProfile, const AvHAIPathNode* ImpactedPathNode, const edict_t* Platform, AvHAIMoveTask& NewMoveTask)
{
	if (!NavProfile || !ImpactedPathNode || !UTIL_IsEdictActive(Platform)) { return false; }

	const DynamicMapObjectHandle PlatformRefHandle = AIMAP_GetDynamicObjectByEdict(Platform);

	const DynamicMapObject* PlatformRef = PlatformRefHandle.GetObjectRef();

	if (!PlatformRef) { return false; }

	if (!AIMAP_PlatformNeedsActivating(NavProfile, PlatformRefHandle, ImpactedPathNode->FromLocation, ImpactedPathNode->ToLocation)) { return false; }

	DynamicMapObjectStop DesiredEmbarkStop;
	DynamicMapObjectStop DesiredDisembarkStop;

	const bool bFoundStops = AIMAP_GetDesiredPlatformStops(PlatformRefHandle, ImpactedPathNode->FromLocation, ImpactedPathNode->ToLocation, DesiredEmbarkStop, DesiredDisembarkStop);

	if (!bFoundStops) { return false; }

	DynamicMapObjectHandle TriggerHandle = DynamicMapObjectHandle();

	if (vEquals(UTIL_GetCentreOfEntity(Platform), DesiredEmbarkStop.StopLocation, 5.0f))
	{
		TriggerHandle = AIMAP_GetTriggerReachableFromPlatform(PlatformRefHandle, ImpactedPathNode->FromLocation.z + 32.0f);

		if (TriggerHandle.IsValid())
		{
			return false;
		}
	}

	if (!TriggerHandle.IsValid())
	{
		TriggerHandle = AIMAP_GetBestTriggerForObject(NavProfile, PlatformRefHandle, ImpactedPathNode->FromLocation);

		if (TriggerHandle.IsValid())
		{
			const DynamicMapObject* TriggerRef = TriggerHandle.GetObjectRef();

			if (TriggerRef)
			{
				// Do NOT try to use a trigger which is in the way of the platform's next stop, as this will cause the bot to get squished most likely
				if (PlatformRef->State == EAIDynamicMapObjectState::OBJECTSTATE_MOVING)
				{
					if (const DynamicMapObjectStop* NextStop = PlatformRef->GetNextStop())
					{
						const Vector TriggerLocation = AIMAP_GetButtonFloorLocation(NavProfile, ImpactedPathNode->FromLocation, TriggerRef->Edict);

						if (!vIsZero(TriggerLocation))
						{
							const Vector PlatformMinPosition = NextStop->StopLocation - (Platform->v.size * 0.5f);
							const Vector PlatformMaxPosition = NextStop->StopLocation + (Platform->v.size * 0.5f);

							const bool bInTheWay = vPointOverlaps2D(TriggerLocation, PlatformMinPosition, PlatformMaxPosition);

							if (bInTheWay)
							{
								return false;
							}
						}
					}
				}

				return AINAV_AddTriggerMovementTask(NavProfile, ImpactedPathNode->FromLocation, ImpactedPathNode->ToLocation, TriggerRef->Edict, PlatformRef->Edict, NewMoveTask);
			}
		}
	}

	return false;
}

bool AINAV_AddTriggerMovementTask(const NavAgentProfile* NavProfile, const Vector& StartPoint, const Vector& DesiredEndPoint, const edict_t* Trigger, const edict_t* TriggerTarget, AvHAIMoveTask& NewTask)
{
	if (!NavProfile || !NavProfile->IsValid()) { return false; }
	if (!UTIL_IsEdictActive(Trigger)) { return false; }
	if (!UTIL_IsEdictActive(TriggerTarget)) { return false; }

	DynamicMapObjectHandle TriggerRefHandle = AIMAP_GetDynamicObjectByEdict(Trigger);

	if (!TriggerRefHandle.IsValid()) { return false; }

	const DynamicMapObject* TriggerRef = TriggerRefHandle.GetObjectRef();

	if (!TriggerRef) { return false; }

	DynamicMapObjectHandle TriggerTargetRefHandle = AIMAP_GetDynamicObjectByEdict(TriggerTarget);

	const DynamicMapObject* TriggerTargetRef = TriggerTargetRefHandle.GetObjectRef();

	AvHAIPathNode RelevantMoveInfo;

	if (TriggerTargetRef && TriggerTargetRef->IsValid() && TriggerTargetRef->Type == EAIDynamicMapObjectType::MAPOBJECT_TRAIN)
	{
		AvHAIPath TestPath;

		const bool bSuccess = AINAV_FindPathClosestToPoint(NavProfile, StartPoint, DesiredEndPoint, &TestPath, max_ai_use_reach);

		if (bSuccess)
		{
			for (auto PathIt = TestPath.PathNodes.begin(); PathIt != TestPath.PathNodes.end(); PathIt++)
			{
				const AvHAIPathNode* ThisNode = &(*PathIt);

				if (!ThisNode || !ThisNode->IsValidMove()) { continue; }

				if (ThisNode->MovementFlag != EAINavMovementFlag::NAV_FLAG_PLATFORM) { continue; }

				if (ThisNode->MovementObject == TriggerTarget)
				{
					RelevantMoveInfo = *ThisNode;
					break;
				}
			}
		}
	}

	switch (TriggerRef->Type)
	{
		case EAIDynamicMapObjectType::TRIGGER_SHOOT:
		case EAIDynamicMapObjectType::TRIGGER_BREAK:
			return AINAV_AddBreakMovementTask(NavProfile, StartPoint, Trigger, TriggerTarget, NewTask, &RelevantMoveInfo);
			break;
		case EAIDynamicMapObjectType::TRIGGER_TOUCH:
			return AINAV_AddTouchMovementTask(NavProfile, StartPoint, Trigger, TriggerTarget, NewTask, &RelevantMoveInfo);
			break;
		case EAIDynamicMapObjectType::TRIGGER_USE:
			return AINAV_AddUseMovementTask(NavProfile, StartPoint, Trigger, TriggerTarget, NewTask, &RelevantMoveInfo);
			break;
		case EAIDynamicMapObjectType::TRIGGER_WELD:
			return AINAV_AddWeldMovementTask(NavProfile, StartPoint, Trigger, TriggerTarget, NewTask, &RelevantMoveInfo);
			break;
		default:
			return AINAV_AddUseMovementTask(NavProfile, StartPoint, Trigger, TriggerTarget, NewTask, &RelevantMoveInfo);
			break;
	}
}

bool AINAV_AddPickupMovementTask(const NavAgentProfile* NavProfile, const Vector& StartPoint, const edict_t* ThingToPickup, const edict_t* TriggerTarget, AvHAIMoveTask& NewTask, const AvHAIPathNode* RelevantMoveInfo)
{
	if (!NavProfile || !NavProfile->IsValid() || !UTIL_IsEdictActive(ThingToPickup)) { return false; }

	NewTask.Clear();

	NewTask.TaskType = EAIMovementTaskType::MOVE_TASK_PICKUP;
	NewTask.NavProfile = NavProfile;
	NewTask.TaskTarget = ThingToPickup;
	NewTask.TriggerToActivate = (UTIL_IsEdictActive(TriggerTarget)) ? TriggerTarget : nullptr;
	NewTask.TaskStartLocation = StartPoint;
	NewTask.TaskLocation = ThingToPickup->v.origin;

	if (RelevantMoveInfo && RelevantMoveInfo->IsValidMove())
	{
		NewTask.RelatedPathData = *RelevantMoveInfo;
	}

	return true;
}

bool AINAV_AddTouchMovementTask(const NavAgentProfile* NavProfile, const Vector& StartPoint, const edict_t* EntityToTouch, const edict_t* TriggerTarget, AvHAIMoveTask& NewTask, const AvHAIPathNode* RelevantMoveInfo)
{
	if (!NavProfile || !NavProfile->IsValid() || !UTIL_IsEdictActive(EntityToTouch)) { return false; }

	Vector PathEndPoint = ZERO_VECTOR;

	if (!AINAV_IsPointReachable(NavProfile, StartPoint, UTIL_GetCentreOfEntity(EntityToTouch), 200.0f, &PathEndPoint)) { return false; }

	NewTask.Clear();

	NewTask.TaskType = EAIMovementTaskType::MOVE_TASK_TOUCH;
	NewTask.NavProfile = NavProfile;
	NewTask.TaskTarget = EntityToTouch;
	NewTask.TriggerToActivate = (UTIL_IsEdictActive(TriggerTarget)) ? TriggerTarget : nullptr;
	NewTask.TaskStartLocation = StartPoint;
	NewTask.TaskLocation = PathEndPoint;

	if (RelevantMoveInfo && RelevantMoveInfo->IsValidMove())
	{
		NewTask.RelatedPathData = *RelevantMoveInfo;
	}

	return true;
}

bool AINAV_AddBreakMovementTask(const NavAgentProfile* NavProfile, const Vector& StartPoint, const edict_t* EntityToBreak, const edict_t* TriggerTarget, AvHAIMoveTask& NewTask, const AvHAIPathNode* RelevantMoveInfo)
{
	if (!NavProfile || !NavProfile->IsValid() || !UTIL_IsEdictActive(EntityToBreak)) { return false; }

	NewTask.Clear();

	NewTask.TaskType = EAIMovementTaskType::MOVE_TASK_BREAK;
	NewTask.NavProfile = NavProfile;
	NewTask.TaskTarget = EntityToBreak;
	NewTask.TriggerToActivate = (UTIL_IsEdictActive(TriggerTarget)) ? TriggerTarget : nullptr;
	NewTask.TaskStartLocation = StartPoint;
	NewTask.TaskLocation = AIMAP_GetButtonFloorLocation(NavProfile, StartPoint, EntityToBreak);

	if (RelevantMoveInfo && RelevantMoveInfo->IsValidMove())
	{
		NewTask.RelatedPathData = *RelevantMoveInfo;
	}

	return true;
}

bool AINAV_AddObtainWeaponMovementTask(const NavAgentProfile* NavProfile, const Vector& StartPoint, const edict_t* ArmoryEdict, EAIWeaponId DesiredWeaponType, const edict_t* TriggerTarget, AvHAIMoveTask& NewTask, const AvHAIPathNode* RelevantMoveInfo)
{
	if (!NavProfile || !NavProfile->IsValid() || DesiredWeaponType == EAIWeaponId::WEAPON_INVALID) { return false; }

	if (!UTIL_IsEdictActive(ArmoryEdict)) { return false; }

	NewTask.Clear();

	NewTask.TaskType = EAIMovementTaskType::MOVE_TASK_OBTAIN_WEAPON;
	NewTask.NavProfile = NavProfile;
	NewTask.TaskTarget = ArmoryEdict;
	NewTask.TriggerToActivate = (UTIL_IsEdictActive(TriggerTarget)) ? TriggerTarget : nullptr;
	NewTask.TaskStartLocation = StartPoint;
	NewTask.TaskLocation = ArmoryEdict->v.origin;
	NewTask.WeaponToObtain = DesiredWeaponType;

	if (RelevantMoveInfo && RelevantMoveInfo->IsValidMove())
	{
		NewTask.RelatedPathData = *RelevantMoveInfo;
	}

	return true;
}

bool AINAV_AddWeldMovementTask(const NavAgentProfile* NavProfile, const Vector& StartPoint, const edict_t* EntityToWeld, const edict_t* TriggerTarget, AvHAIMoveTask& NewTask, const AvHAIPathNode* RelevantMoveInfo)
{
	if (!NavProfile || !NavProfile->IsValid() || !UTIL_IsEdictActive(EntityToWeld)) { return false; }

	DynamicMapObjectHandle WeldableObjectHandle = AIMAP_GetDynamicObjectByEdict(EntityToWeld);

	if (!WeldableObjectHandle.IsValid()) { return false; }

	NewTask.Clear();

	NewTask.TaskType = EAIMovementTaskType::MOVE_TASK_WELD;
	NewTask.NavProfile = NavProfile;
	NewTask.TaskTarget = EntityToWeld;
	NewTask.TriggerToActivate = (UTIL_IsEdictActive(TriggerTarget)) ? TriggerTarget : nullptr;
	NewTask.TaskStartLocation = StartPoint;
	NewTask.TaskLocation = AIMAP_GetButtonFloorLocation(NavProfile, StartPoint, EntityToWeld);

	if (RelevantMoveInfo && RelevantMoveInfo->IsValidMove())
	{
		NewTask.RelatedPathData = *RelevantMoveInfo;
	}

	return true;
}

bool AINAV_AddUseMovementTask(const NavAgentProfile* NavProfile, const Vector& StartPoint, const edict_t* EntityToUse, const edict_t* TriggerTarget, AvHAIMoveTask& NewTask, const AvHAIPathNode* RelevantMoveInfo)
{
	if (!NavProfile || !NavProfile->IsValid() || !UTIL_IsEdictActive(EntityToUse)) { return false; }

	NewTask.Clear();

	NewTask.TaskType = EAIMovementTaskType::MOVE_TASK_USE;
	NewTask.NavProfile = NavProfile;
	NewTask.TaskTarget = EntityToUse;
	NewTask.TriggerToActivate = (UTIL_IsEdictActive(TriggerTarget)) ? TriggerTarget : nullptr;
	NewTask.TaskStartLocation = StartPoint;
	NewTask.TaskLocation = AIMAP_GetButtonFloorLocation(NavProfile, StartPoint, EntityToUse);

	if (RelevantMoveInfo && RelevantMoveInfo->IsValidMove())
	{
		NewTask.RelatedPathData = *RelevantMoveInfo;
	}

	return true;
}

bool AINAV_AddMoveMovementTask(const NavAgentProfile* NavProfile, const Vector& StartPoint, const Vector& MoveLocation, const edict_t* TriggerTarget, AvHAIMoveTask& NewTask, const AvHAIPathNode* RelevantMoveInfo)
{
 	if (!NavProfile || !NavProfile->IsValid()) { return false; }

	Vector PathEndPoint = ZERO_VECTOR;

	if (!AINAV_IsPointReachable(NavProfile, StartPoint, MoveLocation, 55.0f, &PathEndPoint)) { return false; }

	NewTask.Clear();

	NewTask.TaskType = EAIMovementTaskType::MOVE_TASK_MOVE;
	NewTask.NavProfile = NavProfile;
	NewTask.TaskStartLocation = StartPoint;
	NewTask.TaskLocation = PathEndPoint;

	if (RelevantMoveInfo && RelevantMoveInfo->IsValidMove())
	{
		NewTask.RelatedPathData = *RelevantMoveInfo;
	}

	return true;
}

bool AINAV_IsPathPointComplete(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* CurrentPathNode, const AvHAIPathNode* NextPathNode)
{
	if (!UTIL_IsEdictActive(AIPlayer) || !CurrentPathNode || !CurrentPathNode->IsValidMove()) { return false; }

	EAINavMovementFlag CurrentNavFlag = CurrentPathNode->MovementFlag;
	Vector MoveFrom = CurrentPathNode->FromLocation;
	Vector MoveTo = CurrentPathNode->ToLocation;

	if (UTIL_IsPointInSwimArea(MoveTo))
	{
		Vector ClosestPointToPath = vClosestPointOnLine(MoveFrom, MoveTo, AIPlayer->v.origin);
		bool bAtOrPastDestination = vEquals(ClosestPointToPath, MoveTo, 32.0f);

		return vPointOverlaps3D(MoveTo, AIPlayer->v.absmin, AIPlayer->v.absmax) || bAtOrPastDestination;
	}

	const bool bHasNextPathNode = NextPathNode && NextPathNode->IsValidMove();

	if (bHasNextPathNode)
	{
		// Teleporters work as soon as you touch them, so we could have gone through before reaching the exact point we were aiming for
		if (NextPathNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_TELEPORT)
			&& vDist3DSq(AIPlayer->v.origin, NextPathNode->ToLocation) < sqrf(64.0f)
			&& AINAV_IsTeleportMoveComplete(NavProfile, AIPlayer, NextPathNode, nullptr))
		{
			return true;
		}

		if (NextPathNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_PHASEGATE_TEAM1)
			|| NextPathNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_PHASEGATE_TEAM2))
		{
			if (!FNullEnt(NextPathNode->MovementObject))
			{
				if (IsPlayerInUseRange(AIPlayer, NextPathNode->MovementObject))
				{
					return true;
				}
			}
		}
	}

	switch (CurrentNavFlag)
	{
	case EAINavMovementFlag::NAV_FLAG_WALK:
		return AINAV_IsWalkMoveComplete(NavProfile, AIPlayer, CurrentPathNode, NextPathNode);
	case EAINavMovementFlag::NAV_FLAG_LADDER:
		return AINAV_IsLadderMoveComplete(NavProfile, AIPlayer, CurrentPathNode, NextPathNode);
	case EAINavMovementFlag::NAV_FLAG_FALL:
	case EAINavMovementFlag::NAV_FLAG_FATALFALL:
		return AINAV_IsFallMoveComplete(NavProfile, AIPlayer, CurrentPathNode, NextPathNode);
	case EAINavMovementFlag::NAV_FLAG_JUMP:
	case EAINavMovementFlag::NAV_FLAG_FATALJUMP:
		return AINAV_IsJumpMoveComplete(NavProfile, AIPlayer, CurrentPathNode, NextPathNode);
	case EAINavMovementFlag::NAV_FLAG_PLATFORM:
		return AINAV_IsLiftMoveComplete(NavProfile, AIPlayer, CurrentPathNode, NextPathNode);
	case EAINavMovementFlag::NAV_FLAG_WALLCLIMB:
		return AINAV_IsWallClimbMoveComplete(NavProfile, AIPlayer, CurrentPathNode, NextPathNode);
	case EAINavMovementFlag::NAV_FLAG_PHASEGATE_TEAM1:
	case EAINavMovementFlag::NAV_FLAG_PHASEGATE_TEAM2:
		return AINAV_IsPhaseGateMoveComplete(NavProfile, AIPlayer, CurrentPathNode, NextPathNode);
	case EAINavMovementFlag::NAV_FLAG_TELEPORT:
		return AINAV_IsTeleportMoveComplete(NavProfile, AIPlayer, CurrentPathNode, NextPathNode);
	case EAINavMovementFlag::NAV_FLAG_FLY:
	case EAINavMovementFlag::NAV_FLAG_SWIM:
		return AINAV_IsFlyMoveComplete(NavProfile, AIPlayer, CurrentPathNode, NextPathNode);
	default:
		return AINAV_IsWalkMoveComplete(NavProfile, AIPlayer, CurrentPathNode, NextPathNode);
	}

	return AINAV_IsWalkMoveComplete(NavProfile, AIPlayer, CurrentPathNode, NextPathNode);
}

bool AINAV_IsWalkMoveComplete(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* CurrentPathNode, const AvHAIPathNode* NextPathNode)
{
	if (!NavProfile || !UTIL_IsEdictActive(AIPlayer) || !CurrentPathNode || !CurrentPathNode->IsValidMove()) { return true; }

	const Vector CurrentPosition = UTIL_GetFloorUnderEntity(AIPlayer);

	const Vector PlayerFloorBBMin = CurrentPosition + Vector(AIPlayer->v.mins.x, AIPlayer->v.mins.y, 0.0f);
	const Vector PlayerFloorBBMax = CurrentPosition + Vector(AIPlayer->v.maxs.x, AIPlayer->v.maxs.y, AIPlayer->v.maxs.z - AIPlayer->v.mins.z);

	if (vPointOverlaps3D(CurrentPathNode->ToLocation, PlayerFloorBBMin, PlayerFloorBBMax)) { return true; }

	const Vector PositionInMove = vClosestPointOnLine2D(CurrentPathNode->FromLocation, CurrentPathNode->ToLocation, AIPlayer->v.origin);

	if (vDist2DSq(PositionInMove, CurrentPathNode->ToLocation) > sqrf(GetPlayerRadius(AIPlayer) * 2.0f)) { return false; }

	const bool bHasNextPathNode = (NextPathNode && NextPathNode->IsValidMove());

	if (bHasNextPathNode && !NextPathNode->IsPrecisionMove())
	{
		const bool bNextPointDirectlyReachable = AINAV_IsPointDirectlyReachable(NavProfile, CurrentPosition, NextPathNode->ToLocation, Vector(8.0f, 8.0f, 55.0f));

		if (!bNextPointDirectlyReachable) { return false; }

		if (NextPathNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_WALK)) { return true; }

		TraceResult hit;
		UTIL_TraceHull(AIPlayer->v.origin, NextPathNode->ToLocation, ignore_monsters, head_hull, AIPlayer->v.pContainingEntity, &hit);

		if (hit.flFraction >= 1.0f || vDist3DSq(hit.vecEndPos, NextPathNode->ToLocation) <= sqrf(GetPlayerHeight(AIPlayer, false)))
		{
			return true;
		}
	}

	return false;
}

bool AINAV_IsLadderMoveComplete(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* CurrentPathNode, const AvHAIPathNode* NextPathNode)
{
	if (!NavProfile || !UTIL_IsEdictActive(AIPlayer) || !CurrentPathNode || !CurrentPathNode->IsValidMove()) { return true; }

	bool bIsOnLadder = IsPlayerOnLadder(AIPlayer);

	if (IsPlayerSkulk(AIPlayer))
	{
		// Skulks don't really attach to ladders, so IsPlayerOnLadder only tells us if they're touching one. They could just be standing next to it having finished the climb.
		// When going down there's nothing to detach from, so all that matters is if they've reached the bottom
		const bool bGoingDownLadder = (CurrentPathNode->ToLocation.z < CurrentPathNode->FromLocation.z);

		if (bGoingDownLadder || IsPlayerOnGround(AIPlayer))
		{
			bIsOnLadder = false;
		}
	}

	if (bIsOnLadder) { return false; }

	return vPointOverlaps3D(CurrentPathNode->ToLocation, AIPlayer->v.absmin, AIPlayer->v.absmax);
}

bool AINAV_IsFallMoveComplete(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* CurrentPathNode, const AvHAIPathNode* NextPathNode)
{
	if (!NavProfile || !UTIL_IsEdictActive(AIPlayer) || !CurrentPathNode || !CurrentPathNode->IsValidMove()) { return true; }

	const bool bHasNextPathNode = (NextPathNode && NextPathNode->IsValidMove());

	if (bHasNextPathNode && !NextPathNode->IsPrecisionMove())
	{
		Vector ThisMoveDir = vGetNormalized2D(CurrentPathNode->ToLocation - CurrentPathNode->FromLocation);
		Vector NextMoveDir = vGetNormalized2D(NextPathNode->ToLocation - NextPathNode->FromLocation);

		float MoveDot = vDotProduct2D(ThisMoveDir, NextMoveDir);

		if (MoveDot > 0.0f)
		{
			const Vector FloorPosition = UTIL_GetFloorUnderEntity(AIPlayer);

			if (AINAV_IsPointDirectlyReachable(NavProfile, FloorPosition, NextPathNode->ToLocation, Vector(8.0f, 8.0f, 50.0f)))
			{
				TraceResult hit;
				UTIL_TraceHull(AIPlayer->v.origin, NextPathNode->ToLocation, ignore_monsters, head_hull, AIPlayer->v.pContainingEntity, &hit);

				if (hit.flFraction >= 1.0f || vDist3DSq(hit.vecEndPos, NextPathNode->ToLocation) <= sqrf(GetPlayerHeight(AIPlayer, false)))
				{
					return true;
				}
			}
		}
	}

	return vPointOverlaps3D(CurrentPathNode->ToLocation, AIPlayer->v.absmin, AIPlayer->v.absmax);
}

bool AINAV_IsJumpMoveComplete(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* CurrentPathNode, const AvHAIPathNode* NextPathNode)
{
	if (!NavProfile || !UTIL_IsEdictActive(AIPlayer) || !CurrentPathNode || !CurrentPathNode->IsValidMove()) { return true; }

	const Vector PositionInMove = vClosestPointOnLine2D(CurrentPathNode->FromLocation, CurrentPathNode->ToLocation, AIPlayer->v.origin);

	if (!vEquals2D(PositionInMove, CurrentPathNode->ToLocation, 2.0f)) { return false; }

	const bool bHasNextPathNode = (NextPathNode && NextPathNode->IsValidMove());

	if (bHasNextPathNode && !NextPathNode->IsPrecisionMove())
	{
		Vector ThisMoveDir = vGetNormalized2D(CurrentPathNode->ToLocation - CurrentPathNode->FromLocation);
		Vector NextMoveDir = vGetNormalized2D(NextPathNode->ToLocation - NextPathNode->FromLocation);

		float MoveDot = vDotProduct2D(ThisMoveDir, NextMoveDir);

		if (MoveDot >= 0.0f)
		{
			const Vector FloorPosition = UTIL_GetFloorUnderEntity(AIPlayer);

			if (AINAV_IsPointDirectlyReachable(NavProfile, FloorPosition, NextPathNode->ToLocation, Vector(8.0f, 8.0f, 50.0f)))
			{
				TraceResult hit;
				UTIL_TraceHull(AIPlayer->v.origin, NextPathNode->ToLocation, ignore_monsters, head_hull, AIPlayer->v.pContainingEntity, &hit);

				if (hit.flFraction >= 1.0f || vDist3DSq(hit.vecEndPos, NextPathNode->ToLocation) <= sqrf(GetPlayerHeight(AIPlayer, false)))
				{
					return true;
				}
			}
		}
	}

	return vPointOverlaps3D(CurrentPathNode->ToLocation, AIPlayer->v.absmin, AIPlayer->v.absmax);
}

bool AINAV_IsLiftMoveComplete(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* CurrentPathNode, const AvHAIPathNode* NextPathNode)
{
	if (!NavProfile || !UTIL_IsEdictActive(AIPlayer) || !CurrentPathNode || !CurrentPathNode->IsValidMove()) { return true; }

	return vPointOverlaps3D(CurrentPathNode->ToLocation, AIPlayer->v.absmin, AIPlayer->v.absmax);
}

bool AINAV_IsObstacleMoveComplete(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* CurrentPathNode, const AvHAIPathNode* NextPathNode)
{
	if (!AIPlayer || !CurrentPathNode || !CurrentPathNode->IsValidMove()) { return true; }

	return vPointOverlaps3D(CurrentPathNode->ToLocation, AIPlayer->v.absmin, AIPlayer->v.absmax);
}

bool AINAV_IsPhaseGateMoveComplete(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* CurrentPathNode, const AvHAIPathNode* NextPathNode)
{
	if (!AIPlayer || !CurrentPathNode || !CurrentPathNode->IsValidMove()) { return true; }

	return vPointOverlaps3D(CurrentPathNode->ToLocation, AIPlayer->v.absmin, AIPlayer->v.absmax) || vDist2DSq(AIPlayer->v.origin, CurrentPathNode->ToLocation) < sqrf(32.0f);
}

bool AINAV_IsTeleportMoveComplete(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* CurrentPathNode, const AvHAIPathNode* NextPathNode)
{
	if (!AIPlayer || !CurrentPathNode || !CurrentPathNode->IsValidMove()) { return true; }

	// We start off at the entrance, so if we're closer to the exit then we must have gone through
	return vDist3DSq(AIPlayer->v.origin, CurrentPathNode->ToLocation) < vDist3DSq(AIPlayer->v.origin, CurrentPathNode->FromLocation);
}

bool AINAV_IsFlyMoveComplete(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* CurrentPathNode, const AvHAIPathNode* NextPathNode)
{
	if (!AIPlayer || !CurrentPathNode || !CurrentPathNode->IsValidMove()) { return true; }

	return vDist3DSq(AIPlayer->v.origin, CurrentPathNode->ToLocation) < sqrf(8.0f);
}

bool AINAV_IsWallClimbMoveComplete(const NavAgentProfile* NavProfile, const edict_t* AIPlayer, const AvHAIPathNode* CurrentPathNode, const AvHAIPathNode* NextPathNode)
{
	if (!AIPlayer || !CurrentPathNode || !CurrentPathNode->IsValidMove()) { return true; }

	const Vector CurrentPosition = AIPlayer->v.origin;

	Vector PositionInMove = vClosestPointOnLine2D(CurrentPathNode->FromLocation, CurrentPathNode->ToLocation, CurrentPosition);

	if (!vEquals2D(PositionInMove, CurrentPathNode->ToLocation, 4.0f)) { return false; }

	if (vPointOverlaps3D(CurrentPathNode->ToLocation, AIPlayer->v.absmin, AIPlayer->v.absmax)) { return true; }

	const bool bHasNextPathNode = NextPathNode && NextPathNode->IsValidMove();

	if (!bHasNextPathNode) { return false; }

	const Vector FloorPosition = UTIL_GetFloorUnderEntity(AIPlayer);

	const bool bIsNextPointReachable = AINAV_IsPointDirectlyReachable(NavProfile, FloorPosition, NextPathNode->ToLocation);

	if (!bIsNextPointReachable) { return false; }

	TraceResult hit;
	UTIL_TraceHull(AIPlayer->v.origin, NextPathNode->ToLocation, ignore_monsters, head_hull, AIPlayer->v.pContainingEntity, &hit);

	if (hit.flFraction >= 1.0f || vDist3DSq(hit.vecEndPos, NextPathNode->ToLocation) <= sqrf(GetPlayerHeight(AIPlayer, false)))
	{
		return true;
	}

	return false;
}

AvHPlayer* AINAV_GetPlayerRidingOnBot(const edict_t* AIPlayer)
{
	if (!UTIL_IsEdictActive(AIPlayer)) { return nullptr; }

	PlayerListType PotentialRiders = AIMGR_GetAllActivePlayers();

	for (auto it = PotentialRiders.begin(); it != PotentialRiders.end(); it++)
	{
		AvHPlayer* PotentiallyRidingPlayer = (*it);

		if (!PotentiallyRidingPlayer) { continue; }

		edict_t* PotentialRidingEdict = PotentiallyRidingPlayer->edict();

		if (FNullEnt(PotentialRidingEdict)) { continue; }

		if (PotentialRidingEdict->v.groundentity == AIPlayer)
		{
			return PotentiallyRidingPlayer;
		}
	}

	return nullptr;
}

Vector AINAV_GetLadderMountPoint(const edict_t* MountLadder, const Vector StartPoint)
{
	if (FNullEnt(MountLadder)) { return ZERO_VECTOR; }

	Vector LadderCentre = UTIL_GetCentreOfEntity(MountLadder);

	Vector LadderTop = Vector(LadderCentre.x, LadderCentre.y, MountLadder->v.absmax.z);
	Vector LadderBottom = Vector(LadderCentre.x, LadderCentre.y, MountLadder->v.absmin.z);

	Vector MountPoint = LadderCentre;
	MountPoint.z = clampf(MountPoint.z, LadderBottom.z + 10.0f, LadderTop.z - 10.0f);

	bool bUseXAxis = (MountLadder->v.size.x < MountLadder->v.size.y);

	if (bUseXAxis)
	{
		Vector FirstSamplePoint = LadderCentre;
		FirstSamplePoint.z = clampf(StartPoint.z, LadderBottom.z + 5.0f, LadderTop.z - 5.0f);
		FirstSamplePoint.x = (StartPoint.x > LadderCentre.x) ? MountLadder->v.absmax.x + 24.0f : MountLadder->v.absmin.x - 24.0f;

		Vector SecondSamplePoint = LadderCentre;
		SecondSamplePoint.x = (StartPoint.x > LadderCentre.x) ? MountLadder->v.absmin.x - 24.0f : MountLadder->v.absmax.x + 24.0f;

		float Modifier = (StartPoint.x > LadderCentre.x) ? 1.0f : -1.0f;

		if (UTIL_PointContents(FirstSamplePoint) != CONTENTS_SOLID)
		{
			MountPoint = FirstSamplePoint;
		}
		else if (UTIL_PointContents(SecondSamplePoint) != CONTENTS_SOLID)
		{
			MountPoint = SecondSamplePoint;
		}
	}
	else
	{
		Vector FirstSamplePoint = LadderCentre;
		FirstSamplePoint.z = clampf(StartPoint.z, LadderBottom.z + 5.0f, LadderTop.z - 5.0f);
		FirstSamplePoint.y = (StartPoint.y > LadderCentre.y) ? MountLadder->v.absmax.y + 24.0f : MountLadder->v.absmin.y - 24.0f;

		Vector SecondSamplePoint = LadderCentre;
		SecondSamplePoint.y = (StartPoint.y > LadderCentre.y) ? MountLadder->v.absmin.y - 24.0f : MountLadder->v.absmax.y + 24.0f;

		if (UTIL_PointContents(FirstSamplePoint) != CONTENTS_SOLID)
		{
			MountPoint = FirstSamplePoint;
		}
		else if (UTIL_PointContents(SecondSamplePoint) != CONTENTS_SOLID)
		{
			MountPoint = SecondSamplePoint;
		}
	}

	return MountPoint;
}

Vector AINAV_GetLadderDescentPoint(const edict_t* Ladder, const AvHAIPathNode* PathNode)
{
	if (FNullEnt(Ladder) || !PathNode || !PathNode->IsValidMove()) { return ZERO_VECTOR; }

	const Vector LadderCentre = UTIL_GetCentreOfEntity(Ladder);

	// The ladder faces along its thinnest axis. Try the side we're starting from first
	const bool bUseXAxis = (Ladder->v.size.x < Ladder->v.size.y);
	const float LadderHalfDepth = ((bUseXAxis) ? Ladder->v.size.x : Ladder->v.size.y) * 0.5f;

	Vector LadderNormal = (bUseXAxis) ? Vector(1.0f, 0.0f, 0.0f) : Vector(0.0f, 1.0f, 0.0f);

	if (vDotProduct2D(PathNode->FromLocation - LadderCentre, LadderNormal) < 0.0f)
	{
		LadderNormal = -LadderNormal;
	}

	const float StartZ = PathNode->FromLocation.z + 5.0f;
	const float EndZ = fmaxf(PathNode->ToLocation.z + 5.0f, PathNode->FromLocation.z - 100.0f);

	const Vector LadderRight = (bUseXAxis) ? Vector(0.0f, 1.0f, 0.0f) : Vector(1.0f, 0.0f, 0.0f);

	// Second distance is for narrow shafts, where there might only just be enough room for a skulk
	const float LadderDistances[2] = { 24.0f, 17.0f };

	// Start in line with the middle of the ladder and work outwards, in case the ladder isn't in the middle of the opening
	for (float SideDist = 0.0f; SideDist <= 16.0f; SideDist += 4.0f)
	{
		for (int32 i = 0; i < 8; i++)
		{
			// No need to test both left and right if we're in the middle
			if (SideDist == 0.0f && i >= 4) { break; }

			const Vector SideNormal = (i % 2 == 0) ? LadderNormal : -LadderNormal;
			const float LadderDist = LadderDistances[(i / 2) % 2];
			const float SideOffset = (i < 4) ? SideDist : -SideDist;

			const Vector DescentPoint = LadderCentre + (SideNormal * (LadderHalfDepth + LadderDist)) + (LadderRight * SideOffset);

			TraceResult Hit;
			UTIL_TraceHull(Vector(DescentPoint.x, DescentPoint.y, StartZ), Vector(DescentPoint.x, DescentPoint.y, EndZ), ignore_monsters, head_hull, nullptr, &Hit);

			if (!Hit.fStartSolid && Hit.flFraction >= 1.0f)
			{
				return Vector(DescentPoint.x, DescentPoint.y, PathNode->FromLocation.z);
			}
		}
	}

	return AINAV_GetLadderMountPoint(Ladder, PathNode->FromLocation);
}

bool AINAV_CanFallDownLadder(const AvHAIPathNode* PathNode)
{
	if (!PathNode || !PathNode->IsValidMove() || PathNode->ToLocation.z >= PathNode->FromLocation.z) { return false; }

	const Vector FallStart = PathNode->FromLocation + Vector(0.0f, 0.0f, 5.0f);
	const Vector FallEnd = PathNode->ToLocation + Vector(0.0f, 0.0f, 5.0f);

	// See how far we can walk in a straight line towards the end point
	TraceResult Hit;
	UTIL_TraceHull(FallStart, Vector(FallEnd.x, FallEnd.y, FallStart.z), ignore_monsters, head_hull, nullptr, &Hit);

	if (Hit.fStartSolid) { return false; }

	const Vector MoveDir = vGetNormalized2D(FallEnd - FallStart);
	const float MaxDist = vDist2D(FallStart, Hit.vecEndPos);

	for (float Dist = 0.0f; Dist <= MaxDist; Dist += 4.0f)
	{
		const Vector DropStart = FallStart + (MoveDir * Dist);
		const Vector DropEnd = Vector(DropStart.x, DropStart.y, FallEnd.z);

		UTIL_TraceHull(DropStart, DropEnd, ignore_monsters, head_hull, nullptr, &Hit);

		// Still over the ledge
		if (Hit.fStartSolid || Hit.flFraction < 1.0f) { continue; }

		// This is where we'll fall. There must be floor under us rather than the ladder carrying on down, otherwise we'd drop straight past the end point
		UTIL_TraceHull(DropEnd, DropEnd - Vector(0.0f, 0.0f, 23.0f), ignore_monsters, head_hull, nullptr, &Hit);

		if (Hit.fStartSolid || Hit.flFraction >= 1.0f) { return false; }

		// And we need to be able to walk the rest of the way
		UTIL_TraceHull(DropEnd, FallEnd, ignore_monsters, head_hull, nullptr, &Hit);

		return (!Hit.fStartSolid && Hit.flFraction >= 1.0f);
	}

	return false;
}

Vector AINAV_GetFurthestVisiblePointOnPath(const Vector& ViewerLocation, const Vector& DesiredMoveDirection, const AvHAIPath* Path)
{
	if (!Path || !Path->IsValidPath()) { return ZERO_VECTOR; }

	const int32 MaxScanAhead = imini(Path->CurrentNodeIndex + 10, Path->GetPathSize() - 1);

	for (int32 i = MaxScanAhead; i >= Path->CurrentNodeIndex; i--)
	{
		const AvHAIPathNode* CheckNode = Path->GetNodeAtIndex(i);

		if (!CheckNode || !CheckNode->IsValidMove()) { continue; }

		const bool bCheckMoveDirection = !vIsZero(DesiredMoveDirection);

		if (bCheckMoveDirection && vDotProduct2D(vGetNormalized2D(CheckNode->ToLocation - ViewerLocation), DesiredMoveDirection) < 0.0f)
		{
			continue;
		}

		if (UTIL_QuickTrace(NULL, ViewerLocation, CheckNode->ToLocation))
		{
			return CheckNode->ToLocation;
		}

		const Vector Dir = vGetNormalized(CheckNode->FromLocation - CheckNode->ToLocation);

		const float Dist = vDist3D(CheckNode->FromLocation, CheckNode->ToLocation);
		const int Steps = (int)floorf(Dist / 50.0f);

		Vector ThisView = CheckNode->ToLocation + (Dir * 50.0f);

		for (int i = 0; i < Steps; i++)
		{
			if (UTIL_QuickTrace(NULL, ViewerLocation, ThisView))
			{
				return ThisView;
			}

			ThisView = ThisView + (Dir * 50.0f);
		}
	}

	return ZERO_VECTOR;
}

void AINAV_DrawPath(edict_t* OutputPlayer, const AvHAIPath* Path, float DrawTime)
{
	if (!Path || !Path->IsValidPath()) { return; }

	const AvHAIPathNode* CurrentPathNode = Path->GetCurrentPathNode();

	if (CurrentPathNode && CurrentPathNode->IsValidMove())
	{
		Vector FromLoc = CurrentPathNode->FromLocation;
		Vector ToLoc = CurrentPathNode->ToLocation;
		unsigned char r, g, b;
		GetDebugColorForFlag(CurrentPathNode->MovementFlag, r, g, b);
		UTIL_DrawLine(OutputPlayer, FromLoc, ToLoc, DrawTime, r, g, b);
	}

	AvHAIPathNodeList PathNodeList = Path->GetCurrentPathNodeList();

	int NumDrawCalls = 0;

	for (auto it = PathNodeList.begin(); it != PathNodeList.end(); it++)
	{
		const AvHAIPathNode* ThisPathNode = (*it);

		if (!ThisPathNode || !ThisPathNode->IsValidMove()) { continue; }

		Vector FromLoc = ThisPathNode->FromLocation;
		Vector ToLoc = ThisPathNode->ToLocation;

		unsigned char r, g, b;

		GetDebugColorForFlag(ThisPathNode->MovementFlag, r, g, b);

		UTIL_DrawLine(OutputPlayer, FromLoc, ToLoc, DrawTime, r, g, b);

		NumDrawCalls++;

		if (NumDrawCalls > 20) { return; }
	}
}

char* UTIL_MovementTaskTypeToChar(const EAIMovementTaskType TaskType)
{
	switch (TaskType)
	{
	case EAIMovementTaskType::MOVE_TASK_MOVE:
		return "Move";
	case EAIMovementTaskType::MOVE_TASK_BREAK:
		return "Break";
	case EAIMovementTaskType::MOVE_TASK_OBTAIN_WEAPON:
		return "Obtain Weapon";
	case EAIMovementTaskType::MOVE_TASK_PICKUP:
		return "Pick Up Item";
	case EAIMovementTaskType::MOVE_TASK_TOUCH:
		return "Touch";
	case EAIMovementTaskType::MOVE_TASK_USE:
		return "Use";
	case EAIMovementTaskType::MOVE_TASK_WELD:
		return "Weld";
	default:
		return "None";
	}

	return "None";
}

bool AINAV_TraceMovementSegment(const Vector StartTrace, const Vector EndTrace, const enum_hull Hull, edict_t* IgnoreEdict, TraceResult& HitResult, bool& bHitMovementStructure)
{
	const edict_t* HitStructure = AITAC_GetStructureBlockingTrace(StartTrace, EndTrace, Hull, IgnoreEdict);

	bHitMovementStructure = !FNullEnt(HitStructure);

	if (bHitMovementStructure)
	{
		memset(&HitResult, 0, sizeof(HitResult));
		return true;
	}

	const Vector HullExtents = (Hull == point_hull) ? ZERO_VECTOR : Vector(16.0f, 16.0f, 18.0f);
	Vector EngineTraceStart = StartTrace;

	for (int SkippedCustomBoxes = 0; SkippedCustomBoxes < 8; ++SkippedCustomBoxes)
	{
		UTIL_TraceHull(EngineTraceStart, EndTrace, ignore_monsters, Hull, IgnoreEdict, &HitResult);

		if (HitResult.flFraction >= 0.99f && !HitResult.fStartSolid && !HitResult.fAllSolid) { return false; }

		if (FNullEnt(HitResult.pHit)) { return true; }

		vec3_t CustomMins;
		vec3_t CustomMaxs;

		if (!UTIL_GetStructureCollisionSizeForUser3((AvHUser3)HitResult.pHit->v.iuser3, CustomMins, CustomMaxs)) { return true; }

		const edict_t* HitStructure = AITAC_GetStructureBlockingTrace(EngineTraceStart, EndTrace, Hull, IgnoreEdict, HitResult.pHit);

		if (!FNullEnt(HitStructure)) { return true; }

		const Vector ExpandedMins = HitResult.pHit->v.absmin - HullExtents;
		const Vector ExpandedMaxs = HitResult.pHit->v.absmax + HullExtents;
		float ExitFraction = 1.0f;

		if (!vAISegmentIntersectsAABB(EngineTraceStart, EndTrace, ExpandedMins, ExpandedMaxs, &ExitFraction) || ExitFraction >= 1.0f) { break; }

		EngineTraceStart = EngineTraceStart + ((EndTrace - EngineTraceStart) * min(ExitFraction + 0.001f, 1.0f));
	}

	// A rejected server bbox can mask world geometry. Check the world separately
	// if there was no remaining segment beyond that bbox.
	UTIL_TraceHull(StartTrace, EndTrace, ignore_monsters, Hull, IgnoreEdict, &HitResult);

	return HitResult.flFraction < 0.99f || HitResult.fStartSolid || HitResult.fAllSolid;
}

bool AINAV_TraceMovementSegment(const Vector MoveOrigin, const Vector Direction, float TraceDistance, const enum_hull Hull, edict_t* IgnoreEdict)
{
	const Vector DirectionNormal = vGetNormalized2D(Direction);

	if (vIsZero(DirectionNormal)) { return true; }

	float DistanceRemaining = TraceDistance;

	Vector StartTrace = MoveOrigin;
	Vector TraceDirection = DirectionNormal;

	while (DistanceRemaining > 0.1f)
	{
		const Vector EndTrace = StartTrace + (TraceDirection * DistanceRemaining);

		const edict_t* HitStructure = AITAC_GetStructureBlockingTrace(StartTrace, EndTrace, Hull, IgnoreEdict);

		if (!FNullEnt(HitStructure))
		{
			return false;
		}

		TraceResult HitResult;

		UTIL_TraceHull(StartTrace, EndTrace, ignore_monsters, Hull, IgnoreEdict, &HitResult);

		if (HitResult.flFraction >= 0.99f) { return true; }

		if (HitResult.fAllSolid || HitResult.fStartSolid)
		{
			return false;
		}

		const float HitSlopeAngle = vWalkableSlopeAngle(HitResult.vecPlaneNormal);

		DistanceRemaining -= DistanceRemaining * HitResult.flFraction;

		if (HitSlopeAngle <= 45.0f)
		{
			StartTrace = HitResult.vecEndPos;
			StartTrace.z += 5.0f;
			continue;
		}

		float StepHeight = 1.0f;
		const float PreviousFraction = HitResult.flFraction;

		bool bMadeItOverStep = false;

		while (StepHeight < 16.0f)
		{
			const Vector StepTraceStart = StartTrace + Vector(0.0f, 0.0f, StepHeight);
			const Vector StepTraceEnd = EndTrace + Vector(0.0f, 0.0f, StepHeight);

			UTIL_TraceHull(StepTraceStart, StepTraceEnd, ignore_monsters, Hull, IgnoreEdict, &HitResult);

			if (HitResult.fAllSolid || HitResult.fStartSolid) { return false; }

			if (HitResult.flFraction >= 0.99f) { return true; }

			if (HitResult.flFraction > PreviousFraction)
			{
				DistanceRemaining -= DistanceRemaining * HitResult.flFraction;
				StartTrace = HitResult.vecEndPos;
				bMadeItOverStep = true;
				break;
			}

			StepHeight += 1.0f;
		}

		if (!bMadeItOverStep)
		{
			return false;
		}
	}

	return true;
}

// Finds a flight path between the two points and adds it to the end of the supplied list. Leaves the list alone if there isn't one
static bool AINAV_AppendFlightPath(const NavAgentProfile& NavProfile, const Vector& FromLocation, const Vector& ToLocation, AvHAIPathList& OutPath)
{
	std::vector<FlightPathNode> FlightNodes;

	if (!AIFLIGHT_FindPath(FromLocation, ToLocation, NavProfile, kMaxFlightPathShortfall, FlightNodes)) { return false; }

	for (const FlightPathNode& FlightNode : FlightNodes)
	{
		const bool bStartsInWater = UTIL_IsPointInSwimArea(FlightNode.FromLocation);

		// If we can fly, then take off as we leave the water rather than trying to swim through the air
		const bool bIsSwimMove = (NavProfile.bFlyingProfile)
			? bStartsInWater && UTIL_IsPointInSwimArea(FlightNode.ToLocation)
			: bStartsInWater;

		AvHAIPathNode NewNode;
		NewNode.FromLocation = FlightNode.FromLocation;
		NewNode.ToLocation = FlightNode.ToLocation;
		NewNode.FlightHullIndex = FlightNode.HullIndex;
		NewNode.MovementArea = (FlightNode.bCrouch)
			? EAINavArea::NAV_AREA_CROUCH
			: EAINavArea::NAV_AREA_WALK;
		NewNode.MovementFlag = (bIsSwimMove)
			? EAINavMovementFlag::NAV_FLAG_SWIM
			: EAINavMovementFlag::NAV_FLAG_FLY;

		// This uses a teleporter or phase gate, so it's the same as using an off-mesh connection
		if (FlightNode.IsLink())
		{
			NewNode.MovementFlag = FlightNode.LinkFlags;
			NewNode.MovementObject = AINAV_GetMovementObjectForPathNode(&NavProfile, &NewNode);
		}

		OutPath.push_back(NewNode);
	}

	return true;
}

bool AvHAIPath::GenerateFlightPath(const Vector& AgentLocation)
{
	if (!IsValidPath()) { return false; }

	bTriedGeneratingFlightPath = true;
	bGeneratedFlightPath = false;
	FlightObstacleRevision = AIFLIGHT_GetObstacleRevision();

	const bool bCanFly = GeneratedWithProfile.bFlyingProfile;
	const bool bAgentCanStartFlight = bCanFly || UTIL_IsPointInSwimArea(AgentLocation);

	// These need the bot to stop and do something at a specific place. Everything else can be flown past, including lifts: if one is in the way of the flight path then it is treated like any other obstacle
	const EAINavMovementFlag NonFlightFlags = (EAINavMovementFlag::NAV_FLAG_TELEPORT | EAINavMovementFlag::NAV_FLAG_PHASEGATE_TEAM1 | EAINavMovementFlag::NAV_FLAG_PHASEGATE_TEAM2
		| EAINavMovementFlag::NAV_FLAG_WELD | EAINavMovementFlag::NAV_FLAG_BLOCKAGE_TEAM1 | EAINavMovementFlag::NAV_FLAG_BLOCKAGE_TEAM2);

	const int32 NumNodes = GetPathSize();

	AvHAIPathList MergedPath;
	std::vector<bool> CanFlyNode(NumNodes, false);

	for (int32 i = 0; i < NumNodes; i++)
	{
		const AvHAIPathNode& ThisNode = PathNodes[i];

		if (ThisNode.HasMovementFlag(NonFlightFlags)) { continue; }

		CanFlyNode[i] = bCanFly || (UTIL_IsPointInSwimArea(ThisNode.FromLocation) && UTIL_IsPointInSwimArea(ThisNode.ToLocation));
	}

	// Flies from the start of the first node to the end of the last node. The very first move starts from wherever the bot is right now
	const auto FlyNodes = [&](int32 FirstNode, int32 LastNode)
	{
		const Vector FlightStart = (FirstNode == 0 && bAgentCanStartFlight) ? AgentLocation : PathNodes[FirstNode].FromLocation;

		if (!AINAV_AppendFlightPath(GeneratedWithProfile, FlightStart, PathNodes[LastNode].ToLocation, MergedPath)) { return false; }

		bGeneratedFlightPath = true;
		return true;
	};

	for (int32 FirstNode = 0; FirstNode < NumNodes;)
	{
		if (!CanFlyNode[FirstNode])
		{
			MergedPath.push_back(PathNodes[FirstNode]);
			FirstNode++;
			continue;
		}

		int32 LastNode = FirstNode;

		while (LastNode + 1 < NumNodes && CanFlyNode[LastNode + 1]) { LastNode++; }

		if (FlyNodes(FirstNode, LastNode))
		{
			FirstNode = LastNode + 1;
			continue;
		}

		// We can't fly the whole way, most likely because of a door which can only be opened from one side. Fly as far as the obstacle, deal with it on the ground, and then carry on flying
		int32 SectionStart = FirstNode;

		for (int32 i = FirstNode; i <= LastNode; i++)
		{
			const bool bIsBlocked = AIMAP_FindObjectBlockingPathPoint(&PathNodes[i], DynamicMapObjectHandle()).IsValid();

			if (!bIsBlocked && i < LastNode) { continue; }

			const int32 SectionEnd = (bIsBlocked) ? i - 1 : i;

			if (SectionEnd >= SectionStart && !FlyNodes(SectionStart, SectionEnd))
			{
				MergedPath.insert(MergedPath.end(), PathNodes.begin() + SectionStart, PathNodes.begin() + SectionEnd + 1);
			}

			if (bIsBlocked)
			{
				MergedPath.push_back(PathNodes[i]);
			}

			SectionStart = i + 1;
		}

		FirstNode = LastNode + 1;
	}

	if (!bGeneratedFlightPath) { return false; }

	PathNodes = std::move(MergedPath);
	CurrentNodeIndex = 0;

	return true;
}
