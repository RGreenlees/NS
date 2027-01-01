//
// EvoBot - Neoptolemus' Natural Selection bot, based on Botman's HPB bot template
//
// AvHAIMapData.cpp
//
// Handles all dynamic map data that impacts bot navigation and movement
//
#include "AvHAIMapData.h"
#include "AvHAINavigation.h"
#include "AvHServerUtil.h"
#include "AvHAIHelper.h"
#include "AvHWeldable.h"

#include <dlls/triggers.h>
#include <dlls/plats.h>

#include <dlls/cbase.h>       // Core base entity classes (CBaseEntity)
#include "AvHAIPlayerUtil.h"
#include <cfloat>
#include <cstring>

// Be very careful if you're access this directly, prefer to use the handles array where possible
std::unordered_map<uint32_t, DynamicMapObject> DynamicMapObjects;

// The safe list of dynamic map objects for external access
std::vector<DynamicMapObjectHandle> DynamicMapObjectHandles;

// Links in the flight graph for each teleporter in the map
std::vector<FlightLinkHandle> TeleporterFlightLinks;

uint32_t NextDynamicObjectIndex = 1;
extern uint32_t CurrentNavMeshGeneration;

static const int DOOR_START_OPEN = 1;
static const int DOOR_USE_ONLY = 256; // Flag used by GoldSrc to determine if a door entity can only be used to open (i.e. can't be remotely triggered)
static const int SF_BUTTON_TOGGLE = 32;	// button stays pushed until reactivated
static const int SF_PLAT_TRIGGER_ONLY = 1;

bool AIMAP_BuildMapData()
{
	AIMAP_PopulateDynamicMapObjects();
	AIMAP_LinkDynamicMapObjectsToTriggers();
	AIMAP_LinkDynamicMapObjectsToOffMeshConnections();
	AIMAP_SetTrainStartPoints();
	AIMAP_PopulateAllConnectionsAffectedByDynamicObjects();
	AIMAP_AddTeleporterFlightLinks();

	return true;
}

// Adds a flight link from a teleporter to wherever it goes
static void AIMAP_AddTeleporterFlightLink(CBaseTrigger* Teleporter)
{
	const edict_t* TeleporterEdict = Teleporter->edict();

	// Doesn't work on players
	if (FBitSet(TeleporterEdict->v.spawnflags, SF_TRIGGER_NOCLIENTS)) { return; }

	// Has to be unlocked first, so we can't rely on it
	if (!FStringNull(Teleporter->m_sMaster)) { return; }

	if (FStringNull(TeleporterEdict->v.target)) { return; }

	// If there are several destinations then the teleporter always uses the first one, so do the same
	const edict_t* DestinationEdict = FIND_ENTITY_BY_TARGETNAME(NULL, STRING(TeleporterEdict->v.target));

	if (FNullEnt(DestinationEdict)) { return; }

	FlightLinkHandle NewLinkHandle;

	if (!AIFLIGHT_AddDynamicLink(UTIL_GetCentreOfEntity(TeleporterEdict), DestinationEdict->v.origin, EAINavMovementFlag::NAV_FLAG_TELEPORT, false, NewLinkHandle)) { return; }

	TeleporterFlightLinks.push_back(NewLinkHandle);
}

// Lets flying bots use any teleporters in the map. The nav mesh isn't involved here, as it has its own off-mesh connections for these
void AIMAP_AddTeleporterFlightLinks()
{
	AIMAP_ClearTeleporterFlightLinks();

	FOR_ALL_ENTITIES("trigger_teleport", CBaseTrigger*)
		AIMAP_AddTeleporterFlightLink(theEntity);
	END_FOR_ALL_ENTITIES("trigger_teleport")
}

void AIMAP_ClearTeleporterFlightLinks()
{
	for (auto it = TeleporterFlightLinks.begin(); it != TeleporterFlightLinks.end(); it++)
	{
		AIFLIGHT_RemoveDynamicLink(*it);
	}

	TeleporterFlightLinks.clear();
}

bool AIMAP_PopulateDynamicMapObjects()
{
	DynamicMapObjects.clear();

	FOR_ALL_ENTITIES("func_door", CBaseEntity*)
		AIMAP_PopulateDynamicDoorObject(theEntity->edict());
	END_FOR_ALL_ENTITIES("func_door")

	FOR_ALL_ENTITIES("func_seethroughdoor", CBaseEntity*)
		AIMAP_PopulateDynamicDoorObject(theEntity->edict());
	END_FOR_ALL_ENTITIES("func_seethroughdoor")

	FOR_ALL_ENTITIES("func_door_rotating", CBaseEntity*)
		AIMAP_PopulateDynamicDoorObject(theEntity->edict());
	END_FOR_ALL_ENTITIES("func_door_rotating")

	FOR_ALL_ENTITIES("func_train", CBaseEntity*)
		AIMAP_PopulateDynamicTrainObject(theEntity->edict());
	END_FOR_ALL_ENTITIES("func_train")

	FOR_ALL_ENTITIES("func_plat", CBaseEntity*)
		AIMAP_PopulateDynamicPlatObject(theEntity->edict());
	END_FOR_ALL_ENTITIES("func_plat")

	FOR_ALL_ENTITIES("func_button", CBaseEntity*)
		AIMAP_PopulateDynamicButtonObject(theEntity->edict());
	END_FOR_ALL_ENTITIES("func_button")

	FOR_ALL_ENTITIES("trigger_once", CBaseEntity*)
		AIMAP_PopulateDynamicTriggerObject(theEntity->edict());
	END_FOR_ALL_ENTITIES("trigger_once")

	FOR_ALL_ENTITIES("trigger_plat", CBaseEntity*)
		AIMAP_PopulateDynamicTriggerObject(theEntity->edict());
	END_FOR_ALL_ENTITIES("trigger_plat")

	FOR_ALL_ENTITIES("trigger_multiple", CBaseEntity*)
		AIMAP_PopulateDynamicTriggerObject(theEntity->edict());
	END_FOR_ALL_ENTITIES("trigger_multiple")

	FOR_ALL_ENTITIES("avhweldable", CBaseEntity*)
		AIMAP_PopulateDynamicWeldableObject(theEntity->edict());
	END_FOR_ALL_ENTITIES("avhweldable")

	FOR_ALL_ENTITIES("func_breakable", CBaseEntity*)
		AIMAP_PopulateDynamicBreakableObject(theEntity->edict());
	END_FOR_ALL_ENTITIES("func_breakable")

	AIMAP_RefreshDynamicHandleList();

	return true;
}

void AIMAP_RefreshDynamicHandleList()
{
	DynamicMapObjectHandles.clear();

	for (auto it = DynamicMapObjects.begin(); it != DynamicMapObjects.end(); it++)
	{
		const uint32_t ObjectId = it->first;
		const DynamicMapObject* ThisObject = &it->second;

		if (!ThisObject || !ThisObject->IsValid()) { continue; }

		DynamicMapObjectHandle NewHandle;
		NewHandle.ObjectId = ObjectId;
		NewHandle.Generation = CurrentNavMeshGeneration;

		DynamicMapObjectHandles.push_back(NewHandle);
	}
}

bool AIMAP_PopulateDynamicDoorObject(edict_t* DoorObject)
{
	if (FNullEnt(DoorObject)) { return false; }

	CBaseDoor* DoorRef = dynamic_cast<CBaseDoor*>(CBaseEntity::Instance(DoorObject));

	if (!DoorRef) { return false; }

	DynamicMapObject NewObject;

	NewObject.ObjectId = NextDynamicObjectIndex;
	NewObject.ObjectRef = DoorRef;
	NewObject.EdictIndex = ENTINDEX(DoorObject);
	NewObject.Edict = DoorObject;

	CBaseEntity* MasterEdict = UTIL_FindEntityByTargetname(NULL, STRING(DoorRef->m_sMaster));

	if (MasterEdict)
	{
		NewObject.Master = MasterEdict->edict();
	}

	NewObject.ObjectName = STRING(NewObject.Edict->v.targetname);
	NewObject.Triggers.clear();
	NewObject.Wait = DoorRef->m_flWait;
	NewObject.Delay = DoorRef->m_flDelay;
	NewObject.Type = EAIDynamicMapObjectType::MAPOBJECT_DOOR;

	Vector DoorCentre = UTIL_GetCentreOfEntity(NewObject.Edict);

	DynamicMapObjectStop FirstStop;
	FirstStop.StopLocation = DoorCentre;
	FirstStop.WaitTime = 0.0f;
	FirstStop.bWaitForRetrigger = true;

	NewObject.StopPoints.push_back(FirstStop);

	DynamicMapObjectStop SecondStop;
	SecondStop.StopLocation = DoorCentre + (DoorRef->m_vecPosition2 - DoorRef->m_vecPosition1);
	SecondStop.WaitTime = NewObject.Wait;
	SecondStop.bWaitForRetrigger = ((NewObject.Edict->v.spawnflags & SF_DOOR_NO_AUTO_RETURN) || NewObject.Wait < 0.0f);

	NewObject.bToggleActive = SecondStop.bWaitForRetrigger;

	NewObject.StopPoints.push_back(SecondStop);

	if (CBaseEntity* DoorTarget = DoorRef->GetNextTarget())
	{
		edict_t* TargetEdict = DoorTarget->edict();

		if (!FNullEnt(TargetEdict))
		{
			NewObject.Targets.push_back(DoorTarget->edict());
		}
	}

	NewObject.State = EAIDynamicMapObjectState::OBJECTSTATE_START;

	if (CBaseEntity* Target = DoorRef->GetNextTarget())
	{
		NewObject.Targets.push_back(Target->edict());
	}

	DynamicMapObjects.emplace(NextDynamicObjectIndex, NewObject);

	NextDynamicObjectIndex++;

	return true;
}

bool AIMAP_PopulateDynamicTrainObject(edict_t* TrainObject)
{
	if (FNullEnt(TrainObject)) { return false; }

	CBaseToggle* TrainRef = dynamic_cast<CBaseToggle*>(CBaseEntity::Instance(TrainObject));

	if (!TrainRef) { return false; }

	DynamicMapObject NewObject;

	NewObject.ObjectId = NextDynamicObjectIndex;
	NewObject.ObjectRef = TrainRef;
	NewObject.EdictIndex = ENTINDEX(TrainObject);
	NewObject.Edict = TrainObject;

	CBaseEntity* MasterEdict = UTIL_FindEntityByTargetname(NULL, STRING(TrainRef->m_sMaster));

	if (MasterEdict)
	{
		NewObject.Master = MasterEdict->edict();
	}

	NewObject.ObjectName = STRING(NewObject.Edict->v.targetname);
	NewObject.Triggers.clear();
	NewObject.Wait = TrainRef->m_flWait;
	NewObject.Delay = TrainRef->m_flDelay;
	NewObject.Type = EAIDynamicMapObjectType::MAPOBJECT_TRAIN;

	AIMAP_PopulateTrainStopPoints(TrainObject, &NewObject);

	NewObject.NextStopIndex = (NewObject.StopPoints.size() > 1) ? 1 : 0;

	if (CBaseEntity* DoorTarget = TrainRef->GetNextTarget())
	{
		edict_t* TargetEdict = DoorTarget->edict();

		if (!FNullEnt(TargetEdict))
		{
			NewObject.Targets.push_back(DoorTarget->edict());
		}
	}

	NewObject.State = EAIDynamicMapObjectState::OBJECTSTATE_START;

	if (CBaseEntity* Target = TrainRef->GetNextTarget())
	{
		NewObject.Targets.push_back(Target->edict());
	}

	DynamicMapObjects.emplace(NextDynamicObjectIndex, NewObject);

	NextDynamicObjectIndex++;

	return true;
}

void AIMAP_PopulateTrainStopPoints(edict_t* TrainObject, DynamicMapObject* MapObject)
{
	if (FNullEnt(TrainObject) || !MapObject) { return; }

	CBaseToggle* TrainRef = dynamic_cast<CBaseToggle*>(CBaseEntity::Instance(TrainObject));

	if (!TrainRef) { return; }

	edict_t* TrainEdict = MapObject->Edict;
	CBaseEntity* StartCorner = nullptr;

	if (TrainEdict->v.target)
	{
		StartCorner = UTIL_FindEntityByTargetname(NULL, STRING(TrainEdict->v.target));
	}

	// We aren't using path corners, so treat like a door
	if (!StartCorner || FNullEnt(StartCorner->edict()))
	{
		edict_t* ObjectEdict = MapObject->Edict;

		Vector ObjectCentre = UTIL_GetCentreOfEntity(ObjectEdict);

		DynamicMapObjectStop FirstStop;
		FirstStop.StopLocation = ObjectCentre;
		FirstStop.WaitTime = 0.0f;
		FirstStop.bWaitForRetrigger = true;

		MapObject->StopPoints.push_back(FirstStop);

		Vector OpenPosition = UTIL_GetCentreOfEntity(MapObject->Edict) + TrainRef->m_vecPosition2;

		DynamicMapObjectStop SecondStop;
		SecondStop.StopLocation = OpenPosition;
		SecondStop.WaitTime = 0.0f;
		SecondStop.bWaitForRetrigger = (ObjectEdict->v.spawnflags & SF_DOOR_NO_AUTO_RETURN);

		MapObject->StopPoints.push_back(SecondStop);

		return;
	}

	// We already check to ensure the edict is not null above
	edict_t* StartCornerEdict = StartCorner->edict();

	DynamicMapObjectStop NextStop;
	NextStop.CornerEdict = StartCornerEdict;
	NextStop.StopLocation = StartCornerEdict->v.origin;
	NextStop.WaitTime = 0.0f;
	NextStop.bWaitForRetrigger = (StartCornerEdict->v.spawnflags & SF_TRAIN_WAIT_RETRIGGER);

	MapObject->StopPoints.push_back(NextStop);

	// Populate all path corners at which this func_train stops. Bot will use this to determine when to board the train

	const char* StartCornerName = STRING(StartCornerEdict->v.targetname);

	CBaseEntity* CurrentCorner = UTIL_FindEntityByTargetname(NULL, STRING(StartCornerEdict->v.target));

	while (CurrentCorner != NULL && CurrentCorner != StartCorner)
	{
		edict_t* CurrentCornerEdict = CurrentCorner->edict();

		if (FNullEnt(CurrentCornerEdict)) { break; }

		NextStop.CornerEdict = CurrentCornerEdict;
		NextStop.StopLocation = CurrentCornerEdict->v.origin;
		NextStop.WaitTime = 0.0f;
		NextStop.bWaitForRetrigger = (CurrentCornerEdict->v.spawnflags & SF_TRAIN_WAIT_RETRIGGER);

		MapObject->StopPoints.push_back(NextStop);

		CurrentCorner = UTIL_FindEntityByTargetname(NULL, STRING(CurrentCornerEdict->v.target));
	}
}

bool AIMAP_PopulateDynamicPlatObject(edict_t* PlatObject)
{
	if (!PlatObject) { return false; }

	CBaseToggle* PlatRef = dynamic_cast<CBaseToggle*>(CBaseEntity::Instance(PlatObject));

	if (!PlatRef) { return false; }

	DynamicMapObject NewObject;

	NewObject.ObjectId = NextDynamicObjectIndex;
	NewObject.ObjectRef = PlatRef;
	NewObject.EdictIndex = ENTINDEX(PlatObject);
	NewObject.Edict = PlatObject;

	CBaseEntity* MasterEdict = UTIL_FindEntityByTargetname(NULL, STRING(PlatRef->m_sMaster));

	if (MasterEdict)
	{
		NewObject.Master = MasterEdict->edict();
	}

	const Vector PlatformCentre = UTIL_GetCentreOfEntity(PlatObject);

	NewObject.ObjectName = STRING(NewObject.Edict->v.targetname);
	NewObject.Triggers.clear();
	NewObject.Wait = PlatRef->m_flWait;
	NewObject.Delay = PlatRef->m_flDelay;
	NewObject.Type = EAIDynamicMapObjectType::MAPOBJECT_PLATFORM;

	// The plat's top and bottom positions are entity origins, whereas our stop locations are the centre of the plat at each stop. We also can't assume
	// the plat is currently at the top, since those without a targetname spawn at the bottom. Measure both stops relative to where it is right now
	const Vector PlatformOrigin = PlatObject->v.origin;

	DynamicMapObjectStop FirstStop;
	FirstStop.StopLocation = PlatformCentre + (PlatRef->m_vecPosition1 - PlatformOrigin);
	FirstStop.WaitTime = 0.0f;
	FirstStop.bWaitForRetrigger = true;

	NewObject.StopPoints.push_back(FirstStop);

	DynamicMapObjectStop SecondStop;
	SecondStop.StopLocation = PlatformCentre + (PlatRef->m_vecPosition2 - PlatformOrigin);
	SecondStop.WaitTime = 3.0f;
	SecondStop.bWaitForRetrigger = (NewObject.Edict->v.spawnflags & SF_PLAT_TRIGGER_ONLY);

	NewObject.StopPoints.push_back(SecondStop);

	NewObject.NextStopIndex = (NewObject.StopPoints.size() > 1) ? 1 : 0;

	NewObject.State = EAIDynamicMapObjectState::OBJECTSTATE_START;

	DynamicMapObjects.emplace(NextDynamicObjectIndex, NewObject);

	NextDynamicObjectIndex++;

	return true;
}

bool AIMAP_PopulateDynamicButtonObject(edict_t* ButtonObject)
{
	if (FNullEnt(ButtonObject)) { return false; }

	CBaseButton* ButtonRef = dynamic_cast<CBaseButton*>(CBaseEntity::Instance(ButtonObject));

	if (!ButtonRef) { return false; }

	DynamicMapObject NewObject;

	NewObject.ObjectId = NextDynamicObjectIndex;
	NewObject.ObjectRef = ButtonRef;
	NewObject.EdictIndex = ENTINDEX(ButtonObject);
	NewObject.Edict = ButtonObject;

	CBaseEntity* MasterEdict = UTIL_FindEntityByTargetname(NULL, STRING(ButtonRef->m_sMaster));

	if (MasterEdict)
	{
		NewObject.Master = MasterEdict->edict();
	}

	NewObject.ObjectName = STRING(NewObject.Edict->v.targetname);
	NewObject.Triggers.clear();
	NewObject.Wait = ButtonRef->m_flWait;
	NewObject.Delay = ButtonRef->m_flDelay;

	if (NewObject.Edict->v.health > 0.0f)
	{
		NewObject.Type = EAIDynamicMapObjectType::TRIGGER_SHOOT;
	}
	else
	{
		NewObject.Type = EAIDynamicMapObjectType::TRIGGER_USE;
	}

	const bool bZeroOrigin = (vIsZero(ButtonRef->m_vecPosition1));

	DynamicMapObjectStop FirstStop;
	FirstStop.StopLocation = (bZeroOrigin) ? UTIL_GetCentreOfEntity(ButtonObject) : ButtonRef->m_vecPosition1;
	FirstStop.WaitTime = 0.0f;
	FirstStop.bWaitForRetrigger = true;

	NewObject.StopPoints.push_back(FirstStop);

	DynamicMapObjectStop SecondStop;
	SecondStop.StopLocation = (bZeroOrigin) ? FirstStop.StopLocation + ButtonRef->m_vecPosition2 : ButtonRef->m_vecPosition2;
	SecondStop.WaitTime = ButtonRef->m_flWait;
	SecondStop.bWaitForRetrigger = (NewObject.Edict->v.spawnflags & SF_DOOR_NO_AUTO_RETURN);

	NewObject.StopPoints.push_back(SecondStop);
	NewObject.NextStopIndex = (NewObject.StopPoints.size() > 1) ? 1 : 0;
	NewObject.State = EAIDynamicMapObjectState::OBJECTSTATE_START;

	DynamicMapObjects.emplace(NextDynamicObjectIndex, NewObject);

	NextDynamicObjectIndex++;

	return true;
}

bool AIMAP_PopulateDynamicWeldableObject(edict_t* WeldableObject)
{
	if (FNullEnt(WeldableObject)) { return false; }

	AvHWeldable* WeldableRef = dynamic_cast<AvHWeldable*>(CBaseEntity::Instance(WeldableObject));

	if (!WeldableRef) { return false; }

	DynamicMapObject NewObject;

	NewObject.ObjectId = NextDynamicObjectIndex;
	NewObject.ObjectRef = WeldableRef;
	NewObject.EdictIndex = ENTINDEX(WeldableObject);
	NewObject.Edict = WeldableObject;
	NewObject.ObjectName = STRING(NewObject.Edict->v.targetname);
	NewObject.Triggers.clear();
	NewObject.Wait = 0.0f;
	NewObject.Delay = WeldableRef->GetDelay();
	NewObject.Type = EAIDynamicMapObjectType::TRIGGER_WELD;
	NewObject.State = EAIDynamicMapObjectState::OBJECTSTATE_START;
	NewObject.NextStopIndex = (NewObject.StopPoints.size() > 1) ? 1 : 0;

	DynamicMapObjectStop DummyStop;
	DummyStop.StopLocation = UTIL_GetCentreOfEntity(WeldableObject);
	DummyStop.WaitTime = 0.0f;
	DummyStop.bWaitForRetrigger = true;

	NewObject.StopPoints.push_back(DummyStop);

	DynamicMapObjects.emplace(NextDynamicObjectIndex, NewObject);

	NextDynamicObjectIndex++;

	return true;
}

bool AIMAP_PopulateDynamicTriggerObject(edict_t* TriggerObject)
{
	if (FNullEnt(TriggerObject)) { return false; }

	CBaseTrigger* TriggerRef = dynamic_cast<CBaseTrigger*>(CBaseEntity::Instance(TriggerObject));

	if (!TriggerRef) { return false; }

	DynamicMapObject NewObject;

	NewObject.ObjectId = NextDynamicObjectIndex;
	NewObject.ObjectRef = TriggerRef;
	NewObject.EdictIndex = ENTINDEX(TriggerObject);
	NewObject.Edict = TriggerObject;

	CBaseEntity* MasterEdict = UTIL_FindEntityByTargetname(NULL, STRING(TriggerRef->m_sMaster));

	if (MasterEdict)
	{
		NewObject.Master = MasterEdict->edict();
	}

	NewObject.ObjectName = STRING(NewObject.Edict->v.targetname);
	NewObject.Triggers.clear();
	NewObject.Wait = TriggerRef->m_flWait;
	NewObject.Delay = TriggerRef->m_flDelay;
	NewObject.Type = EAIDynamicMapObjectType::TRIGGER_TOUCH;
	NewObject.State = EAIDynamicMapObjectState::OBJECTSTATE_START;
	NewObject.NextStopIndex = (NewObject.StopPoints.size() > 1) ? 1 : 0;

	DynamicMapObjects.emplace(NextDynamicObjectIndex, NewObject);

	NextDynamicObjectIndex++;

	return true;
}

bool AIMAP_PopulateDynamicBreakableObject(edict_t* BreakableObject)
{
	if (FNullEnt(BreakableObject)) { return false; }

	CBreakable* BreakableRef = dynamic_cast<CBreakable*>(CBaseEntity::Instance(BreakableObject));

	if (!BreakableRef) { return false; }

	DynamicMapObject NewObject;

	NewObject.ObjectId = NextDynamicObjectIndex;
	NewObject.ObjectRef = BreakableRef;
	NewObject.EdictIndex = ENTINDEX(BreakableObject);
	NewObject.Edict = BreakableObject;
	NewObject.ObjectName = STRING(NewObject.Edict->v.targetname);
	NewObject.Triggers.clear();
	NewObject.Delay = BreakableRef->m_flDelay;

	const bool bIsTriggerOnly = (BreakableObject->v.spawnflags & SF_BREAK_TRIGGER_ONLY);

	// If we can only be broken via a trigger, then we will behave like a door rather than a breakable
	NewObject.Type = (bIsTriggerOnly)
		? EAIDynamicMapObjectType::MAPOBJECT_DOOR
		: EAIDynamicMapObjectType::TRIGGER_BREAK;

	if (bIsTriggerOnly)
	{
		DynamicMapObjectStop NewStop;
		NewStop.StopLocation = UTIL_GetCentreOfEntity(BreakableObject);

		NewObject.StopPoints.push_back(NewStop);
	}

	NewObject.State = EAIDynamicMapObjectState::OBJECTSTATE_START;

	DynamicMapObjects.emplace(NextDynamicObjectIndex, NewObject);

	NextDynamicObjectIndex++;

	return true;
}

void AIMAP_InitializeDynamicMapObject(DynamicMapObject* Object)
{
	if (!Object || !Object->IsValid()) { return; }

	int32 CurrentStopIndex = 0;

	Object->LastToggleState = static_cast<TOGGLE_STATE>(Object->ObjectRef->GetToggleState());

	for (int32 StopIndex = 0; StopIndex < Object->StopPoints.size(); StopIndex++)
	{
		const DynamicMapObjectStop* StopPoint = &Object->StopPoints[StopIndex];

		if (vEquals(StopPoint->StopLocation, UTIL_GetCentreOfEntity(Object->Edict), 5.0f))
		{
			Object->CurrentStop = &Object->StopPoints[StopIndex];
			CurrentStopIndex = StopIndex;
			break;
		}
	}

	if (Object->Type == EAIDynamicMapObjectType::MAPOBJECT_TRAIN)
	{
		CBaseToggle* TrainRef = dynamic_cast<CBaseToggle*>(CBaseEntity::Instance(Object->Edict));

		if (!TrainRef) { return; }

		CBaseEntity* NextPathCorner = TrainRef->GetNextTarget();

		if (!NextPathCorner) { return; }

		const edict_t* CornerEdict = NextPathCorner->edict();

		if (FNullEnt(CornerEdict)) { return; }

		for (int32 StopIndex = 0; StopIndex < Object->StopPoints.size(); StopIndex++)
		{
			const DynamicMapObjectStop* StopPoint = &Object->StopPoints[StopIndex];

			if (vEquals(StopPoint->StopLocation, CornerEdict->v.origin, 5.0f))
			{
				Object->NextStopIndex = StopIndex;
				return;
			}
		}
	}

	Object->NextStopIndex = CurrentStopIndex + 1;

	if (Object->NextStopIndex >= Object->StopPoints.size())
	{
		Object->NextStopIndex = 0;
	}

	AIMAP_SetDynamicObjectStatus(Object, EAIDynamicMapObjectState::OBJECTSTATE_IDLE);
}

// Checks whether the object has been locked by its master (e.g. a button which does nothing until something else has been welded)
static void AIMAP_UpdateDynamicObjectActiveState(DynamicMapObject* Object)
{
	CBaseToggle* ToggleEntityRef = dynamic_cast<CBaseToggle*>(CBaseEntity::Instance(Object->Edict));

	const bool bNewActiveState = (ToggleEntityRef)
		? !ToggleEntityRef->IsLockedByMaster()
		: true;

	Object->bActiveStateChanged = (Object->bIsActive != bNewActiveState);
	Object->bIsActive = bNewActiveState;
}

// Forgets about any triggers which can't be used any more. Returns true if the ways to activate this object have changed since the last update,
// either because a trigger has gone or because one has been locked or unlocked
static bool AIMAP_UpdateDynamicObjectTriggers(DynamicMapObject* Object)
{
	bool bTriggersChanged = false;

	for (auto TriggerIt = Object->Triggers.begin(); TriggerIt != Object->Triggers.end();)
	{
		const DynamicMapObject* ThisTriggerRef = TriggerIt->GetObjectRef();

		if (!ThisTriggerRef || !ThisTriggerRef->IsValid() || ThisTriggerRef->Type == EAIDynamicMapObjectType::MAPOBJECT_STATIC)
		{
			TriggerIt = Object->Triggers.erase(TriggerIt);
			bTriggersChanged = true;
			continue;
		}

		if (ThisTriggerRef->bActiveStateChanged)
		{
			bTriggersChanged = true;
		}

		++TriggerIt;
	}

	return bTriggersChanged;
}

// The ways to activate this object have changed, so work out again what's needed to get past it from each side
static void AIMAP_OnDynamicObjectTriggersChanged(DynamicMapObject* Object)
{
	if (!Object->IsRideablePlatformType()) { return; }

	// If it's moving then this will be worked out when it comes to rest
	if (Object->State == EAIDynamicMapObjectState::OBJECTSTATE_MOVING) { return; }

	Object->UndoOffMeshConnectionChanges();

	AIMAP_RefreshObjectConnections(Object);
	AIMAP_RefreshFlightObstacles(Object);
}

void AIMAP_UpdateDynamicMapObjects()
{
	if (DynamicMapObjects.empty()) { return; }

	bool bListModified = false;

	// Find out which triggers are locked or otherwise unusable before updating the states of the objects they trigger.
	for (auto it = DynamicMapObjects.begin(); it != DynamicMapObjects.end();)
	{
		DynamicMapObject* ThisObject = &it->second;

		if (!ThisObject->IsValid() && !ThisObject->bPendingDestroy)
		{
			ThisObject->Destroy();
			ThisObject->bPendingDestroy = true;
		}

		if (ThisObject->bPendingDestroy)
		{
			it = DynamicMapObjects.erase(it);
			bListModified = true;
			continue;
		}

		AIMAP_UpdateDynamicObjectActiveState(ThisObject);

		++it;
	}

	for (auto it = DynamicMapObjects.begin(); it != DynamicMapObjects.end(); it++)
	{
		DynamicMapObject* ThisObject = &it->second;

		const bool bTriggersChanged = AIMAP_UpdateDynamicObjectTriggers(ThisObject);

		if (ThisObject->State == EAIDynamicMapObjectState::OBJECTSTATE_START)
		{
			AIMAP_InitializeDynamicMapObject(ThisObject);
		}
		else if (bTriggersChanged)
		{
			AIMAP_OnDynamicObjectTriggersChanged(ThisObject);
		}

		switch (ThisObject->Type)
		{
			case EAIDynamicMapObjectType::MAPOBJECT_DOOR:
				AIMAP_UpdateDynamicDoorObject(ThisObject);
				break;
			case EAIDynamicMapObjectType::TRIGGER_BREAK:
				AIMAP_UpdateDynamicBreakableObject(ThisObject);
				break;
			case EAIDynamicMapObjectType::TRIGGER_TOUCH:
				AIMAP_UpdateDynamicTouchTriggerObject(ThisObject);
				break;
			case EAIDynamicMapObjectType::TRIGGER_WELD:
				AIMAP_UpdateDynamicWeldableObject(ThisObject);
				break;
			case EAIDynamicMapObjectType::MAPOBJECT_PLATFORM:
				AIMAP_UpdateDynamicPlatformObject(ThisObject);
				break;
			case EAIDynamicMapObjectType::MAPOBJECT_TRAIN:
				AIMAP_UpdateDynamicTrainObject(ThisObject);
				break;
			case EAIDynamicMapObjectType::TRIGGER_SHOOT:
			case EAIDynamicMapObjectType::TRIGGER_USE:
				AIMAP_UpdateDynamicButtonObject(ThisObject);
				break;
			case EAIDynamicMapObjectType::MAPOBJECT_STATIC:
				AIMAP_UpdateDynamicInactiveObject(ThisObject);
				break;
			default:
				break;
		}
	}

	if (bListModified)
	{
		AIMAP_RefreshDynamicHandleList();
	}
}

void AIMAP_UpdateDynamicInactiveObject(DynamicMapObject* InactiveObject)
{
	if (!InactiveObject || FNullEnt(InactiveObject->Edict)) { return;  }

	if (InactiveObject->Edict->v.velocity.Length() > 0.0f)
	{
		AIMAP_SetDynamicObjectStatus(InactiveObject, EAIDynamicMapObjectState::OBJECTSTATE_MOVING);
		return;
	}

	AIMAP_SetDynamicObjectStatus(InactiveObject, EAIDynamicMapObjectState::OBJECTSTATE_IDLE);
}

void AIMAP_UpdateDynamicButtonObject(DynamicMapObject* ButtonObject)
{
	if (!ButtonObject || FNullEnt(ButtonObject->Edict)) { return; }

	CBaseButton* ButtonRef = dynamic_cast<CBaseButton*>(CBaseEntity::Instance(ButtonObject->Edict));

	if (!ButtonRef) { return; }

	const TOGGLE_STATE ButtonOldState = ButtonObject->LastToggleState;
	const TOGGLE_STATE ButtonNewState = static_cast<TOGGLE_STATE>(ButtonRef->GetToggleState());

	if (ButtonOldState == ButtonNewState) { return; }

	ButtonObject->LastToggleState = ButtonNewState;

	if (ButtonNewState == TS_GOING_UP)
	{
		AIMAP_OnTriggerActivated(ButtonObject);
		AIMAP_SetDynamicObjectStatus(ButtonObject, EAIDynamicMapObjectState::OBJECTSTATE_MOVING);
		return;
	}

	if (ButtonNewState == TS_GOING_DOWN)
	{
		if (FBitSet(ButtonRef->pev->spawnflags, SF_BUTTON_TOGGLE))
		{
			AIMAP_OnTriggerActivated(ButtonObject);
		}

		AIMAP_SetDynamicObjectStatus(ButtonObject, EAIDynamicMapObjectState::OBJECTSTATE_MOVING);
		return;
	}

	if (ButtonNewState == TS_AT_BOTTOM)
	{
		// Button doesn't move so it will go direct from TS_AT_TOP to TS_AT_BOTTOM
		if (ButtonOldState == TS_AT_TOP)
		{
			AIMAP_OnTriggerActivated(ButtonObject);
		}

		AIMAP_SetDynamicObjectStatus(ButtonObject, EAIDynamicMapObjectState::OBJECTSTATE_IDLE);
		return;
	}

	if (ButtonNewState == TS_AT_TOP)
	{
		// Button doesn't move so it will go direct from TS_AT_BOTTOM to TS_AT_TOP
		if (ButtonOldState == TS_AT_BOTTOM)
		{
			AIMAP_OnTriggerActivated(ButtonObject);
		}

		const bool bIsToggle = ButtonRef->m_fStayPushed || FBitSet(ButtonRef->pev->spawnflags, SF_BUTTON_TOGGLE);

		if (bIsToggle)
		{
			// Button is single use only, remove it from the nav data as it no longer has a role to play
			if (ButtonRef->m_fStayPushed && !FBitSet(ButtonRef->pev->spawnflags, SF_BUTTON_TOGGLE))
			{
				ButtonObject->Edict = nullptr;
				return;
			}
			else
			{
				AIMAP_SetDynamicObjectStatus(ButtonObject, EAIDynamicMapObjectState::OBJECTSTATE_IDLE);
				return;
			}
		}

		AIMAP_SetDynamicObjectStatus(ButtonObject, EAIDynamicMapObjectState::OBJECTSTATE_PREPARING);
		return;
	}
}

void AIMAP_UpdateDynamicPlatformObject(DynamicMapObject* PlatformObject)
{
	if (!PlatformObject || !PlatformObject->IsValid()) { return; }

	CBaseToggle* PlatRef = dynamic_cast<CBaseToggle*>(CBaseEntity::Instance(PlatformObject->Edict));

	if (!PlatRef) { return; }

	const TOGGLE_STATE PlatOldState = PlatformObject->LastToggleState;
	const TOGGLE_STATE PlatCurrentState = static_cast<TOGGLE_STATE>(PlatRef->GetToggleState());

	if (PlatOldState == PlatCurrentState) { return; }

	PlatformObject->LastToggleState = PlatCurrentState;

	if (PlatCurrentState == TS_GOING_UP || PlatCurrentState == TS_GOING_DOWN)
	{
		// Do this every time rather than only when we start moving, since we can reverse direction part-way (e.g. if a player is in the way)
		if (const CBaseToggle* BaseToggle = dynamic_cast<CBaseToggle*>(PlatformObject->ObjectRef))
		{
			// Final destination is an entity origin, so convert it to the object's centre to match our stop locations
			const Vector FinalDestination = UTIL_GetCentreOfEntity(PlatformObject->Edict) + (BaseToggle->m_vecFinalDest - PlatformObject->Edict->v.origin);

			for (int32 StopIndex = 0; StopIndex < PlatformObject->StopPoints.size(); StopIndex++)
			{
				const DynamicMapObjectStop* StopPoint = &PlatformObject->StopPoints[StopIndex];

				if (vEquals(StopPoint->StopLocation, FinalDestination, 5.0f))
				{
					PlatformObject->NextStopIndex = StopIndex;
					break;
				}
			}
		}

		PlatformObject->CurrentStop = nullptr;

		AIMAP_SetDynamicObjectStatus(PlatformObject, EAIDynamicMapObjectState::OBJECTSTATE_MOVING);
		return;
	}

	if (PlatCurrentState == TS_AT_TOP || PlatCurrentState == TS_AT_BOTTOM)
	{
		if (PlatformObject->State == EAIDynamicMapObjectState::OBJECTSTATE_MOVING)
		{
			for (int32 StopIndex = 0; StopIndex < PlatformObject->StopPoints.size(); StopIndex++)
			{
				const DynamicMapObjectStop* StopPoint = &PlatformObject->StopPoints[StopIndex];

				if (vEquals(StopPoint->StopLocation, UTIL_GetCentreOfEntity(PlatformObject->Edict), 5.0f))
				{
					PlatformObject->CurrentStop = &PlatformObject->StopPoints[StopIndex];
					PlatformObject->NextStopIndex = (StopIndex + 1 < PlatformObject->StopPoints.size()) ? StopIndex + 1 : 0;
					break;
				}
			}
		}

		const EAIDynamicMapObjectState NewState = (PlatCurrentState == TS_AT_BOTTOM || PlatRef->pev->spawnflags & SF_PLAT_TOGGLE)
			? EAIDynamicMapObjectState::OBJECTSTATE_IDLE
			: EAIDynamicMapObjectState::OBJECTSTATE_PREPARING;

		AIMAP_SetDynamicObjectStatus(PlatformObject, NewState);
	}
}

void AIMAP_UpdateDynamicTrainObject(DynamicMapObject* TrainObject)
{
	if (!TrainObject || FNullEnt(TrainObject->Edict)) { return; }

	CBaseToggle* TrainRef = dynamic_cast<CBaseToggle*>(CBaseEntity::Instance(TrainObject->Edict));

	if (!TrainRef) { return; }

	// We have no way of activating this door. It's now a permanent blockage once it finishes moving
	if (TrainObject->Triggers.size() == 0)
	{
		TrainObject->Type = EAIDynamicMapObjectType::MAPOBJECT_STATIC;
	}

	if (TrainObject->Edict->v.velocity.Length() > 0.0f)
	{
		if (TrainObject->State != EAIDynamicMapObjectState::OBJECTSTATE_MOVING)
		{
			TrainObject->CurrentStop = nullptr;
		}

		AIMAP_SetDynamicObjectStatus(TrainObject, EAIDynamicMapObjectState::OBJECTSTATE_MOVING);

		return;
	}

	// Train isn't moving now

	// It WAS moving: handle stuff here
	if (TrainObject->State == EAIDynamicMapObjectState::OBJECTSTATE_MOVING)
	{
		for (int32 StopIndex = 0; StopIndex < TrainObject->StopPoints.size(); StopIndex++)
		{
			const DynamicMapObjectStop* StopPoint = &TrainObject->StopPoints[StopIndex];

			if (vEquals(StopPoint->StopLocation, UTIL_GetCentreOfEntity(TrainObject->Edict), 5.0f))
			{
				TrainObject->CurrentStop = &TrainObject->StopPoints[StopIndex];
				break;
			}
		}

		CBaseEntity* NextPathCorner = TrainRef->GetNextTarget();

		if (NextPathCorner)
		{
			const edict_t* CornerEdict = NextPathCorner->edict();

			if (!FNullEnt(CornerEdict))
			{
				for (int32 StopIndex = 0; StopIndex < TrainObject->StopPoints.size(); StopIndex++)
				{
					const DynamicMapObjectStop* StopPoint = &TrainObject->StopPoints[StopIndex];

					if (vEquals(StopPoint->StopLocation, CornerEdict->v.origin, 5.0f))
					{
						TrainObject->NextStopIndex = StopIndex;
						break;
					}
				}
			}
		}
	}

	if (TrainObject->State != EAIDynamicMapObjectState::OBJECTSTATE_PREPARING)
	{
		const DynamicMapObjectStop* CurrentStop = TrainObject->GetCurrentStop();

		if (CurrentStop && !CurrentStop->bWaitForRetrigger)
		{
			AIMAP_SetDynamicObjectStatus(TrainObject, EAIDynamicMapObjectState::OBJECTSTATE_PREPARING);
		}
		else
		{
			AIMAP_SetDynamicObjectStatus(TrainObject, EAIDynamicMapObjectState::OBJECTSTATE_IDLE);
		}
	}
}

void AIMAP_UpdateDynamicDoorObject(DynamicMapObject* DoorObject)
{
	if (!DoorObject || FNullEnt(DoorObject->Edict)) { return; }

	CBaseDoor* DoorRef = dynamic_cast<CBaseDoor*>(CBaseEntity::Instance(DoorObject->Edict));

	if (!DoorRef) { return; }

	// We have no way of activating this door. It's now a permanent blockage once it finishes moving
	if (DoorObject->Triggers.size() == 0 || (!DoorObject->bToggleActive && DoorObject->Wait < 0.0f))
	{
		DoorObject->Type = EAIDynamicMapObjectType::MAPOBJECT_STATIC;
	}

	const TOGGLE_STATE DoorCurrentState = static_cast<TOGGLE_STATE>(DoorRef->GetToggleState());

	if (DoorCurrentState == TS_GOING_UP || DoorCurrentState == TS_GOING_DOWN)
	{
		// Do this every time rather than only when we start moving, since we can reverse direction part-way (e.g. if a player is in the way)
		if (const CBaseToggle* BaseToggle = dynamic_cast<CBaseToggle*>(DoorObject->ObjectRef))
		{
			// Final destination is an entity origin, so convert it to the object's centre to match our stop locations
			const Vector FinalDestination = UTIL_GetCentreOfEntity(DoorObject->Edict) + (BaseToggle->m_vecFinalDest - DoorObject->Edict->v.origin);

			for (int32 StopIndex = 0; StopIndex < DoorObject->StopPoints.size(); StopIndex++)
			{
				const DynamicMapObjectStop* StopPoint = &DoorObject->StopPoints[StopIndex];

				if (vEquals(StopPoint->StopLocation, FinalDestination, 5.0f))
				{
					DoorObject->NextStopIndex = StopIndex;
					break;
				}
			}
		}

		DoorObject->CurrentStop = nullptr;

		AIMAP_SetDynamicObjectStatus(DoorObject, EAIDynamicMapObjectState::OBJECTSTATE_MOVING);
		return;
	}

	if (DoorObject->State == EAIDynamicMapObjectState::OBJECTSTATE_MOVING)
	{
		for (int32 StopIndex = 0; StopIndex < DoorObject->StopPoints.size(); StopIndex++)
		{
			const DynamicMapObjectStop* StopPoint = &DoorObject->StopPoints[StopIndex];

			if (vEquals(StopPoint->StopLocation, UTIL_GetCentreOfEntity(DoorObject->Edict), 5.0f))
			{
				DoorObject->CurrentStop = &DoorObject->StopPoints[StopIndex];
				DoorObject->NextStopIndex = StopIndex + 1;

				if (DoorObject->NextStopIndex >= DoorObject->StopPoints.size())
				{
					DoorObject->NextStopIndex = 0;
				}

				break;
			}
		}
	}

	if (DoorObject->State != EAIDynamicMapObjectState::OBJECTSTATE_PREPARING && DoorCurrentState == TS_AT_BOTTOM)
	{
		AIMAP_SetDynamicObjectStatus(DoorObject, EAIDynamicMapObjectState::OBJECTSTATE_IDLE);
		return;
	}

	if (DoorObject->State != EAIDynamicMapObjectState::OBJECTSTATE_PREPARING && DoorCurrentState == TS_AT_TOP)
	{
		if (DoorObject->bToggleActive)
		{
			AIMAP_SetDynamicObjectStatus(DoorObject, EAIDynamicMapObjectState::OBJECTSTATE_IDLE);
		}
		else
		{
			AIMAP_SetDynamicObjectStatus(DoorObject, EAIDynamicMapObjectState::OBJECTSTATE_PREPARING);
		}

		return;
	}
}

void AIMAP_UpdateDynamicTouchTriggerObject(DynamicMapObject* TriggerObject)
{
	if (!TriggerObject || FNullEnt(TriggerObject->Edict)) { return; }

	if (TriggerObject->State == EAIDynamicMapObjectState::OBJECTSTATE_IDLE && TriggerObject->Edict->v.nextthink > 0.0f)
	{
		AIMAP_OnTriggerActivated(TriggerObject);

		AIMAP_SetDynamicObjectStatus(TriggerObject, EAIDynamicMapObjectState::OBJECTSTATE_PREPARING);

		// This is a trigger once, so it now needs to remove itself from the object list
		if (TriggerObject->Wait < 0.0f)
		{
			TriggerObject->Edict = nullptr;
			return;
		}
	}

	if (TriggerObject->State == EAIDynamicMapObjectState::OBJECTSTATE_PREPARING && TriggerObject->Edict->v.nextthink <= 0.0f)
	{
		AIMAP_SetDynamicObjectStatus(TriggerObject, EAIDynamicMapObjectState::OBJECTSTATE_IDLE);
	}
}

void AIMAP_UpdateDynamicBreakableObject(DynamicMapObject* BreakableObject)
{
	if (!BreakableObject || FNullEnt(BreakableObject->Edict)) { return; }

	AIMAP_SetDynamicObjectStatus(BreakableObject, EAIDynamicMapObjectState::OBJECTSTATE_IDLE);

	if (BreakableObject->Edict->v.health <= 0.0f)
	{
		AIMAP_OnTriggerActivated(BreakableObject);
		BreakableObject->Edict = nullptr;
		return;
	}
}

void AIMAP_UpdateDynamicWeldableObject(DynamicMapObject* WeldableObject)
{
	if (!WeldableObject || FNullEnt(WeldableObject->Edict)) { return; }

	AIMAP_SetDynamicObjectStatus(WeldableObject, EAIDynamicMapObjectState::OBJECTSTATE_IDLE);

	AvHWeldable* WeldableRef = dynamic_cast<AvHWeldable*>(CBaseEntity::Instance(WeldableObject->Edict));

	if (WeldableRef && WeldableRef->GetIsWelded())
	{
		AIMAP_OnTriggerActivated(WeldableObject);

		if (WeldableRef->GetWeldOpens())
		{
			WeldableObject->Destroy();
		}
		else
		{
			WeldableObject->Type = EAIDynamicMapObjectType::MAPOBJECT_STATIC;
			AIMAP_ForceRefreshDynamicObjectConnections(WeldableObject);
			AIMAP_OnDynamicMapObjectBecomeIdle(WeldableObject);
		}

		return;
	}
}

DynamicMapObjectHandle AIMAP_GetBestTriggerForObject_Internal(const NavAgentProfile* NavProfile, const DynamicMapObject* ObjectToActivate, const Vector& ActivateLocation)
{
	DynamicMapObjectHandle NullHandle = DynamicMapObjectHandle();

	if (!NavProfile || !NavProfile->IsValid()) { return NullHandle; }
	if (vIsZero(ActivateLocation)) { return NullHandle; }
	if (!ObjectToActivate || !ObjectToActivate->IsValid()) { return NullHandle; }

	if (ObjectToActivate->GetNumTriggers() == 0) { return NullHandle; }

	DynamicMapObjectHandle WinningHandle = DynamicMapObjectHandle();
	const DynamicMapObject* WinningTrigger = nullptr;

	Vector FromLoc = ActivateLocation;

	float MinDist = FLT_MAX;

	// This object is triggered by itself, such as a door set to USE_ONLY or a func_plat which needs to be touched to activate
	if (ObjectToActivate->Triggers.size() == 1 && ObjectToActivate->Triggers[0].GetObjectRef() == ObjectToActivate)
	{
		return ObjectToActivate->Triggers[0];
	}

	for (auto it = ObjectToActivate->Triggers.begin(); it != ObjectToActivate->Triggers.end(); it++)
	{
		DynamicMapObjectHandle FoundObjectHandle = *it;

		const DynamicMapObject* ThisTrigger = FoundObjectHandle.GetObjectRef();

		if (!ThisTrigger || !ThisTrigger->bIsActive) { continue; }

		// For triggers we can activate from a distance and are in our LOS, short-cut and add them to the list
		if (ThisTrigger->Type == EAIDynamicMapObjectType::TRIGGER_SHOOT || ThisTrigger->Type == EAIDynamicMapObjectType::TRIGGER_BREAK)
		{
			TraceResult hit;

			UTIL_TraceLine(ActivateLocation + Vector(0.0f, 0.0f, 5.0f), UTIL_GetCentreOfEntity(ThisTrigger->Edict), ignore_monsters, ignore_glass, nullptr, &hit);

			if (hit.pHit == ThisTrigger->Edict)
			{
				float ThisDist = vDist3DSq(FromLoc, UTIL_GetCentreOfEntity(ThisTrigger->Edict));

				if (ThisDist < MinDist)
				{
					WinningTrigger = ThisTrigger;
					WinningHandle = FoundObjectHandle;
					MinDist = ThisDist;
				}

				continue;
			}
		}

		Vector TriggerLocation = AIMAP_GetButtonFloorLocation(NavProfile, FromLoc, ThisTrigger->Edict);

		if (vIsZero(TriggerLocation))
		{
			TriggerLocation = UTIL_GetClosestPointOnEntityToLocation(FromLoc, ThisTrigger->Edict);
		}

		const float MaxDist = (ThisTrigger->Type == EAIDynamicMapObjectType::TRIGGER_BREAK || ThisTrigger->Type == EAIDynamicMapObjectType::TRIGGER_SHOOT) ? UTIL_MetresToGoldSrcUnits(5.0f) : 64.0f;

		if (!AINAV_IsPointReachable(NavProfile, FromLoc, TriggerLocation, MaxDist)) { continue; }

		if (AIMAP_IsPathBlockedByObject(NavProfile, FromLoc, TriggerLocation, ObjectToActivate)) { continue; }

		const float ThisDist = vDist3DSq(FromLoc, TriggerLocation);

		// If we have an alternative trigger that doesn't require welding, then prefer that since it avoids locking out players without a welder
		const bool bCanReplaceWeldTrigger = (WinningTrigger)
			? (WinningTrigger->Type == EAIDynamicMapObjectType::TRIGGER_WELD && ThisTrigger->Type != EAIDynamicMapObjectType::TRIGGER_WELD)
			: true;

		if (ThisDist < MinDist || bCanReplaceWeldTrigger)
		{
			MinDist = ThisDist;
			WinningTrigger = ThisTrigger;
			WinningHandle = FoundObjectHandle;
		}
	}

	return WinningHandle;
}

DynamicMapObjectHandle AIMAP_TraceForDynamicObject(const Vector& TraceFrom, const Vector& TraceTo)
{
	TraceResult Hit;
	UTIL_TraceHull(TraceFrom, TraceTo, ignore_monsters, head_hull, nullptr, &Hit);

	return AIMAP_GetDynamicObjectByEdict(Hit.pHit);
}

void AIMAP_OnTriggerActivated(DynamicMapObject* UsedObject)
{
	if (!UsedObject || !UsedObject->IsValid()) { return; }

	if (!UsedObject->bIsActive) { return; }

	UsedObject->NumTimesActivated++;

	UsedObject->LastActivatedTime = gpGlobals->time;

	UsedObject->State = EAIDynamicMapObjectState::OBJECTSTATE_PREPARING;

	for (auto it = UsedObject->Targets.begin(); it != UsedObject->Targets.end(); it++)
	{
		DynamicMapObjectHandle FoundObjectHandle = AIMAP_GetDynamicObjectByEdict(*it);

		if (!FoundObjectHandle.IsValid()) { continue; }

		DynamicMapObject* TargetObject = FoundObjectHandle.GetObjectRef_Mutable();

		if (!TargetObject || !TargetObject->IsValid()) { continue; }

		AIMAP_OnTriggerActivated(TargetObject);
	}
}

void AIMAP_SetDynamicObjectStatus(DynamicMapObject* Object, EAIDynamicMapObjectState NewState)
{
	if (!Object || !Object->IsValid()) { return; }

	if (NewState == Object->State) { return; }

	Object->State = NewState;

	if (NewState == EAIDynamicMapObjectState::OBJECTSTATE_MOVING)
	{
		AIMAP_OnDynamicMapObjectStopIdle(Object);
	}

	if (NewState == EAIDynamicMapObjectState::OBJECTSTATE_IDLE)
	{
		AIMAP_OnDynamicMapObjectBecomeIdle(Object);
	}
}

static bool AIMAP_DoConnectionPointsMatch(const NavOffMeshConnection* Connection, const Vector& StartPoint, const Vector& EndPoint, float MaxDist)
{
	return vDist2DSq(Connection->FromLocation, StartPoint) < sqrf(MaxDist)
		&& vDist2DSq(Connection->ToLocation, EndPoint) < sqrf(MaxDist)
		&& fabsf(Connection->FromLocation.z - StartPoint.z) < max_ai_jump_height
		&& fabsf(Connection->ToLocation.z - EndPoint.z) < max_ai_jump_height;
}

bool AIMAP_CanRideObjectInsteadOfFalling(const DynamicMapObject* Object, const NavOffMeshConnection* FallConnection)
{
	if (!Object || !Object->IsValid() || !Object->IsRideablePlatformType() || !FallConnection) { return false; }

	if (!FallConnection->HasDefaultFlag(EAINavMovementFlag::NAV_FLAG_FALL | EAINavMovementFlag::NAV_FLAG_FATALFALL)) { return false; }

	const NavMesh* FoundMesh = AIMESH_GetNavMeshAtIndex(FallConnection->NavMeshIndex);

	if (!FoundMesh) { return false; }

	// The lift needs to get on and off at roughly the same places as the fall for it to be a like-for-like replacement
	const float MaxDist = Object->Edict->v.size.Length2D() + 64.0f;

	for (auto it = FoundMesh->MeshConnectionHandles.begin(); it != FoundMesh->MeshConnectionHandles.end(); it++)
	{
		const NavOffMeshConnection* ThisConnection = it->GetConnectionRef();

		if (!ThisConnection || ThisConnection->LinkedObject != Object->Edict || !ThisConnection->HasFlag(EAINavMovementFlag::NAV_FLAG_PLATFORM)) { continue; }

		if (AIMAP_DoConnectionPointsMatch(FallConnection, ThisConnection->FromLocation, ThisConnection->ToLocation, MaxDist)) { return true; }

		if (ThisConnection->bIsBiDirectional && AIMAP_DoConnectionPointsMatch(FallConnection, ThisConnection->ToLocation, ThisConnection->FromLocation, MaxDist)) { return true; }
	}

	return false;
}

void AIMAP_ForceRefreshDynamicObjectConnections(DynamicMapObject* Object)
{
	if (!Object || !Object->IsValid()) { return; }

	for (auto it = Object->Targets.begin(); it != Object->Targets.end(); it++)
	{
		DynamicMapObjectHandle FoundObjectHandle = AIMAP_GetDynamicObjectByEdict(*it);

		if (!FoundObjectHandle.IsValid()) { continue; }

		DynamicMapObject* TargetObject = FoundObjectHandle.GetObjectRef_Mutable();

		if (!TargetObject || !TargetObject->IsValid()) { continue; }

		AIMAP_ForceRefreshDynamicObjectConnections(TargetObject);
	}

	Object->UndoOffMeshConnectionChanges();

	if (Object->State == EAIDynamicMapObjectState::OBJECTSTATE_MOVING) { return; }

	if (Object->StopPoints.empty()) { return; }

	if (Object->Type == EAIDynamicMapObjectType::MAPOBJECT_STATIC)
	{
		int CurrStopIndex = (Object->NextStopIndex > 0) ? Object->NextStopIndex - 1 : Object->StopPoints.size() - 1;

		for (auto it = Object->StopPoints[CurrStopIndex].AffectedConnections.begin(); it != Object->StopPoints[CurrStopIndex].AffectedConnections.end();)
		{
			OffMeshConnectionHandle& ThisConnectionHandle = (*it);

			if (!ThisConnectionHandle.IsValid())
			{
				it = Object->StopPoints[CurrStopIndex].AffectedConnections.erase(it);
				continue;
			}

			AIMESH_ModifyOffMeshConnectionFlag(ThisConnectionHandle, EAINavMovementFlag::NAV_FLAG_DISABLED);

			++it;
		}

		AIMAP_RefreshFlightObstacles(Object);
		return;
	}

	// Door is not permanently blocking anything and can still be activated. We need to do a more nuanced take on how connections are modified
	AIMAP_RefreshObjectConnections(Object);
	AIMAP_RefreshFlightObstacles(Object);
}

// What does a bot need to be able to do to activate this object from a location? Returns NAV_FLAG_DISABLED if there's no way to do it from there
static EAINavMovementFlag AIMAP_GetFlagNeededToActivateObject(const NavAgentProfile* NavProfile, const DynamicMapObject* Object, const Vector& Location)
{
	const DynamicMapObjectHandle BestTriggerHandle = AIMAP_GetBestTriggerForObject_Internal(NavProfile, Object, Location);
	const DynamicMapObject* BestTrigger = BestTriggerHandle.GetObjectRef();

	if (!BestTrigger || !BestTrigger->IsValid()) { return EAINavMovementFlag::NAV_FLAG_DISABLED; }

	return (BestTrigger->Type == EAIDynamicMapObjectType::TRIGGER_WELD)
		? EAINavMovementFlag::NAV_FLAG_WELD
		: EAINavMovementFlag::NAV_FLAG_NONE;
}

void AIMAP_RefreshObjectConnections(DynamicMapObject* Object)
{
	if (!Object || !Object->IsValid() || Object->StopPoints.empty()) { return; }

	// The idea is that if a connection is one-way, we detect how we can activate the door from that side and modify the connection flag accordingly
	// Two-way connections will end up being treated like a one-way connection, so use 2 one-way connections if a door requires different capabilities for each side!

	const int CurrStopIndex = (Object->NextStopIndex > 0) ? Object->NextStopIndex - 1 : Object->StopPoints.size() - 1;

	const NavAgentProfile* DefaultBase = GetBaseAgentProfile(EAINavProfileIndex::NAV_PROFILE_DEFAULT);

	NavAgentProfile TestProfile = *DefaultBase;

	// Remember what we find for each connection, so that the flight graph can be updated to match. See AIMAP_GetFlightBlockingFlags
	Object->BlockedCrossings.clear();

	for (auto it = Object->StopPoints[CurrStopIndex].AffectedConnections.begin(); it != Object->StopPoints[CurrStopIndex].AffectedConnections.end();)
	{
		OffMeshConnectionHandle& ThisConnectionHandle = (*it);

		const NavOffMeshConnection* ThisConnection = ThisConnectionHandle.GetConnectionRef();

		if (!ThisConnection)
		{
			it = Object->StopPoints[CurrStopIndex].AffectedConnections.erase(it);
			continue;
		}

		DynamicMapObjectCrossing ThisCrossing;
		ThisCrossing.FromLocation = ThisConnection->FromLocation;
		ThisCrossing.ToLocation = ThisConnection->ToLocation;
		ThisCrossing.RequiredFlag = AIMAP_GetFlagNeededToActivateObject(&TestProfile, Object, ThisConnection->FromLocation);

		Object->BlockedCrossings.push_back(ThisCrossing);

		if (ThisCrossing.RequiredFlag != EAINavMovementFlag::NAV_FLAG_NONE)
		{
			AIMESH_ModifyOffMeshConnectionFlag(ThisConnectionHandle, ThisCrossing.RequiredFlag);
		}
		else if (AIMAP_CanRideObjectInsteadOfFalling(Object, ThisConnection))
		{
			AIMESH_ModifyOffMeshConnectionFlag(ThisConnectionHandle, EAINavMovementFlag::NAV_FLAG_DISABLED);
		}

		++it;
	}
}

// Returns whichever of the two flags is harder to get past
static EAINavMovementFlag AIMAP_GetMostRestrictiveFlag(EAINavMovementFlag FirstFlag, EAINavMovementFlag SecondFlag)
{
	if (EnumHasAnyFlags(FirstFlag | SecondFlag, EAINavMovementFlag::NAV_FLAG_DISABLED)) { return EAINavMovementFlag::NAV_FLAG_DISABLED; }
	if (EnumHasAnyFlags(FirstFlag | SecondFlag, EAINavMovementFlag::NAV_FLAG_WELD)) { return EAINavMovementFlag::NAV_FLAG_WELD; }

	return EAINavMovementFlag::NAV_FLAG_NONE;
}

// Works out the flags for each direction using the off-mesh connections which go past the object, so that flying and walking bots follow the same rules
static DynamicMapObjectFlightFlags AIMAP_GetFlightFlagsFromConnections(const DynamicMapObject* Object)
{
	EAINavMovementFlag StrictestFlag = EAINavMovementFlag::NAV_FLAG_NONE;

	for (auto it = Object->BlockedCrossings.begin(); it != Object->BlockedCrossings.end(); it++)
	{
		StrictestFlag = AIMAP_GetMostRestrictiveFlag(StrictestFlag, it->RequiredFlag);
	}

	// If we can't tell which direction is which, then play it safe and use the strictest flag for both
	const DynamicMapObjectFlightFlags SameBothWays = DynamicMapObjectFlightFlags(StrictestFlag);

	// It isn't blocking any connections where it is now
	if (Object->BlockedCrossings.empty()) { return SameBothWays; }

	FlightCrossing Crossing;

	if (!AIFLIGHT_GetObjectCrossing(Object->Edict, Crossing)) { return SameBothWays; }

	const Vector ObjectCentre = UTIL_GetCentreOfEntity(Object->Edict);

	// Connections start and end on the floor, so raise them up a bit. Otherwise a point standing on top of a hatch could look like it's underneath
	const auto IsPastObject = [&](const Vector& Location)
	{
		return vDotProduct((Location + Vector(0.0f, 0.0f, 18.0f)) - ObjectCentre, Crossing.Direction) > 0.0f;
	};

	// The first of each is for going in the crossing's direction, and the second is for coming back
	EAINavMovementFlag Flags[2] = { EAINavMovementFlag::NAV_FLAG_NONE, EAINavMovementFlag::NAV_FLAG_NONE };
	bool bFoundConnection[2] = { false, false };
	Vector StartLocation[2] = { ZERO_VECTOR, ZERO_VECTOR };

	for (auto it = Object->BlockedCrossings.begin(); it != Object->BlockedCrossings.end(); it++)
	{
		const bool bStartsPast = IsPastObject(it->FromLocation);

		// This stays on one side of the object, so it tells us nothing about going through it
		if (bStartsPast == IsPastObject(it->ToLocation)) { continue; }

		const int Direction = (bStartsPast) ? 1 : 0;

		Flags[Direction] = AIMAP_GetMostRestrictiveFlag(Flags[Direction], it->RequiredFlag);
		bFoundConnection[Direction] = true;

		// To come back the other way, you would start from where this one ends
		StartLocation[1 - Direction] = it->ToLocation;
	}

	if (!bFoundConnection[0] && !bFoundConnection[1]) { return SameBothWays; }

	// The connections might only go one way (e.g. a fall), but something which can fly could still try to go back. See how we'd open the door from there
	if (Object->Type == EAIDynamicMapObjectType::MAPOBJECT_DOOR)
	{
		const NavAgentProfile* DefaultProfile = GetBaseAgentProfile(EAINavProfileIndex::NAV_PROFILE_DEFAULT);

		for (int Direction = 0; Direction < 2; Direction++)
		{
			if (bFoundConnection[Direction]) { continue; }

			Flags[Direction] = AIMAP_GetFlagNeededToActivateObject(DefaultProfile, Object, StartLocation[Direction]);
		}
	}

	DynamicMapObjectFlightFlags Result;
	Result.ForwardDirection = Crossing.Direction;
	Result.ForwardFlag = Flags[0];
	Result.BackwardFlag = Flags[1];
	return Result;
}

// What does a bot need to be able to do to activate this object, if it can only fly there? Assumes that the object is currently blocking the flight graph,
// so that any triggers on the other side of it don't count
static EAINavMovementFlag AIMAP_GetFlagNeededToActivateByFlying(const DynamicMapObject* Object, const Vector& Location)
{
	const NavAgentProfile* FlyingProfile = GetBaseAgentProfile(EAINavProfileIndex::NAV_PROFILE_LERK);

	EAINavMovementFlag BestFlag = EAINavMovementFlag::NAV_FLAG_DISABLED;

	for (auto it = Object->Triggers.begin(); it != Object->Triggers.end(); it++)
	{
		const DynamicMapObject* ThisTrigger = it->GetObjectRef();

		if (!ThisTrigger || !ThisTrigger->IsValid() || !ThisTrigger->bIsActive) { continue; }

		const bool bNeedsWelding = (ThisTrigger->Type == EAIDynamicMapObjectType::TRIGGER_WELD);

		// We already know about a different one which can be welded, so this wouldn't change anything
		if (bNeedsWelding && BestFlag == EAINavMovementFlag::NAV_FLAG_WELD) { continue; }

		// Big triggers can be used from anywhere along them, otherwise go for the middle
		const bool bIsLarge = (ThisTrigger->Edict->v.size.x > 64.0f || ThisTrigger->Edict->v.size.y > 64.0f);
		const Vector TriggerLocation = (bIsLarge)
			? UTIL_GetClosestPointOnEntityToLocation(Location, ThisTrigger->Edict)
			: UTIL_GetCentreOfEntity(ThisTrigger->Edict);

		// Buttons are usually set into a wall, so find the open space in front of it. We have to be able to get to that exact spot, as being
		// close enough isn't good enough when the button could be right on the other side of the door
		Vector UseLocation;

		if (!AIFLIGHT_FindNearestOpenPoint(TriggerLocation, *FlyingProfile, 64.0f, UseLocation)) { continue; }
		if (!AIFLIGHT_IsPointReachable(Location, UseLocation, *FlyingProfile)) { continue; }

		// It doesn't get any better than this, so there's no need to check the rest
		if (!bNeedsWelding) { return EAINavMovementFlag::NAV_FLAG_NONE; }

		BestFlag = EAINavMovementFlag::NAV_FLAG_WELD;
	}

	return BestFlag;
}

// Works out the flags for an object with no off-mesh connections going past it, as it could be somewhere that you can only reach by flying
static DynamicMapObjectFlightFlags AIMAP_GetFlightFlagsFromTriggers(DynamicMapObject* Object)
{
	// Start with the best that any of the triggers can offer, ignoring where they are
	EAINavMovementFlag BestFlag = EAINavMovementFlag::NAV_FLAG_DISABLED;
	bool bOnlyTouchTriggers = true;

	for (auto it = Object->Triggers.begin(); it != Object->Triggers.end(); it++)
	{
		const DynamicMapObject* ThisTrigger = it->GetObjectRef();

		if (!ThisTrigger || !ThisTrigger->IsValid()) { continue; }

		if (ThisTrigger->Type != EAIDynamicMapObjectType::TRIGGER_WELD)
		{
			BestFlag = EAINavMovementFlag::NAV_FLAG_NONE;
		}
		else if (BestFlag != EAINavMovementFlag::NAV_FLAG_NONE)
		{
			BestFlag = EAINavMovementFlag::NAV_FLAG_WELD;
		}

		bOnlyTouchTriggers = bOnlyTouchTriggers && (ThisTrigger->Type == EAIDynamicMapObjectType::TRIGGER_TOUCH);
	}

	const DynamicMapObjectFlightFlags SameBothWays = DynamicMapObjectFlightFlags(BestFlag);

	// Nothing can open it, so it doesn't matter which side we're on
	if (BestFlag == EAINavMovementFlag::NAV_FLAG_DISABLED) { return SameBothWays; }

	// Doors which open when you touch them, or walk up to them, work the same from either side. Lifts have open space all around them, so there's no side to be on
	if (Object->Type != EAIDynamicMapObjectType::MAPOBJECT_DOOR || Object->IsSelfActivated() || bOnlyTouchTriggers) { return SameBothWays; }

	FlightCrossing Crossing;

	if (!AIFLIGHT_GetObjectCrossing(Object->Edict, Crossing)) { return SameBothWays; }

	// Shut the door completely while we check, so that we only find triggers which can be reached without going through it
	const FlightBlockerHandle BlockingHandle = AIFLIGHT_AddBlockingEdict(Object->Edict, EAINavMovementFlag::NAV_FLAG_DISABLED);

	if (!BlockingHandle.IsValid()) { return SameBothWays; }

	Object->FlightObstacles.clear();
	Object->FlightObstacles.push_back(BlockingHandle);

	DynamicMapObjectFlightFlags Result;
	Result.ForwardDirection = Crossing.Direction;
	Result.ForwardFlag = AIMAP_GetFlagNeededToActivateByFlying(Object, Crossing.StartPoint);
	Result.BackwardFlag = AIMAP_GetFlagNeededToActivateByFlying(Object, Crossing.EndPoint);

	const bool bCanActivate = Result.ForwardFlag != EAINavMovementFlag::NAV_FLAG_DISABLED || Result.BackwardFlag != EAINavMovementFlag::NAV_FLAG_DISABLED;

	// If we couldn't get to a trigger from either side, then it must be somewhere that you can't fly to. Someone else could still open it for us
	return (bCanActivate) ? Result : SameBothWays;
}

DynamicMapObjectFlightFlags AIMAP_GetFlightBlockingFlags(DynamicMapObject* Object)
{
	const DynamicMapObjectFlightFlags NotBlocking = DynamicMapObjectFlightFlags(EAINavMovementFlag::NAV_FLAG_NONE);

	// We only care about solid objects which are at rest. If something is moving then we wait and see where it ends up
	if (!Object || !Object->IsValid() || !Object->BlocksMovement() || Object->State == EAIDynamicMapObjectState::OBJECTSTATE_MOVING) { return NotBlocking; }

	// This is never going to move again
	if (Object->Type == EAIDynamicMapObjectType::MAPOBJECT_STATIC) { return DynamicMapObjectFlightFlags(EAINavMovementFlag::NAV_FLAG_DISABLED); }

	if (Object->Type == EAIDynamicMapObjectType::TRIGGER_WELD) { return DynamicMapObjectFlightFlags(EAINavMovementFlag::NAV_FLAG_WELD); }

	// Anything else which doesn't move can simply be broken or pressed
	if (!Object->IsRideablePlatformType()) { return NotBlocking; }

	for (auto it = Object->StopPoints.begin(); it != Object->StopPoints.end(); it++)
	{
		// Off-mesh connections go past this object, so we already know how it can be activated from either side
		if (!it->AffectedConnections.empty()) { return AIMAP_GetFlightFlagsFromConnections(Object); }
	}

	// The nav mesh knows nothing about this object. Go by what activates it instead
	return AIMAP_GetFlightFlagsFromTriggers(Object);
}

void AIMAP_RefreshFlightObstacles(DynamicMapObject* Object)
{
	if (!Object) { return; }

	const DynamicMapObjectFlightFlags BlockingFlags = AIMAP_GetFlightBlockingFlags(Object);

	if (BlockingFlags.ForwardFlag == EAINavMovementFlag::NAV_FLAG_NONE && BlockingFlags.BackwardFlag == EAINavMovementFlag::NAV_FLAG_NONE)
	{
		Object->ClearFlightObstacles();
		return;
	}

	// If this object is already blocking the flight graph, then this updates the existing blocker rather than adding another
	const FlightBlockerHandle NewBlockingHandle = AIFLIGHT_AddBlockingEdict(Object->Edict, BlockingFlags.ForwardDirection, BlockingFlags.ForwardFlag, BlockingFlags.BackwardFlag);

	if (!NewBlockingHandle.IsValid()) { return; }

	Object->FlightObstacles.clear();
	Object->FlightObstacles.push_back(NewBlockingHandle);
}

void AIMAP_OnWeldableObjectBecomeIdle(DynamicMapObject* Object)
{
	if (!Object) { return; }

	AvHWeldable* WeldableRef = dynamic_cast<AvHWeldable*>(Object->ObjectRef);

	if (!WeldableRef) { return; }

	// Only apply the temporary obstacles if the weldable object starts solid and has to be welded open
	if (WeldableRef->GetWeldOpens())
	{
		AIMAP_ApplyTempObstaclesToObject(Object, EAINavArea::NAV_AREA_WELDABLE);
	}

	if (Object->StopPoints.size() == 0) { return; }

	// Weldable triggers can never move, so will only ever have one stop point (their spawn position)
	for (auto it = Object->StopPoints[0].AffectedConnections.begin(); it != Object->StopPoints[0].AffectedConnections.end();)
	{
		OffMeshConnectionHandle& ThisConnectionHandle = (*it);

		const NavOffMeshConnection* ThisConnection = ThisConnectionHandle.GetConnectionRef();

		if (!ThisConnection)
		{
			it = Object->StopPoints[0].AffectedConnections.erase(it);
			continue;
		}

		// Only modify connections if the weldable object starts "closed" i.e. solid
		if (WeldableRef->GetWeldOpens())
		{
			AIMESH_ModifyOffMeshConnectionFlag(ThisConnectionHandle, EAINavMovementFlag::NAV_FLAG_WELD);
		}

		it++;
	}
}

void AIMAP_OnStaticObjectBecomeIdle(DynamicMapObject* Object)
{
	if (!Object || !Object->IsValid()) { return; }

	// It is possible for a static object to become idle if it is a door that was previously triggerable but is no longer.
	// For example: It is activated by a trigger_once and, once triggered, can never be triggered again.

	// In theory, a static object should never move again under any circumstances, since all means of triggering it are gone. Just block any pathing through it.

	AIMAP_ApplyTempObstaclesToObject(Object, EAINavArea::NAV_AREA_NULL);

	if (Object->StopPoints.empty()) { return; }

	const Vector ObjectLocation = UTIL_GetCentreOfEntity(Object->Edict);
	int32 CurrentStopIndex = 0;

	for (auto StopIt = Object->StopPoints.begin(); StopIt != Object->StopPoints.end(); StopIt++)
	{
		DynamicMapObjectStop* ThisStop = &(*StopIt);

		if (!ThisStop || !vEquals(StopIt->StopLocation, ObjectLocation, 5.0f))
		{
			CurrentStopIndex++;
			continue;
		}

		for (auto it = ThisStop->AffectedConnections.begin(); it != ThisStop->AffectedConnections.end();)
		{
			OffMeshConnectionHandle& ThisConnectionHandle = (*it);

			if (!ThisConnectionHandle.IsValid())
			{
				it = ThisStop->AffectedConnections.erase(it);
				continue;
			}

			AIMESH_ModifyOffMeshConnectionFlag(ThisConnectionHandle, EAINavMovementFlag::NAV_FLAG_DISABLED);

			++it;
		}

		Object->NextStopIndex = (CurrentStopIndex < Object->StopPoints.size() - 1) ? CurrentStopIndex + 1 : 0;

		break;
	}
}

void AIMAP_OnMovingObjectBecomeIdle(DynamicMapObject* Object)
{
	AIMAP_RefreshObjectConnections(Object);
}

void AIMAP_OnDynamicMapObjectBecomeIdle(DynamicMapObject* Object)
{
	if (!Object || !Object->IsValid()) { return; }

	switch (Object->Type)
	{
		case EAIDynamicMapObjectType::MAPOBJECT_STATIC:
			AIMAP_OnStaticObjectBecomeIdle(Object);
			break;
		case EAIDynamicMapObjectType::TRIGGER_WELD:
			AIMAP_OnWeldableObjectBecomeIdle(Object);
			break;
		default:
			AIMAP_OnMovingObjectBecomeIdle(Object);
			break;
	}

	AIMAP_RefreshFlightObstacles(Object);
}

void AIMAP_OnDynamicMapObjectStopIdle(DynamicMapObject* Object)
{
	Object->UndoOffMeshConnectionChanges();
	Object->ClearTemporaryObstacles();
	Object->ClearFlightObstacles();
}

void AIMAP_LinkDynamicMapObjectsToTriggers()
{
	for (auto objectIt = DynamicMapObjectHandles.begin(); objectIt != DynamicMapObjectHandles.end(); objectIt++)
	{
		DynamicMapObjectHandle& ThisObjectHandle = *objectIt;
		DynamicMapObject* ThisObject = objectIt->GetObjectRef_Mutable();

		if (!ThisObject) { continue; }

		switch (ThisObject->Type)
		{
			case EAIDynamicMapObjectType::MAPOBJECT_DOOR:
			{
				// Gotta use this door to open it, so add the door itself as its own trigger
				if (ThisObject->Edict->v.spawnflags & DOOR_USE_ONLY)
				{
					ThisObject->Triggers.push_back(ThisObjectHandle);
				}
				// Must be one o' them fancy touch-activamated doors. Technically the bot will still try to use the door, but they will touch it in the process so no big deal
				else if (!ThisObject->ObjectName || ThisObject->ObjectName[0] == '\0')
				{
					ThisObject->Triggers.push_back(ThisObjectHandle);
				}
			}
			break;

			case EAIDynamicMapObjectType::TRIGGER_USE:
			case EAIDynamicMapObjectType::TRIGGER_TOUCH:
			case EAIDynamicMapObjectType::TRIGGER_SHOOT:
			case EAIDynamicMapObjectType::TRIGGER_BREAK:
			case EAIDynamicMapObjectType::TRIGGER_WELD:
			{
				for (auto TargetsIt = DynamicMapObjects.begin(); TargetsIt != DynamicMapObjects.end(); TargetsIt++)
				{
					DynamicMapObject* OtherObject = &TargetsIt->second;

					if (OtherObject == ThisObject) { continue; }

					vector<edict_t*> CheckedObjects;

					const EAITriggerLinkType LinkType = AIMAP_IsDynamicMapTriggerLinkedToObject(ThisObject->Edict, OtherObject->Edict, CheckedObjects);

					if (LinkType != EAITriggerLinkType::NOT_LINKED)
					{
						OtherObject->Triggers.push_back(ThisObjectHandle);

						if (LinkType == EAITriggerLinkType::LINKED_DIRECT)
						{
							ThisObject->Targets.push_back(OtherObject->Edict);
						}
					}
				}
			}
			break;

			default:
				break;
		}
	}

	// Now do a secondary sweep for platform objects specifically. This is because a platform will be self-activated IF the toggle flag
	// is not set AND if nothing else is already targeting it
	for (auto objectIt = DynamicMapObjectHandles.begin(); objectIt != DynamicMapObjectHandles.end(); objectIt++)
	{
		DynamicMapObjectHandle& ThisObjectHandle = *objectIt;
		DynamicMapObject* ThisObject = ThisObjectHandle.GetObjectRef_Mutable();

		if (!ThisObject || ThisObject->Type != EAIDynamicMapObjectType::MAPOBJECT_PLATFORM) { continue; }

		if (ThisObject->Triggers.size() == 0 && !(ThisObject->Edict->v.flags & SF_PLAT_TOGGLE))
		{
			ThisObject->Triggers.push_back(ThisObjectHandle);
		}
	}
}

void AIMAP_LinkDynamicMapObjectsToOffMeshConnections()
{
	const int InvalidIndex = static_cast<int>(EAINavMeshIndex::NAV_MESH_INVALID);

	NavAgentProfile Profile = *GetBaseAgentProfile(EAINavProfileIndex::NAV_PROFILE_SKULK);

	for (int i = 0; i < InvalidIndex; i++)
	{
		const EAINavMeshIndex MeshIndex = static_cast<EAINavMeshIndex>(i);

		NavMesh* FoundNavMesh = AIMESH_GetNavMeshAtIndex(MeshIndex);

		if (!FoundNavMesh) { continue; }

		Profile.MeshIndex = MeshIndex;

		for (auto it = FoundNavMesh->MeshConnectionHandles.begin(); it != FoundNavMesh->MeshConnectionHandles.end(); it++)
		{
			const OffMeshConnectionHandle& ThisConnectionHandle = (*it);

			NavOffMeshConnection* ThisConnection = ThisConnectionHandle.GetConnectionRef_Mutable();

			if (!ThisConnection) { continue; }

			if (ThisConnection->HasDefaultFlag(EAINavMovementFlag::NAV_FLAG_PLATFORM))
			{
				const DynamicMapObjectHandle NearestPlatformHandle = AIMAP_GetClosestPlatformToPoints(&Profile, ThisConnection->FromLocation, ThisConnection->ToLocation);

				const DynamicMapObject* NearestPlatform = NearestPlatformHandle.GetObjectRef();

				if (!NearestPlatform) { continue; }

				ThisConnection->LinkedObject = NearestPlatform->Edict;
			}
		}
	}
}

void AIMAP_SetTrainStartPoints()
{
	for (auto it = DynamicMapObjects.begin(); it != DynamicMapObjects.end(); it++)
	{
		DynamicMapObject* ThisObject = &it->second;

		if (!ThisObject) { continue; }

		// We are only interested in trains which have more than 2 stop points and are using path corners.
		// If the train is acting like a regular up/down lift then we will just treat it like a regular platform.
		if (ThisObject->Type != EAIDynamicMapObjectType::MAPOBJECT_TRAIN
			|| ThisObject->StopPoints.size() <= 2
			|| ThisObject->Targets.size() == 0) { continue; }


		edict_t* TargetEdict = ThisObject->Targets[0];
		const char* TargetEdictName = STRING(TargetEdict->v.targetname);

		int CurrIndex = 0;

		for (auto stopIt = ThisObject->StopPoints.begin(); stopIt != ThisObject->StopPoints.end(); stopIt++)
		{
			if (stopIt->CornerEdict == TargetEdict)
			{
				break;
			}

			CurrIndex++;
		}

		ThisObject->NextStopIndex = CurrIndex + 1;

		if (ThisObject->NextStopIndex >= ThisObject->StopPoints.size())
		{
			ThisObject->NextStopIndex = 0;
		}
	}
}

bool AIMAP_DoesObjectBlockMove(const DynamicMapObject* Object, const Vector& ObjectLocation, const Vector& MoveStart, const Vector& MoveEnd)
{
	if (!Object || !Object->IsValid()) { return false; }

	// Shift the move rather than the object itself, so we can test the object at any of its stop points
	const Vector Offset = ObjectLocation - UTIL_GetCentreOfEntity(Object->Edict);

	// Trace against the object's actual brushes, since the bounding box also covers any empty space (e.g. inside a lift with railings, or around an open rotating door)
	TraceResult Hit;
	UTIL_TraceModel(MoveStart - Offset, MoveEnd - Offset, point_hull, Object->Edict, &Hit);

	// If the move starts inside the object then the bot will really be standing on it (e.g. a lowered lift covering the nav mesh), so it isn't in the way
	return !Hit.fStartSolid && Hit.flFraction < 1.0f;
}

bool AIMAP_DoesObjectBlockFlight(const DynamicMapObject* Object, const Vector& ObjectLocation, const Vector& FlightStart, const Vector& FlightEnd, int HullIndex)
{
	if (!Object || !Object->IsValid()) { return false; }

	// Shift the move rather than the object itself, so we can test the object at any of its stop points
	const Vector Offset = ObjectLocation - UTIL_GetCentreOfEntity(Object->Edict);
	const Vector Start = FlightStart - Offset;
	const Vector End = FlightEnd - Offset;

	TraceResult Hit;
	UTIL_TraceModel(Start, End, HullIndex, Object->Edict, &Hit);

	if (Hit.fStartSolid || Hit.fAllSolid)
	{
		// The flight path doesn't know about lifts, so it can start inside one if we're standing on it. That's fine as long as we're on our way out
		UTIL_TraceModel(End, End, HullIndex, Object->Edict, &Hit);

		return Hit.fStartSolid || Hit.fAllSolid;
	}

	if (Hit.flFraction >= 1.0f) { return false; }

	// We're coming down to land on top of it, so it isn't in the way
	const bool bIsLandingOnObject = Hit.vecPlaneNormal.z > 0.7f && vDist3DSq(Hit.vecEndPos, End) < sqrf(18.0f);

	return !bIsLandingOnObject;
}

bool AIMAP_DoesObjectBlockFall(const DynamicMapObject* Object, const Vector& ObjectLocation, const Vector& FallStart, const Vector& FallEnd)
{
	if (!Object || !Object->IsValid()) { return false; }

	const Vector Offset = ObjectLocation - UTIL_GetCentreOfEntity(Object->Edict);

	// Raise the start point slightly so we don't scrape along the floor (or the top of the lift we're standing on)
	const Vector Start = FallStart + Vector(0.0f, 0.0f, 5.0f);

	// Quick early exit: the object is nowhere near the fall, so don't bother with the more expensive traces below
	const Vector FallMin = Vector(fminf(Start.x, FallEnd.x), fminf(Start.y, FallEnd.y), fminf(Start.z, FallEnd.z)) - Vector(16.0f, 16.0f, 36.0f);
	const Vector FallMax = Vector(fmaxf(Start.x, FallEnd.x), fmaxf(Start.y, FallEnd.y), fmaxf(Start.z, FallEnd.z)) + Vector(16.0f, 16.0f, 36.0f);

	if (!vBBOverlaps(FallMin, FallMax, Object->Edict->v.absmin + Offset, Object->Edict->v.absmax + Offset)) { return false; }

	// See how far we can go before the map itself stops us. Ignore the object, as we test that separately
	TraceResult Hit;
	UTIL_TraceHull(Start, Vector(FallEnd.x, FallEnd.y, Start.z), ignore_monsters, head_hull, Object->Edict, &Hit);

	const Vector MoveDir = vGetNormalized2D(FallEnd - FallStart);
	const float MaxDist = vDist2D(Start, Hit.vecEndPos);

	// Anything we can land on within jump height of the end point is as good as reaching it (e.g. a lift which is already at the bottom)
	const float DropEndZ = fminf(Start.z, FallEnd.z + max_ai_jump_height);

	bool bObjectBlocksFall = false;

	// Look for anywhere along the way that we can drop down. If there is nowhere, and the object is at least partly to blame, then it's in the way
	for (float Dist = 0.0f; Dist <= MaxDist; Dist += 4.0f)
	{
		const Vector DropStart = Start + (MoveDir * Dist);
		const Vector DropEnd = Vector(DropStart.x, DropStart.y, DropEndZ);

		// We can't get past the object to reach this point, or any point after it
		if (AIMAP_DoesObjectBlockMove(Object, ObjectLocation, Start, DropStart)) { return true; }

		// The map is in the way, so we couldn't drop down here even if the object wasn't there
		UTIL_TraceHull(DropStart, DropEnd, ignore_monsters, head_hull, Object->Edict, &Hit);

		if (Hit.fStartSolid || Hit.flFraction < 1.0f) { continue; }

		UTIL_TraceModel(DropStart - Offset, DropEnd - Offset, head_hull, Object->Edict, &Hit);

		const bool bBlocksDrop = (Hit.fStartSolid || Hit.flFraction < 1.0f);

		// We can drop down here, and the object isn't between where we land and where we want to go
		if (!bBlocksDrop && !AIMAP_DoesObjectBlockMove(Object, ObjectLocation, Vector(DropStart.x, DropStart.y, FallEnd.z), FallEnd)) { return false; }

		bObjectBlocksFall = true;
	}

	return bObjectBlocksFall;
}

bool AIMAP_DoesObjectBlockClimb(const DynamicMapObject* Object, const Vector& ObjectLocation, const Vector& ClimbStart, const Vector& ClimbEnd, float ClimbHeight, bool bAlreadyClimbing)
{
	if (!Object || !Object->IsValid()) { return false; }

	const Vector Offset = ObjectLocation - UTIL_GetCentreOfEntity(Object->Edict);

	const bool bClimbingUp = (ClimbEnd.z > ClimbStart.z);

	const Vector Bottom = (bClimbingUp) ? ClimbStart : ClimbEnd;

	// Start from the height we need to climb to, which might be higher than the end point if there is a railing. Raise it slightly so we don't scrape the ledge
	Vector Top = (bClimbingUp) ? ClimbEnd : ClimbStart;
	Top.z = fmaxf(Top.z, ClimbHeight) + 5.0f;

	// Quick early exit: the object is nowhere near the climb, so don't bother with the more expensive traces below
	const Vector ClimbMin = Vector(fminf(Top.x, Bottom.x), fminf(Top.y, Bottom.y), Bottom.z) - Vector(16.0f, 16.0f, 36.0f);
	const Vector ClimbMax = Vector(fmaxf(Top.x, Bottom.x), fmaxf(Top.y, Bottom.y), Top.z) + Vector(16.0f, 16.0f, 36.0f);

	if (!vBBOverlaps(ClimbMin, ClimbMax, Object->Edict->v.absmin + Offset, Object->Edict->v.absmax + Offset)) { return false; }

	// See how far out from the ledge we can go before the map itself stops us. Ignore the object, as we test that separately
	TraceResult Hit;
	UTIL_TraceHull(Top, Vector(Bottom.x, Bottom.y, Top.z), ignore_monsters, head_hull, Object->Edict, &Hit);

	const Vector MoveDir = vGetNormalized2D(Bottom - Top);
	const float MaxDist = vDist2D(Top, Hit.vecEndPos);

	// Anything we'd be standing on within jump height of the bottom isn't in the way (e.g. a lift which is already at the bottom). Doesn't apply if we're already on the wall
	const float ColumnBottomZ = (bAlreadyClimbing) ? Bottom.z : fminf(Top.z, Bottom.z + max_ai_jump_height);

	// Unlike a fall, where any clear spot will do, we have to climb the wall right by the ledge. That means only the first gap we find matters
	for (float Dist = 0.0f; Dist <= MaxDist; Dist += 4.0f)
	{
		const Vector ColumnTop = Top + (MoveDir * Dist);
		const Vector ColumnBottom = Vector(ColumnTop.x, ColumnTop.y, ColumnBottomZ);

		// The map is in the way, so this isn't where we climb
		UTIL_TraceHull(ColumnTop, ColumnBottom, ignore_monsters, head_hull, Object->Edict, &Hit);

		if (Hit.fStartSolid || Hit.flFraction < 1.0f) { continue; }

		UTIL_TraceModel(ColumnTop - Offset, ColumnBottom - Offset, head_hull, Object->Edict, &Hit);

		if (Hit.fStartSolid || Hit.flFraction < 1.0f) { return true; }

		// The climb itself is clear, so check we can also get to it and get off it again
		return AIMAP_DoesObjectBlockMove(Object, ObjectLocation, Vector(ColumnTop.x, ColumnTop.y, Bottom.z), Bottom)
			|| AIMAP_DoesObjectBlockMove(Object, ObjectLocation, ColumnTop, Top);
	}

	// Couldn't find a straight way up (e.g. a very tight shaft, or an awkward climb), so fall back to testing straight up and across
	const Vector MidPoint = Vector(Bottom.x, Bottom.y, Top.z);

	return AIMAP_DoesObjectBlockMove(Object, ObjectLocation, Bottom, MidPoint)
		|| AIMAP_DoesObjectBlockMove(Object, ObjectLocation, MidPoint, Top);
}

bool AIMAP_IsPathBlockedByObject(const NavAgentProfile* NavProfile, const Vector StartLoc, const Vector EndLoc, const DynamicMapObject* SearchObject)
{
	if (!SearchObject || !SearchObject->IsValid()) { return false; }

	if (UTIL_IsPointInSwimArea(StartLoc) && UTIL_IsPointInSwimArea(EndLoc))
	{
		if (UTIL_QuickHullTrace(nullptr, StartLoc, EndLoc))
		{
			return AIMAP_DoesObjectBlockMove(SearchObject, UTIL_GetCentreOfEntity(SearchObject->Edict), StartLoc, EndLoc);
		}
	}

	Vector ValidNavmeshPoint = AIMESH_ProjectPointToNavmesh(NavProfile, EndLoc);

	if (UTIL_IsPointInSwimArea(EndLoc))
	{
		TraceResult Hit;
		UTIL_TraceLine(EndLoc, EndLoc - Vector(0.0f, 0.0f, 1000.0f), ignore_monsters, nullptr, &Hit);

		if (Hit.flFraction < 1.0f)
		{
			ValidNavmeshPoint = AIMESH_ProjectPointToNavmesh(NavProfile, Hit.vecEndPos);
		}
	}

	if (!ValidNavmeshPoint)
	{
		return false;
	}

	AvHAIPath TestPath;

	// Now we find a path backwards from the valid nav mesh point to our location, trying to get as close as we can to it

	const bool bFoundPath = AINAV_FindPathClosestToPoint(NavProfile, StartLoc, ValidNavmeshPoint, &TestPath, 50.0f);

	if (!bFoundPath) { return true; }

	for (int32 i = 0; i < TestPath.GetPathSize(); i++)
	{
		const AvHAIPathNode* ThisPathNode = TestPath.GetNodeAtIndex(i);

		if (!ThisPathNode || !ThisPathNode->IsValidMove()) { break; }

		// Check that this path does not require us to go up the very platform we are checking for blockages
		if (ThisPathNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_PLATFORM))
		{
			DynamicMapObjectHandle RetrievedHandle = AIMAP_GetDynamicObjectByEdict(ThisPathNode->MovementObject);

			const DynamicMapObject* FoundObject = RetrievedHandle.GetObjectRef();

			if (FoundObject && FoundObject == SearchObject) { return true; }
		}

		if (AIMAP_GetObjectBlockingPathPoint(ThisPathNode->FromLocation, ThisPathNode->ToLocation, ThisPathNode->MovementFlag, ThisPathNode->RequiredClimbZ, SearchObject, nullptr) != nullptr)
		{
			return true;
		}
	}

	return false;
}

const DynamicMapObject* AIMAP_GetObjectBlockingPathPoint(const Vector FromLocation, const Vector ToLocation, const EAINavMovementFlag MovementFlag, const float ClimbHeight, const DynamicMapObject* SearchObject, const DynamicMapObject* IgnoreObject)
{
	if (IsFlagTeleportType(MovementFlag)) { return nullptr; }

	Vector FromLoc = FromLocation;
	Vector ToLoc = ToLocation;

	TraceResult doorHit;

	if (EnumHasAnyFlags(MovementFlag, EAINavMovementFlag::NAV_FLAG_LADDER))
	{
		Vector TargetLoc = (ToLocation.z > FromLocation.z) ? Vector(FromLoc.x, FromLoc.y, ToLoc.z) : Vector(ToLoc.x, ToLoc.y, FromLoc.z);

		if (SearchObject != nullptr)
		{
			if (AIMAP_DoesObjectBlockMove(SearchObject, UTIL_GetCentreOfEntity(SearchObject->Edict), FromLoc, TargetLoc))
			{
				return SearchObject;
			}
		}
		else
		{
			for (auto it = DynamicMapObjects.begin(); it != DynamicMapObjects.end(); it++)
			{
				const DynamicMapObject* ThisObject = &it->second;

				if (!ThisObject) { continue; }

				if (IgnoreObject && ThisObject->Edict == IgnoreObject->Edict) { continue; }

				if (AIMAP_DoesObjectBlockMove(ThisObject, UTIL_GetCentreOfEntity(ThisObject->Edict), FromLoc, TargetLoc))
				{
					return ThisObject;
				}
			}
		}

		if (SearchObject != nullptr)
		{
			if (AIMAP_DoesObjectBlockMove(SearchObject, UTIL_GetCentreOfEntity(SearchObject->Edict), TargetLoc, ToLoc))
			{
				return SearchObject;
			}
		}
		else
		{
			for (auto it = DynamicMapObjects.begin(); it != DynamicMapObjects.end(); it++)
			{
				const DynamicMapObject* ThisObject = &it->second;

				if (!ThisObject) { continue; }

				if (IgnoreObject && ThisObject->Edict == IgnoreObject->Edict) { continue; }

				if (AIMAP_DoesObjectBlockMove(ThisObject, UTIL_GetCentreOfEntity(ThisObject->Edict), TargetLoc, ToLoc))
				{
					return ThisObject;
				}
			}
		}

	}
	else if (EnumHasAnyFlags(MovementFlag, EAINavMovementFlag::NAV_FLAG_WALLCLIMB))
	{
		if (SearchObject != nullptr)
		{
			return (AIMAP_DoesObjectBlockClimb(SearchObject, UTIL_GetCentreOfEntity(SearchObject->Edict), FromLoc, ToLoc, ClimbHeight)) ? SearchObject : nullptr;
		}

		for (auto it = DynamicMapObjects.begin(); it != DynamicMapObjects.end(); it++)
		{
			const DynamicMapObject* ThisObject = &it->second;

			if (!ThisObject) { continue; }

			if (IgnoreObject && ThisObject->Edict == IgnoreObject->Edict) { continue; }

			if (AIMAP_DoesObjectBlockClimb(ThisObject, UTIL_GetCentreOfEntity(ThisObject->Edict), FromLoc, ToLoc, ClimbHeight))
			{
				return ThisObject;
			}
		}

		return nullptr;
	}
	else if (EnumHasAnyFlags(MovementFlag, EAINavMovementFlag::NAV_FLAG_FALL | EAINavMovementFlag::NAV_FLAG_FATALFALL))
	{
		if (SearchObject != nullptr)
		{
			return (AIMAP_DoesObjectBlockFall(SearchObject, UTIL_GetCentreOfEntity(SearchObject->Edict), FromLoc, ToLoc)) ? SearchObject : nullptr;
		}

		for (auto it = DynamicMapObjects.begin(); it != DynamicMapObjects.end(); it++)
		{
			const DynamicMapObject* ThisObject = &it->second;

			if (!ThisObject) { continue; }

			if (IgnoreObject && ThisObject->Edict == IgnoreObject->Edict) { continue; }

			if (AIMAP_DoesObjectBlockFall(ThisObject, UTIL_GetCentreOfEntity(ThisObject->Edict), FromLoc, ToLoc))
			{
				return ThisObject;
			}
		}

		return nullptr;
	}

	Vector TargetLoc = ToLoc + Vector(0.0f, 0.0f, 10.0f);

	if (SearchObject != nullptr)
	{
		if (AIMAP_DoesObjectBlockMove(SearchObject, UTIL_GetCentreOfEntity(SearchObject->Edict), FromLoc, TargetLoc))
		{
			return SearchObject;
		}
	}
	else
	{
		for (auto it = DynamicMapObjects.begin(); it != DynamicMapObjects.end(); it++)
		{
			const DynamicMapObject* ThisObject = &it->second;

			if (!ThisObject) { continue; }

			if (IgnoreObject && ThisObject->Edict == IgnoreObject->Edict) { continue; }

			if (AIMAP_DoesObjectBlockMove(ThisObject, UTIL_GetCentreOfEntity(ThisObject->Edict), FromLoc, TargetLoc))
			{
				return ThisObject;
			}
		}
	}

	return nullptr;
}

Vector AIMAP_GetButtonFloorLocation(const NavAgentProfile* NavProfile, const Vector UserLocation, const edict_t* ButtonEdict)
{
	if (!NavProfile || !UTIL_IsEdictActive(ButtonEdict)) { return ZERO_VECTOR; }

	if (UTIL_IsPointInSwimArea(UserLocation))
	{
		Vector NearestTriggerPoint = UTIL_GetClosestPointOnEntityToLocation(UserLocation, ButtonEdict);

		TraceResult Hit;

		UTIL_TraceHull(UserLocation, NearestTriggerPoint, ignore_monsters, head_hull, nullptr, &Hit);

		if (Hit.fInWater)
		{
			if (vDist3DSq(NearestTriggerPoint, Hit.vecEndPos) < sqrf(max_ai_use_reach)) { return Hit.vecEndPos; }
		}
	}

	Vector ClosestPoint = ZERO_VECTOR;

	if (ButtonEdict->v.size.x > 64.0f || ButtonEdict->v.size.y > 64.0f)
	{
		ClosestPoint = UTIL_GetClosestPointOnEntityToLocation(UserLocation, ButtonEdict);
	}
	else
	{
		ClosestPoint = UTIL_GetCentreOfEntity(ButtonEdict);
	}

	if (UTIL_IsPointInSwimArea(ClosestPoint))
	{
		return ClosestPoint;
	}

	Vector ButtonAccessPoint = AIMESH_ProjectPointToNavmesh(NavProfile, ClosestPoint, Vector(100.0f, 100.0f, 100.0f));

	if (vIsZero(ButtonAccessPoint))
	{
		ButtonAccessPoint = ClosestPoint;
	}

	Vector PlayerAccessLoc = ButtonAccessPoint;

	if (ButtonAccessPoint.z > ClosestPoint.z)
	{
		PlayerAccessLoc.z += 18.0f;
	}
	else
	{
		PlayerAccessLoc.z += 36.0f;
	}

	if (fabsf(PlayerAccessLoc.z - ClosestPoint.z) <= max_ai_use_reach)
	{
		return ButtonAccessPoint;
	}

	Vector NewProjection = ClosestPoint;

	if (ButtonAccessPoint.z > ClosestPoint.z)
	{
		NewProjection = ClosestPoint - Vector(0.0f, 0.0f, 100.0f);
	}
	else
	{
		NewProjection = ClosestPoint + Vector(0.0f, 0.0f, 100.0f);
	}

	Vector NewButtonAccessPoint = AIMESH_ProjectPointToNavmesh(NavProfile, NewProjection);

	if (vIsZero(NewButtonAccessPoint))
	{
		NewButtonAccessPoint = ClosestPoint;
	}
	else
	{
		if (UTIL_IsPointInSwimArea(NewButtonAccessPoint))
		{
			Vector NewClosestPoint = NewButtonAccessPoint + ((ClosestPoint - NewButtonAccessPoint) * 0.95f);

			if (UTIL_IsPointInSwimArea(NewClosestPoint))
			{
				NewButtonAccessPoint = NewClosestPoint;
			}
		}
	}

	return NewButtonAccessPoint;
}

DynamicMapObjectHandle AIMAP_GetClosestPlatformToPoints(const NavAgentProfile* NavProfile, const Vector StartPoint, const Vector EndPoint)
{
	DynamicMapObjectHandle Result = DynamicMapObjectHandle();

	float LowestDist = FLT_MAX;

	for (auto it = DynamicMapObjectHandles.begin(); it != DynamicMapObjectHandles.end(); it++)
	{
		const DynamicMapObjectHandle ThisObjectHandle = *it;

		const DynamicMapObject* ThisObject = ThisObjectHandle.GetObjectRef();

		if (!ThisObject || !ThisObject->IsRideablePlatformType() || ThisObject->StopPoints.empty()) { continue; }

		float DistEmbarkPoint = FLT_MAX;
		float DistDisembarkPoint = FLT_MAX;

		for (int32 i = 0; i < ThisObject->StopPoints.size(); i++)
		{
			const DynamicMapObjectStop* CurrentStop = &ThisObject->StopPoints[i];
			const DynamicMapObjectStop* NextStop = (i < ThisObject->StopPoints.size() - 1)
				? &ThisObject->StopPoints[i + 1]
				: &ThisObject->StopPoints[0];

			// Handle situations where the lift doesn't necessarily stop exactly where the embark/disembark points are
			const Vector ClosestStartPointOnLine = vClosestPointOnLine(CurrentStop->StopLocation, NextStop->StopLocation, StartPoint);
			const Vector ClosestEndPointOnLine = vClosestPointOnLine(CurrentStop->StopLocation, NextStop->StopLocation, EndPoint);

			const Vector ClosestPointEmbark = UTIL_GetClosestPointOnEntityToLocation(StartPoint, ThisObject->Edict, ClosestStartPointOnLine);
			const Vector ClosestPointDisembark = UTIL_GetClosestPointOnEntityToLocation(EndPoint, ThisObject->Edict, ClosestEndPointOnLine);

			const Vector ClosestEmbarkPointNavigable = AIMESH_TraceNavLine(NavProfile, StartPoint, ClosestPointEmbark);
			const Vector ClosestDisembarkPointNavigable = AIMESH_TraceNavLine(NavProfile, EndPoint, ClosestPointDisembark);

			const Vector DistEmbarkCheck = (!vIsZero(ClosestEmbarkPointNavigable))
				? ClosestEmbarkPointNavigable
				: StartPoint;

			const Vector DistDisembarkCheck = (!vIsZero(ClosestDisembarkPointNavigable))
				? ClosestDisembarkPointNavigable
				: EndPoint;

			DistEmbarkPoint = fminf(DistEmbarkPoint, vDist3DSq(DistEmbarkCheck, ClosestPointEmbark));
			DistDisembarkPoint = fminf(DistDisembarkPoint, vDist3DSq(DistDisembarkCheck, ClosestPointDisembark));
		}

		// Get the furthest embark/disembark point for this platform, whichever is worse.
		const float ThisDist = fmaxf(DistEmbarkPoint, DistDisembarkPoint);

		if (ThisDist < LowestDist)
		{
			Result = ThisObjectHandle;
			LowestDist = ThisDist;
		}
	}

	return Result;
}

bool AIMAP_DoesObjectBlockPathPoint(const DynamicMapObject* Object, const Vector& ObjectLocation, const AvHAIPathNode* PathNode)
{
	if (!Object || !Object->IsValid()) { return false; }
	if (!PathNode || !PathNode->IsValidMove() || PathNode->IsTeleportMove()) { return false; }

	const Vector FromLoc = PathNode->FromLocation;
	const Vector ToLoc = PathNode->ToLocation;

	if (PathNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_WALLCLIMB))
	{
		return AIMAP_DoesObjectBlockClimb(Object, ObjectLocation, FromLoc, ToLoc, PathNode->RequiredClimbZ);
	}

	if (PathNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_LADDER))
	{
		const Vector TargetLoc = (ToLoc.z > FromLoc.z) ? Vector(FromLoc.x, FromLoc.y, ToLoc.z) : Vector(ToLoc.x, ToLoc.y, FromLoc.z);

		return AIMAP_DoesObjectBlockMove(Object, ObjectLocation, FromLoc, TargetLoc)
			|| AIMAP_DoesObjectBlockMove(Object, ObjectLocation, TargetLoc, ToLoc);
	}

	if (PathNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_FALL | EAINavMovementFlag::NAV_FLAG_FATALFALL))
	{
		return AIMAP_DoesObjectBlockFall(Object, ObjectLocation, FromLoc, ToLoc);
	}

	if (PathNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_JUMP))
	{
		Vector MidLoc1 = FromLoc + ((ToLoc - FromLoc) * 0.33f);
		MidLoc1.z = FromLoc.z;

		Vector MidLoc2 = FromLoc + ((ToLoc - FromLoc) * 0.66f);
		MidLoc2.z = ToLoc.z;

		return AIMAP_DoesObjectBlockMove(Object, ObjectLocation, FromLoc, MidLoc1)
			|| AIMAP_DoesObjectBlockMove(Object, ObjectLocation, MidLoc1, MidLoc2)
			|| AIMAP_DoesObjectBlockMove(Object, ObjectLocation, MidLoc2, ToLoc);
	}

	if (PathNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_FLY | EAINavMovementFlag::NAV_FLAG_SWIM))
	{
		return AIMAP_DoesObjectBlockFlight(Object, ObjectLocation, FromLoc, ToLoc, PathNode->FlightHullIndex);
	}

	Vector TargetLoc = FromLoc + (ToLoc - FromLoc) * 0.5f;
	TargetLoc.z = fmaxf(FromLoc.z, ToLoc.z);

	return AIMAP_DoesObjectBlockMove(Object, ObjectLocation, FromLoc, TargetLoc)
		|| AIMAP_DoesObjectBlockMove(Object, ObjectLocation, TargetLoc, ToLoc);
}

bool AIMAP_WillNextStopClearPathPoint(const DynamicMapObject* Object, const AvHAIPathNode* PathNode)
{
	if (!Object || !Object->IsValid()) { return false; }

	// Not something which moves between stops (e.g. breakable or weldable), so activating it will get rid of it instead
	if (!Object->IsRideablePlatformType()) { return true; }

	const DynamicMapObjectStop* NextStop = Object->GetNextStop();
	const DynamicMapObjectStop* PreviousStop = Object->GetPreviousStop();

	if (!NextStop || !PreviousStop) { return true; }

	// Rotating doors turn on the spot, so we can't tell from the stop location if they will be out of the way. Assume they will be
	if (vEquals(NextStop->StopLocation, PreviousStop->StopLocation, 5.0f)) { return true; }

	return !AIMAP_DoesObjectBlockPathPoint(Object, NextStop->StopLocation, PathNode);
}

bool AIMAP_HasPlayerPassedObject(const edict_t* Player, const DynamicMapObject* Object, const AvHAIPathNode* PathNode)
{
	if (FNullEnt(Player) || !Object || !Object->IsValid() || !PathNode || !PathNode->IsValidMove()) { return false; }

	// If the rest of the move is clear, then it must be behind us
	if (PathNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_FLY | EAINavMovementFlag::NAV_FLAG_SWIM))
	{
		return !AIMAP_DoesObjectBlockFlight(Object, UTIL_GetCentreOfEntity(Object->Edict), Player->v.origin, PathNode->ToLocation, PathNode->FlightHullIndex);
	}

	// Haven't set off yet, or have landed on something
	if (Player->v.flags & FL_ONGROUND) { return false; }

	if (PathNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_WALLCLIMB))
	{
		return Object->Edict->v.absmax.z <= Player->v.origin.z;
	}

	if (PathNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_FALL | EAINavMovementFlag::NAV_FLAG_FATALFALL))
	{
		return Object->Edict->v.absmin.z >= Player->v.origin.z;
	}

	return false;
}

bool AIMAP_IsWallClimbClosing(const edict_t* Player, const AvHAIPathNode* PathNode)
{
	if (FNullEnt(Player) || !PathNode || !PathNode->IsValidMove() || !PathNode->HasMovementFlag(EAINavMovementFlag::NAV_FLAG_WALLCLIMB)) { return false; }

	const bool bAlreadyClimbing = !(Player->v.flags & FL_ONGROUND);

	const Vector ClimbStart = (bAlreadyClimbing) ? Player->v.origin : PathNode->FromLocation;

	for (auto it = DynamicMapObjectHandles.begin(); it != DynamicMapObjectHandles.end(); it++)
	{
		const DynamicMapObject* ThisObject = it->GetObjectRef();

		if (!ThisObject || !ThisObject->BlocksMovement() || ThisObject->State != EAIDynamicMapObjectState::OBJECTSTATE_MOVING) { continue; }

		if (AIMAP_HasPlayerPassedObject(Player, ThisObject, PathNode)) { continue; }

		const DynamicMapObjectStop* NextStop = ThisObject->GetNextStop();
		const DynamicMapObjectStop* PreviousStop = ThisObject->GetPreviousStop();

		// Rotating doors turn on the spot, so we can't tell from the stop location if they are opening or closing
		if (!NextStop || (PreviousStop && vEquals(NextStop->StopLocation, PreviousStop->StopLocation, 5.0f))) { continue; }

		// It's going to come to rest in our way
		if (AIMAP_DoesObjectBlockClimb(ThisObject, NextStop->StopLocation, ClimbStart, PathNode->ToLocation, PathNode->RequiredClimbZ, bAlreadyClimbing)) { return true; }

		// It won't stop in our way, but it's above us and will come down through us to get there (e.g. a lift going back down)
		const Vector CurrentLocation = UTIL_GetCentreOfEntity(ThisObject->Edict);

		if (bAlreadyClimbing && NextStop->StopLocation.z < CurrentLocation.z
			&& AIMAP_DoesObjectBlockClimb(ThisObject, CurrentLocation, ClimbStart, PathNode->ToLocation, PathNode->RequiredClimbZ, bAlreadyClimbing))
		{
			return true;
		}
	}

	return false;
}

DynamicMapObjectHandle AIMAP_FindObjectBlockingPathPoint(const AvHAIPathNode* PathNode, const DynamicMapObjectHandle& IgnoreObjectHandle)
{
	const DynamicMapObject* IgnoreObject = IgnoreObjectHandle.GetObjectRef();

	for (auto it = DynamicMapObjectHandles.begin(); it != DynamicMapObjectHandles.end(); it++)
	{
		const DynamicMapObject* ThisObject = it->GetObjectRef();

		if (!ThisObject || !ThisObject->BlocksMovement()) { continue; }

		if (IgnoreObject && ThisObject == IgnoreObject) { continue; }

		if (AIMAP_DoesObjectBlockPathPoint(ThisObject, UTIL_GetCentreOfEntity(ThisObject->Edict), PathNode))
		{
			return *it;
		}
	}

	return DynamicMapObjectHandle();
}

std::vector<DynamicMapObjectHandle> AIMAP_FindAllObjectsBlockingPathPoint(const AvHAIPathNode* PathNode)
{
	std::vector<DynamicMapObjectHandle> Result;

	for (auto it = DynamicMapObjectHandles.begin(); it != DynamicMapObjectHandles.end(); it++)
	{
		const DynamicMapObject* ThisObject = it->GetObjectRef();

		if (!ThisObject || !ThisObject->BlocksMovement()) { continue; }

		if (AIMAP_DoesObjectBlockPathPoint(ThisObject, UTIL_GetCentreOfEntity(ThisObject->Edict), PathNode))
		{
			Result.push_back(*it);
		}
	}

	return Result;
}

void AIMAP_PopulateAllConnectionsAffectedByDynamicObjects()
{
	for (auto ObjectIt = DynamicMapObjects.begin(); ObjectIt != DynamicMapObjects.end(); ObjectIt++)
	{
		DynamicMapObject* ThisObject = &ObjectIt->second;

		if (!ThisObject || !ThisObject->IsValid()) { continue; }

		DynamicMapObjectHandle NewHandle = DynamicMapObjectHandle(ThisObject);

		AIMAP_PopulateConnectionsAffectedByDynamicObject(NewHandle);
	}
}

void AIMAP_PopulateConnectionsAffectedByDynamicObject(DynamicMapObjectHandle& ObjectHandle)
{
	if (!ObjectHandle.IsValid()) { return; }

	DynamicMapObject* Object = ObjectHandle.GetObjectRef_Mutable();

	const int InvalidMeshIndex = static_cast<int>(EAINavMeshIndex::NAV_MESH_INVALID);

	for (auto stopIt = Object->StopPoints.begin(); stopIt != Object->StopPoints.end(); stopIt++)
	{
		DynamicMapObjectStop* ThisStop = &(*stopIt);

		if (!ThisStop) { continue; }

		ThisStop->AffectedConnections.clear();
	}

	for (int i = 0; i < InvalidMeshIndex; i++)
	{
		const EAINavMeshIndex MeshIndex = static_cast<EAINavMeshIndex>(i);

		NavMesh* FoundMesh = AIMESH_GetNavMeshAtIndex(MeshIndex);

		if (!FoundMesh) { continue; }

		for (auto stopIt = Object->StopPoints.begin(); stopIt != Object->StopPoints.end(); stopIt++)
		{
			DynamicMapObjectStop* ThisStop = &(*stopIt);

			if (!ThisStop) { continue; }

			Vector ObjectCentre = ThisStop->StopLocation;

			for (auto it = FoundMesh->MeshConnectionHandles.begin(); it != FoundMesh->MeshConnectionHandles.end(); it++)
			{
				const OffMeshConnectionHandle& TestConnectionHandle = *it;

				if (!TestConnectionHandle.IsValid()) { continue; }

				if (AIMAP_IsOffMeshConnectionAffectedByObject(ObjectHandle, ObjectCentre, TestConnectionHandle))
				{
					ThisStop->AffectedConnections.push_back(TestConnectionHandle);
				}
			}
		}
	}
}

bool AIMAP_IsOffMeshConnectionAffectedByObject(const DynamicMapObjectHandle& TestObjectHandle, const Vector& ObjectPosition, const OffMeshConnectionHandle& ConnectionHandle)
{
	if (!TestObjectHandle.IsValid() || !ConnectionHandle.IsValid()) { return false; }

	const NavOffMeshConnection* Connection = ConnectionHandle.GetConnectionRef();

	if (!Connection) { return false; }

	EAINavMovementFlag MovementTypes = static_cast<EAINavMovementFlag>(Connection->ConnectionFlags);

	if (IsFlagTeleportType(MovementTypes)) { return false; }

	const DynamicMapObject* TestObject = TestObjectHandle.GetObjectRef();

	if (!TestObject) { return false; }

	if (TestObject->Type == EAIDynamicMapObjectType::TRIGGER_TOUCH) { return false; }

	if (TestObject->Edict->v.solid == SOLID_NOT) { return false; }

	// For falls and climbs, use the same tests as we do when following the path. A simple box test would think a lowered lift is in the way if it sticks up out of the floor
	if (Connection->HasDefaultFlag(EAINavMovementFlag::NAV_FLAG_FALL | EAINavMovementFlag::NAV_FLAG_FATALFALL | EAINavMovementFlag::NAV_FLAG_WALLCLIMB))
	{
		// Ignore the object when finding the floor, otherwise the result depends on where the object happens to be right now
		const Vector MoveStart = UTIL_FindFloor(Connection->FromLocation, TestObject->Edict) + Vector(0.0f, 0.0f, 18.0f);
		const Vector MoveEnd = UTIL_FindFloor(Connection->ToLocation, TestObject->Edict) + Vector(0.0f, 0.0f, 18.0f);

		if (Connection->HasDefaultFlag(EAINavMovementFlag::NAV_FLAG_WALLCLIMB))
		{
			return AIMAP_DoesObjectBlockClimb(TestObject, ObjectPosition, MoveStart, MoveEnd, fmaxf(MoveStart.z, MoveEnd.z));
		}

		return AIMAP_DoesObjectBlockFall(TestObject, ObjectPosition, MoveStart, MoveEnd);
	}

	Vector HalfExtents = (TestObject->Edict->v.size * 0.5f);

	const Vector ConnStart = UTIL_FindFloor(Connection->FromLocation) + Vector(0.0f, 0.0f, 18.0f);
	const Vector ConnEnd = UTIL_FindFloor(Connection->ToLocation) + Vector(0.0f, 0.0f, 18.0f);

	Vector MidPoint = ConnStart + ((ConnEnd - ConnStart) * 0.5f);
	MidPoint.z = fmaxf(ConnStart.z, ConnEnd.z);

	if (vBoxIntersectsAABB(ConnStart, MidPoint, Vector(4.0f, 4.0f, 4.0f), ObjectPosition - HalfExtents, ObjectPosition + HalfExtents))
	{
		return true;
	}

	if (vBoxIntersectsAABB(MidPoint, ConnEnd, Vector(4.0f, 4.0f, 4.0f), ObjectPosition - HalfExtents, ObjectPosition + HalfExtents))
	{
		return true;
	}

	return false;
}

EAITriggerLinkType AIMAP_IsDynamicMapTriggerLinkedToObject(edict_t* TriggerObject, edict_t* TargetObject, vector<edict_t*> CheckedObjects)
{
	if (FNullEnt(TriggerObject) || FNullEnt(TargetObject)) { return EAITriggerLinkType::NOT_LINKED; }

	if (TriggerObject == TargetObject) { return EAITriggerLinkType::LINKED_DIRECT; }

	CheckedObjects.push_back(TriggerObject);

	CBaseEntity* TriggerObjectRef = CBaseEntity::Instance(TriggerObject);
	CBaseEntity* TargetObjectRef = CBaseEntity::Instance(TargetObject);

	if (!TriggerObjectRef || !TargetObjectRef) { return EAITriggerLinkType::NOT_LINKED; }

	// Check the trigger's target for a direct reference, walk down the chain
	if (TriggerObject->v.target)
	{
		const char* Target = STRING(TriggerObject->v.target);

		CBaseEntity* CurrentTarget = UTIL_FindEntityByTargetname(NULL, Target);

		if (CurrentTarget != NULL && CurrentTarget == TargetObjectRef)
		{
			return EAITriggerLinkType::LINKED_DIRECT;
		}

		while (CurrentTarget != NULL)
		{
			edict_t* TargetEdict = CurrentTarget->edict();
			if (!FNullEnt(TargetEdict))
			{
				if (find(CheckedObjects.begin(), CheckedObjects.end(), TargetEdict) == CheckedObjects.end())
				{
					const EAITriggerLinkType LinkType = AIMAP_IsDynamicMapTriggerLinkedToObject(TargetEdict, TargetObject, CheckedObjects);

					if (LinkType != EAITriggerLinkType::NOT_LINKED) { return EAITriggerLinkType::LINKED_INDIRECT; }
				}
			}

			CurrentTarget = UTIL_FindEntityByTargetname(CurrentTarget, Target);
		}
	}

	// If the target is locked by us, then we are linked of course
	if (CBaseToggle* TargetToggleRef = dynamic_cast<CBaseToggle*>(TargetObjectRef))
	{
		CBaseEntity* MasterEntity = UTIL_FindEntityByTargetname(NULL, STRING(TargetToggleRef->m_sMaster));

		if (MasterEntity == TriggerObjectRef) { return EAITriggerLinkType::LINKED_INDIRECT; }
	}

	// If we are a multi manager, check all our targets
	if (CMultiManager* MultiManagerRef = dynamic_cast<CMultiManager*>(TriggerObjectRef))
	{
		for (int i = 0; i < MultiManagerRef->m_cTargets; i++)
		{
			CBaseEntity* MMTargetEntity = UTIL_FindEntityByTargetname(NULL, STRING(MultiManagerRef->m_iTargetName[i]));

			if (!MMTargetEntity) { continue; }

			edict_t* MMTargetEdict = MMTargetEntity->edict();

			if (FNullEnt(MMTargetEdict)) { continue; }

			if (find(CheckedObjects.begin(), CheckedObjects.end(), MMTargetEdict) != CheckedObjects.end()) { continue; }

			const EAITriggerLinkType LinkedType = AIMAP_IsDynamicMapTriggerLinkedToObject(MMTargetEdict, TargetObject, CheckedObjects);

			if (LinkedType != EAITriggerLinkType::NOT_LINKED) { return EAITriggerLinkType::LINKED_INDIRECT; }
		}

		return EAITriggerLinkType::NOT_LINKED;
	}

	if (CEnvGlobal* EnvGlobalRef = dynamic_cast<CEnvGlobal*>(TriggerObjectRef))
	{
		edict_t* pent = FIND_ENTITY_BY_CLASSNAME(NULL, "multisource");

		while (!FNullEnt(pent))
		{
			CMultiSource* MultiSourceRef = dynamic_cast<CMultiSource*>(CBaseEntity::Instance(pent));

			if (MultiSourceRef)
			{
				const char* MSState = STRING(MultiSourceRef->m_globalstate);
				const char* EnvState = STRING(EnvGlobalRef->m_globalstate);

				if (FStrEq(MSState, EnvState))
				{
					if (find(CheckedObjects.begin(), CheckedObjects.end(), pent) == CheckedObjects.end())
					{
						const EAITriggerLinkType LinkedType = AIMAP_IsDynamicMapTriggerLinkedToObject(pent, TargetObject, CheckedObjects);

						if (LinkedType != EAITriggerLinkType::NOT_LINKED) { return EAITriggerLinkType::LINKED_INDIRECT; }
					}
				}
			}

			pent = FIND_ENTITY_BY_CLASSNAME(pent, "multisource");
		}

		return EAITriggerLinkType::NOT_LINKED;
	}

	if (AvHWeldable* WeldableRef = dynamic_cast<AvHWeldable*>(TriggerObjectRef))
	{
		string targetString = WeldableRef->GetTargetOnFinish();
		const char* targetOnFinish = targetString.c_str();
		CBaseEntity* TargetOnFinish = UTIL_FindEntityByTargetname(NULL, targetOnFinish);

		if (!TargetOnFinish) { return EAITriggerLinkType::NOT_LINKED; }

		edict_t* TargetOnFinishEdict = TargetOnFinish->edict();

		if (FNullEnt(TargetOnFinishEdict)) { return EAITriggerLinkType::NOT_LINKED; }

		if (TargetOnFinishEdict == TargetObject) { return EAITriggerLinkType::LINKED_DIRECT; }

		if (find(CheckedObjects.begin(), CheckedObjects.end(), TargetOnFinishEdict) == CheckedObjects.end())
		{
			const EAITriggerLinkType LinkedType = AIMAP_IsDynamicMapTriggerLinkedToObject(TargetOnFinishEdict, TargetObject, CheckedObjects);

			if (LinkedType != EAITriggerLinkType::NOT_LINKED) { return EAITriggerLinkType::LINKED_INDIRECT; }
		}

		return EAITriggerLinkType::NOT_LINKED;
	}

	if (CMultiSource* MultiSourceRef = dynamic_cast<CMultiSource*>(TriggerObjectRef))
	{
		for (auto it = DynamicMapObjects.begin(); it != DynamicMapObjects.end(); it++)
		{
			const DynamicMapObject* ThisObject = &it->second;

			if (!ThisObject) { continue; }

			if (ThisObject->Edict == TriggerObject) { continue; }
			if (find(CheckedObjects.begin(), CheckedObjects.end(), ThisObject->Edict) != CheckedObjects.end()) { continue; }

			CBaseToggle* ToggleObjectRef = dynamic_cast<CBaseToggle*>(CBaseEntity::Instance(ThisObject->Edict));

			if (!ToggleObjectRef) { continue; }

			CBaseEntity* ToggleObjectMaster = UTIL_FindEntityByTargetname(NULL, STRING(ToggleObjectRef->m_sMaster));

			if (!ToggleObjectMaster || ToggleObjectMaster != TriggerObjectRef) { continue; }

			const EAITriggerLinkType LinkedType = AIMAP_IsDynamicMapTriggerLinkedToObject(ToggleObjectRef->edict(), TargetObject, CheckedObjects);

			if (LinkedType != EAITriggerLinkType::NOT_LINKED) { return EAITriggerLinkType::LINKED_INDIRECT; }
		}

		return EAITriggerLinkType::NOT_LINKED;
	}

	return EAITriggerLinkType::NOT_LINKED;
}

DynamicMapObjectHandle AIMAP_GetDynamicObjectByEdict(const edict_t* SearchEdict)
{
	DynamicMapObjectHandle NullHandle = DynamicMapObjectHandle();

	if (!SearchEdict || FNullEnt(SearchEdict)) { return NullHandle; }

	for (auto it = DynamicMapObjectHandles.begin(); it != DynamicMapObjectHandles.end(); it++)
	{
		DynamicMapObjectHandle ThisHandle = *it;

		const DynamicMapObject* ThisObject = ThisHandle.GetObjectRef();

		if (!ThisObject) { continue; }

		if (ThisObject->Edict == SearchEdict)
		{
			return ThisHandle;
		}
	}

	return NullHandle;
}

void AIMAP_ApplyTempObstaclesToObject(DynamicMapObject* Object, EAINavArea Area)
{
	if (!Object) { return; }

	Object->ClearTemporaryObstacles();

	if (!Object->IsValid()) { return; }

	float SizeX = Object->Edict->v.size.x;
	float SizeY = Object->Edict->v.size.y;
	float SizeZ = Object->Edict->v.size.z;

	bool bUseXAxis = (SizeX >= SizeY);

	float CylinderRadius = fminf(SizeX, SizeY) * 0.5f;

	if (CylinderRadius < 1.0f) { return; }

	float Ratio = (bUseXAxis) ? (SizeX / (CylinderRadius * 2.0f)) : (SizeY / (CylinderRadius * 2.0f));

	int NumObstacles = (int)ceil(Ratio);

	Vector Dir = (bUseXAxis) ? RIGHT_VECTOR : FWD_VECTOR;

	Vector StartPoint = UTIL_GetCentreOfEntity(Object->Edict);

	if (bUseXAxis)
	{
		StartPoint.x = Object->Edict->v.absmin.x + CylinderRadius;
	}
	else
	{
		StartPoint.y = Object->Edict->v.absmin.y + CylinderRadius;
	}

	StartPoint.z -= 25.0f;

	Vector CurrentPoint = StartPoint;

	for (int ii = 0; ii < NumObstacles; ii++)
	{
		const int InvalidIndex = static_cast<int>(EAINavMeshIndex::NAV_MESH_INVALID);

		for (int NavIndex = 0; NavIndex < InvalidIndex; NavIndex++)
		{
			const EAINavMeshIndex MeshIndex = static_cast<EAINavMeshIndex>(NavIndex);

			NavTempObstacleHandle NewObstacle = AIMESH_AddTemporaryObstacle(MeshIndex, CurrentPoint, CylinderRadius, SizeZ, Area);

			if (NewObstacle.IsValid())
			{
				Object->TempObstacles.push_back(NewObstacle);
			}
		}

		if (bUseXAxis)
		{
			CurrentPoint.x += CylinderRadius * 2.0f;
		}
		else
		{
			CurrentPoint.y += CylinderRadius * 2.0f;
		}
	}
}

void AIMAP_RemoveAllTempObstaclesFromObject(DynamicMapObject* Object)
{
	if (!Object) { return; }

	for (auto ObsIt = Object->TempObstacles.begin(); ObsIt != Object->TempObstacles.end(); ObsIt++)
	{
		AIMESH_RemoveTemporaryObstacle(*ObsIt);
	}

	Object->TempObstacles.clear();
}

void AIMAP_ClearCachedMapData()
{
	AIMAP_ClearTeleporterFlightLinks();

	if (!AIMESH_IsNavMeshLoaded())
	{
		DynamicMapObjects.clear();
		return;
	}

	for (auto ObjIt = DynamicMapObjects.begin(); ObjIt != DynamicMapObjects.end(); ObjIt++)
	{
		DynamicMapObject* ThisObject = &ObjIt->second;

		if (!ThisObject) { continue; }

		// The flight graph isn't reloaded between rounds, so clear these even if the object itself has gone
		ThisObject->ClearFlightObstacles();

		if (!ThisObject->IsValid()) { continue; }

		ThisObject->UndoOffMeshConnectionChanges();
		ThisObject->ClearTemporaryObstacles();
	}

	DynamicMapObjects.clear();
}

Vector AIMAP_GetNearestPlatformDisembarkPoint(const NavAgentProfile* NavProfile, const Vector& RiderPosition, const DynamicMapObjectHandle& LiftObjectHandle)
{
	if (!LiftObjectHandle.IsValid()) { return ZERO_VECTOR; }

	Vector BestDisembarkPoint = ZERO_VECTOR;
	float MinDist = 0.0f;

	NavMesh* ChosenNavMesh = AIMESH_GetNavMeshAtIndex(NavProfile->MeshIndex);

	if (!ChosenNavMesh) { return ZERO_VECTOR; }

	const DynamicMapObject* LiftReference = LiftObjectHandle.GetObjectRef();

	if (!LiftReference) { return ZERO_VECTOR; }

	for (auto it = ChosenNavMesh->MeshConnectionHandles.begin(); it != ChosenNavMesh->MeshConnectionHandles.end(); it++)
	{
		const OffMeshConnectionHandle& ThisConnectionHandle = *it;

		const NavOffMeshConnection* ThisConnection = ThisConnectionHandle.GetConnectionRef();

		if (!ThisConnection) { continue; }

		if (!ThisConnection->HasFlag(EAINavMovementFlag::NAV_FLAG_PLATFORM)) { continue; }

		if (ThisConnection->LinkedObject != LiftReference->Edict) { continue; }

		if (const DynamicMapObjectStop* CurrentStop = LiftReference->GetCurrentStop())
		{
			const float DistToPoint = vDist3DSq(UTIL_GetClosestPointOnEntityToLocation(ThisConnection->ToLocation, LiftReference->Edict), ThisConnection->ToLocation);

			const float DistFromPoint = (ThisConnection->bIsBiDirectional)
				? vDist3DSq(UTIL_GetClosestPointOnEntityToLocation(ThisConnection->FromLocation, LiftReference->Edict), ThisConnection->FromLocation)
				: FLT_MAX;

			const float ThisDist = fminf(DistFromPoint, DistToPoint);

			if (ThisDist < sqrf(100.0f) && (vIsZero(BestDisembarkPoint) || ThisDist < MinDist))
			{
				BestDisembarkPoint = (DistFromPoint < DistToPoint) ? ThisConnection->FromLocation : ThisConnection->ToLocation;
				MinDist = ThisDist;
			}

			continue;
		}

		const DynamicMapObjectStop* NextStop = LiftReference->GetNextStop();
		const DynamicMapObjectStop* PreviousStop = LiftReference->GetPreviousStop();

		if (NextStop)
		{
			const Vector CurrentPosition = UTIL_GetCentreOfEntity(LiftReference->Edict);
			const Vector Destination = NextStop->StopLocation;

			const Vector ClosestToPointOnLine = vClosestPointOnLine(CurrentPosition, Destination, ThisConnection->ToLocation);
			const float DistToPoint = vDist3DSq(UTIL_GetClosestPointOnEntityToLocation(ThisConnection->ToLocation, LiftReference->Edict, ClosestToPointOnLine), ThisConnection->ToLocation);
			float DistFromPoint = FLT_MAX;

			float ThisDist = DistToPoint;

			if (ThisConnection->bIsBiDirectional)
			{
				const Vector ClosestFromPointOnLine = vClosestPointOnLine(CurrentPosition, Destination, ThisConnection->FromLocation);
				DistFromPoint = vDist3DSq(UTIL_GetClosestPointOnEntityToLocation(ThisConnection->FromLocation, LiftReference->Edict, ClosestFromPointOnLine), ThisConnection->FromLocation);

				ThisDist = fminf(ThisDist, DistFromPoint);
			}

			if (ThisDist < sqrf(100.0f) && (vIsZero(BestDisembarkPoint) || ThisDist < MinDist))
			{
				BestDisembarkPoint = (DistFromPoint < DistToPoint) ? ThisConnection->FromLocation : ThisConnection->ToLocation;
				MinDist = ThisDist;
			}

			continue;
		}

		if (PreviousStop)
		{
			const Vector CurrentPosition = UTIL_GetCentreOfEntity(LiftReference->Edict);
			const Vector PreviousDestination = PreviousStop->StopLocation;

			if (vDist3DSq(CurrentPosition, PreviousDestination) > sqrf(32.0f)) { continue; }

			const Vector ClosestToPointOnLine = vClosestPointOnLine(CurrentPosition, PreviousDestination, ThisConnection->ToLocation);
			const float DistToPoint = vDist3DSq(UTIL_GetClosestPointOnEntityToLocation(ThisConnection->ToLocation, LiftReference->Edict, ClosestToPointOnLine), ThisConnection->ToLocation);
			float DistFromPoint = FLT_MAX;

			float ThisDist = DistToPoint;

			if (ThisConnection->bIsBiDirectional)
			{
				const Vector ClosestFromPointOnLine = vClosestPointOnLine(CurrentPosition, PreviousDestination, ThisConnection->FromLocation);
				DistFromPoint = vDist3DSq(UTIL_GetClosestPointOnEntityToLocation(ThisConnection->FromLocation, LiftReference->Edict, ClosestFromPointOnLine), ThisConnection->FromLocation);

				ThisDist = fminf(ThisDist, DistFromPoint);
			}

			if (ThisDist < sqrf(100.0f) && (vIsZero(BestDisembarkPoint) || ThisDist < MinDist))
			{
				BestDisembarkPoint = (DistFromPoint < DistToPoint) ? ThisConnection->FromLocation : ThisConnection->ToLocation;
				MinDist = ThisDist;
			}
		}
	}

	return BestDisembarkPoint;
}

OffMeshConnectionHandle AIMAP_GetOffMeshConnectionForPlatform(const NavAgentProfile* NavProfile, const DynamicMapObjectHandle& PlatformRefHandle)
{
	OffMeshConnectionHandle NullHandle = OffMeshConnectionHandle();

	if (!NavProfile || !PlatformRefHandle.IsValid()) { return NullHandle; }

	NavMesh* ChosenNavMesh = AIMESH_GetNavMeshAtIndex(NavProfile->MeshIndex);

	if (!ChosenNavMesh) { return NullHandle; }

	const DynamicMapObject* PlatformRef = PlatformRefHandle.GetObjectRef();

	if (!PlatformRef) { return NullHandle; }

	// TODO: What about cases where multiple off-mesh connections are associated with this?
	for (auto it = ChosenNavMesh->MeshConnectionHandles.begin(); it != ChosenNavMesh->MeshConnectionHandles.end(); it++)
	{
		OffMeshConnectionHandle ThisConnectionHandle = *it;

		if (!ThisConnectionHandle.IsValid()) { continue; }

		const NavOffMeshConnection* ThisConnection = ThisConnectionHandle.GetConnectionRef();

		if (!ThisConnection || !ThisConnection->IsValid()) { continue; }

		if (!ThisConnection->HasFlag(EAINavMovementFlag::NAV_FLAG_PLATFORM)) { continue; }

		if (ThisConnection->LinkedObject == PlatformRef->Edict)
		{
			return ThisConnectionHandle;
		}
	}

	return NullHandle;
}

bool AIMAP_CanBoardPlatform(const NavAgentProfile* NavProfile, const DynamicMapObject* Platform, const Vector& BoardingPoint, const Vector& DesiredStop)
{
	if (!NavProfile || !NavProfile->IsValid() || !Platform || !Platform->IsValid()) { return false; }

	const Vector IdealClosestPoint = UTIL_GetClosestPointOnEntityToLocation(BoardingPoint, Platform->Edict, DesiredStop);
	const Vector ClosestNavigablePoint = AIMESH_TraceNavLine(NavProfile, BoardingPoint, IdealClosestPoint);

	return vDist3DSq(IdealClosestPoint, ClosestNavigablePoint) < sqrf(32.0f);
}

bool AIMAP_PlatformNeedsActivating(const NavAgentProfile* NavProfile, const DynamicMapObjectHandle& PlatformHandle , const Vector& EmbarkPoint, const Vector& DisembarkPoint)
{
	if (!NavProfile || !NavProfile->IsValid() || !PlatformHandle.IsValid()) { return false; }

	const DynamicMapObject* Platform = PlatformHandle.GetObjectRef();

	if (!Platform) { return false; }

	if (Platform->Triggers.size() <= 1 || Platform->Triggers[0].GetObjectRef() == Platform) { return false; }

	// Obviously if the platform is idle then it needs activating regardless of where it is
	if (Platform->State == EAIDynamicMapObjectState::OBJECTSTATE_IDLE) { return true; }

	DynamicMapObjectStop DesiredEmbarkStop;
	DynamicMapObjectStop DesiredDisembarkStop;

	const bool bFoundStops = AIMAP_GetDesiredPlatformStops(PlatformHandle, EmbarkPoint, DisembarkPoint, DesiredEmbarkStop, DesiredDisembarkStop);

	if (!bFoundStops) { return false; }

	const DynamicMapObjectStop* CurrentStop = Platform->GetCurrentStop();

	// Platform is at or leaving our desired stop, check if we can get on. If so then we don't need to retrigger
	if (CurrentStop && vEquals(CurrentStop->StopLocation, DesiredEmbarkStop.StopLocation))
	{
		return false;
	}

	int32 CurrentIndex = Platform->NextStopIndex;
	int32 PrevIndex = (CurrentIndex == 0) ? Platform->StopPoints.size() - 1 : CurrentIndex - 1;

	int32 DesiredStopIndex = 0;

	// We will go through every stop the platform will go to on its way to us, and if it doesn't stop before reaching us
	// (and isn't stopping at our desired stop) then we don't need to trigger it
	while (true)
	{
		const DynamicMapObjectStop* PrevStop = &Platform->StopPoints[PrevIndex];
		const DynamicMapObjectStop* NextStop = &Platform->StopPoints[CurrentIndex];

		if (vEquals(NextStop->StopLocation, DesiredEmbarkStop.StopLocation))
		{
			return DesiredEmbarkStop.bWaitForRetrigger;
		}

		const Vector ClosestPointOnLine = vClosestPointOnLine(PrevStop->StopLocation, NextStop->StopLocation, DesiredEmbarkStop.StopLocation);

		// The platform will pass by our desired stop point, so don't need to trigger it
		if (vEquals(ClosestPointOnLine, DesiredEmbarkStop.StopLocation, 5.0f) && !vEquals(PrevStop->StopLocation, ClosestPointOnLine, 5.0f) && !vEquals(NextStop->StopLocation, ClosestPointOnLine, 5.0f))
		{
			return false;
		}

		if (NextStop->bWaitForRetrigger) { return true; }

		CurrentIndex++;

		if (CurrentIndex > Platform->StopPoints.size() - 1)
		{
			CurrentIndex = 0;
		}

		PrevIndex = (CurrentIndex == 0) ? Platform->StopPoints.size() - 1 : CurrentIndex - 1;
	}

	return false;
}

bool AIMAP_GetDesiredPlatformStops(const DynamicMapObjectHandle& PlatformHandle, const Vector& EmbarkPoint, const Vector& DisembarkPoint, DynamicMapObjectStop& EmbarkStop, DynamicMapObjectStop& DisembarkStop)
{
	const DynamicMapObject* PlatformRef = PlatformHandle.GetObjectRef();

	if (!PlatformRef) { return false; }

	float MinStartDist = FLT_MAX;
	float MinEndDist = FLT_MAX;

	bool bFoundStartStop = false;
	bool bFoundEndStop = false;

	// Find the desired stop point for us to get onto the lift
	for (auto it = PlatformRef->StopPoints.begin(); it != PlatformRef->StopPoints.end(); it++)
	{
		const DynamicMapObjectStop* ThisStopRef = &(*it);

		Vector CheckLocation = it->StopLocation;
		CheckLocation.z += PlatformRef->Edict->v.size.z * 0.25f;

		Vector NearestPointStart = UTIL_GetClosestPointOnEntityToLocation(EmbarkPoint, PlatformRef->Edict, it->StopLocation);
		Vector NearestPointEnd = UTIL_GetClosestPointOnEntityToLocation(DisembarkPoint, PlatformRef->Edict, it->StopLocation);

		NearestPointStart.z = it->StopLocation.z + (PlatformRef->Edict->v.size.z * 0.5f);
		NearestPointEnd.z = it->StopLocation.z + (PlatformRef->Edict->v.size.z * 0.5f);

		float ThisStartTouchingDist = vDist2DSq(EmbarkPoint, NearestPointStart);
		float ThisEndTouchingDist = vDist2DSq(DisembarkPoint, NearestPointEnd);

		float ThisStartDist = vDist3DSq(EmbarkPoint, NearestPointStart);
		float ThisEndDist = vDist3DSq(DisembarkPoint, NearestPointEnd);

		if (ThisStartTouchingDist <= sqrf(100.0f) && ThisStartDist < MinStartDist)
		{
			EmbarkStop = *ThisStopRef;
			MinStartDist = ThisStartDist;
			bFoundStartStop = true;
		}

		if (ThisEndTouchingDist <= sqrf(100.0f) && ThisEndDist < MinEndDist)
		{
			DisembarkStop = *ThisStopRef;
			MinEndDist = ThisEndDist;
			bFoundEndStop = true;
		}
	}

	return (bFoundStartStop && bFoundEndStop);
}

Vector AIMAP_GetTriggerFloorLocation(const NavAgentProfile* NavProfile, const DynamicMapObject* TriggerObject, const Vector& UserLocation)
{
	if (!NavProfile || !NavProfile->IsValid()) { return ZERO_VECTOR; }
	if (!TriggerObject || !TriggerObject->IsValid()) { return ZERO_VECTOR; }

	const edict_t* TriggerEdict = TriggerObject->Edict;

	if (UTIL_IsPointInSwimArea(UserLocation))
	{
		Vector NearestTriggerPoint = UTIL_GetClosestPointOnEntityToLocation(UserLocation, TriggerEdict);

		TraceResult Hit;

		UTIL_TraceHull(UserLocation, NearestTriggerPoint, ignore_monsters, head_hull, nullptr, &Hit);

		if (Hit.fInWater)
		{
			if (vDist3DSq(NearestTriggerPoint, Hit.vecEndPos) < sqrf(max_player_use_reach)) { return Hit.vecEndPos; }
		}
	}

	Vector ClosestPoint = ZERO_VECTOR;

	if (TriggerEdict->v.size.x > 64.0f || TriggerEdict->v.size.y > 64.0f)
	{
		ClosestPoint = UTIL_GetClosestPointOnEntityToLocation(UserLocation, TriggerEdict);
	}
	else
	{
		ClosestPoint = UTIL_GetCentreOfEntity(TriggerEdict);
	}

	if (UTIL_IsPointInSwimArea(ClosestPoint))
	{
		return ClosestPoint;
	}

	Vector ButtonAccessPoint = AIMESH_ProjectPointToNavmesh(NavProfile, ClosestPoint, Vector(100.0f, 100.0f, 100.0f));

	if (vIsZero(ButtonAccessPoint))
	{
		ButtonAccessPoint = ClosestPoint;
	}

	Vector PlayerAccessLoc = ButtonAccessPoint;

	if (ButtonAccessPoint.z > ClosestPoint.z)
	{
		PlayerAccessLoc.z += 18.0f;
	}
	else
	{
		PlayerAccessLoc.z += 36.0f;
	}

	if (fabsf(PlayerAccessLoc.z - ClosestPoint.z) <= max_player_use_reach)
	{
		return ButtonAccessPoint;
	}

	Vector NewProjection = ClosestPoint;

	if (ButtonAccessPoint.z > ClosestPoint.z)
	{
		NewProjection = ClosestPoint - Vector(0.0f, 0.0f, 100.0f);
	}
	else
	{
		NewProjection = ClosestPoint + Vector(0.0f, 0.0f, 100.0f);
	}

	Vector NewButtonAccessPoint = AIMESH_ProjectPointToNavmesh(NavProfile, NewProjection);

	if (vIsZero(NewButtonAccessPoint))
	{
		NewButtonAccessPoint = ClosestPoint;
	}
	else
	{
		if (UTIL_IsPointInSwimArea(NewButtonAccessPoint))
		{
			Vector NewClosestPoint = NewButtonAccessPoint + ((ClosestPoint - NewButtonAccessPoint) * 0.95f);

			if (UTIL_IsPointInSwimArea(NewClosestPoint))
			{
				NewButtonAccessPoint = NewClosestPoint;
			}
		}
	}

	return NewButtonAccessPoint;
}

DynamicMapObjectHandle AIMAP_GetBestTriggerForObject(const NavAgentProfile* NavProfile, const DynamicMapObjectHandle ObjectToActivateHandle, const Vector& ActivateLocation)
{
	return AIMAP_GetBestTriggerForObject_Internal(NavProfile, ObjectToActivateHandle.GetObjectRef(), ActivateLocation);
}

void AIMAP_ForceActivateTrigger(const AvHAIPlayer* AIPlayer, const DynamicMapObject* TriggerObject)
{
	if (!AIPlayer || !AIPlayer->IsValid()) { return; }
	if (!TriggerObject || !TriggerObject->IsValid()) { return; }

	switch (TriggerObject->Type)
	{
		case EAIDynamicMapObjectType::TRIGGER_TOUCH:
			TriggerObject->ObjectRef->Touch(AIPlayer->Player);
			break;
		case EAIDynamicMapObjectType::TRIGGER_USE:
			TriggerObject->ObjectRef->Use(AIPlayer->Player, AIPlayer->Player, USE_TOGGLE, 0.0f);
			break;
		case EAIDynamicMapObjectType::TRIGGER_BREAK:
		case EAIDynamicMapObjectType::TRIGGER_SHOOT:
			TriggerObject->ObjectRef->TakeDamage(AIPlayer->Player->pev, AIPlayer->Player->pev, 10000.0f, NS_DMG_NORMAL);
			break;
		case EAIDynamicMapObjectType::TRIGGER_WELD:
		{
			if (AvHWeldable* WeldableRef = dynamic_cast<AvHWeldable*>(TriggerObject->ObjectRef))
			{
				WeldableRef->AddBuildTime(300.0f);
			}
		}
		break;

		default:
			TriggerObject->ObjectRef->Use(AIPlayer->Player, AIPlayer->Player, USE_TOGGLE, 0.0f);
			break;
	}
}

DynamicMapObjectHandle AIMAP_GetTriggerReachableFromPlatform(const DynamicMapObjectHandle& PlatformHandle, float LiftHeight, const Vector& PlatformPosition)
{
	DynamicMapObjectHandle NullHandle = DynamicMapObjectHandle();

	if (!PlatformHandle.IsValid()) { return NullHandle; }

	const DynamicMapObject* Platform = PlatformHandle.GetObjectRef();

	const Vector CheckPlatformLocation = (vIsZero(PlatformPosition)) ? UTIL_GetCentreOfEntity(Platform->Edict) : PlatformPosition;

	for (auto it = Platform->Triggers.begin(); it != Platform->Triggers.end(); it++)
	{
		DynamicMapObjectHandle ThisTriggerHandle = *it;

		const DynamicMapObject* ThisTrigger = ThisTriggerHandle.GetObjectRef();

		if (!ThisTrigger || !ThisTrigger->bIsActive) { continue; }

		Vector ClosestPointOnButton = UTIL_GetClosestPointOnEntityToLocation(CheckPlatformLocation, ThisTrigger->Edict);
		Vector ClosestPointOnLift = UTIL_GetClosestPointOnEntityToLocation(ClosestPointOnButton, Platform->Edict, CheckPlatformLocation);

		if (vDist2DSq(ClosestPointOnButton, ClosestPointOnLift) < sqrf(max_player_use_reach - 32.0f) && fabsf(LiftHeight - ClosestPointOnButton.z) < 64.0f)
		{
			return ThisTriggerHandle;
		}
	}

	return NullHandle;
}

void DEBUG_PrintObjectInfo(edict_t* OutputPlayer, const DynamicMapObjectHandle& ObjectHandle)
{
	constexpr size_t MaxTriggerInfoLength = 400; // HUD messages can't be longer than 511 characters, so leave some room for the best trigger

	string DebugText;
	char interbuf[256];

	const DynamicMapObject* Object = ObjectHandle.GetObjectRef();

	if (!Object) { return; }

	if (FNullEnt(OutputPlayer)) { return; }

	Vector OutputPlayerPosition = UTIL_GetFloorUnderEntity(OutputPlayer);
	Vector ObjectLocation = UTIL_GetCentreOfEntity(Object->Edict);

	snprintf(interbuf, sizeof(interbuf), "Info for %s (%s):\n\n", (Object->Edict->v.targetname != 0) ? STRING(Object->Edict->v.targetname) : "Unnamed", STRING(Object->Edict->v.classname));
	DebugText = interbuf;

	string CurrentType;

	if (Object->IsRideablePlatformType())
	{
		const Vector DisembarkPoint = AIMAP_GetNearestPlatformDisembarkPoint(GetBaseAgentProfile(EAINavProfileIndex::NAV_PROFILE_MARINE), ObjectLocation, ObjectHandle);

		if (!vIsZero(DisembarkPoint))
		{
			UTIL_DrawLine(OutputPlayer, ObjectLocation, DisembarkPoint, 0, 0, 128);
		}
	}

	switch (Object->Type)
	{
		case EAIDynamicMapObjectType::MAPOBJECT_STATIC:
			CurrentType = "Static";
			break;
		case EAIDynamicMapObjectType::MAPOBJECT_DOOR:
			CurrentType = "Door";
			break;
		case EAIDynamicMapObjectType::MAPOBJECT_PLATFORM:
			CurrentType = "Platform";
			break;
		case EAIDynamicMapObjectType::MAPOBJECT_TRAIN:
			CurrentType = "Train";
			break;
		case EAIDynamicMapObjectType::TRIGGER_WELD:
			CurrentType = "Weldable";
			break;
		default:
			CurrentType = "Other";
			break;
	}

	snprintf(interbuf, sizeof(interbuf), "Type: %s\n", CurrentType.c_str());
	DebugText += interbuf;

	string CurrentState;

	switch (Object->State)
	{
		case EAIDynamicMapObjectState::OBJECTSTATE_START:
			CurrentState = "Start";
			break;
		case EAIDynamicMapObjectState::OBJECTSTATE_IDLE:
			CurrentState = "Idle";
			break;
		case EAIDynamicMapObjectState::OBJECTSTATE_PREPARING:
			CurrentState = "Activated";
			break;
		case EAIDynamicMapObjectState::OBJECTSTATE_MOVING:
			CurrentState = "Moving";
			break;
		case EAIDynamicMapObjectState::OBJECTSTATE_OPEN:
			CurrentState = "Open";
			break;
		default:
			CurrentState = "Invalid";
			break;
	}

	snprintf(interbuf, sizeof(interbuf), "State: %s\n", CurrentState.c_str());
	DebugText += interbuf;

	snprintf(interbuf, sizeof(interbuf), "Is Active: %s\n", (Object->bIsActive) ? "True" : "False");
	DebugText += interbuf;

	snprintf(interbuf, sizeof(interbuf), "Current Stop: %s\n", (Object->GetCurrentStop()) ? vToString(Object->GetCurrentStop()->StopLocation) : "NONE");
	DebugText += interbuf;

	snprintf(interbuf, sizeof(interbuf), "Next Stop: %s\n", (Object->GetNextStop() != nullptr) ? vToString(Object->GetNextStop()->StopLocation) : "NONE");
	DebugText += interbuf;

	UTIL_DrawHUDText(OutputPlayer, 0, 0.1, 0.1f, 255, 255, 255, DebugText.c_str());

	if (!Object->StopPoints.empty())
	{
		Vector NextStop = Object->StopPoints[Object->NextStopIndex].StopLocation;

		UTIL_DrawLine(OutputPlayer, ObjectLocation, NextStop, 0, 0, 255);
	}

	DebugText = "Trigger States:\n\n";

	if (Object->Triggers.size() == 0)
	{
		DebugText += "NONE";
		UTIL_DrawHUDText(OutputPlayer, 1, 0.6, 0.1f, 255, 255, 255, DebugText.c_str());
		return;
	}

	int NumTriggersNotShown = 0;

	for (auto it = Object->Triggers.begin(); it != Object->Triggers.end(); it++)
	{
		const DynamicMapObjectHandle FoundHandle = *it;

		const DynamicMapObject* ThisTrigger = FoundHandle.GetObjectRef();

		if (!ThisTrigger || !ThisTrigger->IsValid()) { continue; }

		string TriggerText;

		snprintf(interbuf, sizeof(interbuf), "Trigger %s (%s):\n", (ThisTrigger->Edict->v.targetname != 0) ? STRING(ThisTrigger->Edict->v.targetname) : "Unnamed", STRING(ThisTrigger->Edict->v.classname));
		TriggerText += interbuf;

		switch (ThisTrigger->State)
		{
			case EAIDynamicMapObjectState::OBJECTSTATE_IDLE:
				CurrentState = "Idle";
				break;
			case EAIDynamicMapObjectState::OBJECTSTATE_PREPARING:
				CurrentState = "Activated";
				break;
			case EAIDynamicMapObjectState::OBJECTSTATE_MOVING:
				CurrentState = "Moving";
				break;
			case EAIDynamicMapObjectState::OBJECTSTATE_OPEN:
				CurrentState = "Open";
				break;
			default:
				CurrentState = "Invalid";
				break;
		}

		snprintf(interbuf, sizeof(interbuf), "State: %s\n", CurrentState.c_str());
		TriggerText += interbuf;

		switch (ThisTrigger->Type)
		{
			case EAIDynamicMapObjectType::TRIGGER_TOUCH:
				CurrentState = "Touch";
				break;
			case EAIDynamicMapObjectType::TRIGGER_USE:
				CurrentState = "Use";
				break;
			case EAIDynamicMapObjectType::TRIGGER_SHOOT:
				CurrentState = "Shoot";
				break;
			case EAIDynamicMapObjectType::TRIGGER_BREAK:
				CurrentState = "Break";
				break;
			case EAIDynamicMapObjectType::TRIGGER_WELD:
				CurrentState = "Weld";
				break;
			case EAIDynamicMapObjectType::MAPOBJECT_PLATFORM:
				CurrentState = "Touch";
				break;
			case EAIDynamicMapObjectType::MAPOBJECT_DOOR:
				CurrentState = "Use";
				break;
			default:
				CurrentState = "Other";
				break;
		}

		snprintf(interbuf, sizeof(interbuf), "Activation Method: %s\n", CurrentState.c_str());
		TriggerText += interbuf;

		snprintf(interbuf, sizeof(interbuf), "Is Active: %s\n\n", (ThisTrigger->bIsActive) ? "True" : "False");
		TriggerText += interbuf;

		if (DebugText.length() + TriggerText.length() > MaxTriggerInfoLength)
		{
			NumTriggersNotShown++;
			continue;
		}

		DebugText += TriggerText;
	}

	if (NumTriggersNotShown > 0)
	{
		snprintf(interbuf, sizeof(interbuf), "...and %d more\n\n", NumTriggersNotShown);
		DebugText += interbuf;
	}

	const NavAgentProfile* NavProfile = GetBaseAgentProfile(EAINavProfileIndex::NAV_PROFILE_MARINE);

	const DynamicMapObjectHandle BestTrigger = AIMAP_GetBestTriggerForObject(NavProfile, ObjectHandle, OutputPlayerPosition);

	if (const DynamicMapObject* BestTriggerRef = BestTrigger.GetObjectRef())
	{
		snprintf(interbuf, sizeof(interbuf), "Best Trigger: %s", BestTriggerRef->ObjectName);
		DebugText += interbuf;

		UTIL_DrawLine(OutputPlayer, OutputPlayer->v.origin, UTIL_GetClosestPointOnEntityToLocation(OutputPlayer->v.origin, BestTriggerRef->Edict), 128, 0, 0);
	}

	UTIL_DrawHUDText(OutputPlayer, 1, 0.6, 0.1f, 255, 255, 255, DebugText.c_str());
}

void DynamicMapObject::ClearTemporaryObstacles()
{
	for (auto ObsIt = TempObstacles.begin(); ObsIt != TempObstacles.end(); ObsIt++)
	{
		NavTempObstacleHandle& ThisObstacle = (*ObsIt);

		AIMESH_RemoveTemporaryObstacle(ThisObstacle);
	}

	TempObstacles.clear();
}

void DynamicMapObject::ClearFlightObstacles()
{
	for (auto ObsIt = FlightObstacles.begin(); ObsIt != FlightObstacles.end(); ObsIt++)
	{
		FlightBlockerHandle& ThisObstacle = (*ObsIt);

		AIFLIGHT_RemoveBlockingEdict(ThisObstacle);
	}

	FlightObstacles.clear();
}

void DynamicMapObject::Destroy()
{
	for (auto it = Targets.begin(); it != Targets.end(); it++)
	{
		DynamicMapObjectHandle FoundObjectHandle = AIMAP_GetDynamicObjectByEdict(*it);

		if (!FoundObjectHandle.IsValid()) { continue; }

		DynamicMapObject* TargetObject = FoundObjectHandle.GetObjectRef_Mutable();

		if (!TargetObject || !TargetObject->IsValid()) { continue; }

		AIMAP_ForceRefreshDynamicObjectConnections(TargetObject);
	}

	UndoOffMeshConnectionChanges();
	ClearTemporaryObstacles();
	ClearFlightObstacles();

	ObjectRef = nullptr;
	Edict = NULL;
}

void DynamicMapObject::UndoOffMeshConnectionChanges()
{
	for (auto stopIt = StopPoints.begin(); stopIt != StopPoints.end(); stopIt++)
	{
		for (auto it = stopIt->AffectedConnections.begin(); it != stopIt->AffectedConnections.end();)
		{
			OffMeshConnectionHandle& ThisConnectionHandle = (*it);

			if (!ThisConnectionHandle.IsValid())
			{
				it = stopIt->AffectedConnections.erase(it);
				continue;
			}

			AIMESH_RestoreDefaultOffMeshConnectionFlags(ThisConnectionHandle);

			++it;
		}
	}
}

bool DynamicMapObject::IsSelfActivated() const
{
	return IsValid() && Triggers.size() > 0 && Triggers[0].GetObjectRef() == this;
}

DynamicMapObjectHandle::DynamicMapObjectHandle(const DynamicMapObject* ObjectRef)
{
	if (ObjectRef && ObjectRef->IsValid())
	{
		ObjectId = ObjectRef->ObjectId;
		Generation = CurrentNavMeshGeneration;
	}
	else
	{
		ObjectId = 0;
		Generation = 0;
	}
}

bool DynamicMapObjectHandle::IsValid() const
{
	return ObjectId > 0 && Generation > 0 && Generation == CurrentNavMeshGeneration;
}

const DynamicMapObject* DynamicMapObjectHandle::GetObjectRef() const
{
	if (!IsValid()) { return nullptr; }

	auto FoundObjectIt = DynamicMapObjects.find(ObjectId);

	if (FoundObjectIt == DynamicMapObjects.end()) { return nullptr; }

	const DynamicMapObject* FoundObject = &FoundObjectIt->second;

	if (!FoundObject || !FoundObject->IsValid()) { return nullptr; }

	return FoundObject;
}

DynamicMapObject* DynamicMapObjectHandle::GetObjectRef_Mutable() const
{
	if (!IsValid()) { return nullptr; }

	auto FoundObjectIt = DynamicMapObjects.find(ObjectId);

	if (FoundObjectIt == DynamicMapObjects.end()) { return nullptr; }

	DynamicMapObject* FoundObject = &FoundObjectIt->second;

	if (!FoundObject || !FoundObject->IsValid()) { return nullptr; }

	return FoundObject;
}
