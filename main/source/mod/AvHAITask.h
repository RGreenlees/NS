//
// EvoBot - Neoptolemus' Natural Selection bot, based on Botman's HPB bot template
//
// AvHAITask.h
//
// Handles the bot's task management logic, including task creation, prioritization, and execution
//

#pragma once

#ifndef AVH_AI_TASK_H
#define AVH_AI_TASK_H

#include <dlls/extdll.h>
#include <dlls/util.h>
#include "AvHMessage.h"

// The list of potential task types for the bot_task structure
enum class EAITaskType
{
	TASK_NONE,
	TASK_GET_HEALTH,
	TASK_GET_AMMO,
	TASK_GET_WEAPON,
	TASK_GET_EQUIPMENT,
	TASK_BUILD,
	TASK_ATTACK,
	TASK_MOVE,
	TASK_CAP_RESNODE,
	TASK_DEFEND,
	TASK_GUARD,
	TASK_HEAL,
	TASK_WELD,
	TASK_RESUPPLY,
	TASK_EVOLVE,
	TASK_COMMAND,
	TASK_USE,
	TASK_TOUCH,
	TASK_REINFORCE_STRUCTURE,
	TASK_SECURE_HIVE,
	TASK_PLACE_MINE,
	TASK_ASSAULT_MARINE_BASE
};

// A bot task is a goal the bot wants to perform, such as attacking a structure, placing a structure etc. NOT USED BY COMMANDER
struct AvHAIPlayerTask
{
	EAITaskType TaskType = EAITaskType::TASK_NONE; // Task Type (e.g. build, attack, defend, heal etc)
	Vector TaskLocation = g_vecZero; // Task location, if task needs one (e.g. where to place structure for TASK_BUILD)
	edict_t* TaskTarget = nullptr; // Reference to a target, if task needs one (e.g. TASK_ATTACK)
	edict_t* TaskSecondaryTarget = nullptr; // Secondary target, if task needs one (e.g. TASK_REINFORCE)
	unsigned int TaskFlags = 0; // Task flags, if task needs them (e.g. Structure type if a build task)
	float TaskStartedTime = 0.0f; // When the bot started this task. Helps time-out if the bot gets stuck trying to complete it
	bool bIssuedByCommander = false; // Was this task issued by the commander (if marine)?
	bool bIsWaitingForBuildLink = false; // If true, bot has attempted to deploy a structure, and is waiting to see if it materialized
	float LastAttemptTime = 0.0f; // When did the bot last try to complete this task?
	int TaskAttempts = 0; // How many attempts the bot has tried to complete this task. If it fails too many times, it will be abandoned.
	AvHMessageID Impulse = MESSAGE_NULL; // Used by TASK_EVOLVE to determine what to evolve into
	float MaxTaskLength = 0.0f; // If a task has gone on longer than this time, it will be considered completed

	bool IsValid() const;
};

#endif