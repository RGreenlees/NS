
#include "AvHAITask.h"

bool AvHAIPlayerTask::IsValid() const
{
	if (TaskType == EAITaskType::TASK_NONE) { return false; }
	return true;
}
