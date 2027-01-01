//
// EvoBot - Neoptolemus' Natural Selection bot, based on Botman's HPB bot template
//
// AvHAIFlightNav.cpp
//
// Handles 3D path finding for flying and swimming, using a graph built from the map's clipnodes
//

#include "AvHAIFlightNav.h"

#include <common/com_model.h>
#include "AvHConstants.h"
#include "AvHAINavMesh.h"
#include <dlls/enginecallback.h>

#undef min
#undef max

#include <algorithm>
#include <array>
#include <cmath>
#include <cstdio>
#include <cstring>
#include <functional>
#include <iterator>
#include <limits>
#include <map>
#include <memory>
#include <queue>
#include <set>
#include <sstream>
#include <string>
#include <utility>
#include "AvHAIHelper.h"
#include "AvHAIPlayerUtil.h"

// ---------------------------------------------------------------------------------------------------------------
// How it works
//
// GoldSrc already works out where a player can and can't go: every map comes with a tree of "clipnodes" for each
// hull size, which the engine uses for player collision. Each clipnode cuts space in two with a plane, and by
// following them down you eventually reach either open space or solid. The collision is already expanded by the size
// of the hull, so a player can be treated as a single point: if the point is in the open, the player fits there.
//
// When a map loads (AIFLIGHT_LoadNavMesh):
//  1. Read the planes, clipnodes, brush models and entities from the .bsp file.
//  2. For each hull, start with a box around the whole map and keep cutting it up using the clipnode planes (FlightTree).
//     Whatever isn't solid at the end becomes a "cell": a convex shape, so any two points in it can be joined by a
//     straight line without hitting anything.
//  3. Where two cells touch, add a "portal": the opening which can be flown through to get from one to the other.
//  4. Add portals between cells of different hulls where they overlap, so a path can switch between standing and crouching.
//
// While playing:
//  - Doors, weldables etc. don't rebuild anything. They set flags on the portals they cover (AIFLIGHT_AddBlockingEdict),
//    and paths avoid any portal with flags the bot isn't allowed to use.
//  - Portals have separate flags for each direction. If a door's button is only on one side, bots can go through from that side but
//    not from the other, in the same way as a pair of one-way off-mesh connections in the nav mesh.
//  - Teleporters and phase gates are added as links (AIFLIGHT_AddDynamicLink), which go straight from a point in one cell to a point
//    in another. They are separate from the nav mesh's off-mesh connections, and can be added and removed at any time.
//  - Paths are found with an A* search from cell to cell (FlightGraph::FindPath), then straightened out by skipping
//    any points which aren't needed (FlightGraph::ShortcutPath).
//  - Both steps try to stay clear of the floor. Portals know how high up they are, so the search avoids the low ones where
//    there's an alternative, and ShortcutPath won't take a shortcut which is lower than the points it skips.
//  - The straightest path touches every corner it goes around. The last step moves it away from walls and corners where there's
//    space (FlightGraph::WidenPath), so the bot doesn't catch on them if it's slightly off course.
//
// Performance:
//  The search runs while people are playing, including in debug builds, where every use of a std::vector or std::array is
//  slow due to the extra checks. The code which runs thousands of times per path uses plain pointers for this reason.
//
// Terms used in this file:
//  - Hull: the collision size. 0 is a point (not used here), 1 is a standing human, 2 is large (e.g. Onos), 3 is small (e.g. crouching humans).
//  - Volume: a convex 3D shape, stored as a list of its faces.
//  - Front/back: the two sides of a plane. The normal points to the front, where distances to the plane are positive.
// ---------------------------------------------------------------------------------------------------------------

namespace
{
static constexpr int kBSPVersion = 30; // The only BSP version GoldSrc supports
static constexpr size_t kBSPLumpCount = 15; // How many lumps are listed in the BSP header
static constexpr double kMinCrossingAlignment = 0.9; // How closely a portal has to face along a door's direction to count as going through it. Anything else is the side of the door
static constexpr double kSameDirectionAlignment = 0.95; // Portals on a door which are at least this closely lined up are treated as facing the same way

// Where to find each lump (block of data) in the BSP header
static constexpr size_t kEntityLump = 0;
static constexpr size_t kPlaneLump = 1;
static constexpr size_t kClipnodeLump = 9;
static constexpr size_t kModelLump = 14;

// Limits so that a corrupt BSP can't make us loop forever or run out of memory
static constexpr int kMaxFlightTreeDepth = 512; // How deep we can go into the clipnode tree before we treat the BSP as invalid
static constexpr int kMaxFlightTreeVisits = 8000000; // How many clipnodes we can visit in total before we treat the BSP as invalid or too complex
static constexpr double kPortalAreaEpsilon = 0.001; // Openings smaller than this can't be flown through
static constexpr double kGeometryEpsilon = 1e-8; // Tolerance for deciding which side of a plane a point is on
static constexpr double kEngineTraceEpsilon = 0.03125; // How far from a plane the engine stops when tracing a line (DIST_EPSILON)

// How paths stay clear of the floor
static constexpr double kFloorClearance = 32.0; // How far to stay above the floor when flying, if there is enough headroom
static constexpr double kCeilingClearance = 8.0; // How much space to leave above us when moving up to avoid the floor
static constexpr double kLowFlightPenalty = 2.0; // Flying right along the floor counts as this much extra distance, e.g. 2 makes it 3x as far
static constexpr double kMinTakeOffDistance = 128.0; // Don't bother gaining height for a direct flight which is shorter than this
static constexpr double kTakeOffRunUp = 64.0; // How far to travel while climbing away from the floor, or coming back down to it
static constexpr double kFloorCheckInterval = 32.0; // How often to measure the height of the floor along a line
static constexpr double kMaxClearanceDetour = 1.5; // If we can fly straight there, don't go further than this many times the distance just to stay high
static constexpr int kMaxRaiseDepth = 2; // How many times a straight line can be split to lift it over a raised area of floor
static constexpr int kMaxShortcutMisses = 3; // How many points in a row can be out of sight before we stop looking for a shortcut

// How paths stay clear of walls and corners
static constexpr double kWallClearance = 16.0; // How far to stay from walls and corners, if there is enough space
static constexpr double kTightSpotDistance = 10.0; // Only add extra points to a path to go around things which are closer than this
static constexpr double kMinWallAdjustment = 1.0; // Don't bother moving a point by less than this
static constexpr int kMaxWidenAttempts = 3; // How many times to try moving a point, halving the distance each time
static constexpr double kLinkCost = 64.0; // Using a link counts as flying this far, so that we don't teleport just to save a few units
static constexpr double kMaxLinkSnapDistance = 72.0; // How far the ends of a link can be moved to somewhere that the bot fits
static constexpr int kMaxWidenDepth = 3; // How many times a straight line can be split to go around corners which are too close

// Prints the reason to the console. Always returns false, so callers can report the error and exit in one line.
bool AIFLIGHT_ReportLoadError(const char* MapName, const char* Message)
{
	if (g_engfuncs.pfnAlertMessage)
	{
		char Format[] = "Could not load flight navigation for %s: %s\n";
		ALERT(at_console, Format, MapName, Message);
	}

	return false;
}

// Restricts a value to between Minimum and Maximum.
template <class T>
T AIFLIGHT_Clamp(T Value, T Minimum, T Maximum)
{
	return std::max(Minimum, std::min(Maximum, Value));
}

// A read-only view of part of the BSP file. Doesn't own the memory, so must not outlive the loaded file.
struct BSPLumpView
{
	const ::byte* Data;
	size_t Size;

	// Returns a smaller view starting at Offset. Data will be null if it would go past the end of this one.
	BSPLumpView Slice(size_t Offset, size_t Length) const
	{
		if (Offset > Size || Length > Size - Offset) { return {nullptr, 0}; }

		return {Data + Offset, Length};
	}

	// Treats the data as an array of T, and copies out the element at Index. Returns false if it's past the end.
	template <class T>
	bool Read(size_t Index, T& Value) const
	{
		if (Index >= Size / sizeof(T)) { return false; }

		std::memcpy(&Value, Data + Index * sizeof(T), sizeof(T));
		return true;
	}
};

// Reads the BSP header, and finds where each lump is within the file. Returns false if this isn't a valid GoldSrc map.
bool AIFLIGHT_GetBSPLumps(BSPLumpView BSP, std::array<BSPLumpView, kBSPLumpCount>& Lumps)
{
	// This has to match the layout in the file exactly
	struct BSPLump
	{
		int Offset;
		int Length;
	};

	// The file starts with the version number, followed by the list of lumps
	int Version;
	if (!BSP.Read(0, Version) || Version != kBSPVersion) { return false; }

	const auto Directory = BSP.Slice(sizeof(int), kBSPLumpCount * sizeof(BSPLump));
	for (size_t Index = 0; Index < Lumps.size(); Index++)
	{
		BSPLump Lump;
		if (!Directory.Read(Index, Lump)) { return false; }

		Lumps[Index] = BSP.Slice(Lump.Offset, Lump.Length);
		if (!Lumps[Index].Data) { return false; }
	}

	// The entity lump is text, so we can recognise it as the first thing in it is always an opening brace
	const auto IsEntityLump = [](BSPLumpView Lump)
	{
		// Skip any spaces or line breaks at the start
		const ::byte* First = std::find_if(Lump.Data, Lump.Data + Lump.Size, [](::byte Character)
		{
			return Character > ' ';
		});

		return First != Lump.Data + Lump.Size && *First == '{';
	};

	// Blue Shift maps have the entity and plane lumps the wrong way round, so swap them back if that's what we have
	if (!IsEntityLump(Lumps[kEntityLump]) && IsEntityLump(Lumps[kPlaneLump]))
	{
		std::swap(Lumps[kEntityLump], Lumps[kPlaneLump]); // Blue Shift swaps these two lumps.
	}

	return true;
}

// Returns a copy of the text with any capital letters made lower case.
std::string AIFLIGHT_ToLowercase(std::string Value)
{
	for (auto& Character : Value)
	{
		if (Character >= 'A' && Character <= 'Z')
		{
			Character += 'a' - 'A';
		}
	}

	return Value;
}

// An entity from the BSP entity lump, with all of its key/value pairs. Keys are always lower case.
struct FlightBSPEntity
{
	std::map<std::string, std::string> Fields;
};

// Reads all of the entities placed in the map. They are stored as text, with each entity looking like this:
// {
// "classname" "func_door"
// "model" "*12"
// }
// Returns false if the text isn't laid out as expected.
bool AIFLIGHT_ReadBSPEntities(BSPLumpView Data, std::vector<FlightBSPEntity>& OutEntities)
{
	std::string Text(reinterpret_cast<const char*>(Data.Data), Data.Size);

	// How far through the text we are. Everything below moves this forwards as it reads.
	size_t TextIndex = 0;

	// Moves on to the next thing worth reading, skipping spaces, line breaks and comments
	auto SkipWhitespace = [&]
	{
		for (;;)
		{
			while (TextIndex < Text.size() && static_cast<unsigned char>(Text[TextIndex]) <= ' ')
			{
				TextIndex++;
			}

			// Anything other than a comment means we've found what we're looking for
			if (Text.substr(TextIndex, 2) != "//") { break; }

			// Jump to the end of the comment line, then go round again in case there's more to skip
			TextIndex = Text.find('\n', TextIndex);
			if (TextIndex == Text.npos)
			{
				TextIndex = Text.size();
			}
		}
	};

	// Reads the next piece of quoted text, without the quotes
	auto ReadToken = [&](std::string& Value)
	{
		SkipWhitespace();
		if (TextIndex >= Text.size() || Text[TextIndex++] != '"') { return false; }

		auto End = Text.find('"', TextIndex);
		if (End == Text.npos) { return false; }

		Value = Text.substr(TextIndex, End - TextIndex);
		TextIndex = End + 1;
		return true;
	};

	// Each time round this loop reads one whole entity
	SkipWhitespace();
	while (TextIndex < Text.size())
	{
		if (Text[TextIndex++] != '{') { return false; }

		FlightBSPEntity Entity;
		SkipWhitespace();

		// Read pairs of keys and values until we reach the closing brace
		while (TextIndex < Text.size() && Text[TextIndex] != '}')
		{
			std::string Key;
			std::string Value;
			if (!ReadToken(Key) || !ReadToken(Value)) { return false; }

			Entity.Fields[AIFLIGHT_ToLowercase(std::move(Key))] = std::move(Value);
			SkipWhitespace();
		}

		// The text ended before the entity was closed
		if (TextIndex >= Text.size()) { return false; }

		// Step over the closing brace
		TextIndex++;
		OutEntities.push_back(std::move(Entity));
		SkipWhitespace();
	}

	return true;
}

// Returns the value of an entity's key, or an empty string if it doesn't have one.
std::string AIFLIGHT_GetEntityField(const FlightBSPEntity& Entity, const char* FieldName)
{
	auto FieldIt = Entity.Fields.find(FieldName);
	return FieldIt == Entity.Fields.end() ? "" : FieldIt->second;
}

// Returns the entity's origin. Most brushes don't have one, as they are already in the right place, so use zero for those.
Vector AIFLIGHT_GetBrushOrigin(const FlightBSPEntity& Entity)
{
	Vector Origin(0, 0, 0);
	std::istringstream OriginInput(AIFLIGHT_GetEntityField(Entity, "origin"));
	if (OriginInput >> Origin[0] >> Origin[1] >> Origin[2] && std::isfinite(Origin.x) && std::isfinite(Origin.y)
		&& std::isfinite(Origin.z))
	{
		return Origin;
	}

	return Vector(0, 0, 0);
}

// Returns true if this brush is solid and always will be, so it can be treated the same as a wall.
// Returns false for anything which is never solid (e.g. triggers), and for anything which could move, open or be destroyed.
// Some of those are handled as blockers during play instead.
bool AIFLIGHT_IsBlockingBrush(const FlightBSPEntity& Entity, std::string Type, AIFlightDynamicBrushFilter ExtraDynamicBrush)
{
	// Ignore anything which starts with one of these
	static const std::string IgnoredPrefixes[] =
	{
		"trigger_",
		"info_",
		"cycler",
		"light",
		"func_door",
		"func_plat",
		"func_train",
		"func_track",
		"func_rot",
		"func_tank",
		"momentary_"
	};

	for (const auto& IgnoredPrefix : IgnoredPrefixes)
	{
		if (Type.substr(0, IgnoredPrefix.size()) == IgnoredPrefix) { return false; }
	}

	// Ignore anything which matches one of these exactly
	static const std::string IgnoredClasses[] =
	{
		"",
		"worldspawn",
		"env_bubbles",
		"func_bomb_target",
		"func_breakable",
		"func_button",
		"func_escapezone",
		"func_friction",
		"func_hostage_rescue",
		"func_illusionary",
		"func_ladder",
		"func_monsterclip",
		"func_mortar_field",
		"func_pendulum",
		"func_pushable",
		"func_vehicle",
		"func_wall_toggle",
		"func_water",
		"func_guntarget",
		"func_pushable_breakable",
		"func_elevator",
		"func_weldable",
		"func_seethroughdoor"
	};

	for (const auto& IgnoredClass : IgnoredClasses)
	{
		if (Type == IgnoredClass) { return false; }
	}

	// These two can be set as non-solid by the mapper, using a different spawn flag for each
	int SpawnFlags = 0;
	std::istringstream(AIFLIGHT_GetEntityField(Entity, "spawnflags")) >> SpawnFlags;
	if ((Type == "func_conveyor" && (SpawnFlags & 2)) || (Type == "monster_generic" && (SpawnFlags & 4))) { return false; }

	// Finally, let the caller rule it out if it knows this type of entity can change
	return !ExtraDynamicBrush || !ExtraDynamicBrush(Type.c_str());
}

// A position or direction. Uses doubles instead of Vector's floats, because maps are cut up by many planes in a row
// and the small rounding errors from each one would add up.
using FlightPoint = std::array<double, 3>;

// Brushes which can seal off a route until something opens or removes them. The graph is split around these, so it can be blocked exactly where they are.
bool AIFLIGHT_IsSealingBrush(const FlightBSPEntity& Entity, const std::string& Type)
{
	if (Type == "func_door" || Type == "func_seethroughdoor" || Type == "func_weldable") { return true; }
	if (Type != "func_breakable") { return false; }

	// Anything else can simply be broken by whoever wants to get past
	constexpr int kBreakTriggerOnly = 1;
	int SpawnFlags = 0;
	std::istringstream(AIFLIGHT_GetEntityField(Entity, "spawnflags")) >> SpawnFlags;
	return (SpawnFlags & kBreakTriggerOnly) != 0;
}

// Where a sliding door ends up once triggered. Matches the calculation in CBaseDoor::Spawn
bool AIFLIGHT_GetDoorOpenOffset(const FlightBSPEntity& Entity, const std::string& Type, const dmodel_t& Model, Vector& OutOffset)
{
	if (Type != "func_door" && Type != "func_seethroughdoor") { return false; }

	// Mappers can set the direction with either "angles" (all three) or "angle" (just the yaw), so check for both
	Vector Angles(0, 0, 0);
	std::istringstream AnglesInput(AIFLIGHT_GetEntityField(Entity, "angles"));
	if (!(AnglesInput >> Angles[0] >> Angles[1] >> Angles[2]))
	{
		Angles = Vector(0, 0, 0);
		std::istringstream AngleInput(AIFLIGHT_GetEntityField(Entity, "angle"));
		if (!(AngleInput >> Angles[1]))
		{
			Angles[1] = 0.0f;
		}
	}

	// Special values used by SetMovedir for straight up and straight down
	if (Angles[0] == 0.0f && Angles[1] < 0.0f && Angles[2] == 0.0f)
	{
		if (Angles[1] == -1.0f)
		{
			Angles = Vector(-90, 0, 0);
		}
		else if (Angles[1] == -2.0f)
		{
			Angles = Vector(90, 0, 0);
		}
	}

	// The lip is how much of the door is left showing when it's open
	float Lip = 0.0f;
	std::istringstream LipInput(AIFLIGHT_GetEntityField(Entity, "lip"));
	if (!(LipInput >> Lip))
	{
		Lip = 0.0f;
	}

	// Turn the angles into the direction the door moves in. In GoldSrc, a positive pitch points downwards.
	constexpr double kDegreesToRadians = 3.14159265358979323846 / 180.0;
	const double Pitch = Angles[0] * kDegreesToRadians;
	const double Yaw = Angles[1] * kDegreesToRadians;
	const FlightPoint Direction{std::cos(Pitch) * std::cos(Yaw), std::cos(Pitch) * std::sin(Yaw), -std::sin(Pitch)};

	// The door moves by its own size in that direction, less the lip.
	// These are the bounds from the BSP, so they don't have the padding which the engine adds and CBaseDoor has to subtract
	double Distance = -Lip;
	for (int Axis = 0; Axis < 3; Axis++)
	{
		Distance += std::abs(Direction[Axis] * (Model.maxs[Axis] - Model.mins[Axis]));
	}

	OutOffset = Vector(float(Direction[0] * Distance), float(Direction[1] * Distance), float(Direction[2] * Distance));

	// Ignore doors which hardly move, as being open is no different to being closed
	return std::isfinite(OutOffset.x) && std::isfinite(OutOffset.y) && std::isfinite(OutOffset.z) && OutOffset.Length() > 1.0f;
}

// A flat shape, stored as its corners in order around the edge.
using FlightPolygon = std::vector<FlightPoint>;

// Returns A + (B * Scale). Use a scale of -1 to subtract, or pass {} for A to just scale B.
FlightPoint AIFLIGHT_AddScaled(FlightPoint PointA, FlightPoint PointB, double Scale = 1)
{
	return {PointA[0] + PointB[0] * Scale, PointA[1] + PointB[1] * Scale, PointA[2] + PointB[2] * Scale};
}

// Same as UTIL_GetDotProduct, but for FlightPoint.
double AIFLIGHT_DotProduct(FlightPoint PointA, FlightPoint PointB)
{
	return PointA[0] * PointB[0] + PointA[1] * PointB[1] + PointA[2] * PointB[2];
}

// Returns a vector which is at right angles to both A and B.
FlightPoint AIFLIGHT_CrossProduct(FlightPoint PointA, FlightPoint PointB)
{
	return {PointA[1] * PointB[2] - PointA[2] * PointB[1], PointA[2] * PointB[0] - PointA[0] * PointB[2], PointA[0] * PointB[1] - PointA[1] * PointB[0]};
}

// A plane in 3D space, with the normal pointing towards the front side.
struct FlightPlane
{
	FlightPoint Normal;
	double DistanceFromOrigin;

	// How far the point is from the plane. Positive if it's in front, negative if it's behind.
	double Distance(FlightPoint Point) const
	{
		return AIFLIGHT_DotProduct(Normal, Point) - DistanceFromOrigin;
	}

	// The same plane facing the other way, so front and back swap over.
	FlightPlane Reversed() const
	{
		return {AIFLIGHT_AddScaled({}, Normal, -1), -DistanceFromOrigin};
	}
};

// Returns true if players would be swimming here.
bool AIFLIGHT_IsSwimmingContents(int Contents)
{
	// Water, and the six directional water currents.
	constexpr int kContentsCurrentDown = -14;
	constexpr int kContentsCurrentStart = -9;
	return Contents == CONTENTS_WATER || (Contents >= kContentsCurrentDown && Contents <= kContentsCurrentStart);
}

// Returns true if players can move through here, whether flying or swimming.
bool AIFLIGHT_IsTraversableContents(int Contents)
{
	return Contents == CONTENTS_EMPTY || AIFLIGHT_IsSwimmingContents(Contents);
}

// The planes and clipnodes read from the BSP, which are shared by every hull and brush model.
struct FlightClipTree
{
	std::vector<FlightPlane> Planes;
	std::vector<dclipnode_t> Nodes;
};

// Reads the planes and clipnodes from the BSP. Returns false if any of the data is invalid.
bool AIFLIGHT_ReadClipTree(BSPLumpView PlaneData, BSPLumpView ClipnodeData, FlightClipTree& Tree)
{
	// This has to match the layout in the file exactly
	struct BSPDiskPlane
	{
		float Normal[3];
		float Distance;
		int Type;
	};

	// Stop the build if the compiler has laid any of these out differently to the file
	static_assert(sizeof(dmodel_t) == 64, "Unexpected BSP model layout.");
	static_assert(sizeof(dclipnode_t) == 8 && sizeof(BSPDiskPlane) == 20, "Unexpected BSP collision layout.");

	// Each lump should hold a whole number of entries
	if (PlaneData.Size % sizeof(BSPDiskPlane) != 0 || ClipnodeData.Size % sizeof(dclipnode_t) != 0) { return false; }

	// Read the planes
	for (size_t Index = 0; Index < PlaneData.Size / sizeof(BSPDiskPlane); Index++)
	{
		BSPDiskPlane DiskPlane;
		if (!PlaneData.Read(Index, DiskPlane)) { return false; }

		const Vector Direction(DiskPlane.Normal);

		// Use doubles for clipping so chains of oblique intersections keep their precision.
		const FlightPoint Normal{Direction.x, Direction.y, Direction.z};
		const double Length = std::sqrt(AIFLIGHT_DotProduct(Normal, Normal));

		// Without a proper length and distance, the plane is meaningless
		if (!std::isfinite(Length) || Length <= 0 || !std::isfinite(DiskPlane.Distance)) { return false; }

		// Make sure the normal is exactly one unit long, so that distances to the plane are correct
		Tree.Planes.push_back({AIFLIGHT_AddScaled({}, Normal, 1 / Length), DiskPlane.Distance / Length});
	}

	// Read the clipnodes, making sure that each one uses a plane which exists
	const size_t Count = ClipnodeData.Size / sizeof(dclipnode_t);
	for (size_t Index = 0; Index < Count; Index++)
	{
		dclipnode_t Node;
		if (!ClipnodeData.Read(Index, Node) || Node.planenum < 0 || size_t(Node.planenum) >= Tree.Planes.size()) { return false; }

		Tree.Nodes.push_back(Node);
	}

	return true;
}

// Returns what is on one side of a clipnode (0 is the front, 1 is the back).
// This is either the index of the next clipnode or, if it's negative, the contents (e.g. CONTENTS_SOLID).
int AIFLIGHT_GetClipnodeChild(const dclipnode_t& Node, int Side)
{
	// Extended BSP30 maps use unsigned indices up to the reserved contents range.
	const unsigned short Child = static_cast<unsigned short>(Node.children[Side]);
	return Child >= 0xfff0 ? Node.children[Side] : Child;
}

// A convex 3D shape, stored as a list of its faces.
using ConvexVolume = std::vector<FlightPolygon>;

// Creates a box, which is the starting shape that gets cut up into cells.
ConvexVolume AIFLIGHT_MakeBoxVolume(FlightPoint Mins, FlightPoint Maxs)
{
	ConvexVolume BoxFaces;
	for (int Axis = 0; Axis < 3; Axis++)
	{
		// Each axis has two faces, one at each end. U and V are the other two axes, which the face is spread across.
		const int AxisU = (Axis + 1) % 3;
		const int AxisV = (Axis + 2) % 3;
		for (double SideDistance : {Mins[Axis], Maxs[Axis]})
		{
			// Put the four corners in order around the edge of the face: (min, min), (max, min), (max, max), (min, max)
			auto CornerA = Mins;
			auto CornerB = Mins;
			auto CornerC = Maxs;
			auto CornerD = Mins;
			CornerA[Axis] = CornerB[Axis] = CornerC[Axis] = CornerD[Axis] = SideDistance;
			CornerB[AxisU] = Maxs[AxisU];
			CornerD[AxisV] = Maxs[AxisV];
			BoxFaces.push_back({CornerA, CornerB, CornerC, CornerD});
		}
	}

	return BoxFaces;
}

// Cuts a shape along a plane, and returns the part in front of it. To get the part behind, pass in the reversed plane.
// If Separator is provided, it's set to the new face created by the cut.
ConvexVolume AIFLIGHT_ClipVolume(const ConvexVolume& Volume, const FlightPlane& Plane, FlightPolygon* Separator = nullptr)
{
	ConvexVolume Result;

	// Cutting the shape leaves a hole where the plane went through it. This collects the points around the hole, so it can be filled in.
	FlightPolygon CapFace;

	// Cut each face in turn
	for (const auto& Face : Volume)
	{
		FlightPolygon ClippedFace;

		// Go around the edge of the face one side at a time, starting with the side which joins the last point to the first
		auto PreviousPoint = Face.back();
		auto PreviousDistance = Plane.Distance(PreviousPoint);

		for (const auto& Point : Face)
		{
			const auto PointDistance = Plane.Distance(Point);

			// The two ends are on different sides of the plane, so find the point where this side crosses it
			if ((PreviousDistance < 0) != (PointDistance < 0))
			{
				const auto Crossing = AIFLIGHT_AddScaled(PreviousPoint, AIFLIGHT_AddScaled(Point, PreviousPoint, -1), PreviousDistance / (PreviousDistance - PointDistance));
				ClippedFace.push_back(Crossing);

				// Neighbouring faces share this point, so only add it to the hole once
				if (std::none_of(CapFace.begin(), CapFace.end(), [&](FlightPoint CapPoint)
				{
					const auto Delta = AIFLIGHT_AddScaled(CapPoint, Crossing, -1);
					return AIFLIGHT_DotProduct(Delta, Delta) <= kGeometryEpsilon * kGeometryEpsilon;
				}))
				{
					CapFace.push_back(Crossing);
				}
			}

			// Keep any points which are in front of the plane
			if (PointDistance >= 0)
			{
				ClippedFace.push_back(Point);
			}

			PreviousPoint = Point;
			PreviousDistance = PointDistance;
		}

		// Anything with less than 3 points has no area, which means that none of the face was in front of the plane
		if (ClippedFace.size() >= 3)
		{
			Result.push_back(std::move(ClippedFace));
		}
	}

	// Fill in the hole with a new face
	if (CapFace.size() >= 3)
	{
		FlightPoint Center{};

		for (const auto& CapPoint : CapFace)
		{
			Center = AIFLIGHT_AddScaled(Center, CapPoint, 1.0 / CapFace.size());
		}

		// The points were found in no particular order, so sort them by their angle around the centre to put them in order around the edge.
		// First we need two directions along the plane to measure the angle with. The reference can be anything which isn't in line with the normal.
		const FlightPoint ReferenceAxis = std::abs(Plane.Normal[2]) > 0.9 ? FlightPoint{1, 0, 0} : FlightPoint{0, 0, 1};
		const auto AxisU = AIFLIGHT_CrossProduct(Plane.Normal, ReferenceAxis);
		const auto AxisV = AIFLIGHT_CrossProduct(Plane.Normal, AxisU);
		const auto GetCapAngle = [&](FlightPoint CapPoint)
		{
			const auto Delta = AIFLIGHT_AddScaled(CapPoint, Center, -1);
			return std::atan2(AIFLIGHT_DotProduct(Delta, AxisV), AIFLIGHT_DotProduct(Delta, AxisU));
		};

		std::sort(CapFace.begin(), CapFace.end(), [&](FlightPoint PointA, FlightPoint PointB)
		{
			return GetCapAngle(PointA) < GetCapAngle(PointB);
		});

		if (Separator)
		{
			*Separator = CapFace;
		}

		Result.push_back(std::move(CapFace));
	}

	return Result;
}

// Works out which sides of the plane a shape is on. The first result is true if any of it is in front, and the second if any is behind.
// Both are true if the plane cuts through the shape.
std::array<bool, 2> AIFLIGHT_ClassifyVolume(const ConvexVolume& Volume, const FlightPlane& Plane)
{
	std::array<bool, 2> Sides{};

	for (const auto& Face : Volume)
	{
		for (const auto& Point : Face)
		{
			const auto Distance = Plane.Distance(Point);
			Sides[0] |= Distance > kGeometryEpsilon;
			Sides[1] |= Distance < -kGeometryEpsilon;
		}
	}

	return Sides;
}

// Returns the size of a shape in cubic units.
double AIFLIGHT_MeasureVolume(const ConvexVolume& Volume)
{
	if (Volume.empty()) { return 0; }

	// Find a point in the middle by taking the average of all the corners
	FlightPoint Center{};
	size_t NumPoints = 0;

	for (const auto& Face : Volume)
	{
		for (const auto& Point : Face)
		{
			Center = AIFLIGHT_AddScaled(Center, Point);
			NumPoints++;
		}
	}

	Center = AIFLIGHT_AddScaled({}, Center, 1.0 / NumPoints);

	// Split each face into triangles. Joining each triangle to the middle makes a pyramid, and together they fill the whole shape.
	double TotalVolume = 0;
	for (const auto& Face : Volume)
	{
		const auto Base = AIFLIGHT_AddScaled(Face[0], Center, -1);
		for (size_t i = 1; i + 1 < Face.size(); i++)
		{
			// This gives 6 times the volume of the pyramid, which is why the total is divided by 6 at the end
			TotalVolume += std::abs(AIFLIGHT_DotProduct(Base, AIFLIGHT_CrossProduct(AIFLIGHT_AddScaled(Face[i], Center, -1), AIFLIGHT_AddScaled(Face[i + 1], Center, -1))));
		}
	}

	return TotalVolume / 6.0;
}

// Cuts a flat shape along a plane, and returns the part in front of it.
// Points within Epsilon of the plane count as being on it, and are always kept.
FlightPolygon AIFLIGHT_ClipPolygon(const FlightPolygon& Polygon, const FlightPlane& Plane, double Epsilon = kPortalAreaEpsilon)
{
	if (Polygon.empty()) { return {}; }

	FlightPolygon Result;

	// Go around the edge one side at a time, starting with the side which joins the last point to the first
	auto PreviousPoint = Polygon.back();
	double PreviousDistance = Plane.Distance(PreviousPoint);

	for (const auto& Point : Polygon)
	{
		double PointDistance = Plane.Distance(Point);

		// The two ends are clearly on different sides of the plane, so add the point where this side crosses it
		if (std::abs(PreviousDistance) > Epsilon && std::abs(PointDistance) > Epsilon && (PreviousDistance < 0) != (PointDistance < 0))
		{
			Result.push_back(AIFLIGHT_AddScaled(PreviousPoint, AIFLIGHT_AddScaled(Point, PreviousPoint, -1), PreviousDistance / (PreviousDistance - PointDistance)));
		}

		if (PointDistance >= -Epsilon)
		{
			Result.push_back(Point);
		}

		PreviousPoint = Point;
		PreviousDistance = PointDistance;
	}

	return Result;
}

// Returns the squared distance between two points, which is cheaper to work out than the real distance and just as good for comparing.
double AIFLIGHT_DistanceSquared(FlightPoint PointA, FlightPoint PointB)
{
	const auto Delta = AIFLIGHT_AddScaled(PointA, PointB, -1);
	return AIFLIGHT_DotProduct(Delta, Delta);
}

// Conversions between our own points and the Vector used by the rest of the code.
Vector AIFLIGHT_ToVector(FlightPoint Point)
{
	return {float(Point[0]), float(Point[1]), float(Point[2])};
}

FlightPoint AIFLIGHT_ToFlightPoint(const Vector& Point)
{
	return {Point.x, Point.y, Point.z};
}

// Returns the distance between two points. Takes pointers as this is used heavily by the path search (see "Performance" at the top).
double AIFLIGHT_GetDistance(const double* PointA, const double* PointB)
{
	const double DeltaX = PointA[0] - PointB[0];
	const double DeltaY = PointA[1] - PointB[1];
	const double DeltaZ = PointA[2] - PointB[2];

	return std::sqrt(DeltaX * DeltaX + DeltaY * DeltaY + DeltaZ * DeltaZ);
}

// Returns a vector of the same direction with a length of 1.
FlightPoint AIFLIGHT_GetNormalized(const FlightPoint& Direction)
{
	const double Length = std::sqrt(AIFLIGHT_DotProduct(Direction, Direction));

	if (Length <= kGeometryEpsilon) { return Direction; }

	return {Direction[0] / Length, Direction[1] / Length, Direction[2] / Length};
}

// Returns a vector pointing the opposite way.
FlightPoint AIFLIGHT_GetReversed(const FlightPoint& Direction)
{
	return {-Direction[0], -Direction[1], -Direction[2]};
}

// Works out which directions are to our right and above us when travelling along Direction, which must be normalized.
void AIFLIGHT_GetSideDirections(const FlightPoint& Direction, FlightPoint& OutRight, FlightPoint& OutUp)
{
	// If we're going straight up or down then any sideways direction will do
	const bool bIsVertical = std::abs(Direction[2]) > 0.99;

	OutRight = (bIsVertical)
		? FlightPoint{1, 0, 0}
		: AIFLIGHT_GetNormalized({Direction[1], -Direction[0], 0});

	OutUp = AIFLIGHT_GetNormalized(AIFLIGHT_CrossProduct(OutRight, Direction));
}

// Works out how high above the floor we should be, given how much open space there is between the floor and ceiling.
double AIFLIGHT_GetIdealFloorClearance(double Headroom)
{
	// In a tight space like a vent, stay near the middle rather than scraping along the ceiling
	return std::min(kFloorClearance, std::max(Headroom * 0.5, Headroom - kCeilingClearance));
}

// Returns the direction which a flat shape is facing. The length of the result is twice the shape's area.
FlightPoint AIFLIGHT_GetPolygonAreaNormal(const FlightPolygon& Face)
{
	FlightPoint Normal{};

	// Split the shape into triangles which all share the first corner, and add them together
	for (size_t i = 1; i + 1 < Face.size(); i++)
	{
		Normal = AIFLIGHT_AddScaled(Normal, AIFLIGHT_CrossProduct(AIFLIGHT_AddScaled(Face[i], Face[0], -1), AIFLIGHT_AddScaled(Face[i + 1], Face[0], -1)));
	}

	return Normal;
}

// An axis-aligned bounding box.
struct FlightBounds
{
	FlightPoint Mins;
	FlightPoint Maxs;

	// Returns true if the two boxes touch, or are within Epsilon of touching.
	bool Overlaps(const FlightBounds& Other, double Epsilon = 0) const
	{
		for (int i = 0; i < 3; i++)
		{
			if (Maxs[i] + Epsilon < Other.Mins[i] || Mins[i] > Other.Maxs[i] + Epsilon) { return false; }
		}

		return true;
	}

	// Returns the squared distance from a point to the nearest part of the box, or zero if it's inside.
	double GetDistanceSquared(const FlightPoint& Point) const
	{
		double TotalSquared = 0;
		for (int Axis = 0; Axis < 3; Axis++)
		{
			const double Delta = Point[Axis] - AIFLIGHT_Clamp(Point[Axis], Mins[Axis], Maxs[Axis]);
			TotalSquared += Delta * Delta;
		}

		return TotalSquared;
	}

	// Grows this box to also contain the other one.
	void Include(const FlightBounds& Other)
	{
		for (int Axis = 0; Axis < 3; Axis++)
		{
			Mins[Axis] = std::min(Mins[Axis], Other.Mins[Axis]);
			Maxs[Axis] = std::max(Maxs[Axis], Other.Maxs[Axis]);
		}
	}
};

// A tree of bounding boxes, so cells, portals and brushes can be looked up by location without checking every one.
struct FlightBoundsIndex
{
	// Builds the tree from a list of objects, which can be anything with a Bounds. Objects before First are left out.
	// GetMask returns which hulls an object is for, so that searches can skip the ones they don't need.
	template <class Items, class Mask>
	void Build(const Items& Objects, int First, const Mask& GetMask)
	{
		for (int Id = First; Id < int(Objects.size()); Id++)
		{
			Order.push_back(Id);
		}

		if (!Order.empty())
		{
			BuildNode(0, int(Order.size()), Objects, GetMask);
		}
	}

	// Calls VisitItem for every object in the tree whose surrounding box passes the Match test.
	// If VisitItem returns true then the search stops there, and this also returns true.
	// RightFirst decides which half to look in first, so that a search for the nearest object can find it sooner.
	template <class Test, class Visitor, class Nearer>
	bool Visit(const Test& Match, const Visitor& VisitItem, const Nearer& RightFirst, int Id = 0) const
	{
		if (Nodes.empty()) { return false; }

		const auto& Node = Nodes[Id];

		// If this box doesn't match then nothing inside it will either, so skip everything below here
		if (!Match(Node.Bounds, Node.Hulls)) { return false; }

		// We've reached the bottom of the tree, so check each object in this box
		if (Node.Children[0] < 0)
		{
			for (int Index = Node.First; Index < Node.Last; Index++)
			{
				if (VisitItem(Order[Index])) { return true; }
			}

			return false;
		}

		// Otherwise look in both halves. The bools are used as indices here: false is the left half (0), and true is the right (1).
		const bool bRightFirst = RightFirst(Nodes[Node.Children[0]].Bounds, Nodes[Node.Children[1]].Bounds);
		return Visit(Match, VisitItem, RightFirst, Node.Children[bRightFirst])
			|| Visit(Match, VisitItem, RightFirst, Node.Children[!bRightFirst]);
	}

	// Calls VisitItem for every object which might be touching the given box. These are only the likely candidates,
	// as it doesn't check the bounds of each object, so VisitItem should do that itself if it needs to be exact.
	template <class Visitor>
	void VisitOverlaps(const FlightBounds& Bounds, unsigned int Hulls, const Visitor& VisitItem) const
	{
		Visit([&](const FlightBounds& NodeBounds, unsigned int Mask)
		{
			return (Mask & Hulls) && NodeBounds.Overlaps(Bounds);
		}, VisitItem, [](const FlightBounds&, const FlightBounds&)
		{
			return false;
		});
	}

private:
	// A box containing a group of objects, which is split into two smaller boxes unless there are only a few objects in it
	struct Node
	{
		FlightBounds Bounds;

		// All of the hulls used by the objects inside
		unsigned int Hulls;

		// The range of objects in the Order list which are inside. Last is one past the end.
		int First;
		int Last;

		// The two smaller boxes, or -1 if this one isn't split any further
		std::array<int, 2> Children;
	};

	std::vector<Node> Nodes;

	// The index of every object, arranged so that each box's objects are next to each other
	std::vector<int> Order;

	// Creates a box for a range of objects, and then does the same for each half of them. Returns the index of the new box.
	template <class Items, class Mask>
	int BuildNode(int First, int Last, const Items& Objects, const Mask& GetMask)
	{
		// Grow the box until it contains all of the objects
		Node Entry{Objects[Order[First]].Bounds, 0, First, Last, {-1, -1}};
		for (int Index = First; Index < Last; Index++)
		{
			const auto& Object = Objects[Order[Index]];
			Entry.Bounds.Include(Object.Bounds);
			Entry.Hulls |= GetMask(Object);
		}

		const int Id = int(Nodes.size());
		Nodes.push_back(Entry);

		// With this few objects, it's quicker to check them all than to keep splitting
		if (Last - First <= 8) { return Id; }

		// Split across the longest side of the box, with half of the objects going to each side
		const auto Extent = AIFLIGHT_AddScaled(Entry.Bounds.Maxs, Entry.Bounds.Mins, -1);
		const int Axis = int(std::max_element(Extent.begin(), Extent.end()) - Extent.begin());
		const int Middle = First + (Last - First) / 2;

		// Comparing Mins + Maxs is the same as comparing the middle of each object
		std::nth_element(Order.begin() + First, Order.begin() + Middle, Order.begin() + Last, [&](int Left, int Right)
		{
			const auto& LeftBounds = Objects[Left].Bounds;
			const auto& RightBounds = Objects[Right].Bounds;
			return LeftBounds.Mins[Axis] + LeftBounds.Maxs[Axis] < RightBounds.Mins[Axis] + RightBounds.Maxs[Axis];
		});

		// Creating the smaller boxes can move the list in memory, so look this one up again instead of keeping a reference to it
		const int Left = BuildNode(First, Middle, Objects, GetMask);
		const int Right = BuildNode(Middle, Last, Objects, GetMask);
		Nodes[Id].Children = {Left, Right};
		return Id;
	}
};

// Returns the smallest box which a shape will fit in.
FlightBounds AIFLIGHT_GetVolumeBounds(const ConvexVolume& Volume)
{
	FlightBounds Bounds{Volume.front().front(), Volume.front().front()};
	for (const auto& Face : Volume)
	{
		for (const auto& Point : Face)
		{
			for (int i = 0; i < 3; i++)
			{
				Bounds.Mins[i] = std::min(Bounds.Mins[i], Point[i]);
				Bounds.Maxs[i] = std::max(Bounds.Maxs[i], Point[i]);
			}
		}
	}

	return Bounds;
}

// A convex area of open space which can be crossed in a straight line without hitting anything.
struct FlightCell
{
	FlightBounds Bounds;

	// The average of all the corners. As the cell is convex, this is always inside it
	FlightPoint Interior{};
	ConvexVolume Faces;

	// One for each face, all pointing inwards. A point is inside the cell if it's in front of every one
	std::vector<FlightPlane> Planes;

	// The portals leading out of this cell. Each portal has two entries, one for each direction:
	// (portal * 2) goes from the portal's first cell to its second, and (portal * 2) + 1 goes back the other way.
	// To turn an exit back into a portal, use (exit / 2), and Cells[1 - exit % 2] to get the cell on the other side.
	std::vector<int> Exits;
	int Hull;
	bool bWater;

	// True if there are any links which start in this cell, so the search knows to look for them
	bool bHasLinks = false;

	FlightCell(const ConvexVolume& Volume, int HullIndex, bool bWater)
		: Bounds(AIFLIGHT_GetVolumeBounds(Volume))
		, Hull(HullIndex)
		, bWater(bWater)
	{
		// Find the middle of the cell
		size_t NumPoints = 0;

		for (const auto& Face : Volume)
		{
			for (const auto& Point : Face)
			{
				Interior = AIFLIGHT_AddScaled(Interior, Point);
				NumPoints++;
			}
		}

		Interior = AIFLIGHT_AddScaled({}, Interior, 1.0 / NumPoints);

		// Work out the plane for each face
		for (const auto& Face : Volume)
		{
			auto Normal = AIFLIGHT_GetPolygonAreaNormal(Face);
			const auto Length = std::sqrt(AIFLIGHT_DotProduct(Normal, Normal));

			// Skip any slivers which are left over from cutting, as they have no real direction
			if (Length <= kGeometryEpsilon) { continue; }

			Normal = AIFLIGHT_AddScaled({}, Normal, 1 / Length);
			FlightPlane Plane{Normal, AIFLIGHT_DotProduct(Normal, Face.front())};

			// Flip the plane if it's facing outwards, so that the middle of the cell is always in front
			Planes.push_back(Plane.Distance(Interior) >= 0 ? Plane : Plane.Reversed());
			Faces.push_back(Face);
		}
	}

	// Returns true if the point is inside the cell, or on its edge.
	bool Contains(FlightPoint Point) const
	{
		return std::all_of(Planes.begin(), Planes.end(), [&](const FlightPlane& Plane)
		{
			return Plane.Distance(Point) >= -kGeometryEpsilon;
		});
	}

	// Finds which part of a straight line is inside the cell. OutEnter and OutExit are how far along the line it goes in and out,
	// where 0 is Start and 1 is End. Returns false if the line misses the cell completely.
	bool ClipSegment(const FlightPoint& Start, const FlightPoint& End, double& OutEnter, double& OutExit) const
	{
		// Start with the whole line, and trim it down using each plane
		OutEnter = 0;
		OutExit = 1;

		const double* StartData = Start.data();
		const double* EndData = End.data();
		const FlightPlane* PlaneData = Planes.data();
		const int NumPlanes = int(Planes.size());

		for (int i = 0; i < NumPlanes; i++)
		{
			const double* Normal = PlaneData[i].Normal.data();
			const double Offset = kGeometryEpsilon - PlaneData[i].DistanceFromOrigin;
			const double From = Normal[0] * StartData[0] + Normal[1] * StartData[1] + Normal[2] * StartData[2] + Offset;
			const double To = Normal[0] * EndData[0] + Normal[1] * EndData[1] + Normal[2] * EndData[2] + Offset;

			// Both ends are outside of this face, so none of the line can be inside the cell
			if (From < 0 && To < 0) { return false; }

			// Only one end is outside, so trim that end back to where the line crosses the plane
			if (From < 0)
			{
				OutEnter = std::max(OutEnter, From / (From - To));
			}
			else if (To < 0)
			{
				OutExit = std::min(OutExit, From / (From - To));
			}

			// Nothing left
			if (OutEnter > OutExit) { return false; }
		}

		return true;
	}

	// Returns the nearest point to this one which is inside the cell.
	FlightPoint GetClosestPoint(FlightPoint Point) const
	{
		if (Contains(Point)) { return Point; }

		FlightPoint NearestPoint = Faces.front().front();
		auto BestDistance = AIFLIGHT_DistanceSquared(Point, NearestPoint);

		// Remembers the candidate if it's nearer than the best one so far
		const auto ConsiderPoint = [&](FlightPoint Candidate)
		{
			const auto Distance = AIFLIGHT_DistanceSquared(Point, Candidate);
			if (Distance < BestDistance)
			{
				BestDistance = Distance;
				NearestPoint = Candidate;
			}
		};

		// The nearest point must be somewhere on the surface, so check each face
		for (size_t i = 0; i < Faces.size(); i++)
		{
			const auto& Plane = Planes[i];

			// Move the point straight onto the face. If that lands inside the cell, it's the nearest point on this face.
			const auto Projection = AIFLIGHT_AddScaled(Point, Plane.Normal, -Plane.Distance(Point));
			if (Contains(Projection))
			{
				ConsiderPoint(Projection);
				continue;
			}

			// Otherwise the nearest point on this face is somewhere along its edge, so check each side
			const auto& Face = Faces[i];
			auto PreviousVertex = Face.back();

			for (const auto& Vertex : Face)
			{
				const auto Edge = AIFLIGHT_AddScaled(Vertex, PreviousVertex, -1);
				const auto Length = AIFLIGHT_DotProduct(Edge, Edge);

				// Find how far along this side is nearest to the point, without going past either end
				if (Length > kGeometryEpsilon * kGeometryEpsilon)
				{
					ConsiderPoint(AIFLIGHT_AddScaled(PreviousVertex, Edge, AIFLIGHT_Clamp(AIFLIGHT_DotProduct(AIFLIGHT_AddScaled(Point, PreviousVertex, -1), Edge) / Length, 0., 1.)));
				}

				PreviousVertex = Vertex;
			}
		}

		return NearestPoint;
	}

	// Same as GetClosestPoint, but makes sure the result is still inside the cell after being converted to a Vector.
	bool GetClosestOutput(FlightPoint Point, FlightPoint& OutPoint) const
	{
		const auto PointOnHull = GetClosestPoint(Point);
		const auto InwardDirection = AIFLIGHT_AddScaled(Interior, PointOnHull, -1);

		// Float rounding can put a point on an oblique boundary back inside solid space.
		// If rounding is a problem then nudge the point towards the middle, starting with a tiny amount and doubling it each time.
		for (double Fraction = 0; Fraction <= 1; Fraction = Fraction == 0 ? (1.0 / 1073741824) : 2 * Fraction)
		{
			const auto Candidate = AIFLIGHT_ToVector(AIFLIGHT_AddScaled(PointOnHull, InwardDirection, Fraction));
			const auto Rounded = AIFLIGHT_ToFlightPoint(Candidate);
			if (Contains(Rounded))
			{
				OutPoint = Rounded;
				return true;
			}
		}

		return false;
	}
};

// A connection between two cells. The opening is empty if it links two different hulls, in which case the centre is the transition point.
struct FlightPortal
{
	// Middle of the opening
	FlightPoint Center;

	// The cells on either side. For openings, the first is the one in front of the normal
	std::array<int, 2> Cells;

	// The shape of the hole between the two cells
	FlightPolygon Opening;

	// Which way the opening is facing
	FlightPoint Normal;
	FlightBounds Bounds;

	// How a bot has to move to use this portal, i.e. NAV_FLAG_FLY or NAV_FLAG_SWIM. Never changes
	unsigned int MovementFlag = 0;

	// Combined flags of everything currently blocking this portal (e.g. NAV_FLAG_WELD), or zero if nothing is. There is one for each direction:
	// the first is for leaving Cells[0] and the second is for leaving Cells[1]
	std::array<unsigned int, 2> ObstacleFlags{};

	// Where paths will go through the opening. This is the middle, or higher up if that's too close to the floor
	FlightPoint PathPoint{};

	// How far PathPoint is above the floor, up to a maximum of kFloorClearance. Always zero in water, where it doesn't matter
	double FloorClearance = 0;

	// How much closer PathPoint is to the floor than we'd like, from 0 (high enough) to 1 (touching the floor)
	double FloorPenalty = 0;

	// Returns true if a straight line goes through the opening. Doesn't count if it only touches the edge.
	bool CrossesInterior(FlightPoint From, FlightPoint To) const
	{
		const auto Direction = AIFLIGHT_AddScaled(To, From, -1);
		const auto Denominator = AIFLIGHT_DotProduct(Direction, Normal);

		// The line runs alongside the opening, so will never go through it
		if (std::abs(Denominator) <= kGeometryEpsilon) { return false; }

		// Find how far along the line it reaches the opening, and give up if that's beyond either end
		const auto CrossingFraction = AIFLIGHT_DotProduct(AIFLIGHT_AddScaled(Center, From, -1), Normal) / Denominator;
		if (CrossingFraction < -kGeometryEpsilon || CrossingFraction > 1 + kGeometryEpsilon) { return false; }

		// Now check if that point is within the opening
		const auto Crossing = AIFLIGHT_AddScaled(From, Direction, AIFLIGHT_Clamp(CrossingFraction, 0., 1.));
		auto PreviousPoint = Opening.back();

		for (const auto& Point : Opening)
		{
			const auto Edge = AIFLIGHT_AddScaled(Point, PreviousPoint, -1);
			const auto Length = std::sqrt(AIFLIGHT_DotProduct(Edge, Edge));

			if (Length > kGeometryEpsilon)
			{
				// Points across the opening, at right angles to this side. The crossing point has to be on the same side as the middle.
				const auto EdgeNormal = AIFLIGHT_CrossProduct(Normal, Edge);
				const auto Distance = AIFLIGHT_DotProduct(EdgeNormal, AIFLIGHT_AddScaled(Crossing, PreviousPoint, -1));
				const auto InsideDistance = AIFLIGHT_DotProduct(EdgeNormal, AIFLIGHT_AddScaled(Center, PreviousPoint, -1));
				if ((InsideDistance < 0 ? -Distance : Distance) <= kGeometryEpsilon * Length) { return false; }
			}

			PreviousPoint = Point;
		}

		return true;
	}
};

// A way of getting from one place to another without flying between them, such as a teleporter. These only go in one direction, and only work for
// one hull, so adding a two-way link creates several of these with the same ID.
struct FlightLink
{
	// Which call to AIFLIGHT_AddDynamicLink this came from
	uint32_t LinkId = 0;

	// What a bot needs to be able to do to use it, e.g. NAV_FLAG_TELEPORT
	unsigned int Flags = 0;
	int Hull = 0;

	// The cells at either end, and where the bot will be when it goes in and comes out
	int FromCell = -1;
	int ToCell = -1;
	FlightPoint FromPoint{};
	FlightPoint ToPoint{};

	// The exact locations which were asked for. These can be somewhere that the bot doesn't quite fit, such as right on the floor
	Vector FromLocation = Vector(0.0f, 0.0f, 0.0f);
	Vector ToLocation = Vector(0.0f, 0.0f, 0.0f);
};

// Determines which portals and links can be used, based on the movement flags of the agent.
struct FlightPortalFilter
{
	// The portal can only have flags which are in this list
	unsigned int IncludeFlags = 0;

	// The portal can't have any flags which are in this list
	unsigned int ExcludeFlags = 0;

	// Returns true if an agent with these flags can use the portal right now. Nobody can use a disabled portal.
	// Side is which of the portal's cells they would be leaving, either 0 or 1.
	bool Allows(const FlightPortal& Portal, int Side) const
	{
		return AllowsFlags(Portal.MovementFlag | Portal.ObstacleFlags.data()[Side]);
	}

	// Returns true if an agent with these flags can use the link.
	bool Allows(const FlightLink& Link) const
	{
		return AllowsFlags(Link.Flags);
	}

	// Returns true if the agent is able to do everything in this list of flags.
	bool AllowsFlags(unsigned int RequiredFlags) const
	{
		return (RequiredFlags & IncludeFlags) == RequiredFlags
			&& (RequiredFlags & ExcludeFlags) == 0
			&& (RequiredFlags & static_cast<unsigned int>(EAINavMovementFlag::NAV_FLAG_DISABLED)) == 0;
	}

	// Returns true if the agent can go through the portal in either direction.
	bool AllowsBothWays(const FlightPortal& Portal) const
	{
		return Allows(Portal, 0) && Allows(Portal, 1);
	}
};

// A point along the path, and the cell it belongs to.
struct FlightWaypoint
{
	FlightPoint Position;
	int Cell;

	// How far this is above the floor, up to a maximum of kFloorClearance
	double FloorClearance = 0;

	// A point just above the floor directly below this one, and the cell it's in. Used to check that a shortcut doesn't pass too
	// close to the floor. The cell is -1 if there isn't one.
	FlightPoint LowPosition{};
	int LowCell = -1;
};

// The path search's record of a cell: the best way found of getting there, and what it cost.
struct FlightSearchNode
{
	// Which search this was last used by. Anything left over from an earlier search is reset the first time it's needed, which saves
	// having to clear thousands of these before each search
	uint32_t SearchId = 0;

	// Cost of getting here. Paths are compared by how far they travel using the fallback hull (i.e. crouched) first, and the total
	// distance is only used if those are equal. This means we'll always prefer to crouch as little as possible, even if that makes
	// the path longer
	double FallbackCost = 0;
	double TotalCost = 0;

	// TotalCost plus the least that the rest of the path could cost from here. See FlightGraph::GetRemainingCost
	double EstimatedCost = 0;

	// Where we entered the cell
	double Position[3] = {0, 0, 0};

	// The portal or link we came in through, and the cell on the other side of it. All of these are -1 if this is where the path starts
	int EntryPortal = -1;
	int EntryLink = -1;
	int PreviousCell = -1;

	// Where this is in the queue, or -1 if it isn't in there
	int QueueIndex = -1;

	// Index into the list of goals, or -1 if this isn't one
	int GoalIndex = -1;
};

// Keeps track of the cells which the path search still has to look at, and always gives us the most promising one next.
//
// This is a binary heap, the same as std::priority_queue. The differences are that a cell can be moved forward if we find a better way
// of getting to it, instead of being added again, and that it isn't slowed down by the checks which std containers have in debug builds.
struct FlightSearchQueue
{
	std::vector<FlightSearchNode> Nodes; // One for each cell. These are kept between searches, to avoid allocating memory each time
	std::vector<int> Queue; // Cells waiting to be looked at. Each entry is better than the ones at (index * 2) + 1 and (index * 2) + 2
	int NumQueued = 0; // How many entries of Queue are in use
	uint32_t SearchId = 0; // Changes with every search

	// Gets ready for a new search.
	void Reset(size_t NumCells)
	{
		if (Nodes.size() != NumCells)
		{
			Nodes.assign(NumCells, FlightSearchNode());
			Queue.assign(NumCells, 0);
			SearchId = 0;
		}

		SearchId++;
		NumQueued = 0;
	}

	// Returns the record for a cell, resetting it first if this is the first time it's been used in this search.
	FlightSearchNode& GetNode(int Cell)
	{
		FlightSearchNode& Node = Nodes.data()[Cell];

		if (Node.SearchId != SearchId)
		{
			Node = FlightSearchNode();
			Node.SearchId = SearchId;
			Node.FallbackCost = std::numeric_limits<double>::infinity();
			Node.TotalCost = std::numeric_limits<double>::infinity();
		}

		return Node;
	}

	// Adds a cell to the queue. If it's already there, moves it forward to match its new cost.
	void AddOrUpdate(int Cell)
	{
		FlightSearchNode* NodeData = Nodes.data();
		int* QueueData = Queue.data();

		int Index = NodeData[Cell].QueueIndex;

		if (Index < 0)
		{
			Index = NumQueued;
			NumQueued++;
		}

		// Swap places with the entry above until we reach one which is better than us
		while (Index > 0)
		{
			const int ParentIndex = (Index - 1) / 2;
			const int ParentCell = QueueData[ParentIndex];

			if (!IsBetter(NodeData[Cell], NodeData[ParentCell])) { break; }

			QueueData[Index] = ParentCell;
			NodeData[ParentCell].QueueIndex = Index;
			Index = ParentIndex;
		}

		QueueData[Index] = Cell;
		NodeData[Cell].QueueIndex = Index;
	}

	// Takes the best cell out of the queue and returns it. Don't call this if the queue is empty.
	int RemoveBest()
	{
		FlightSearchNode* NodeData = Nodes.data();
		int* QueueData = Queue.data();

		const int BestCell = QueueData[0];
		NodeData[BestCell].QueueIndex = -1;
		NumQueued--;

		if (NumQueued == 0) { return BestCell; }

		// Fill the gap with the last entry, then swap it with the better of the two below it until it's back in the right place
		const int MovedCell = QueueData[NumQueued];
		int Index = 0;

		for (;;)
		{
			int ChildIndex = (Index * 2) + 1;

			if (ChildIndex >= NumQueued) { break; }

			if (ChildIndex + 1 < NumQueued && IsBetter(NodeData[QueueData[ChildIndex + 1]], NodeData[QueueData[ChildIndex]]))
			{
				ChildIndex++;
			}

			const int ChildCell = QueueData[ChildIndex];

			if (!IsBetter(NodeData[ChildCell], NodeData[MovedCell])) { break; }

			QueueData[Index] = ChildCell;
			NodeData[ChildCell].QueueIndex = Index;
			Index = ChildIndex;
		}

		QueueData[Index] = MovedCell;
		NodeData[MovedCell].QueueIndex = Index;

		return BestCell;
	}

	// Returns true if A should be looked at before B.
	static bool IsBetter(const FlightSearchNode& NodeA, const FlightSearchNode& NodeB)
	{
		if (NodeA.FallbackCost != NodeB.FallbackCost) { return NodeA.FallbackCost < NodeB.FallbackCost; }

		return NodeA.EstimatedCost < NodeB.EstimatedCost;
	}
};

// Converts a hull index to a bit, so several hulls can be combined in one value.
constexpr unsigned int AIFLIGHT_GetHullMask(int Hull)
{
	return 1U << Hull;
}

// A brush model placed in the world, for a specific hull.
struct FlightModel
{
	// The first clipnode to check, or the contents if the whole model is the same
	int Root;

	// How far the model has been moved from where it is in the BSP
	FlightPoint Origin;
	FlightBounds Bounds;

	// Which way the model's own X, Y and Z axes point in the world
	std::array<FlightPoint, 3> Axes;

	// False if the axes can be ignored, which is quicker
	bool bRotated = false;
	bool bSealing = false; // Splits the graph, but is only solid while it has been registered as a blocker

	// Converts one of the model's planes to where it is in the world, allowing for the model being moved or rotated.
	FlightPlane ToWorld(FlightPlane Plane) const
	{
		if (!bRotated)
		{
			Plane.DistanceFromOrigin += AIFLIGHT_DotProduct(Plane.Normal, Origin);
			return Plane;
		}

		FlightPoint Normal{};
		for (int Axis = 0; Axis < 3; Axis++)
		{
			Normal = AIFLIGHT_AddScaled(Normal, Axes[Axis], Plane.Normal[Axis]);
		}

		return {Normal, Plane.DistanceFromOrigin + AIFLIGHT_DotProduct(Normal, Origin)};
	}
};

// The axes of a model which hasn't been rotated.
const std::array<FlightPoint, 3> kIdentityAxes{{{1, 0, 0}, {0, 1, 0}, {0, 0, 1}}};

// Places a brush model in the world, ready to be used for one hull.
FlightModel AIFLIGHT_MakeFlightModel(const dmodel_t& Model, const Vector& Origin, int Hull, const std::array<FlightPoint, 3>& Axes = kIdentityAxes)
{
	FlightModel Result{Model.headnode[Hull], AIFLIGHT_ToFlightPoint(Origin), {}, Axes, Axes != kIdentityAxes};
	const auto& Mins = Model.mins;
	const auto& Maxs = Model.maxs;

	// Allow for the expanded hull and the padding around BSP model bounds.
	for (int i = 0; i < 3; i++)
	{
		// Work out the box which the model fits in once it has been rotated. Each of the model's own axes can add to its size in any direction.
		Result.Bounds.Mins[i] = Result.Bounds.Maxs[i] = Result.Origin[i];
		for (int Axis = 0; Axis < 3; Axis++)
		{
			const double Lower = (Mins[Axis] - 64.0) * Axes[Axis][i];
			const double Upper = (Maxs[Axis] + 64.0) * Axes[Axis][i];
			Result.Bounds.Mins[i] += std::min(Lower, Upper);
			Result.Bounds.Maxs[i] += std::max(Lower, Upper);
		}
	}

	return Result;
}

// Everything permanently solid for one hull. Used to find out how far things are from the floor and ceiling.
// Doors and other sealing brushes aren't included, as they could be somewhere else by the time a bot gets there.
struct FlightSolids
{
	std::vector<FlightModel> Models; // The world is always first, followed by the brushes
	FlightBoundsIndex BrushIndex; // For finding brushes by location. Doesn't include the world

	// Returns how far we can go straight up or down from a point before hitting something solid, up to MaxDistance.
	double GetOpenDistance(const FlightClipTree& Tree, const FlightPoint& Point, double MaxDistance, bool bUpwards) const
	{
		return GetOpenDistance(Tree, Point, {0, 0, bUpwards ? 1.0 : -1.0}, MaxDistance);
	}

	// Returns how far we can go in any direction from a point before hitting something solid, up to MaxDistance. Direction must be normalized.
	double GetOpenDistance(const FlightClipTree& Tree, const FlightPoint& Point, const FlightPoint& Direction, double MaxDistance) const
	{
		return MaxDistance * GetOpenFraction(Tree, Point, AIFLIGHT_AddScaled(Point, Direction, MaxDistance));
	}

	// Returns how far along a line we can go before hitting something solid, where 0 is the start and 1 means we made it to the end.
	double GetOpenFraction(const FlightClipTree& Tree, const FlightPoint& From, const FlightPoint& To) const
	{
		const FlightPoint Movement = AIFLIGHT_AddScaled(To, From, -1);
		double OpenFraction = 1;

		// The end is brought closer each time we hit something, so we always finish with the nearest
		FindSolid(Tree, Models.front().Root, true, From.data(), Movement.data(), 0, OpenFraction, OpenFraction);

		FlightBounds LineBounds{From, From};
		LineBounds.Include({To, To});

		BrushIndex.VisitOverlaps(LineBounds, 1U, [&](int Id)
		{
			const FlightModel& Brush = Models[Id];

			if (!Brush.Bounds.Overlaps(LineBounds)) { return false; }

			// It's quicker to move the line to where the brush is in the BSP than to move all of the brush's planes to the line
			const FlightPoint LocalFrom = AIFLIGHT_AddScaled(From, Brush.Origin, -1);
			FindSolid(Tree, Brush.Root, false, LocalFrom.data(), Movement.data(), 0, OpenFraction, OpenFraction);
			return false;
		});

		return OpenFraction;
	}

private:
	// Follows part of a line through a model's clipnodes. Returns true if it hits something solid, and sets OutFraction to how far along that is.
	// The line starts at From and covers Movement in total, and we only look at the part between StartFraction and EndFraction.
	static bool FindSolid(const FlightClipTree& Tree, int NodeIndex, bool bIsWorld, const double* From, const double* Movement, double StartFraction, double EndFraction, double& OutFraction)
	{
		const dclipnode_t* NodeData = Tree.Nodes.data();
		const FlightPlane* PlaneData = Tree.Planes.data();

		while (NodeIndex >= 0)
		{
			const dclipnode_t& Node = NodeData[NodeIndex];
			const FlightPlane& Plane = PlaneData[Node.planenum];
			const double* Normal = Plane.Normal.data();

			// Work out which side of the plane each end of the line is on
			const double FromDistance = Normal[0] * From[0] + Normal[1] * From[1] + Normal[2] * From[2] - Plane.DistanceFromOrigin;
			const double MovementDistance = Normal[0] * Movement[0] + Normal[1] * Movement[1] + Normal[2] * Movement[2];
			const double StartDistance = FromDistance + MovementDistance * StartFraction;
			const double EndDistance = FromDistance + MovementDistance * EndFraction;
			const int StartSide = (StartDistance < 0) ? 1 : 0;
			const int EndSide = (EndDistance < 0) ? 1 : 0;

			// If they are on different sides, check the part of the line up to the plane first, and then carry on with the rest of it
			if (StartSide != EndSide)
			{
				// The engine stops slightly before each plane rather than exactly on it. When flying almost parallel to a wall that can be several
				// units early, which is enough to hit a corner that the line itself just misses. Do the same, so that we get the same answer.
				const double DistanceToPlane = std::max(std::abs(StartDistance) - kEngineTraceEpsilon, 0.0);
				const double CrossingFraction = StartFraction + (EndFraction - StartFraction) * (DistanceToPlane / std::abs(StartDistance - EndDistance));

				if (FindSolid(Tree, AIFLIGHT_GetClipnodeChild(Node, StartSide), bIsWorld, From, Movement, StartFraction, CrossingFraction, OutFraction)) { return true; }

				StartFraction = CrossingFraction;
			}

			NodeIndex = AIFLIGHT_GetClipnodeChild(Node, EndSide);
		}

		// We've reached the bottom of the tree, so this whole piece of the line has the same contents
		const bool bIsSolid = (bIsWorld)
			? !AIFLIGHT_IsTraversableContents(NodeIndex)
			: NodeIndex == CONTENTS_SOLID;

		if (!bIsSolid) { return false; }

		OutFraction = StartFraction;
		return true;
	}
};

// All cells and portals for the map, and the path finding which uses them.
struct FlightGraph
{
	std::vector<FlightCell> Cells;
	std::vector<FlightPortal> Portals;

	// For finding cells by location
	FlightBoundsIndex CellIndex;

	// For finding portals by location
	FlightBoundsIndex PortalIndex;

	// The clipnodes, and everything solid in the map for each hull. Used for checking how far things are from the floor
	const FlightClipTree* ClipTree = nullptr;
	std::array<FlightSolids, MAX_MAP_HULLS> Solids;

	// Goes up whenever a portal is blocked or unblocked, so that bots know to check their path again
	uint32_t ObstacleRevision = 0;

	// Portals which currently have different flags for each direction. There are only ever a few of these, on doors that need something
	// different from each side
	std::vector<int> OneWayPortals;

	// Teleporters, phase gates etc. There are only ever a few of these
	std::vector<FlightLink> Links;

	// Adds a link for every hull which fits at both ends. Returns false if there aren't any. See AIFLIGHT_AddDynamicLink.
	bool AddLink(uint32_t LinkId, const Vector& StartLocation, const Vector& EndLocation, unsigned int Flags, bool bBiDirectional);

	// Removes everything which was added with this ID. Returns false if there wasn't anything.
	bool RemoveLink(uint32_t LinkId);

	// Adds a portal to the graph, and to the list of exits for the cells on both sides of it.
	void AddPortal(FlightPortal Portal)
	{
		const int CellA = Portal.Cells[0];
		const int CellB = Portal.Cells[1];

		// A crossing at the water surface also requires swimming.
		const bool bWater = Cells[CellA].bWater || Cells[CellB].bWater
			|| (g_engfuncs.pfnPointContents && UTIL_IsPointInSwimArea(AIFLIGHT_ToVector(Portal.Center)));
		Portal.MovementFlag = static_cast<unsigned int>(bWater ? EAINavMovementFlag::NAV_FLAG_SWIM : EAINavMovementFlag::NAV_FLAG_FLY);

		const int Id = int(Portals.size());
		Portals.push_back(std::move(Portal));
		Cells[CellA].Exits.push_back(2 * Id);
		Cells[CellB].Exits.push_back(2 * Id + 1);
	}

	// Blocks or unblocks a portal. There is one set of flags for each direction (see FlightPortal::ObstacleFlags), and zero unblocks it.
	void SetObstacleFlags(int PortalId, const std::array<unsigned int, 2>& Flags)
	{
		auto& Portal = Portals[PortalId];

		if (Portal.ObstacleFlags == Flags) { return; }

		const bool bWasAllowed = ComponentFilter.AllowsBothWays(Portal);
		Portal.ObstacleFlags = Flags;
		ObstacleRevision++;

		// Keep the list of one-way portals up to date
		OneWayPortals.erase(std::remove(OneWayPortals.begin(), OneWayPortals.end(), PortalId), OneWayPortals.end());

		if (Flags[0] != Flags[1])
		{
			OneWayPortals.push_back(PortalId);
		}

		// Whether bots can go back and forth between the two sides has changed, so what we know about these areas is out of date
		if (bWasAllowed != ComponentFilter.AllowsBothWays(Portal))
		{
			InvalidateConnection(Portal.Cells[0], Portal.Cells[1]);
		}
	}


	// Connects two cells of the same hull which share part of a face. Opening is the part they share.
	void AddOpeningPortal(int CellA, int CellB, FlightPolygon Opening, FlightPoint Normal)
	{
		if (Opening.size() < 3) { return; }

		// Ignore gaps which are too small to be useful
		const auto Area = AIFLIGHT_GetPolygonAreaNormal(Opening);
		if (AIFLIGHT_DotProduct(Area, Area) <= kPortalAreaEpsilon * kPortalAreaEpsilon) { return; }

		FlightPoint Center{};
		FlightBounds Bounds{Opening.front(), Opening.front()};

		for (const auto& Point : Opening)
		{
			Center = AIFLIGHT_AddScaled(Center, Point, 1.0 / Opening.size());
			Bounds.Include({Point, Point});
		}

		AddPortal({Center, {CellA, CellB}, std::move(Opening), Normal, Bounds});
	}

	// Connects two overlapping cells of different hulls. This is a place where both hulls fit, so the bot can stand up or crouch.
	// Overlap is the space which is inside both cells.
	void AddHullPortal(int CellA, int CellB, const ConvexVolume& Overlap)
	{
		if (AIFLIGHT_MeasureVolume(Overlap) <= kGeometryEpsilon) { return; }

		// Use the middle of the overlap as the place to switch
		FlightPoint Sum{};
		size_t Count = 0;
		FlightBounds Bounds{Overlap.front().front(), Overlap.front().front()};

		for (const auto& Face : Overlap)
		{
			for (const auto& Point : Face)
			{
				Sum = AIFLIGHT_AddScaled(Sum, Point);
				Bounds.Include({Point, Point});
				Count++;
			}
		}

		const auto Center = AIFLIGHT_ToFlightPoint(AIFLIGHT_ToVector(AIFLIGHT_AddScaled({}, Sum, 1.0 / Count)));

		// Make sure that it's still inside both cells after being rounded to a Vector
		if (Cells[CellA].Contains(Center) && Cells[CellB].Contains(Center))
		{
			AddPortal({Center, {CellA, CellB}, {}, {}, Bounds});
		}
	}

	// Decides where paths should go through each portal, so that bots don't skim along the floor. Call once everything has been added.
	void PlacePathPoints();

	// Finds a path between two points. See AIFLIGHT_FindPath.
	// PreferredHull is used wherever possible (usually standing), and FallbackHull only where it's needed (usually crouching).
	bool FindPath(FlightPoint Start, FlightPoint End, int PreferredHull, int FallbackHull, double MaxShortfall, const FlightPortalFilter& Filter, std::vector<FlightPathNode>& OutPoints) const;

	// Checks if there is a path between two points, without the cost of finding it. See AIFLIGHT_IsPointReachable.
	bool IsPointReachable(FlightPoint Start, FlightPoint End, int PreferredHull, int FallbackHull, double MaxShortfall, const FlightPortalFilter& Filter) const;

	// Finds the nearest place to Point where either hull fits, and moves Point there. Returns false if the map has nowhere for them to go.
	bool MoveToNearestOpenPoint(FlightPoint& Point, int PreferredHull, int FallbackHull) const;

private:
	// Marks a group of cells which can all be reached from each other. Every cell in the group shares the same one, so checking
	// if two cells are connected is usually just a case of checking if they have the same Component. Portals which can only be used in
	// one direction don't join groups together, as you can't get back again. CanReachCell looks at those separately, along with any links.
	struct Component
	{
		// Set to false when a portal is blocked or unblocked, so that the group is worked out again when next needed
		bool bValid = true;
	};

	// The movement flags that the groups were worked out for. All of these are mutable as they only cache results
	mutable FlightPortalFilter ComponentFilter;

	// The group each cell belongs to. There is a separate list for each combination of hulls, as that affects where you can go
	mutable std::array<std::vector<std::shared_ptr<Component>>, 1U << MAX_MAP_HULLS> Components;

	// Which of those lists have been used so far, with one bit for each
	mutable unsigned int CachedHullMasks = 0;

	// Remembers where along a line we last entered a cell, so that CanFlyDirect doesn't keep checking the same ones.
	// Query is which line it was for, which saves having to clear the whole list for each new line.
	struct FlightCellVisit
	{
		size_t Query = 0;
		double Enter = 0;
	};

	// The part of a line which is inside a cell, where 0 is the start of the line and 1 is the end
	struct FlightCellSpan
	{
		int Cell;
		double Enter;
		double Exit;
	};

	// The entrance to a link, and the shortest distance that the rest of the path could be after going in
	struct FlightLinkEstimate
	{
		double Entrance[3] = {0, 0, 0};
		double RemainingCost = 0;
	};

	// Working space for finding paths. Only kept here so that we don't have to allocate it each time
	mutable FlightSearchQueue SearchQueue;
	mutable std::vector<FlightCellVisit> CellVisits;
	mutable std::vector<FlightCellSpan> PendingSpans;
	mutable size_t CurrentQuery = 0;
	mutable std::vector<FlightLinkEstimate> LinkEstimates;

	// Finds where a bot will be when it's at one end of a link. Returns false if there's nowhere close enough for this hull.
	bool GetLinkPoint(const Vector& Location, int Hull, FlightPoint& OutPoint, int& OutCell) const;

	// Makes a note of which cells have links, so that we don't have to look for them in the rest.
	void RefreshLinkedCells();

	// Works out how much each link could shorten a path to End. Call this before using GetRemainingCost.
	void EstimateLinkCosts(const FlightPoint& End, const FlightPortalFilter& Filter, unsigned int Hulls) const;

	// Returns the least that it could possibly cost to get to End, which is either a straight line or a straight line to a link.
	double GetRemainingCost(const double* Position, const double* End) const;

	// Clears all groups if they were worked out for different movement flags.
	void SetComponentFilter(const FlightPortalFilter& Filter) const;

	// Marks the groups on both sides of a portal as out of date.
	void InvalidateConnection(int CellA, int CellB);

	// Returns the group that a cell belongs to, working it out if necessary.
	const Component* GetComponent(int Cell, unsigned int Hulls) const;

	// Returns true if it's possible to get from one cell to the other. This might not be true the other way round, due to one-way portals and links.
	bool CanReachCell(int FromCell, int ToCell, unsigned int Hulls) const;


	// Makes sure that a point is somewhere the bot can actually be, moving it if not. SnappedCell is the cell it was moved to,
	// or -1 if it didn't have to move.
	bool ResolveEndpoint(FlightPoint& Point, int PreferredHull, unsigned int Hulls, int& SnappedCell) const;

	// Moves a point to the nearest place inside any cell. Returns the cell, or -1 if none could be found.
	int SnapEndpoint(FlightPoint& Point, int PreferredHull, unsigned int Hulls) const;

	// Returns any cell which contains the point, or -1 if it isn't inside one.
	int FindCell(const FlightPoint& Point, int Hull) const;

	// Creates a waypoint for a position within a cell, including how far it is above the floor.
	FlightWaypoint MakeWaypoint(const FlightPoint& Position, int Cell) const;
	FlightWaypoint MakeWaypoint(const FlightPoint& Position, int Cell, double FloorClearance) const;

	// Finds a point directly above this one which is a comfortable distance from the floor. Returns false if there's no need or no room.
	// Set bDescending if the bot will be coming down from the raised point, rather than going up to it.
	bool GetRaisedWaypoint(const FlightWaypoint& Waypoint, const FlightPortalFilter& Filter, FlightWaypoint& OutRaised, bool bDescending = false) const;

	// Finds a point part of the way from one waypoint to another. Returns false if it can't be reached directly from Origin.
	// Set bDescending if the bot will be going from the new point to Origin, rather than the other way round.
	bool GetRunUpWaypoint(const FlightWaypoint& Origin, const FlightWaypoint& From, const FlightWaypoint& To, const FlightPortalFilter& Filter, FlightWaypoint& OutWaypoint, bool bDescending = false) const;

	// Returns true if there is nothing in the way of a straight line between two points in the same hull. The order of the points matters, as
	// some doors can only be passed in one direction.
	bool CanFlyDirect(const FlightPoint& From, int FromCell, const FlightPoint& To, int ToCell, const FlightPortalFilter& Filter) const;

	// Same as above, but also makes sure that the line doesn't pass closer to the floor than the waypoints themselves.
	bool CanFlyClearOfFloor(const FlightWaypoint& From, const FlightWaypoint& To, const FlightPortalFilter& Filter) const;

	// Adds points between a waypoint and the next to lift the path over any areas where the floor is higher in between.
	void RaiseLowSection(std::vector<FlightWaypoint>& Path, size_t SectionStart, const FlightPortalFilter& Filter, int Depth = 0) const;

	// Moves a point on a path away from any walls and corners which are too close. Returns the same position if it's fine where it is.
	FlightPoint GetWidenedPosition(const FlightPoint& Position, int Hull, const FlightPoint& Direction) const;

	// Finds the first place between two waypoints where something is too close to the path. Returns false if there's plenty of space all the way.
	bool FindTightSpot(const FlightWaypoint& From, const FlightWaypoint& To, FlightPoint& OutPosition) const;

	// Adds points between a waypoint and the next to take the path around any corners which are too close to it.
	void WidenSection(std::vector<FlightWaypoint>& Path, size_t SectionStart, const FlightPortalFilter& Filter, int Depth = 0) const;

	// Moves a path away from walls and corners wherever there's space, so that being slightly off course doesn't make us catch on them.
	void WidenPath(std::vector<FlightWaypoint>& Path, const FlightPortalFilter& Filter) const;

	// Straightens out a path by removing any points which can be skipped, and keeps it off the floor where possible.
	void ShortcutPath(std::vector<FlightWaypoint>& Path, const FlightPortalFilter& Filter) const;

	// Calls Visit for each cell with a bounding box within a certain distance of a point, looking in the nearest areas first. Stops if Visit returns true.
	// Distance limits are squared. A nearest-cell visitor can shrink the limit as it searches.
	template <class Visitor>
	bool VisitNearbyCells(const FlightPoint& Point, unsigned int Hulls, const double& Limit, const Visitor& Visit) const
	{
		return CellIndex.Visit([&](const FlightBounds& Bounds, unsigned int Mask)
		{
			return (Mask & Hulls) && Bounds.GetDistanceSquared(Point) <= Limit;
		}, [&](int Id)
		{
			const auto& Cell = Cells[Id];
			return (AIFLIGHT_GetHullMask(Cell.Hull) & Hulls) && Cell.Bounds.GetDistanceSquared(Point) <= Limit && Visit(Id);
		}, [&](const FlightBounds& Left, const FlightBounds& Right)
		{
			return Right.GetDistanceSquared(Point) < Left.GetDistanceSquared(Point);
		});
	}

	// Calls Visit for each cell which contains the point. There can be several, as the hulls overlap and cells share edges.
	template <class Visitor>
	bool VisitContainingCells(const FlightPoint& Point, unsigned int Hulls, const Visitor& Visit) const
	{
		return VisitNearbyCells(Point, Hulls, kGeometryEpsilon * kGeometryEpsilon, [&](int CellIndex)
		{
			return Cells[CellIndex].Contains(Point) && Visit(CellIndex);
		});
	}

	// Calls Visit for each cell which a path could start from. If the start wasn't in any cell, uses the one it was moved to.
	template <class Visitor>
	bool VisitStartCells(const FlightPoint& Start, unsigned int Hulls, int SnappedCell, const Visitor& Visit) const
	{
		bool bVisited = false;
		const bool bFound = VisitContainingCells(Start, Hulls, [&](int CellIndex)
		{
			bVisited = true;
			return Visit(CellIndex);
		});

		return bVisited ? bFound : SnappedCell >= 0 && Visit(SnappedCell);
	}
};

// Splits the open space of a hull into cells, and adds them to the graph along with the portals which connect them.
struct FlightTree
{
	// A place where space was cut in two, or a cell if there was nothing left to cut. Cells and cuts are kept as a tree, so that
	// afterwards we can quickly find which cells are on either side of a cut.
	struct FlightTreeBranch
	{
		// The cell's index, or -1 if this is a cut
		int Cell;
		FlightPlane Plane;

		// Branches in front of and behind the cut. These are -1 if that side is solid
		std::array<int, 2> Children;

		// The face where the two sides meet. Left empty if there's no need to connect them, because one side is solid
		FlightPolygon Separator;

		FlightTreeBranch()
			: Cell(-1)
			, Plane()
			, Children()
		{
		}

		FlightTreeBranch(FlightPlane Plane, std::array<int, 2> Children, FlightPolygon Separator)
			: Cell(-1)
			, Plane(Plane)
			, Children(Children)
			, Separator(std::move(Separator))
		{
		}
	};

	// The clipnodes to read from
	const FlightClipTree& Tree;

	// Everything solid in the map. The world is always first, followed by the brushes
	const std::vector<FlightModel>& Models;

	// Where to add the cells and portals
	FlightGraph& Graph;
	int Hull;
	std::vector<FlightTreeBranch> Branches;

	// For finding brushes by location
	FlightBoundsIndex BrushIndex;

	// Whether there are enough brushes for BrushIndex to be worth using
	bool bIndexBrushes = false;

	// Counts how much work has been done, so we can give up on broken maps
	size_t NumVisits = 0;

	// Set to false if we had to give up
	bool bValid = true;

	FlightTree(const FlightClipTree& Tree, const std::vector<FlightModel>& Models, FlightGraph& Graph, int Hull)
		: Tree(Tree)
		, Models(Models)
		, Graph(Graph)
		, Hull(Hull)
	{
	}

	// Returns true if these contents mean the bot can't go there.
	bool IsBlocked(size_t ModelIndex, int Contents) const
	{
		if (ModelIndex == 0) { return !AIFLIGHT_IsTraversableContents(Contents); }

		// Only the solid part of a brush matters, as anywhere outside of it was already checked against the world.
		// Sealing brushes are treated as open, because they are blocked with flags during play instead.
		return Contents == CONTENTS_SOLID && !Models[ModelIndex].bSealing;
	}

	// Cuts up a shape using the clipnodes, and creates cells from any parts which aren't solid. Calls itself for each smaller part.
	// Every part is cut by the world first, and then by each brush it touches, one after another.
	//  - ModelIndex: which model is currently being used to cut the shape.
	//  - NodeIndex: the current clipnode in that model, or the contents (negative) if we've reached the bottom.
	//  - Volume: the shape to cut up.
	//  - Eligible: the brushes near this shape, if BrushIndex was used to find them.
	//  - bWater: whether the shape is underwater. Set once we've finished with the world.
	// Returns the index of the new branch, or -1 if there was nothing but solid.
	int Partition(size_t ModelIndex, int NodeIndex, const ConvexVolume& Volume, int Depth, const std::vector<int>* Eligible = nullptr, bool bWater = false)
	{
		if (!bValid || Depth >= kMaxFlightTreeDepth || ++NumVisits > kMaxFlightTreeVisits)
		{
			bValid = false;
			return -1;
		}

		if (Volume.empty()) { return -1; }

		// There are no more cuts to make with this model, so the whole shape has the same contents
		if (NodeIndex < 0)
		{
			if (IsBlocked(ModelIndex, NodeIndex)) { return -1; }

			if (ModelIndex == 0)
			{
				bWater = AIFLIGHT_IsSwimmingContents(NodeIndex);
			}

			// This part is open as far as the current model is concerned. If it touches any more brushes, it has to be cut up by those too.
			// There are three ways of finding the next brush. They all give the same result, but looking up nearby brushes is quicker on complex maps.
			if (bIndexBrushes && ModelIndex == 0)
			{
				const auto Bounds = AIFLIGHT_GetVolumeBounds(Volume);
				std::vector<int> Nearby;
				BrushIndex.VisitOverlaps(Bounds, 1, [&](int Model)
				{
					if (Models[Model].Bounds.Overlaps(Bounds))
					{
						Nearby.push_back(Model);
					}

					return false;
				});

				// Start with the first nearby brush, and pass along the list so that we don't have to look them up again
				if (!Nearby.empty())
				{
					std::sort(Nearby.begin(), Nearby.end());
					const int First = Nearby.front();
					return Partition(First, Models[First].Root, Volume, Depth + 1, &Nearby, bWater);
				}
			}
			else if (Eligible)
			{
				// We already have a list of nearby brushes, so carry on from the one we've just finished with
				const auto Next = std::upper_bound(Eligible->begin(), Eligible->end(), int(ModelIndex));
				if (Next != Eligible->end())
				{
					const auto Bounds = AIFLIGHT_GetVolumeBounds(Volume);
					for (auto It = Next; It != Eligible->end(); ++It)
					{
						if (Bounds.Overlaps(Models[*It].Bounds)) { return Partition(*It, Models[*It].Root, Volume, Depth + 1, Eligible, bWater); }
					}
				}
			}
			else if (ModelIndex + 1 < Models.size())
			{
				// There are only a few brushes, so just try each one
				const auto Bounds = AIFLIGHT_GetVolumeBounds(Volume);
				while (++ModelIndex < Models.size())
				{
					if (Bounds.Overlaps(Models[ModelIndex].Bounds)) { return Partition(ModelIndex, Models[ModelIndex].Root, Volume, Depth + 1, nullptr, bWater); }
				}
			}

			// It's clear of everything, so this is a finished cell
			const auto LeafIndex = int(Branches.size());
			FlightTreeBranch LeafBranch;
			LeafBranch.Cell = int(Graph.Cells.size());
			Branches.push_back(std::move(LeafBranch));
			Graph.Cells.emplace_back(Volume, Hull, bWater);
			return LeafIndex;
		}

		// The BSP is pointing to a clipnode which doesn't exist
		if (size_t(NodeIndex) >= Tree.Nodes.size())
		{
			bValid = false;
			return -1;
		}

		// See which side of the clipnode's plane this shape is on
		const auto& Node = Tree.Nodes[NodeIndex];
		const auto Plane = Models[ModelIndex].ToWorld(Tree.Planes[Node.planenum]);
		const auto Sides = AIFLIGHT_ClassifyVolume(Volume, Plane);
		const bool bFront = Sides[0];
		const bool bBack = Sides[1];

		// It's entirely on one side, so there's no need to cut it. Move on to the next clipnode on that side.
		if (!(bFront && bBack)) { return Partition(ModelIndex, AIFLIGHT_GetClipnodeChild(Node, bBack), Volume, Depth + 1, Eligible, bWater); }

		// The plane goes through the shape, so cut it in two and carry on with each half. Don't bother with a half if we already know it's solid.
		const auto Blocks = [&](int Child)
		{
			return Child < 0 && IsBlocked(ModelIndex, Child);
		};

		const int Front = AIFLIGHT_GetClipnodeChild(Node, 0);
		const int Back = AIFLIGHT_GetClipnodeChild(Node, 1);
		const bool bFrontBlocked = Blocks(Front);
		const bool bBackBlocked = Blocks(Back);

		// Remember the face between the two halves, as that's where they can be connected. Not needed if either half is solid.
		FlightPolygon Separator;
		const int FrontChild = bFrontBlocked
			? -1
			: Partition(ModelIndex, Front, AIFLIGHT_ClipVolume(Volume, Plane, bBackBlocked ? nullptr : &Separator), Depth + 1, Eligible, bWater);
		const int BackChild = bBackBlocked
			? -1
			: Partition(ModelIndex, Back, AIFLIGHT_ClipVolume(Volume, Plane.Reversed()), Depth + 1, Eligible, bWater);

		// Both halves turned out to be solid all the way through
		if (FrontChild < 0 && BackChild < 0) { return -1; }

		const auto BranchIndex = int(Branches.size());
		Branches.emplace_back(Plane, std::array<int, 2>{{FrontChild, BackChild}}, std::move(Separator));
		return BranchIndex;
	}

	// Creates the portals for one cut. The face between the two halves could touch many different cells on each side, so it gets divided
	// up until each piece has just one cell in front and one behind. Sides are the branches in front of and behind the face.
	void ConnectPortals(const FlightPolygon& Opening, std::array<int, 2> Sides, FlightPoint Normal)
	{
		if (Opening.size() < 3 || Sides[0] < 0 || Sides[1] < 0) { return; }

		if (!bValid || ++NumVisits > kMaxFlightTreeVisits)
		{
			bValid = false;
			return;
		}

		// Go through each side in turn, following the branches down to find the cells which touch this face
		for (int Side = 0; Side < 2; Side++)
		{
			const auto& ThisBranch = Branches[Sides[Side]];

			// This side has already reached a cell
			if (ThisBranch.Cell >= 0) { continue; }

			// See where the face is compared to where this side was cut
			bool bFront = false;
			bool bBack = false;

			for (const auto& Point : Opening)
			{
				const auto Distance = ThisBranch.Plane.Distance(Point);
				bFront |= Distance > kGeometryEpsilon;
				bBack |= Distance < -kGeometryEpsilon;
			}

			// The cut goes through the face, so divide the face in two and carry on with each piece
			if (bFront && bBack)
			{
				Sides[Side] = ThisBranch.Children[0];
				if (Sides[Side] >= 0)
				{
					ConnectPortals(AIFLIGHT_ClipPolygon(Opening, ThisBranch.Plane, kGeometryEpsilon), Sides, Normal);
				}

				Sides[Side] = ThisBranch.Children[1];
				if (Sides[Side] >= 0)
				{
					ConnectPortals(AIFLIGHT_ClipPolygon(Opening, ThisBranch.Plane.Reversed(), kGeometryEpsilon), Sides, Normal);
				}
			}
			else
			{
				// The face is flat against the cut, so use its direction to work out which half it's touching
				if (!bFront && !bBack)
				{
					bBack = (AIFLIGHT_DotProduct(ThisBranch.Plane.Normal, Normal) < 0) != (Side == 1);
				}

				Sides[Side] = ThisBranch.Children[bBack];
				ConnectPortals(Opening, Sides, Normal);
			}

			// The rest was handled by the calls above
			return;
		}

		// Both sides have reached a cell, so this is where they connect
		Graph.AddOpeningPortal(Branches[Sides[0]].Cell, Branches[Sides[1]].Cell, Opening, Normal);
	}

	// Connects a cell from another hull to every cell in this hull which overlaps it. Volume is the part of the source cell being checked,
	// which is cut up in the same way as this hull was until each piece is inside a single cell.
	void ConnectHulls(int SourceCell, int BranchIndex, const ConvexVolume& Volume)
	{
		if (BranchIndex < 0 || Volume.empty()) { return; }

		if (!bValid || ++NumVisits > kMaxFlightTreeVisits)
		{
			bValid = false;
			return;
		}

		const auto& ThisBranch = Branches[BranchIndex];

		// We've reached a cell, and Volume is the part which is inside both
		if (ThisBranch.Cell >= 0)
		{
			Graph.AddHullPortal(SourceCell, ThisBranch.Cell, Volume);
			return;
		}

		// Otherwise carry on with whichever sides of the cut the shape is on
		const auto Sides = AIFLIGHT_ClassifyVolume(Volume, ThisBranch.Plane);
		const bool bFront = Sides[0];
		const bool bBack = Sides[1];
		if (bFront && bBack)
		{
			if (ThisBranch.Children[0] >= 0)
			{
				ConnectHulls(SourceCell, ThisBranch.Children[0], AIFLIGHT_ClipVolume(Volume, ThisBranch.Plane));
			}

			if (ThisBranch.Children[1] >= 0)
			{
				ConnectHulls(SourceCell, ThisBranch.Children[1], AIFLIGHT_ClipVolume(Volume, ThisBranch.Plane.Reversed()));
			}
		}
		else if (bFront || bBack)
		{
			ConnectHulls(SourceCell, ThisBranch.Children[bBack], Volume);
		}
	}

	// Creates all cells and portals for this hull. Returns false if the BSP is invalid or too complex.
	bool Build()
	{
		bIndexBrushes = Models.size() > 8;
		if (bIndexBrushes)
		{
			BrushIndex.Build(Models, 1, [](const FlightModel&)
			{
				return 1U;
			});
		}

		// Any cells already in the graph belong to the hulls we did before this one
		const int NumPreviousCells = int(Graph.Cells.size());
		const auto& WorldModel = Models.front();

		// Start with a box around the whole map, and cut it up into cells
		const int Root = Partition(0, WorldModel.Root, AIFLIGHT_MakeBoxVolume(WorldModel.Bounds.Mins, WorldModel.Bounds.Maxs), 0);
		if (!bValid) { return false; }

		// Connect the new cells to each other, then to the cells of the other hulls
		ConnectInternalPortals();
		for (int Cell = 0; Cell < NumPreviousCells; Cell++)
		{
			ConnectHulls(Cell, Root, Graph.Cells[Cell].Faces);
		}

		return bValid;
	}

	// Creates portals everywhere that a cut left open space on both sides.
	void ConnectInternalPortals()
	{
		for (const auto& ThisBranch : Branches)
		{
			if (ThisBranch.Cell < 0)
			{
				ConnectPortals(ThisBranch.Separator, ThisBranch.Children, ThisBranch.Plane.Normal);
			}
		}
	}
};

// Moves the point where paths go through each portal further up the opening, if the middle is too close to the floor.
void FlightGraph::PlacePathPoints()
{
	for (auto& Portal : Portals)
	{
		Portal.PathPoint = Portal.Center;
		Portal.FloorClearance = 0;
		Portal.FloorPenalty = 0;

		// Swimmers can go along the bottom if they like
		if (Portal.MovementFlag == static_cast<unsigned int>(EAINavMovementFlag::NAV_FLAG_SWIM)) { continue; }

		const FlightSolids& HullSolids = Solids[Cells[Portal.Cells[0]].Hull];
		Portal.FloorClearance = HullSolids.GetOpenDistance(*ClipTree, Portal.Center, kFloorClearance, false);

		// It's already high enough, which is the case for most portals
		if (Portal.FloorClearance >= kFloorClearance) { continue; }

		const double MaxCeilingDistance = kFloorClearance + kCeilingClearance - Portal.FloorClearance;
		const double CeilingDistance = HullSolids.GetOpenDistance(*ClipTree, Portal.Center, MaxCeilingDistance, true);
		const double IdealClearance = AIFLIGHT_GetIdealFloorClearance(Portal.FloorClearance + CeilingDistance);

		if (Portal.FloorClearance >= IdealClearance) { continue; }

		// We can only move within the opening, so find the direction along it which goes upwards. If the opening is a hole in a floor
		// or ceiling then it's flat, so moving along it won't get us any higher. The same goes for portals between hulls.
		const FlightPoint UpDirection = AIFLIGHT_AddScaled({0, 0, 1}, Portal.Normal, -Portal.Normal[2]);
		const bool bCanMoveUp = !Portal.Opening.empty() && UpDirection[2] > 0.1;

		if (bCanMoveUp)
		{
			// UpDirection gets shorter as the opening gets flatter, so this is how much of it we need to rise by one unit
			double MoveAmount = (IdealClearance - Portal.FloorClearance) / UpDirection[2];
			auto PreviousPoint = Portal.Opening.back();

			// Check against each side of the opening, and stop just before we reach the edge
			for (const auto& Point : Portal.Opening)
			{
				const auto EdgeNormal = AIFLIGHT_CrossProduct(Portal.Normal, AIFLIGHT_AddScaled(Point, PreviousPoint, -1));
				const double EdgeDistance = AIFLIGHT_DotProduct(EdgeNormal, AIFLIGHT_AddScaled(PreviousPoint, Portal.Center, -1));
				const double EdgeSpeed = AIFLIGHT_DotProduct(EdgeNormal, UpDirection);

				// Only matters if we're moving towards this side
				if (std::abs(EdgeSpeed) > kGeometryEpsilon && EdgeDistance / EdgeSpeed > 0)
				{
					MoveAmount = std::min(MoveAmount, 0.9 * EdgeDistance / EdgeSpeed);
				}

				PreviousPoint = Point;
			}

			Portal.PathPoint = AIFLIGHT_AddScaled(Portal.Center, UpDirection, MoveAmount);
			Portal.FloorClearance = HullSolids.GetOpenDistance(*ClipTree, Portal.PathPoint, kFloorClearance, false);
		}

		Portal.FloorPenalty = AIFLIGHT_Clamp(1.0 - (Portal.FloorClearance / IdealClearance), 0.0, 1.0);
	}
}

int FlightGraph::FindCell(const FlightPoint& Point, int Hull) const
{
	int FoundCell = -1;

	VisitContainingCells(Point, AIFLIGHT_GetHullMask(Hull), [&](int CellIndex)
	{
		FoundCell = CellIndex;
		return true;
	});

	return FoundCell;
}

FlightWaypoint FlightGraph::MakeWaypoint(const FlightPoint& Position, int Cell) const
{
	const FlightCell& ThisCell = Cells[Cell];

	// The floor doesn't matter when swimming
	const double FloorClearance = (ThisCell.bWater)
		? 0.0
		: Solids[ThisCell.Hull].GetOpenDistance(*ClipTree, Position, kFloorClearance, false);

	return MakeWaypoint(Position, Cell, FloorClearance);
}

FlightWaypoint FlightGraph::MakeWaypoint(const FlightPoint& Position, int Cell, double FloorClearance) const
{
	FlightWaypoint Result;
	Result.Position = Position;
	Result.Cell = Cell;
	Result.FloorClearance = FloorClearance;
	Result.LowPosition = Position;
	Result.LowCell = Cell;

	// Stay one unit off the floor, so that we don't mistake touching it for being blocked by it
	if (FloorClearance > 1.0)
	{
		Result.LowPosition[2] -= FloorClearance - 1.0;
		Result.LowCell = FindCell(Result.LowPosition, Cells[Cell].Hull);
	}

	return Result;
}

bool FlightGraph::GetRaisedWaypoint(const FlightWaypoint& Waypoint, const FlightPortalFilter& Filter, FlightWaypoint& OutRaised, bool bDescending) const
{
	const FlightCell& ThisCell = Cells[Waypoint.Cell];

	if (ThisCell.bWater || Waypoint.FloorClearance >= kFloorClearance) { return false; }

	const double MaxCeilingDistance = kFloorClearance + kCeilingClearance - Waypoint.FloorClearance;
	const double CeilingDistance = Solids[ThisCell.Hull].GetOpenDistance(*ClipTree, Waypoint.Position, MaxCeilingDistance, true);
	const double IdealClearance = AIFLIGHT_GetIdealFloorClearance(Waypoint.FloorClearance + CeilingDistance);
	const double RaiseAmount = IdealClearance - Waypoint.FloorClearance;

	// Not worth adding another point to the path for
	if (RaiseAmount < 4.0) { return false; }

	FlightPoint RaisedPosition = Waypoint.Position;
	RaisedPosition[2] += RaiseAmount;

	const int RaisedCell = FindCell(RaisedPosition, ThisCell.Hull);

	if (RaisedCell < 0 || Cells[RaisedCell].bWater) { return false; }

	// We know nothing solid is in the way, but there could be a closed door
	const bool bClear = (bDescending)
		? CanFlyDirect(RaisedPosition, RaisedCell, Waypoint.Position, Waypoint.Cell, Filter)
		: CanFlyDirect(Waypoint.Position, Waypoint.Cell, RaisedPosition, RaisedCell, Filter);

	if (!bClear) { return false; }

	OutRaised = MakeWaypoint(RaisedPosition, RaisedCell, IdealClearance);
	return true;
}

bool FlightGraph::GetRunUpWaypoint(const FlightWaypoint& Origin, const FlightWaypoint& From, const FlightWaypoint& To, const FlightPortalFilter& Filter, FlightWaypoint& OutWaypoint, bool bDescending) const
{
	const double Distance = AIFLIGHT_GetDistance(From.Position.data(), To.Position.data());

	if (Distance <= kGeometryEpsilon) { return false; }

	// Don't use up more than a third of the distance, to leave room for doing the same at the other end
	const double Fraction = std::min(kTakeOffRunUp / Distance, 1.0 / 3.0);
	const FlightPoint Position = AIFLIGHT_AddScaled(From.Position, AIFLIGHT_AddScaled(To.Position, From.Position, -1), Fraction);
	const int Cell = FindCell(Position, Cells[From.Cell].Hull);

	if (Cell < 0) { return false; }

	const bool bClear = (bDescending)
		? CanFlyDirect(Position, Cell, Origin.Position, Origin.Cell, Filter)
		: CanFlyDirect(Origin.Position, Origin.Cell, Position, Cell, Filter);

	if (!bClear) { return false; }

	OutWaypoint = MakeWaypoint(Position, Cell);
	return true;
}

// Starts from the first cell, and follows the line through each portal it crosses until it reaches the last one.
bool FlightGraph::CanFlyDirect(const FlightPoint& From, int FromCell, const FlightPoint& To, int ToCell, const FlightPortalFilter& Filter) const
{
	// Cells are convex, so nothing can be in the way if both points are in the same one
	if (FromCell == ToCell) { return true; }

	if (CellVisits.size() != Cells.size())
	{
		CellVisits.assign(Cells.size(), FlightCellVisit());
	}

	const FlightCell* CellData = Cells.data();
	const FlightPortal* PortalData = Portals.data();
	FlightCellVisit* VisitData = CellVisits.data();
	const int Hull = CellData[FromCell].Hull;

	CurrentQuery++;
	PendingSpans.clear();

	double StartEnter;
	double StartExit;
	if (!CellData[FromCell].ClipSegment(From, To, StartEnter, StartExit)) { return false; }

	PendingSpans.push_back({FromCell, StartEnter, StartExit});
	VisitData[FromCell].Query = CurrentQuery;
	VisitData[FromCell].Enter = 0;

	// Cover the segment in order through portal-linked cells. A mere edge or point contact
	// between cells cannot connect two spans.
	for (size_t i = 0; i < PendingSpans.size(); i++)
	{
		const FlightCellSpan ThisSpan = PendingSpans[i];

		// We've made it all the way to the end of the line. Lastly, make sure the engine agrees, as it's less precise than we are
		if (ThisSpan.Cell == ToCell && ThisSpan.Exit == 1) { return Solids[Hull].GetOpenFraction(*ClipTree, From, To) >= 1; }

		const int* ExitData = CellData[ThisSpan.Cell].Exits.data();
		const int NumExits = int(CellData[ThisSpan.Cell].Exits.size());

		for (int ExitNum = 0; ExitNum < NumExits; ExitNum++)
		{
			const int ExitIndex = ExitData[ExitNum];
			const FlightPortal& Portal = PortalData[ExitIndex / 2];
			const int Neighbor = Portal.Cells.data()[1 - ExitIndex % 2];

			// Don't change hulls part-way along, or go through anything that's blocked
			if (CellData[Neighbor].Hull != Hull || !Filter.Allows(Portal, ExitIndex % 2)) { continue; }

			FlightCellVisit& NeighborVisit = VisitData[Neighbor];

			// We've already reached this cell, and at least as early on
			if (NeighborVisit.Query == CurrentQuery && NeighborVisit.Enter <= ThisSpan.Enter) { continue; }

			double CellEnter;
			double CellExit;
			if (!CellData[Neighbor].ClipSegment(From, To, CellEnter, CellExit)) { continue; }

			// The line has to be in both cells at the same time to go from one to the other
			const double SpanEnter = std::max(ThisSpan.Enter, CellEnter);
			if (SpanEnter > std::min(ThisSpan.Exit, CellExit) || (NeighborVisit.Query == CurrentQuery && NeighborVisit.Enter <= SpanEnter)) { continue; }

			// It also has to go through the actual opening between them
			if (!Portal.CrossesInterior(From, To)) { continue; }

			NeighborVisit.Query = CurrentQuery;
			NeighborVisit.Enter = SpanEnter;
			PendingSpans.push_back({Neighbor, SpanEnter, CellExit});
		}
	}

	return false;
}

bool FlightGraph::CanFlyClearOfFloor(const FlightWaypoint& From, const FlightWaypoint& To, const FlightPortalFilter& Filter) const
{
	if (!CanFlyDirect(From.Position, From.Cell, To.Position, To.Cell, Filter)) { return false; }

	// Now check a second line, which goes just above the floor at both ends. If anything is in the way of that one, then the floor must be
	// higher somewhere in between. If the waypoints are already on the floor then this is the same line, so there's no need.
	if (From.FloorClearance <= 1.0 && To.FloorClearance <= 1.0) { return true; }
	if (From.LowCell < 0 || To.LowCell < 0) { return true; }

	return CanFlyDirect(From.LowPosition, From.LowCell, To.LowPosition, To.LowCell, Filter);
}

void FlightGraph::RaiseLowSection(std::vector<FlightWaypoint>& Path, size_t SectionStart, const FlightPortalFilter& Filter, int Depth) const
{
	const FlightWaypoint From = Path[SectionStart];
	const FlightWaypoint To = Path[SectionStart + 1];
	const int Hull = Cells[From.Cell].Hull;
	const int NumSteps = int(AIFLIGHT_GetDistance(From.Position.data(), To.Position.data()) / kFloorCheckInterval);
	const FlightPoint Direction = AIFLIGHT_AddScaled(To.Position, From.Position, -1);

	// Find where the line gets closest to the floor
	FlightPoint LowestPoint{};
	double LowestClearance = kFloorClearance;

	for (int Step = 1; Step < NumSteps; Step++)
	{
		const FlightPoint Point = AIFLIGHT_AddScaled(From.Position, Direction, double(Step) / NumSteps);
		const double Clearance = Solids[Hull].GetOpenDistance(*ClipTree, Point, kFloorClearance, false);

		if (Clearance < LowestClearance)
		{
			LowestClearance = Clearance;
			LowestPoint = Point;
		}
	}

	if (LowestClearance >= kFloorClearance) { return; }

	const int LowestCell = FindCell(LowestPoint, Hull);

	if (LowestCell < 0) { return; }

	// Now go over that point instead of through it, as long as we can still get there and back
	FlightWaypoint Raised;

	if (!GetRaisedWaypoint(MakeWaypoint(LowestPoint, LowestCell, LowestClearance), Filter, Raised)) { return; }
	if (!CanFlyDirect(From.Position, From.Cell, Raised.Position, Raised.Cell, Filter)) { return; }
	if (!CanFlyDirect(Raised.Position, Raised.Cell, To.Position, To.Cell, Filter)) { return; }

	Path.insert(Path.begin() + SectionStart + 1, Raised);

	if (Depth >= kMaxRaiseDepth) { return; }

	// That has split the line in two, so check both halves. Do the second half first, so that adding points to it doesn't move the first
	RaiseLowSection(Path, SectionStart + 1, Filter, Depth + 1);
	RaiseLowSection(Path, SectionStart, Filter, Depth + 1);
}

// Paths from the A* search go through the middle of every portal, so they zig-zag even through open areas.
// This finds which points can be skipped, by checking where the bot could fly in a straight line instead.
void FlightGraph::ShortcutPath(std::vector<FlightWaypoint>& Path, const FlightPortalFilter& Filter) const
{
	if (Path.size() < 2) { return; }

	const FlightWaypoint Start = Path.front();
	const FlightWaypoint End = Path.back();

	// If we're only going a short way then just go straight there
	if (AIFLIGHT_GetDistance(Start.Position.data(), End.Position.data()) < kMinTakeOffDistance
		&& CanFlyDirect(Start.Position, Start.Cell, End.Position, End.Cell, Filter))
	{
		Path.erase(Path.begin() + 1, Path.end() - 1);
		return;
	}

	// The path usually starts and ends on the ground. Left alone, the straight line between the two would go right along the floor, so add
	// a point above each of them to gain some height first. Only use these if we can still get to the rest of the path from there.
	FlightWaypoint RaisedStart;
	FlightWaypoint RaisedEnd;

	bool bRaiseEnd = GetRaisedWaypoint(End, Filter, RaisedEnd, true);

	if (bRaiseEnd)
	{
		const FlightWaypoint& BeforeEnd = Path[Path.size() - 2];
		bRaiseEnd = CanFlyDirect(BeforeEnd.Position, BeforeEnd.Cell, RaisedEnd.Position, RaisedEnd.Cell, Filter);
	}

	if (bRaiseEnd)
	{
		Path.back() = RaisedEnd;
	}

	bool bRaiseStart = GetRaisedWaypoint(Start, Filter, RaisedStart);

	if (bRaiseStart)
	{
		const FlightWaypoint& AfterStart = Path[1];
		bRaiseStart = CanFlyDirect(RaisedStart.Position, RaisedStart.Cell, AfterStart.Position, AfterStart.Cell, Filter);
	}

	if (bRaiseStart)
	{
		Path.front() = RaisedStart;
	}

	std::vector<FlightWaypoint> NewPath;
	NewPath.push_back(Path.front());

	const size_t LastWaypoint = Path.size() - 1;

	// Try the best case first, which is going straight from start to finish
	if (LastWaypoint > 1 && CanFlyClearOfFloor(Path.front(), Path.back(), Filter))
	{
		NewPath.push_back(Path.back());
	}
	else
	{
		// Go through the path one point at a time, and each time find the furthest one ahead which we can fly straight to
		for (size_t From = 0; From < LastWaypoint;)
		{
			// We can always just go to the next point, as we know that's clear
			size_t NextWaypoint = From + 1;
			int NumMisses = 0;

			// A point might only be hidden by a small obstacle, so keep looking for a little while after losing sight of the path
			for (size_t To = From + 2; To <= LastWaypoint && NumMisses < kMaxShortcutMisses; To++)
			{
				if (!CanFlyClearOfFloor(Path[From], Path[To], Filter))
				{
					NumMisses++;
					continue;
				}

				NextWaypoint = To;
				NumMisses = 0;
			}

			NewPath.push_back(Path[NextWaypoint]);
			From = NextWaypoint;
		}
	}

	// Some portals are low down with no way of going through them any higher, for example where a cell is only a few units tall. If there's
	// open space above it, then we can go over the top instead.
	for (size_t i = 1; i + 1 < NewPath.size(); i++)
	{
		FlightWaypoint Raised;

		if (!GetRaisedWaypoint(NewPath[i], Filter, Raised)) { continue; }
		if (!CanFlyDirect(NewPath[i - 1].Position, NewPath[i - 1].Cell, Raised.Position, Raised.Cell, Filter)) { continue; }
		if (!CanFlyDirect(Raised.Position, Raised.Cell, NewPath[i + 1].Position, NewPath[i + 1].Cell, Filter)) { continue; }

		NewPath[i] = Raised;
	}

	// The points themselves are now as high as they can be, but the floor could still be higher somewhere between them. Go backwards, so that
	// adding points doesn't affect the sections we haven't looked at yet.
	for (size_t i = NewPath.size() - 1; i-- > 0;)
	{
		const FlightWaypoint& From = NewPath[i];
		const FlightWaypoint& To = NewPath[i + 1];

		const bool bStartsHigh = From.FloorClearance >= kFloorClearance;
		const bool bEndsHigh = To.FloorClearance >= kFloorClearance;

		// Most sections are fine, and this is quicker than measuring the floor all the way along
		if (bStartsHigh && bEndsHigh && CanFlyClearOfFloor(From, To, Filter)) { continue; }

		RaiseLowSection(NewPath, i, Filter);
	}

	// Now add the original start and end back on. We don't want to go straight up and down, so move the raised points along the path a little
	// to climb and descend at an angle instead.
	if (bRaiseStart)
	{
		FlightWaypoint RunUp;

		if (GetRunUpWaypoint(Start, NewPath[0], NewPath[1], Filter, RunUp))
		{
			NewPath[0] = RunUp;
		}

		NewPath.insert(NewPath.begin(), Start);
	}

	if (bRaiseEnd)
	{
		const size_t NumWaypoints = NewPath.size();
		FlightWaypoint RunUp;

		if (GetRunUpWaypoint(End, NewPath[NumWaypoints - 1], NewPath[NumWaypoints - 2], Filter, RunUp, true))
		{
			NewPath[NumWaypoints - 1] = RunUp;
		}

		NewPath.push_back(End);
	}

	Path = std::move(NewPath);

	// Going a long way round just to stay off the floor isn't worth it if we could have flown straight there. In that case take the direct
	// line, and only lift it where there's room to.
	double PathLength = 0;

	for (size_t i = 1; i < Path.size(); i++)
	{
		PathLength += AIFLIGHT_GetDistance(Path[i - 1].Position.data(), Path[i].Position.data());
	}

	if (PathLength <= AIFLIGHT_GetDistance(Start.Position.data(), End.Position.data()) * kMaxClearanceDetour) { return; }
	if (!CanFlyDirect(Start.Position, Start.Cell, End.Position, End.Cell, Filter)) { return; }

	Path.clear();
	Path.push_back(Start);
	Path.push_back(End);
	RaiseLowSection(Path, 0, Filter);
}

void FlightGraph::SetComponentFilter(const FlightPortalFilter& Filter) const
{
	// The groups depend on which portals can be used, so they are only valid for the flags they were created with
	if (ComponentFilter.IncludeFlags == Filter.IncludeFlags && ComponentFilter.ExcludeFlags == Filter.ExcludeFlags) { return; }

	Components = {};
	CachedHullMasks = 0;
	ComponentFilter = Filter;
}

void FlightGraph::InvalidateConnection(int CellA, int CellB)
{
	// Nothing has been worked out yet, so there's nothing to clear
	if (!CachedHullMasks) { return; }

	// Only lists which include the hulls on both sides of the portal could have used it
	const unsigned int Required = AIFLIGHT_GetHullMask(Cells[CellA].Hull) | AIFLIGHT_GetHullMask(Cells[CellB].Hull);
	for (unsigned int Mask = Required; Mask < Components.size(); Mask++)
	{
		if (!(CachedHullMasks & (1U << Mask)) || (Mask & Required) != Required) { continue; }

		auto& Labels = Components[Mask];
		for (int Id : {CellA, CellB})
		{
			// The whole group shares this, so it only needs to be set once
			if (Id < int(Labels.size()) && Labels[Id])
			{
				Labels[Id]->bValid = false;
			}
		}
	}
}

const FlightGraph::Component* FlightGraph::GetComponent(int Cell, unsigned int Hulls) const
{
	auto& Labels = Components[Hulls];

	// Use the one we already have, if nothing has changed since
	if (Cell < int(Labels.size()) && Labels[Cell] && Labels[Cell]->bValid) { return Labels[Cell].get(); }

	// An edit marks only components incident to changed edges. Label a dirty component
	// when a query actually needs it, including any remote cells reachable from the seed.
	CachedHullMasks |= 1U << Hulls;
	Labels.resize(Cells.size());

	// Spread out from this cell through every portal which can be used, and give the same label to every cell we reach
	const auto Label = std::make_shared<Component>();
	std::vector<int> Pending{Cell};
	Labels[Cell] = Label;
	while (!Pending.empty())
	{
		const int Current = Pending.back();
		Pending.pop_back();
		for (const int Exit : Cells[Current].Exits)
		{
			const auto& Portal = Portals[Exit / 2];
			const int Next = Portal.Cells[1 - Exit % 2];

			// Skip if the portal is blocked in either direction, it leads to a hull we aren't using, or that cell has already been labelled
			if (!ComponentFilter.AllowsBothWays(Portal) || !(AIFLIGHT_GetHullMask(Cells[Next].Hull) & Hulls)
				|| (Labels[Next] && Labels[Next]->bValid))
			{
				continue;
			}

			Labels[Next] = Label;
			Pending.push_back(Next);
		}
	}

	return Label.get();
}

bool FlightGraph::CanReachCell(int FromCell, int ToCell, unsigned int Hulls) const
{
	if (FromCell == ToCell) { return true; }

	const Component* StartGroup = GetComponent(FromCell, Hulls);
	const auto& Labels = Components[Hulls];

	if (ToCell < int(Labels.size()) && Labels[ToCell].get() == StartGroup) { return true; }

	// They're in different groups, so the only way there is with a link, or through something which can be passed in just one direction
	if (OneWayPortals.empty() && Links.empty()) { return false; }

	const Component* EndGroup = GetComponent(ToCell, Hulls);
	std::vector<const Component*> ReachedGroups{StartGroup};

	const auto HasReached = [&](const Component* Group)
	{
		return std::find(ReachedGroups.begin(), ReachedGroups.end(), Group) != ReachedGroups.end();
	};

	// Go through every one-way portal and link that leads out of the groups we can get to, until there aren't any new ones to find
	for (size_t i = 0; i < ReachedGroups.size(); i++)
	{
		for (const int PortalIndex : OneWayPortals)
		{
			const FlightPortal& Portal = Portals[PortalIndex];
			const unsigned int RequiredHulls = AIFLIGHT_GetHullMask(Cells[Portal.Cells[0]].Hull) | AIFLIGHT_GetHullMask(Cells[Portal.Cells[1]].Hull);

			// It's for a hull we aren't using
			if ((RequiredHulls & Hulls) != RequiredHulls) { continue; }

			for (int Side = 0; Side < 2; Side++)
			{
				if (!ComponentFilter.Allows(Portal, Side)) { continue; }
				if (GetComponent(Portal.Cells[Side], Hulls) != ReachedGroups[i]) { continue; }

				const Component* NextGroup = GetComponent(Portal.Cells[1 - Side], Hulls);

				if (NextGroup == EndGroup) { return true; }

				if (!HasReached(NextGroup))
				{
					ReachedGroups.push_back(NextGroup);
				}
			}
		}

		for (const FlightLink& Link : Links)
		{
			if ((AIFLIGHT_GetHullMask(Link.Hull) & Hulls) == 0 || !ComponentFilter.Allows(Link)) { continue; }
			if (GetComponent(Link.FromCell, Hulls) != ReachedGroups[i]) { continue; }

			const Component* NextGroup = GetComponent(Link.ToCell, Hulls);

			if (NextGroup == EndGroup) { return true; }

			if (!HasReached(NextGroup))
			{
				ReachedGroups.push_back(NextGroup);
			}
		}
	}

	return false;
}

bool FlightGraph::GetLinkPoint(const Vector& Location, int Hull, FlightPoint& OutPoint, int& OutCell) const
{
	// Use the exact location if we can
	OutPoint = AIFLIGHT_ToFlightPoint(Location);
	OutCell = FindCell(OutPoint, Hull);

	if (OutCell >= 0) { return true; }

	// It's probably on the floor, so see if there's enough space to stand there
	const Vector StandingLocation = Location + UTIL_GetHullOffsetFromFloor(static_cast<enum_hull>(Hull)) + Vector(0.0f, 0.0f, 1.0f);
	OutPoint = AIFLIGHT_ToFlightPoint(StandingLocation);
	OutCell = FindCell(OutPoint, Hull);

	if (OutCell >= 0) { return true; }

	// Otherwise it's too close to something, so use the nearest place that we'd fit
	OutCell = SnapEndpoint(OutPoint, Hull, AIFLIGHT_GetHullMask(Hull));

	if (OutCell < 0) { return false; }

	return AIFLIGHT_DistanceSquared(OutPoint, AIFLIGHT_ToFlightPoint(StandingLocation)) <= kMaxLinkSnapDistance * kMaxLinkSnapDistance;
}

bool FlightGraph::AddLink(uint32_t LinkId, const Vector& StartLocation, const Vector& EndLocation, unsigned int Flags, bool bBiDirectional)
{
	bool bAdded = false;

	for (int Hull = 1; Hull < MAX_MAP_HULLS; Hull++)
	{
		FlightLink NewLink;
		NewLink.LinkId = LinkId;
		NewLink.Flags = Flags;
		NewLink.Hull = Hull;
		NewLink.FromLocation = StartLocation;
		NewLink.ToLocation = EndLocation;

		if (!GetLinkPoint(StartLocation, Hull, NewLink.FromPoint, NewLink.FromCell)) { continue; }
		if (!GetLinkPoint(EndLocation, Hull, NewLink.ToPoint, NewLink.ToCell)) { continue; }

		// You can always fly straight between two points in the same cell, so there's no need for a link
		if (NewLink.FromCell == NewLink.ToCell) { continue; }

		Links.push_back(NewLink);
		bAdded = true;

		if (!bBiDirectional) { continue; }

		std::swap(NewLink.FromPoint, NewLink.ToPoint);
		std::swap(NewLink.FromCell, NewLink.ToCell);
		std::swap(NewLink.FromLocation, NewLink.ToLocation);
		Links.push_back(NewLink);
	}

	if (!bAdded) { return false; }

	RefreshLinkedCells();

	// Existing paths might be able to use this, so let them know that something has changed
	ObstacleRevision++;
	return true;
}

bool FlightGraph::RemoveLink(uint32_t LinkId)
{
	// Clear these first, as we won't know which cells the links were in after removing them
	for (const FlightLink& Link : Links)
	{
		Cells[Link.FromCell].bHasLinks = false;
	}

	const size_t OldNumLinks = Links.size();

	Links.erase(std::remove_if(Links.begin(), Links.end(), [&](const FlightLink& Link)
	{
		return Link.LinkId == LinkId;
	}), Links.end());

	RefreshLinkedCells();

	if (Links.size() == OldNumLinks) { return false; }

	// Any paths which use this need to find another way
	ObstacleRevision++;
	return true;
}

void FlightGraph::RefreshLinkedCells()
{
	for (const FlightLink& Link : Links)
	{
		Cells[Link.FromCell].bHasLinks = true;
	}
}

// The path search looks at the most promising cells first, which normally means the ones closest to the end. That doesn't work with links, as the
// quickest way could be to go in the opposite direction to reach a teleporter. To account for this, work out the shortest distance that would be
// left after using each link. Just like the straight line distance, it ignores anything in the way.
void FlightGraph::EstimateLinkCosts(const FlightPoint& End, const FlightPortalFilter& Filter, unsigned int Hulls) const
{
	LinkEstimates.clear();

	if (Links.empty()) { return; }

	std::vector<const FlightLink*> UsableLinks;

	for (const FlightLink& Link : Links)
	{
		if ((AIFLIGHT_GetHullMask(Link.Hull) & Hulls) == 0 || !Filter.Allows(Link)) { continue; }

		FlightLinkEstimate NewEstimate;
		std::copy(Link.FromPoint.begin(), Link.FromPoint.end(), NewEstimate.Entrance);
		NewEstimate.RemainingCost = kLinkCost + AIFLIGHT_GetDistance(Link.ToPoint.data(), End.data());

		UsableLinks.push_back(&Link);
		LinkEstimates.push_back(NewEstimate);
	}

	// Going through one link could lead to another, so keep going until there aren't any more improvements
	bool bImproved = true;

	while (bImproved)
	{
		bImproved = false;

		for (size_t i = 0; i < UsableLinks.size(); i++)
		{
			const double NewCost = kLinkCost + GetRemainingCost(UsableLinks[i]->ToPoint.data(), End.data());

			if (NewCost < LinkEstimates[i].RemainingCost)
			{
				LinkEstimates[i].RemainingCost = NewCost;
				bImproved = true;
			}
		}
	}
}

double FlightGraph::GetRemainingCost(const double* Position, const double* End) const
{
	double BestCost = AIFLIGHT_GetDistance(Position, End);

	const FlightLinkEstimate* EstimateData = LinkEstimates.data();
	const int NumEstimates = int(LinkEstimates.size());

	for (int i = 0; i < NumEstimates; i++)
	{
		// This couldn't be any better, no matter how close the entrance is
		if (EstimateData[i].RemainingCost >= BestCost) { continue; }

		BestCost = std::min(BestCost, AIFLIGHT_GetDistance(Position, EstimateData[i].Entrance) + EstimateData[i].RemainingCost);
	}

	return BestCost;
}

int FlightGraph::SnapEndpoint(FlightPoint& Point, int PreferredHull, unsigned int Hulls) const
{
	FlightPoint Snapped{};
	double BestDistance = std::numeric_limits<double>::infinity();
	int BestCell = -1;

	// BestDistance is also the search limit, so the search narrows each time we find something nearer
	VisitNearbyCells(Point, Hulls, BestDistance, [&](int CellIndex)
	{
		const auto& Cell = Cells[CellIndex];
		FlightPoint Candidate;

		// Find the nearest point in this cell
		if (!Cell.GetClosestOutput(Point, Candidate)) { return false; }

		const double Distance = AIFLIGHT_DistanceSquared(Point, Candidate);

		// If two cells are the same distance away, use the one for the preferred hull. Otherwise use the lowest index, so the result
		// is always the same.
		const bool bPreferred = Cell.Hull == PreferredHull;
		const bool bBestPreferred = BestCell >= 0 && Cells[BestCell].Hull == PreferredHull;
		const bool bWinsTie = bPreferred != bBestPreferred ? bPreferred : CellIndex < BestCell;
		if (Distance < BestDistance || (Distance == BestDistance && bWinsTie))
		{
			Snapped = Candidate;
			BestDistance = Distance;
			BestCell = CellIndex;
		}

		return false;
	});

	if (BestCell >= 0)
	{
		Point = Snapped;
	}

	return BestCell;
}

bool FlightGraph::ResolveEndpoint(FlightPoint& Point, int PreferredHull, unsigned int Hulls, int& SnappedCell) const
{
	SnappedCell = -1;

	// Nothing to do if the point is already inside a cell
	if (VisitContainingCells(Point, Hulls, [](int) { return true; }))
	{
		return true;
	}

	// It's probably too close to a wall for the hull to fit, so use the nearest place that it does
	SnappedCell = SnapEndpoint(Point, PreferredHull, Hulls);

	return SnappedCell >= 0;
}

bool FlightGraph::MoveToNearestOpenPoint(FlightPoint& Point, int PreferredHull, int FallbackHull) const
{
	const unsigned int Hulls = AIFLIGHT_GetHullMask(PreferredHull) | AIFLIGHT_GetHullMask(FallbackHull);
	int SnappedCell;

	return ResolveEndpoint(Point, PreferredHull, Hulls, SnappedCell);
}

// Finds the nearest point to End which is inside this cell. Returns false if it's too far away.
// Gap is how far away it is from End, and GapLimit is the furthest it can be. Both are squared.
bool AIFLIGHT_GetReachableGoalPoint(const FlightCell& Cell, const FlightPoint& End, double GapLimit, FlightPoint& Goal, double& Gap)
{
	if (Cell.Contains(End))
	{
		Goal = End;
		Gap = 0;
		return true;
	}

	// The bot has to get to the exact point, and it's not in this cell
	if (GapLimit == 0 || !Cell.GetClosestOutput(End, Goal)) { return false; }

	Gap = AIFLIGHT_DistanceSquared(Goal, End);

	return Gap <= GapLimit;
}

bool FlightGraph::IsPointReachable(FlightPoint Start, FlightPoint End, int PreferredHull, int FallbackHull, double MaxShortfall, const FlightPortalFilter& Filter) const
{
	SetComponentFilter(Filter);
	const unsigned int Hulls = AIFLIGHT_GetHullMask(PreferredHull) | AIFLIGHT_GetHullMask(FallbackHull);
	int SnappedStart;
	int SnappedEnd;

	if (!ResolveEndpoint(Start, PreferredHull, Hulls, SnappedStart)
		|| !ResolveEndpoint(End, PreferredHull, Hulls, SnappedEnd))
	{
		return false;
	}

	// Try every combination of cells the bot could start in and cells which are close enough to the end, until we find two which are connected.
	// The limit is very slightly larger, so that cells which the end is on the edge of aren't missed due to rounding.
	const double ShortfallSquared = MaxShortfall * MaxShortfall;
	return VisitStartCells(Start, Hulls, SnappedStart, [&](int StartCell)
	{
		return VisitNearbyCells(End, Hulls, ShortfallSquared + kGeometryEpsilon * kGeometryEpsilon, [&](int EndCell)
		{
			FlightPoint Closest;
			double Gap;
			return AIFLIGHT_GetReachableGoalPoint(Cells[EndCell], End, ShortfallSquared, Closest, Gap)
				&& CanReachCell(StartCell, EndCell, Hulls);
		});
	});
}

FlightPoint FlightGraph::GetWidenedPosition(const FlightPoint& Position, int Hull, const FlightPoint& Direction) const
{
	FlightPoint Right;
	FlightPoint Up;
	AIFLIGHT_GetSideDirections(Direction, Right, Up);

	// Check diagonally as well, as we could be next to the edge of something with nothing directly to the side, above or below
	const FlightPoint Axes[4] =
	{
		Right,
		Up,
		AIFLIGHT_GetNormalized(AIFLIGHT_AddScaled(Right, Up, 1)),
		AIFLIGHT_GetNormalized(AIFLIGHT_AddScaled(Right, Up, -1))
	};

	FlightPoint Result = Position;

	for (const auto& Axis : Axes)
	{
		const double SpaceAhead = Solids[Hull].GetOpenDistance(*ClipTree, Result, Axis, kWallClearance);
		const double SpaceBehind = Solids[Hull].GetOpenDistance(*ClipTree, Result, AIFLIGHT_GetReversed(Axis), kWallClearance);

		if (SpaceAhead >= kWallClearance && SpaceBehind >= kWallClearance) { continue; }

		// Something is too close on one side, so see how much space there is to move the other way
		const bool bMoveAhead = SpaceAhead > SpaceBehind;
		const FlightPoint MoveDirection = (bMoveAhead)
			? Axis
			: AIFLIGHT_GetReversed(Axis);

		const double SpaceToObstacle = std::min(SpaceAhead, SpaceBehind);
		const double SpaceToMove = Solids[Hull].GetOpenDistance(*ClipTree, Result, MoveDirection, kWallClearance * 2);

		// If there isn't enough space to be clear of both sides, then go down the middle
		const double IdealSpace = std::min(kWallClearance, (SpaceToObstacle + SpaceToMove) * 0.5);

		Result = AIFLIGHT_AddScaled(Result, MoveDirection, std::max(IdealSpace - SpaceToObstacle, 0.0));
	}

	const double DistanceLowered = Position[2] - Result[2];

	if (DistanceLowered <= 0) { return Result; }

	// We've moved down to get away from something above us. Staying off the floor matters more, so go back up if that has made us too low
	const double FloorDistance = Solids[Hull].GetOpenDistance(*ClipTree, Result, kFloorClearance, false);
	const double CeilingDistance = Solids[Hull].GetOpenDistance(*ClipTree, Result, kFloorClearance, true);
	const double IdealClearance = AIFLIGHT_GetIdealFloorClearance(FloorDistance + CeilingDistance);

	Result[2] += AIFLIGHT_Clamp(IdealClearance - FloorDistance, 0.0, DistanceLowered);

	return Result;
}

bool FlightGraph::FindTightSpot(const FlightWaypoint& From, const FlightWaypoint& To, FlightPoint& OutPosition) const
{
	const FlightSolids& HullSolids = Solids[Cells[From.Cell].Hull];
	const double Length = AIFLIGHT_GetDistance(From.Position.data(), To.Position.data());

	if (Length <= kMinWallAdjustment * 2) { return false; }

	const FlightPoint Movement = AIFLIGHT_AddScaled(To.Position, From.Position, -1);
	const FlightPoint Direction = AIFLIGHT_GetNormalized(Movement);

	FlightPoint Right;
	FlightPoint Up;
	AIFLIGHT_GetSideDirections(Direction, Right, Up);

	const FlightPoint UpRight = AIFLIGHT_GetNormalized(AIFLIGHT_AddScaled(Right, Up, 1));
	const FlightPoint DownRight = AIFLIGHT_GetNormalized(AIFLIGHT_AddScaled(Right, Up, -1));

	const FlightPoint Sides[8] =
	{
		Right,
		AIFLIGHT_GetReversed(Right),
		Up,
		AIFLIGHT_GetReversed(Up),
		UpRight,
		AIFLIGHT_GetReversed(UpRight),
		DownRight,
		AIFLIGHT_GetReversed(DownRight)
	};

	double FirstHit = 1;

	// Fly alongside the path on every side of it. If one of those lines hits something, then that's too close to the path.
	for (const auto& Side : Sides)
	{
		// There might not be much space at the ends, but those have already been moved as far as they can be. Stop just short of touching.
		const double FromSpace = 0.95 * HullSolids.GetOpenDistance(*ClipTree, From.Position, Side, kTightSpotDistance);
		const double ToSpace = 0.95 * HullSolids.GetOpenDistance(*ClipTree, To.Position, Side, kTightSpotDistance);

		const FlightPoint SideFrom = AIFLIGHT_AddScaled(From.Position, Side, FromSpace);
		const FlightPoint SideTo = AIFLIGHT_AddScaled(To.Position, Side, ToSpace);

		FirstHit = std::min(FirstHit, HullSolids.GetOpenFraction(*ClipTree, SideFrom, SideTo));
	}

	if (FirstHit >= 1) { return false; }

	// Go slightly past where we hit it, so that we're next to it rather than just before it
	const double HitFraction = std::min(FirstHit + kMinWallAdjustment / Length, 1.0);
	OutPosition = AIFLIGHT_AddScaled(From.Position, Movement, HitFraction);
	return true;
}

void FlightGraph::WidenSection(std::vector<FlightWaypoint>& Path, size_t SectionStart, const FlightPortalFilter& Filter, int Depth) const
{
	const FlightWaypoint From = Path[SectionStart];
	const FlightWaypoint To = Path[SectionStart + 1];
	const int Hull = Cells[From.Cell].Hull;

	FlightPoint TightSpot;

	if (!FindTightSpot(From, To, TightSpot)) { return; }

	const FlightPoint Direction = AIFLIGHT_GetNormalized(AIFLIGHT_AddScaled(To.Position, From.Position, -1));
	const FlightPoint Widened = GetWidenedPosition(TightSpot, Hull, Direction);

	const double MoveDistance = AIFLIGHT_GetDistance(TightSpot.data(), Widened.data());

	// There's no space to move, or not enough to be worth it
	if (MoveDistance < kMinWallAdjustment) { return; }

	// If we go further sideways than forwards then we'd just be zig-zagging. The ends have already been moved as far away from things as they
	// can be, so there's not much to gain this close to them anyway
	if (MoveDistance > AIFLIGHT_GetDistance(TightSpot.data(), From.Position.data())) { return; }
	if (MoveDistance > AIFLIGHT_GetDistance(TightSpot.data(), To.Position.data())) { return; }

	const int WidenedCell = FindCell(Widened, Hull);

	if (WidenedCell < 0) { return; }
	if (!CanFlyDirect(From.Position, From.Cell, Widened, WidenedCell, Filter)) { return; }
	if (!CanFlyDirect(Widened, WidenedCell, To.Position, To.Cell, Filter)) { return; }

	Path.insert(Path.begin() + SectionStart + 1, MakeWaypoint(Widened, WidenedCell));

	if (Depth >= kMaxWidenDepth) { return; }

	// As with RaiseLowSection, check both halves and do the second one first
	WidenSection(Path, SectionStart + 1, Filter, Depth + 1);
	WidenSection(Path, SectionStart, Filter, Depth + 1);
}

// The shortest path around a corner touches it, so a bot which is even slightly off course would catch on it. This moves the points of the path
// into more open space first, and then adds extra ones wherever the lines between them still pass too close to something.
void FlightGraph::WidenPath(std::vector<FlightWaypoint>& Path, const FlightPortalFilter& Filter) const
{
	if (Path.size() < 2) { return; }

	const int Hull = Cells[Path.front().Cell].Hull;

	// Leave the start and end where they are, as we need to go to those exact places
	for (size_t i = 1; i + 1 < Path.size(); i++)
	{
		const FlightWaypoint& Previous = Path[i - 1];
		const FlightWaypoint& Next = Path[i + 1];
		const FlightPoint OldPosition = Path[i].Position;

		if (AIFLIGHT_GetDistance(Next.Position.data(), Previous.Position.data()) <= kMinWallAdjustment) { continue; }

		// The overall direction we're going in as we pass this point
		const FlightPoint Direction = AIFLIGHT_GetNormalized(AIFLIGHT_AddScaled(Next.Position, Previous.Position, -1));
		FlightPoint Movement = AIFLIGHT_AddScaled(GetWidenedPosition(OldPosition, Hull, Direction), OldPosition, -1);

		for (int Attempt = 0; Attempt < kMaxWidenAttempts; Attempt++)
		{
			const FlightPoint Widened = AIFLIGHT_AddScaled(OldPosition, Movement, 1);

			if (AIFLIGHT_GetDistance(OldPosition.data(), Widened.data()) < kMinWallAdjustment) { break; }

			const int WidenedCell = FindCell(Widened, Hull);

			if (WidenedCell >= 0
				&& CanFlyDirect(Previous.Position, Previous.Cell, Widened, WidenedCell, Filter)
				&& CanFlyDirect(Widened, WidenedCell, Next.Position, Next.Cell, Filter))
			{
				Path[i] = MakeWaypoint(Widened, WidenedCell);
				break;
			}

			// We'd lose sight of the points either side of this one, so try not moving as far
			Movement = AIFLIGHT_AddScaled({}, Movement, 0.5);
		}
	}

	// Go backwards, so that adding points doesn't affect the sections we haven't looked at yet
	for (size_t i = Path.size() - 1; i-- > 0;)
	{
		WidenSection(Path, i, Filter);
	}
}

bool FlightGraph::FindPath(FlightPoint Start, FlightPoint End, int PreferredHull, int FallbackHull, double MaxShortfall, const FlightPortalFilter& Filter, std::vector<FlightPathNode>& OutPoints) const
{
	SetComponentFilter(Filter);

	const unsigned int Hulls = AIFLIGHT_GetHullMask(PreferredHull) | AIFLIGHT_GetHullMask(FallbackHull);

	int SnappedStart;
	int SnappedEnd;
	if (!ResolveEndpoint(Start, PreferredHull, Hulls, SnappedStart)
		|| !ResolveEndpoint(End, PreferredHull, Hulls, SnappedEnd))
	{
		return false;
	}

	std::vector<int> StartCells;
	VisitStartCells(Start, Hulls, SnappedStart, [&](int CellIndex)
	{
		StartCells.push_back(CellIndex);
		return false;
	});

	// Find the closest goal cells in the starting regions before allocating the A* search.
	// If the end can't be reached exactly, any cell which gets close enough will do. Only keep the ones which get the closest.
	struct GoalCell
	{
		int Index;
		FlightPoint Position;
	};

	std::vector<GoalCell> Goals;
	double BestGap = MaxShortfall * MaxShortfall;
	double GoalLimit = BestGap + kGeometryEpsilon * kGeometryEpsilon;
	VisitNearbyCells(End, Hulls, GoalLimit, [&](int CellIndex)
	{
		FlightPoint Goal;
		double Gap;

		// This cell isn't any nearer than what we already have
		if (!AIFLIGHT_GetReachableGoalPoint(Cells[CellIndex], End, BestGap, Goal, Gap)) { return false; }

		// There's no way to get here
		if (std::none_of(StartCells.begin(), StartCells.end(), [&](int StartCell)
		{
			return CanReachCell(StartCell, CellIndex, Hulls);
		}))
		{
			return false;
		}

		// This is nearer than all of the others, so forget about those
		if (Gap < BestGap)
		{
			Goals.clear();
			BestGap = Gap;
			GoalLimit = BestGap + kGeometryEpsilon * kGeometryEpsilon;
		}

		Goals.push_back({CellIndex, Goal});
		return false;
	});

	if (Goals.empty()) { return false; }

	// There's no point searching from any cells which don't connect to one of the goals
	const auto FirstUnusedStart = std::remove_if(StartCells.begin(), StartCells.end(), [&](int StartCell)
	{
		return std::none_of(Goals.begin(), Goals.end(), [&](const GoalCell& Goal)
		{
			return CanReachCell(StartCell, Goal.Index, Hulls);
		});
	});

	StartCells.erase(FirstUnusedStart, StartCells.end());

	const double GoalRadius = std::sqrt(BestGap);

	// Everything below runs thousands of times, so use plain pointers (see "Performance" at the top)
	const FlightCell* CellData = Cells.data();
	const FlightPortal* PortalData = Portals.data();
	const double* EndPosition = End.data();

	SearchQueue.Reset(Cells.size());
	EstimateLinkCosts(End, Filter, Hulls);

	// Make a note of which cells are goals, so we can tell as soon as we reach one
	for (int GoalIndex = 0; GoalIndex < int(Goals.size()); GoalIndex++)
	{
		SearchQueue.GetNode(Goals[GoalIndex].Index).GoalIndex = GoalIndex;
	}

	// The search can begin from any cell which contains the start
	for (const int StartCell : StartCells)
	{
		FlightSearchNode& StartNode = SearchQueue.GetNode(StartCell);
		std::copy(Start.begin(), Start.end(), StartNode.Position);
		StartNode.FallbackCost = 0;
		StartNode.TotalCost = 0;
		StartNode.EstimatedCost = GetRemainingCost(StartNode.Position, EndPosition);
		SearchQueue.AddOrUpdate(StartCell);
	}

	// The best way of getting to a goal so far
	int BestCell = -1;
	FlightPoint BestPoint{};
	double BestFallbackCost = std::numeric_limits<double>::infinity();
	double BestTotalCost = std::numeric_limits<double>::infinity();

	// Keep looking at the most promising cell, until there are none left or none which could beat what we have
	while (SearchQueue.NumQueued > 0)
	{
		const int Cell = SearchQueue.RemoveBest();
		const FlightSearchNode& Node = SearchQueue.GetNode(Cell);

		if (BestCell >= 0)
		{
			// Every candidate lies within GoalRadius of End. Subtract that radius from
			// the current heuristic to bound the remaining distance to even a partial goal.
			const double LowestCost = Node.EstimatedCost - GoalRadius;

			if (Node.FallbackCost > BestFallbackCost) { break; }
			if (Node.FallbackCost == BestFallbackCost && LowestCost >= BestTotalCost) { break; }
		}

		const FlightCell& ThisCell = CellData[Cell];
		const bool bUsingFallback = ThisCell.Hull != PreferredHull;

		// Check if we've reached one of the goal cells
		if (Node.GoalIndex >= 0)
		{
			// Include the distance from here to the goal, as there could be a shorter path which enters somewhere else
			const FlightPoint& GoalPosition = Goals[Node.GoalIndex].Position;
			const double Distance = AIFLIGHT_GetDistance(Node.Position, GoalPosition.data());
			const double FallbackCost = Node.FallbackCost + (bUsingFallback ? Distance : 0.0);
			const double TotalCost = Node.TotalCost + Distance;

			if (FallbackCost < BestFallbackCost || (FallbackCost == BestFallbackCost && TotalCost < BestTotalCost))
			{
				BestFallbackCost = FallbackCost;
				BestTotalCost = TotalCost;
				BestPoint = GoalPosition;
				BestCell = Cell;
			}
		}

		const double EntryPenalty = (Node.EntryPortal >= 0) ? PortalData[Node.EntryPortal].FloorPenalty : 0.0;
		const int* ExitData = ThisCell.Exits.data();
		const int NumExits = int(ThisCell.Exits.size());

		// Look at everywhere we can get to from this cell
		for (int ExitNum = 0; ExitNum < NumExits; ExitNum++)
		{
			const int ExitIndex = ExitData[ExitNum];
			const int PortalIndex = ExitIndex / 2;
			const FlightPortal& Portal = PortalData[PortalIndex];

			if (!Filter.Allows(Portal, ExitIndex % 2)) { continue; }

			const int NextCell = Portal.Cells.data()[1 - ExitIndex % 2];

			if ((AIFLIGHT_GetHullMask(CellData[NextCell].Hull) & Hulls) == 0) { continue; }

			// Make it seem further if we'd be flying close to the floor, so that we'll take a higher route if there is one
			const double* NextPosition = Portal.PathPoint.data();
			const double FloorPenalty = kLowFlightPenalty * 0.5 * (EntryPenalty + Portal.FloorPenalty);
			const double Distance = AIFLIGHT_GetDistance(Node.Position, NextPosition) * (1.0 + FloorPenalty);
			const double FallbackCost = Node.FallbackCost + (bUsingFallback ? Distance : 0.0);
			const double TotalCost = Node.TotalCost + Distance;

			FlightSearchNode& NextNode = SearchQueue.GetNode(NextCell);

			// We already have a way of getting there which is at least as good
			if (FallbackCost > NextNode.FallbackCost || (FallbackCost == NextNode.FallbackCost && TotalCost >= NextNode.TotalCost)) { continue; }

			NextNode.FallbackCost = FallbackCost;
			NextNode.TotalCost = TotalCost;
			NextNode.EstimatedCost = TotalCost + GetRemainingCost(NextPosition, EndPosition);
			NextNode.Position[0] = NextPosition[0];
			NextNode.Position[1] = NextPosition[1];
			NextNode.Position[2] = NextPosition[2];
			NextNode.EntryPortal = PortalIndex;
			NextNode.EntryLink = -1;
			NextNode.PreviousCell = Cell;
			SearchQueue.AddOrUpdate(NextCell);
		}

		if (!ThisCell.bHasLinks) { continue; }

		// See if there's a teleporter or something similar that we can use from here
		for (int LinkIndex = 0; LinkIndex < int(Links.size()); LinkIndex++)
		{
			const FlightLink& Link = Links[LinkIndex];

			if (Link.FromCell != Cell || !Filter.Allows(Link)) { continue; }

			const double Distance = AIFLIGHT_GetDistance(Node.Position, Link.FromPoint.data());
			const double FallbackCost = Node.FallbackCost + (bUsingFallback ? Distance : 0.0);
			const double TotalCost = Node.TotalCost + Distance + kLinkCost;

			FlightSearchNode& NextNode = SearchQueue.GetNode(Link.ToCell);

			if (FallbackCost > NextNode.FallbackCost || (FallbackCost == NextNode.FallbackCost && TotalCost >= NextNode.TotalCost)) { continue; }

			NextNode.FallbackCost = FallbackCost;
			NextNode.TotalCost = TotalCost;
			NextNode.EstimatedCost = TotalCost + GetRemainingCost(Link.ToPoint.data(), EndPosition);
			std::copy(Link.ToPoint.begin(), Link.ToPoint.end(), NextNode.Position);
			NextNode.EntryPortal = -1;
			NextNode.EntryLink = LinkIndex;
			NextNode.PreviousCell = Cell;
			SearchQueue.AddOrUpdate(Link.ToCell);
		}
	}

	if (BestCell < 0) { return false; }

	// Follow the path back from the goal to the start, then flip it to be the right way round
	std::vector<int> PathCells;
	for (int Cell = BestCell; Cell >= 0; Cell = SearchQueue.GetNode(Cell).PreviousCell)
	{
		PathCells.push_back(Cell);
	}

	std::reverse(PathCells.begin(), PathCells.end());

	// Turn it into a list of points. The path is split into runs which each use a single hull, and each run is straightened out separately
	// as the bot has to go through the exact points where it changes between standing and crouching.
	std::vector<FlightWaypoint> CurrentRun{MakeWaypoint(Start, PathCells.front())};

	Vector CurrentFromPosition = AIFLIGHT_ToVector(Start);

	// Straightens out the current run, and adds it to the results
	const auto AppendRun = [&]
	{
		ShortcutPath(CurrentRun, Filter);
		WidenPath(CurrentRun, Filter);

		const int Hull = Cells[CurrentRun.front().Cell].Hull;
		for (const auto& Waypoint : CurrentRun)
		{
			const auto Point = AIFLIGHT_ToVector(Waypoint.Position);

			// Don't add sections with no length
			if (Point == CurrentFromPosition) { continue; }

			FlightPathNode NewNode;

			NewNode.FromLocation = CurrentFromPosition;
			NewNode.ToLocation = Point;
			NewNode.bCrouch = (Hull == FallbackHull);
			NewNode.HullIndex = Hull;

			OutPoints.push_back(NewNode);

			CurrentFromPosition = Point;
		}
	};

	for (size_t i = 1; i < PathCells.size(); i++)
	{
		const int CellBefore = PathCells[i - 1];
		const int CellAfter = PathCells[i];
		const FlightSearchNode& NodeAfter = SearchQueue.GetNode(CellAfter);

		// We use a link here, so fly right up to it and then carry on from where it comes out
		if (NodeAfter.EntryLink >= 0)
		{
			const FlightLink& Link = Links[NodeAfter.EntryLink];

			CurrentRun.push_back(MakeWaypoint(Link.FromPoint, CellBefore));
			AppendRun();

			FlightPathNode LinkNode;
			LinkNode.FromLocation = Link.FromLocation;
			LinkNode.ToLocation = Link.ToLocation;
			LinkNode.bCrouch = (Link.Hull == FallbackHull);
			LinkNode.HullIndex = Link.Hull;
			LinkNode.LinkFlags = static_cast<EAINavMovementFlag>(Link.Flags);
			OutPoints.push_back(LinkNode);

			CurrentFromPosition = AIFLIGHT_ToVector(Link.ToPoint);
			CurrentRun.assign(1, MakeWaypoint(Link.ToPoint, CellAfter));
			continue;
		}

		const FlightPortal& Portal = Portals[NodeAfter.EntryPortal];

		// We change hulls here, so finish the current run and start a new one from the same place
		if (Cells[CellBefore].Hull != Cells[CellAfter].Hull)
		{
			CurrentRun.push_back(MakeWaypoint(Portal.PathPoint, CellBefore, Portal.FloorClearance));
			AppendRun();
			CurrentRun.clear();
		}

		CurrentRun.push_back(MakeWaypoint(Portal.PathPoint, CellAfter, Portal.FloorClearance));
	}

	// Finish with the goal itself
	CurrentRun.push_back(MakeWaypoint(BestPoint, BestCell));
	AppendRun();
	return true;
}

// Returns true if the point is made up of real numbers, i.e. isn't infinite or the result of an invalid calculation.
bool AIFLIGHT_IsFinitePoint(const FlightPoint& Point)
{
	return std::all_of(Point.begin(), Point.end(), [](double Value)
	{
		return std::isfinite(Value);
	});
}

// Returns true if the size of the model makes sense.
bool AIFLIGHT_HasValidBounds(const dmodel_t& Model)
{
	for (int Axis = 0; Axis < 3; Axis++)
	{
		if (!std::isfinite(Model.mins[Axis]) || !std::isfinite(Model.maxs[Axis]) || Model.mins[Axis] > Model.maxs[Axis]) { return false; }
	}

	return true;
}

// Works out whether a brush is blocking a portal.
// Test a shared face against the brush clip tree. Hull changes use the portal's
// single transition point, so probe that point against both hulls.
struct FlightBrushProbe
{
	const FlightClipTree& Tree;
	const FlightModel& Model;
	size_t NumVisits = 0;
	bool bValid = true;

	// Returns true if any part of the opening is inside the brush. If bPoint is true, then Opening is just a single point.
	// Works in a similar way to FlightTree::Partition, cutting up the opening with each clipnode until we know what each piece is inside.
	bool IntersectsSolid(int Node, const FlightPolygon& Opening, bool bPoint, int Depth = 0)
	{
		if (!bValid || Depth >= kMaxFlightTreeDepth || ++NumVisits > kMaxFlightTreeVisits)
		{
			bValid = false;
			return false;
		}

		// There's nothing left of the opening on this side
		if (!bPoint && Opening.size() < 3) { return false; }

		// We've reached the bottom, so this piece is either in the brush or it isn't
		if (Node < 0)
		{
			if (Node != CONTENTS_SOLID) { return false; }
			if (bPoint) { return true; }

			// Ignore it if the brush is only just touching the opening
			const auto Area = AIFLIGHT_GetPolygonAreaNormal(Opening);
			return AIFLIGHT_DotProduct(Area, Area) > kPortalAreaEpsilon * kPortalAreaEpsilon;
		}

		// The BSP is pointing to a clipnode which doesn't exist
		if (size_t(Node) >= Tree.Nodes.size())
		{
			bValid = false;
			return false;
		}

		// See which side of the clipnode's plane the opening is on
		const auto& Clipnode = Tree.Nodes[Node];
		const auto Plane = Model.ToWorld(Tree.Planes[Clipnode.planenum]);
		bool bFront = false;
		bool bBack = false;
		for (const auto& Point : Opening)
		{
			const double Distance = Plane.Distance(Point);
			bFront |= Distance > kGeometryEpsilon;
			bBack |= Distance < -kGeometryEpsilon;
		}

		const int Front = AIFLIGHT_GetClipnodeChild(Clipnode, 0);
		const int Back = AIFLIGHT_GetClipnodeChild(Clipnode, 1);

		// It's on both sides, so cut it in two and check each piece
		if (bFront && bBack)
		{
			return IntersectsSolid(Front, AIFLIGHT_ClipPolygon(Opening, Plane, kGeometryEpsilon), bPoint, Depth + 1)
				|| IntersectsSolid(Back, AIFLIGHT_ClipPolygon(Opening, Plane.Reversed(), kGeometryEpsilon), bPoint, Depth + 1);
		}

		// It's all on one side. If it's exactly on the plane then neither is set, and both sides get checked.
		return (!bBack && IntersectsSolid(Front, Opening, bPoint, Depth + 1))
			|| (!bFront && IntersectsSolid(Back, Opening, bPoint, Depth + 1));
	}
};

// A brush entity (e.g. a door or weldable) which is currently blocking portals.
struct FlightBlocker
{
	uintptr_t EdictAddress = 0; // Identity for updates to the same edict.

	// Edicts are reused, so this tells us whether it's still the same entity
	int SerialNumber = 0;

	// The way through this, for example from the front of a door to the back. Zero if it needs the same flags whichever way you're going
	FlightPoint ForwardDirection{};

	// The movement flags which bots need to get past this when going in ForwardDirection, and when going the opposite way
	unsigned int ForwardFlags = 0;
	unsigned int BackwardFlags = 0;

	// Portals which this is in the way of, in order from lowest to highest
	std::vector<int> AffectedPortals;

	// Cells which are completely inside this
	std::set<int> CoveredCells;

	// Returns the flags needed to go through a portal which this is in the way of. Side is which of the portal's cells is being left.
	unsigned int GetPortalFlags(const FlightPortal& Portal, int Side) const
	{
		if (ForwardFlags == BackwardFlags) { return ForwardFlags; }

		// Flags are checked on the way in and out, so there's no need to do it again while moving around inside the brush
		if (CoveredCells.count(Portal.Cells[0]) && CoveredCells.count(Portal.Cells[1])) { return 0; }

		// The normal points towards the first cell, so leaving that one means going against it
		const double NormalAlignment = AIFLIGHT_DotProduct(Portal.Normal, ForwardDirection);
		const double Alignment = (Side == 0) ? -NormalAlignment : NormalAlignment;

		if (Alignment > kMinCrossingAlignment) { return ForwardFlags; }
		if (Alignment < -kMinCrossingAlignment) { return BackwardFlags; }

		// Going in or out through the side or a slanted edge, or changing hulls part-way through. We can't tell which way the bot will go from
		// here, so only allow it if they could go either way. Otherwise this would be a way around the check.
		return ForwardFlags | BackwardFlags;
	}
};

// Everything needed to fly around the current map.
struct FlightNavigation
{
	// Kept from the BSP so that we can check where blockers are
	FlightClipTree Tree;
	std::vector<dmodel_t> Models;
	FlightGraph Graph;

	// Everything which is currently blocking portals, by obstacle ID
	std::map<uint32_t, FlightBlocker> Blockers;

	// The ID to give to the next new blocker. Zero is never used, as that means an invalid handle
	uint32_t NextObstacleId = 1;

	// The ID to give to the next new link. Zero is never used, for the same reason
	uint32_t NextLinkId = 1;

	// Finds which portals an entity is blocking, based on where it is right now. Returns false if it's not a valid brush entity.
	bool ReadBlocker(const edict_t& Entity, FlightBlocker& Blocker);

	// Updates the flags for a list of portals, using everything which is currently blocking them.
	void RefreshPortalFlags(const std::vector<int>& AffectedPortals);
};

bool FlightNavigation::ReadBlocker(const edict_t& Entity, FlightBlocker& Blocker)
{
	if (Entity.free || !Entity.v.model || !gpGlobals || !gpGlobals->pStringBase) { return false; }

	// Brush entities have a model name of an asterisk followed by a number, e.g. "*12"
	const char* Name = STRING(Entity.v.model);
	if (Name[0] != '*' || Name[1] < '0' || Name[1] > '9') { return false; }

	size_t ModelIndex = 0;
	std::istringstream Number(Name + 1);
	if (!(Number >> ModelIndex) || Number.peek() != EOF || ModelIndex == 0 || ModelIndex >= Models.size()
		|| !AIFLIGHT_HasValidBounds(Models[ModelIndex]))
	{
		return false;
	}

	const auto& Origin = Entity.v.origin;
	const auto& Angles = Entity.v.angles;
	if (!AIFLIGHT_IsFinitePoint(AIFLIGHT_ToFlightPoint(Origin)) || !AIFLIGHT_IsFinitePoint(AIFLIGHT_ToFlightPoint(Angles))) { return false; }

	// If the brush has been rotated, get the directions it's now facing. The third axis we need is left rather than right, so flip that one.
	auto Axes = kIdentityAxes;
	if (Angles.x || Angles.y || Angles.z)
	{
		if (!g_engfuncs.pfnAngleVectors) { return false; }

		Vector Forward;
		Vector Right;
		Vector Up;
		UTIL_MakeVectorsPrivate(Angles, Forward, Right, Up);
		Axes = {AIFLIGHT_ToFlightPoint(Forward), AIFLIGHT_ToFlightPoint(-Right), AIFLIGHT_ToFlightPoint(Up)};
	}

	Blocker.EdictAddress = reinterpret_cast<uintptr_t>(&Entity);
	Blocker.SerialNumber = Entity.serialnumber;

	// Collision is different for each hull, so they all need to be checked separately
	for (int Hull = 1; Hull < MAX_MAP_HULLS; Hull++)
	{
		const auto Brush = AIFLIGHT_MakeFlightModel(Models[ModelIndex], Origin, Hull, Axes);

		// The brush has no collision for this hull
		if (Brush.Root < 0 && Brush.Root != CONTENTS_SOLID) { continue; }

		FlightBrushProbe Probe{Tree, Brush};

		// Cells have lots of portals, so remember which ones we've already looked at
		std::set<int> CheckedCells;

		// Checks if a cell is completely inside the brush
		const auto IsCovered = [&](const FlightCell& Cell)
		{
			for (int Axis = 0; Axis < 3; Axis++)
			{
				// Allow a small difference, as the size of the brush in the BSP isn't exact
				if (Cell.Bounds.Mins[Axis] < Brush.Bounds.Mins[Axis] - 1.0) { return false; }
				if (Cell.Bounds.Maxs[Axis] > Brush.Bounds.Maxs[Axis] + 1.0) { return false; }
			}

			// The graph is split around doors when it's built, so cells are never partly inside one. That means we only have to check the middle
			return Probe.IntersectsSolid(Brush.Root, {Cell.Interior}, true);
		};

		// Check every portal near the brush
		Graph.PortalIndex.VisitOverlaps(Brush.Bounds, AIFLIGHT_GetHullMask(Hull), [&](int Id)
		{
			const auto& Portal = Graph.Portals[Id];

			// Ignore if it doesn't use this hull, or isn't actually touching the brush
			if ((Graph.Cells[Portal.Cells[0]].Hull != Hull && Graph.Cells[Portal.Cells[1]].Hull != Hull)
				|| !Portal.Bounds.Overlaps(Brush.Bounds))
			{
				return false;
			}

			// Portals between hulls have no opening, so check the point where the bot would change instead
			const bool bHullChange = Portal.Opening.empty();
			if (bHullChange
				? Probe.IntersectsSolid(Brush.Root, {Portal.Center}, true)
				: Probe.IntersectsSolid(Brush.Root, Portal.Opening, false))
			{
				Blocker.AffectedPortals.push_back(Id);

				for (const int CellIndex : Portal.Cells)
				{
					if (Graph.Cells[CellIndex].Hull != Hull || !CheckedCells.insert(CellIndex).second) { continue; }

					if (IsCovered(Graph.Cells[CellIndex]))
					{
						Blocker.CoveredCells.insert(CellIndex);
					}
				}
			}

			// Stop early if there was a problem with the BSP
			return !Probe.bValid;
		});

		if (!Probe.bValid) { return false; }
	}

	// Portals between two hulls could have been added twice, so remove any duplicates
	auto& Affected = Blocker.AffectedPortals;
	std::sort(Affected.begin(), Affected.end());
	Affected.erase(std::unique(Affected.begin(), Affected.end()), Affected.end());
	return true;
}

void FlightNavigation::RefreshPortalFlags(const std::vector<int>& AffectedPortals)
{
	for (const int Id : AffectedPortals)
	{
		// More than one thing can be in the way of the same portal, so combine the flags of all of them
		std::array<unsigned int, 2> Flags{};
		for (const auto& Entry : Blockers)
		{
			const auto& Blocker = Entry.second;
			if (std::binary_search(Blocker.AffectedPortals.begin(), Blocker.AffectedPortals.end(), Id))
			{
				Flags[0] |= Blocker.GetPortalFlags(Graph.Portals[Id], 0);
				Flags[1] |= Blocker.GetPortalFlags(Graph.Portals[Id], 1);
			}
		}

		Graph.SetObstacleFlags(Id, Flags);
	}
}

// The flight navigation for the current map, or null if it isn't loaded
std::unique_ptr<FlightNavigation> ActiveFlightNav;

// Changes with each map, so that handles from the previous map can't be used by mistake
uint32_t CurrentFlightNavGeneration = 0;

// Returns true if navigation is loaded, and it's safe to search for a path using these values.
bool AIFLIGHT_IsQueryValid(const FlightPoint& Start, const FlightPoint& End, int PreferredHull, int FallbackHull, float MaxShortfall)
{
	const auto IsValidHull = [](int HullIndex)
	{
		return HullIndex > 0 && HullIndex < MAX_MAP_HULLS;
	};

	return ActiveFlightNav && IsValidHull(PreferredHull) && IsValidHull(FallbackHull)
		&& AIFLIGHT_IsFinitePoint(Start) && AIFLIGHT_IsFinitePoint(End) && std::isfinite(MaxShortfall) && MaxShortfall >= 0;
}
}

bool FlightBlockerHandle::IsValid() const
{
	return ActiveFlightNav && Generation == CurrentFlightNavGeneration
		&& ActiveFlightNav->Blockers.find(ObstacleId) != ActiveFlightNav->Blockers.end();
}

bool FlightLinkHandle::IsValid() const
{
	if (!ActiveFlightNav || LinkId == 0 || Generation != CurrentFlightNavGeneration) { return false; }

	const auto& Links = ActiveFlightNav->Graph.Links;

	return std::any_of(Links.begin(), Links.end(), [&](const FlightLink& Link)
	{
		return Link.LinkId == LinkId;
	});
}

void AIFLIGHT_UnloadNavMesh()
{
	ActiveFlightNav.reset();
}

bool AIFLIGHT_IsLoaded()
{
	return ActiveFlightNav != nullptr;
}

bool AIFLIGHT_AddDynamicLink(const Vector& StartLoc, const Vector& EndLoc, EAINavMovementFlag Flags, bool bBiDirectional, FlightLinkHandle& OutHandle)
{
	OutHandle.Invalidate();

	if (!ActiveFlightNav) { return false; }

	// Nobody would ever be able to use this
	if (Flags == EAINavMovementFlag::NAV_FLAG_NONE || EnumHasAnyFlags(Flags, EAINavMovementFlag::NAV_FLAG_DISABLED)) { return false; }

	if (!AIFLIGHT_IsFinitePoint(AIFLIGHT_ToFlightPoint(StartLoc)) || !AIFLIGHT_IsFinitePoint(AIFLIGHT_ToFlightPoint(EndLoc))) { return false; }

	const uint32_t NewLinkId = ActiveFlightNav->NextLinkId;

	if (!ActiveFlightNav->Graph.AddLink(NewLinkId, StartLoc, EndLoc, static_cast<unsigned int>(Flags), bBiDirectional)) { return false; }

	ActiveFlightNav->NextLinkId++;

	OutHandle.LinkId = NewLinkId;
	OutHandle.Generation = CurrentFlightNavGeneration;
	return true;
}

bool AIFLIGHT_RemoveDynamicLink(FlightLinkHandle& LinkToRemove)
{
	const bool bRemoved = LinkToRemove.IsValid() && ActiveFlightNav->Graph.RemoveLink(LinkToRemove.LinkId);

	LinkToRemove.Invalidate();

	return bRemoved;
}

FlightBlockerHandle AIFLIGHT_AddBlockingEdict(const edict_t* Entity, EAINavMovementFlag Flags)
{
	return AIFLIGHT_AddBlockingEdict(Entity, Vector(0.0f, 0.0f, 0.0f), Flags, Flags);
}

FlightBlockerHandle AIFLIGHT_AddBlockingEdict(const edict_t* Entity, const Vector& ForwardDirection, EAINavMovementFlag ForwardFlags, EAINavMovementFlag BackwardFlags)
{
	if (!ActiveFlightNav || !UTIL_IsEdictActive(Entity)) { return {}; }

	// Find out which portals it's blocking
	FlightBlocker Blocker{};
	Blocker.ForwardDirection = AIFLIGHT_ToFlightPoint(ForwardDirection);
	Blocker.ForwardFlags = static_cast<unsigned int>(ForwardFlags);
	Blocker.BackwardFlags = static_cast<unsigned int>(BackwardFlags);
	if (!ActiveFlightNav->ReadBlocker(*Entity, Blocker)) { return {}; }

	auto& Blockers = ActiveFlightNav->Blockers;

	// See if we already know about this entity, in which case we just need to update it
	const auto Existing = std::find_if(Blockers.begin(), Blockers.end(), [&](const auto& Entry)
	{
		return Entry.second.EdictAddress == Blocker.EdictAddress && Entry.second.SerialNumber == Blocker.SerialNumber;
	});

	const bool bNewObstacle = Existing == Blockers.end();
	const auto ObstacleId = bNewObstacle ? ActiveFlightNav->NextObstacleId : Existing->first;

	// We've run out of IDs, which should never happen in practice
	if (ObstacleId == 0) { return {}; }

	// If the entity has moved, then the portals it used to block need updating as well as the ones it's blocking now
	std::vector<int> Affected;
	if (!bNewObstacle)
	{
		const auto& Previous = Existing->second.AffectedPortals;
		std::set_union(Previous.begin(), Previous.end(), Blocker.AffectedPortals.begin(), Blocker.AffectedPortals.end(),
			std::back_inserter(Affected));
	}
	else
	{
		Affected = Blocker.AffectedPortals;
	}

	Blockers[ObstacleId] = std::move(Blocker);
	ActiveFlightNav->RefreshPortalFlags(Affected);

	if (bNewObstacle)
	{
		ActiveFlightNav->NextObstacleId++;
	}

	return {ObstacleId, CurrentFlightNavGeneration};
}

bool AIFLIGHT_RemoveBlockingEdict(FlightBlockerHandle& ObstacleToRemove)
{
	if (!ObstacleToRemove.IsValid()) { return false; }

	auto& Blockers = ActiveFlightNav->Blockers;
	const auto Existing = Blockers.find(ObstacleToRemove.ObstacleId);

	// Take the list of portals before removing the blocker, so that we can update them without it
	const auto Affected = std::move(Existing->second.AffectedPortals);
	Blockers.erase(Existing);
	ActiveFlightNav->RefreshPortalFlags(Affected);
	ObstacleToRemove.Invalidate();

	return true;
}

bool AIFLIGHT_GetObjectCrossing(const edict_t* Entity, FlightCrossing& OutCrossing)
{
	OutCrossing = FlightCrossing();

	if (!ActiveFlightNav || !UTIL_IsEdictActive(Entity)) { return false; }

	// Not actually blocking anything, but this tells us which portals and cells it covers
	FlightBlocker Blocker{};
	if (!ActiveFlightNav->ReadBlocker(*Entity, Blocker)) { return false; }

	const auto& Graph = ActiveFlightNav->Graph;

	// One way of going through the brush, and how much open space there is on either side of it
	struct CrossingOption
	{
		FlightPoint Direction;

		// The first is the side you come out of when going in Direction, and the second is the side you come in from
		double OpenArea[2] = {0, 0};
		double LargestOpening[2] = {0, 0};
		FlightPoint SidePoint[2] = {};

		explicit CrossingOption(const FlightPoint& Direction)
			: Direction(Direction)
		{
		}
	};

	std::vector<CrossingOption> Options;

	// The portals on the outside of the brush are the parts which aren't up against a wall, so they show us which ways you can go through it
	for (const int PortalIndex : Blocker.AffectedPortals)
	{
		const FlightPortal& Portal = Graph.Portals[PortalIndex];
		const bool bFirstInside = Blocker.CoveredCells.count(Portal.Cells[0]) > 0;
		const bool bSecondInside = Blocker.CoveredCells.count(Portal.Cells[1]) > 0;

		if (Portal.Opening.empty() || bFirstInside == bSecondInside) { continue; }

		// The normal points towards the first cell, so flip it if that's the one inside the brush
		const FlightPoint Outwards = (bFirstInside)
			? AIFLIGHT_GetReversed(Portal.Normal)
			: Portal.Normal;

		const FlightPoint AreaNormal = AIFLIGHT_GetPolygonAreaNormal(Portal.Opening);
		const double Area = std::sqrt(AIFLIGHT_DotProduct(AreaNormal, AreaNormal)) * 0.5;

		// See if we already have something on this side, or on the opposite one
		auto Option = std::find_if(Options.begin(), Options.end(), [&](const CrossingOption& ThisOption)
		{
			return std::abs(AIFLIGHT_DotProduct(ThisOption.Direction, Outwards)) > kSameDirectionAlignment;
		});

		if (Option == Options.end())
		{
			Option = Options.insert(Options.end(), CrossingOption(Outwards));
		}

		const int Side = (AIFLIGHT_DotProduct(Option->Direction, Outwards) > 0) ? 0 : 1;
		Option->OpenArea[Side] += Area;

		// Use the largest opening for the point on each side. It has to be one for the smallest hull, so that there's space for anyone
		if (Graph.Cells[Portal.Cells[0]].Hull == MAX_MAP_HULLS - 1 && Area > Option->LargestOpening[Side])
		{
			Option->LargestOpening[Side] = Area;
			Option->SidePoint[Side] = AIFLIGHT_AddScaled(Portal.Center, Outwards, 1.0);
		}
	}

	// To go through something you need space on both sides of it, so use whichever way has the most
	const CrossingOption* BestOption = nullptr;
	double BestArea = 0;

	for (const CrossingOption& Option : Options)
	{
		if (Option.LargestOpening[0] <= 0 || Option.LargestOpening[1] <= 0) { continue; }

		const double Area = std::min(Option.OpenArea[0], Option.OpenArea[1]);

		if (Area > BestArea)
		{
			BestArea = Area;
			BestOption = &Option;
		}
	}

	if (!BestOption) { return false; }

	OutCrossing.Direction = AIFLIGHT_ToVector(BestOption->Direction);
	OutCrossing.EndPoint = AIFLIGHT_ToVector(BestOption->SidePoint[0]);
	OutCrossing.StartPoint = AIFLIGHT_ToVector(BestOption->SidePoint[1]);
	return true;
}

uint32_t AIFLIGHT_GetObstacleRevision()
{
	return ActiveFlightNav ? ActiveFlightNav->Graph.ObstacleRevision : 0;
}

bool AIFLIGHT_LoadNavMesh(const char* MapName, AIFlightDynamicBrushFilter ExtraDynamicBrush)
{
	// Always clear the old map first, even if the new one fails to load
	AIFLIGHT_UnloadNavMesh();

	CurrentFlightNavGeneration = AIMESH_GetNavMeshGeneration();

	if (!MapName || !*MapName) { return false; }

	// Find the map file, which will be closed automatically when we leave this function
	const std::string BSPPath = std::string(getModDirectory()) + "/maps/" + MapName + ".bsp";
	std::unique_ptr<FILE, decltype(&fclose)> BSPFile(fopen(BSPPath.c_str(), "rb"), fclose);

	if (!BSPFile) { return false; }

	// Jump to the end to find out how big the file is, then read all of it into memory
	if (fseek(BSPFile.get(), 0, SEEK_END) != 0) { return AIFLIGHT_ReportLoadError(MapName, "Could not seek in BSP."); }

	const long FileSize = ftell(BSPFile.get());
	if (FileSize <= 0 || FileSize > 512 * 1024 * 1024) { return AIFLIGHT_ReportLoadError(MapName, "Empty or oversized BSP."); }

	rewind(BSPFile.get());
	std::vector<::byte> BSPBytes(static_cast<size_t>(FileSize));
	if (fread(BSPBytes.data(), 1, BSPBytes.size(), BSPFile.get()) != BSPBytes.size()) { return AIFLIGHT_ReportLoadError(MapName, "Incomplete BSP file read."); }

	// Pick out the parts of the file that we need. Everything goes into NewNav, which is only made active if there are no problems.
	std::array<BSPLumpView, kBSPLumpCount> Lumps;
	std::unique_ptr<FlightNavigation> NewNav(new FlightNavigation);
	std::vector<FlightBSPEntity> Entities;
	if (!AIFLIGHT_GetBSPLumps({BSPBytes.data(), BSPBytes.size()}, Lumps)) { return AIFLIGHT_ReportLoadError(MapName, "Invalid GoldSrc BSP30 header or lump offsets."); }
	if (!AIFLIGHT_ReadClipTree(Lumps[kPlaneLump], Lumps[kClipnodeLump], NewNav->Tree) || !AIFLIGHT_ReadBSPEntities(Lumps[kEntityLump], Entities)) { return AIFLIGHT_ReportLoadError(MapName, "Invalid BSP clipnodes, planes, or entities."); }

	// Read the brush models. The first is the world itself, and the rest belong to brush entities.
	const auto ModelData = Lumps[kModelLump];
	if (ModelData.Size % sizeof(dmodel_t) != 0) { return AIFLIGHT_ReportLoadError(MapName, "Invalid BSP model lump."); }

	NewNav->Models.resize(ModelData.Size / sizeof(dmodel_t));
	for (size_t Index = 0; Index < NewNav->Models.size(); Index++)
	{
		ModelData.Read(Index, NewNav->Models[Index]);
	}

	// Now make a list of all the brushes to build the graph from
	struct FlightBrush
	{
		dmodel_t Model;
		Vector Origin;
		bool bSealing;
	};

	std::vector<FlightBrush> Brushes;

	// Adds a model to the list. Returns false if there's something wrong with it.
	const auto AddBrush = [&](unsigned int ModelIndex, const Vector& Origin, bool bSealing)
	{
		if (ModelIndex >= NewNav->Models.size() || !AIFLIGHT_HasValidBounds(NewNav->Models[ModelIndex])) { return false; }

		Brushes.push_back({NewNav->Models[ModelIndex], Origin, bSealing});
		return true;
	};

	// The world always has to come first
	if (!AddBrush(0, Vector(0, 0, 0), false)) { return AIFLIGHT_ReportLoadError(MapName, "Invalid BSP world model."); }

	// Then add any entities which can block the way
	for (const auto& EntityData : Entities)
	{
		const auto ModelName = AIFLIGHT_GetEntityField(EntityData, "model");

		// Ignore anything which isn't a brush
		if (ModelName.empty() || ModelName.front() != '*') { continue; }

		const auto Classname = AIFLIGHT_ToLowercase(AIFLIGHT_GetEntityField(EntityData, "classname"));

		// Ignore any brushes that bots can go through, or which can move but aren't the type to seal off a route
		const bool bSealing = AIFLIGHT_IsSealingBrush(EntityData, Classname);
		if (!bSealing && !AIFLIGHT_IsBlockingBrush(EntityData, Classname, ExtraDynamicBrush)) { continue; }

		// Get the model number from the name, by skipping the asterisk
		unsigned int ModelIndex = 0;
		std::istringstream Number(ModelName.substr(1));
		if (!(Number >> ModelIndex) || ModelIndex == 0) { continue; }

		const Vector Origin = AIFLIGHT_GetBrushOrigin(EntityData);
		if (!AddBrush(ModelIndex, Origin, bSealing)) { return AIFLIGHT_ReportLoadError(MapName, "Invalid BSP brush model."); }

		// Some doors start open and seal off a route when triggered, so split the graph there as well
		Vector OpenOffset;
		if (bSealing && AIFLIGHT_GetDoorOpenOffset(EntityData, Classname, NewNav->Models[ModelIndex], OpenOffset))
		{
			AddBrush(ModelIndex, Origin + OpenOffset, true);
		}
	}

	// Create the cells and portals for each hull. This is the slow part, but it only happens once when the map loads.
	for (int HullIndex = 1; HullIndex < MAX_MAP_HULLS; HullIndex++)
	{
		std::vector<FlightModel> Models;
		Models.reserve(Brushes.size());
		for (const auto& Brush : Brushes)
		{
			Models.push_back(AIFLIGHT_MakeFlightModel(Brush.Model, Brush.Origin, HullIndex));
			Models.back().bSealing = Brush.bSealing;
		}

		if (!FlightTree(NewNav->Tree, Models, NewNav->Graph, HullIndex).Build()) { return AIFLIGHT_ReportLoadError(MapName, "Invalid or overly complex flight navigation graph."); }

		// Hold on to everything which is permanently solid, so that we can check how far things are from the floor
		FlightSolids& HullSolids = NewNav->Graph.Solids[HullIndex];
		std::copy_if(Models.begin(), Models.end(), std::back_inserter(HullSolids.Models), [](const FlightModel& Model)
		{
			return !Model.bSealing;
		});

		HullSolids.BrushIndex.Build(HullSolids.Models, 1, [](const FlightModel&)
		{
			return 1U;
		});
	}

	// Finally, make it possible to look up cells and portals by location. Portals between two hulls are listed under both.
	auto& Graph = NewNav->Graph;
	Graph.ClipTree = &NewNav->Tree;
	Graph.CellIndex.Build(Graph.Cells, 0, [](const FlightCell& Cell)
	{
		return AIFLIGHT_GetHullMask(Cell.Hull);
	});

	Graph.PortalIndex.Build(Graph.Portals, 0, [&](const FlightPortal& Portal)
	{
		return AIFLIGHT_GetHullMask(Graph.Cells[Portal.Cells[0]].Hull) | AIFLIGHT_GetHullMask(Graph.Cells[Portal.Cells[1]].Hull);
	});

	Graph.PlacePathPoints();

	ActiveFlightNav = std::move(NewNav);
	return true;
}

bool AIFLIGHT_FindPath(const Vector& FromLocation, const Vector& ToLocation, const NavAgentProfile& Profile, float MaxShortfall, std::vector<FlightPathNode>& OutPoints)
{
	const auto Start = AIFLIGHT_ToFlightPoint(FromLocation);
	const auto End = AIFLIGHT_ToFlightPoint(ToLocation);
	OutPoints.clear();

	// Stay standing wherever possible, and only crouch if there's no other way
	const int PreferredHull = Profile.AgentStandHullIndex;
	const int FallbackHull = Profile.AgentCrouchHullIndex;

	if (!AIFLIGHT_IsQueryValid(Start, End, PreferredHull, FallbackHull, MaxShortfall)) { return false; }

	const FlightPortalFilter Filter{Profile.Filters.getIncludeFlags(), Profile.Filters.getExcludeFlags()};
	return ActiveFlightNav->Graph.FindPath(Start, End, PreferredHull, FallbackHull, MaxShortfall, Filter, OutPoints);
}

bool AIFLIGHT_FindNearestOpenPoint(const Vector& Location, const NavAgentProfile& Profile, float MaxDistance, Vector& OutLocation)
{
	FlightPoint Point = AIFLIGHT_ToFlightPoint(Location);
	const int PreferredHull = Profile.AgentStandHullIndex;
	const int FallbackHull = Profile.AgentCrouchHullIndex;

	if (!AIFLIGHT_IsQueryValid(Point, Point, PreferredHull, FallbackHull, MaxDistance)) { return false; }
	if (!ActiveFlightNav->Graph.MoveToNearestOpenPoint(Point, PreferredHull, FallbackHull)) { return false; }

	const Vector NearestPoint = AIFLIGHT_ToVector(Point);

	if (vDist3DSq(Location, NearestPoint) > sqrf(MaxDistance)) { return false; }

	OutLocation = NearestPoint;
	return true;
}

bool AIFLIGHT_IsPointReachable(const Vector& FromLocation, const Vector& ToLocation, const NavAgentProfile& Profile, float MaxShortfall)
{
	const auto Start = AIFLIGHT_ToFlightPoint(FromLocation);
	const auto End = AIFLIGHT_ToFlightPoint(ToLocation);
	const int PreferredHull = Profile.AgentStandHullIndex;
	const int FallbackHull = Profile.AgentCrouchHullIndex;
	const FlightPortalFilter Filter{Profile.Filters.getIncludeFlags(), Profile.Filters.getExcludeFlags()};
	return AIFLIGHT_IsQueryValid(Start, End, PreferredHull, FallbackHull, MaxShortfall)
		&& ActiveFlightNav->Graph.IsPointReachable(Start, End, PreferredHull, FallbackHull, MaxShortfall, Filter);
}
