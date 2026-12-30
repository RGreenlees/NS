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
#include <sstream>
#include <string>
#include <utility>
#include "AvHAIHelper.h"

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
//  - Paths are found with an A* search through the portals (FlightGraph::FindPath), then straightened out by skipping
//    any points which aren't needed (FlightGraph::ShortcutPath).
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
	bool ClipSegment(FlightPoint Start, FlightPoint End, double& OutEnter, double& OutExit) const
	{
		// Start with the whole line, and trim it down using each plane
		OutEnter = 0;
		OutExit = 1;
		for (const auto& Plane : Planes)
		{
			const auto From = Plane.Distance(Start) + kGeometryEpsilon;
			const auto To = Plane.Distance(End) + kGeometryEpsilon;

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
	// Middle of the opening, which paths will go through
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

	// Combined flags of everything currently blocking this portal (e.g. NAV_FLAG_WELD). Zero if nothing is
	unsigned int ObstacleFlags = 0;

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

// Determines which portals can be used, based on the movement flags of the agent.
struct FlightPortalFilter
{
	// The portal can only have flags which are in this list
	unsigned int IncludeFlags = 0;

	// The portal can't have any flags which are in this list
	unsigned int ExcludeFlags = 0;

	// Returns true if an agent with these flags can use the portal right now. Nobody can use a disabled portal.
	bool Allows(const FlightPortal& Portal) const
	{
		const unsigned int RequiredFlags = Portal.MovementFlag | Portal.ObstacleFlags;
		return (RequiredFlags & IncludeFlags) == RequiredFlags
			&& (RequiredFlags & ExcludeFlags) == 0
			&& (RequiredFlags & static_cast<unsigned int>(EAINavMovementFlag::NAV_FLAG_DISABLED)) == 0;
	}
};

// A point along the path, and the cell it belongs to.
struct FlightWaypoint
{
	FlightPoint Position;
	int Cell;
};

// Converts a hull index to a bit, so several hulls can be combined in one value.
constexpr unsigned int AIFLIGHT_GetHullMask(int Hull)
{
	return 1U << Hull;
}

// All cells and portals for the map, and the path finding which uses them.
struct FlightGraph
{
	std::vector<FlightCell> Cells;
	std::vector<FlightPortal> Portals;

	// For finding cells by location
	FlightBoundsIndex CellIndex;

	// For finding portals by location
	FlightBoundsIndex PortalIndex;

	// Goes up whenever a portal is blocked or unblocked, so that bots know to check their path again
	uint32_t ObstacleRevision = 0;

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

	// Blocks or unblocks a portal. Use zero to unblock it.
	void SetObstacleFlags(int PortalId, unsigned int Flags)
	{
		auto& Portal = Portals[PortalId];
		if (Portal.ObstacleFlags != Flags)
		{
			const bool bAllowed = ComponentFilter.Allows(Portal);
			Portal.ObstacleFlags = Flags;
			ObstacleRevision++;

			// Whether bots can get from one side to the other has changed, so what we know about these areas is out of date
			if (bAllowed != ComponentFilter.Allows(Portal))
			{
				InvalidateConnection(Portal.Cells[0], Portal.Cells[1]);
			}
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

	// Finds a path between two points. See AIFLIGHT_FindPath.
	// PreferredHull is used wherever possible (usually standing), and FallbackHull only where it's needed (usually crouching).
	bool FindPath(FlightPoint Start, FlightPoint End, int PreferredHull, int FallbackHull, double MaxShortfall, const FlightPortalFilter& Filter, std::vector<FlightPathNode>& OutPoints) const;

	// Checks if there is a path between two points, without the cost of finding it. See AIFLIGHT_IsPointReachable.
	bool IsPointReachable(FlightPoint Start, FlightPoint End, int PreferredHull, int FallbackHull, double MaxShortfall, const FlightPortalFilter& Filter) const;

private:
	// Marks a group of cells which can all be reached from each other. Every cell in the group shares the same one, so checking
	// if two cells are connected is just a case of checking if they have the same Component.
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

	// Clears all groups if they were worked out for different movement flags.
	void SetComponentFilter(const FlightPortalFilter& Filter) const;

	// Marks the groups on both sides of a portal as out of date.
	void InvalidateConnection(int CellA, int CellB);

	// Returns the group that a cell belongs to, working it out if necessary.
	const Component* GetComponent(int Cell, unsigned int Hulls) const;

	// Returns true if it's possible to get from one cell to the other.
	bool ShareComponent(int CellA, int CellB, unsigned int Hulls) const
	{
		if (CellA == CellB) { return true; }

		const auto* Label = GetComponent(CellA, Hulls);
		const auto& Labels = Components[Hulls];
		return CellB < int(Labels.size()) && Labels[CellB].get() == Label;
	}

	// Makes sure that a point is somewhere the bot can actually be, moving it if not. SnappedCell is the cell it was moved to,
	// or -1 if it didn't have to move.
	bool ResolveEndpoint(FlightPoint& Point, int PreferredHull, unsigned int Hulls, int& SnappedCell) const;

	// Moves a point to the nearest place inside any cell. Returns the cell, or -1 if none could be found.
	int SnapEndpoint(FlightPoint& Point, int PreferredHull, unsigned int Hulls) const;

	// Straightens out a path by removing any points which can be skipped.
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

// Paths from the A* search go through the middle of every portal, so they zig-zag even through open areas.
// This finds which points can be skipped, by checking where the bot could fly in a straight line instead.
void FlightGraph::ShortcutPath(std::vector<FlightWaypoint>& Path, const FlightPortalFilter& Filter) const
{
	if (Path.size() < 3) { return; }

	// Remembers where along the line we last entered a cell, so that we don't keep checking the same ones.
	// Query is which line it was for, which saves having to clear the whole list for each new line.
	struct FlightCellVisit
	{
		size_t Query;
		double Enter;
	};

	// The part of the line which is inside a cell, where 0 is the start of the line and 1 is the end
	struct FlightCellSpan
	{
		int Cell;
		double Enter;
		double Exit;
	};

	std::vector<FlightCellVisit> CellVisits(Cells.size());
	std::vector<FlightCellSpan> PendingSpans;
	size_t CurrentQuery = 0;
	const int Hull = Cells[Path.front().Cell].Hull;

	// Returns true if there is nothing in the way of a straight line between two points. Starts from the first cell, and follows
	// the line through each portal it crosses until it reaches the last one.
	const auto CanFlyDirect = [&](const FlightWaypoint& From, const FlightWaypoint& To)
	{
		// Cells are convex, so nothing can be in the way if both points are in the same one
		if (From.Cell == To.Cell) { return true; }

		CurrentQuery++;
		PendingSpans.clear();
		double StartEnter;
		double StartExit;
		if (!Cells[From.Cell].ClipSegment(From.Position, To.Position, StartEnter, StartExit)) { return false; }

		PendingSpans.push_back({From.Cell, StartEnter, StartExit});
		CellVisits[From.Cell] = {CurrentQuery, 0};

		// Cover the segment in order through portal-linked cells. A mere edge or point contact
		// between cells cannot connect two spans.
		for (size_t i = 0; i < PendingSpans.size(); i++)
		{
			const auto ThisSpan = PendingSpans[i];

			// We've made it all the way to the end of the line
			if (ThisSpan.Cell == To.Cell && ThisSpan.Exit == 1) { return true; }

			for (const auto ExitIndex : Cells[ThisSpan.Cell].Exits)
			{
				const auto& Portal = Portals[ExitIndex / 2];
				const int Neighbor = Portal.Cells[1 - ExitIndex % 2];

				// Don't change hulls part-way along, or go through anything that's blocked
				if (Cells[Neighbor].Hull != Hull || !Filter.Allows(Portal)) { continue; }

				auto& NeighborVisit = CellVisits[Neighbor];

				// We've already reached this cell, and at least as early on
				if (NeighborVisit.Query == CurrentQuery && NeighborVisit.Enter <= ThisSpan.Enter) { continue; }

				double CellEnter;
				double CellExit;
				if (!Cells[Neighbor].ClipSegment(From.Position, To.Position, CellEnter, CellExit)) { continue; }

				// The line has to be in both cells at the same time to go from one to the other
				const auto SpanEnter = std::max(ThisSpan.Enter, CellEnter);
				if (SpanEnter > std::min(ThisSpan.Exit, CellExit) || (NeighborVisit.Query == CurrentQuery && NeighborVisit.Enter <= SpanEnter)) { continue; }

				// It also has to go through the actual opening between them
				if (!Portal.CrossesInterior(From.Position, To.Position)) { continue; }

				NeighborVisit = {CurrentQuery, SpanEnter};
				PendingSpans.push_back({Neighbor, SpanEnter, CellExit});
			}
		}

		return false;
	};

	// Try the best case first, which is going straight from start to finish
	if (CanFlyDirect(Path.front(), Path.back()))
	{
		Path.erase(Path.begin() + 1, Path.end() - 1);
		return;
	}

	// Find the shortest subsequence of the A* waypoints that can be joined by straight segments.
	const auto LastWaypoint = Path.size() - 1;

	// The shortest distance found from each point to the end of the path
	std::vector<double> RemainingDistances(Path.size());

	// Which point to go to next from each point to get that distance
	std::vector<size_t> NextWaypoints(LastWaypoint);
	const auto GetPathDistance = [&](size_t FirstIndex, size_t SecondIndex)
	{
		return std::sqrt(AIFLIGHT_DistanceSquared(Path[FirstIndex].Position, Path[SecondIndex].Position));
	};

	// Work backwards from the end, so that by the time we get to each point we already know the best route from all of those after it
	for (size_t From = LastWaypoint; From-- > 0;)
	{
		// We can always just go to the next point, as we know that's clear
		NextWaypoints[From] = From + 1;
		RemainingDistances[From] = GetPathDistance(From, From + 1) + RemainingDistances[From + 1];

		// See if skipping ahead is any shorter. The first point doesn't need to check the last one, as we've already tried that above.
		for (size_t To = From == 0 ? LastWaypoint - 1 : LastWaypoint; To > From + 1; --To)
		{
			const double Distance = GetPathDistance(From, To) + RemainingDistances[To];

			// Check the distance first, as checking if the line is clear is much slower
			if (Distance > RemainingDistances[From] || (Distance == RemainingDistances[From] && To < NextWaypoints[From])) { continue; }
			if (!CanFlyDirect(Path[From], Path[To])) { continue; }

			RemainingDistances[From] = Distance;
			NextWaypoints[From] = To;

			// Nothing can beat going straight to the end
			if (To == LastWaypoint) { break; }
		}
	}

	// Follow the route we found, moving the points we're keeping to the front of the list and then dropping the rest
	size_t NumWaypoints = 1;
	for (size_t i = NextWaypoints[0];; i = NextWaypoints[i])
	{
		Path[NumWaypoints++] = Path[i];
		if (i == LastWaypoint) { break; }
	}

	Path.resize(NumWaypoints);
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

			// Skip if the portal is blocked, it leads to a hull we aren't using, or that cell has already been labelled
			if (!ComponentFilter.Allows(Portal) || !(AIFLIGHT_GetHullMask(Cells[Next].Hull) & Hulls)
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
				&& ShareComponent(StartCell, EndCell, Hulls);
		});
	});
}

bool FlightGraph::FindPath(FlightPoint Start, FlightPoint End, int PreferredHull, int FallbackHull, double MaxShortfall, const FlightPortalFilter& Filter, std::vector<FlightPathNode>& OutPoints) const
{
	SetComponentFilter(Filter);

	// Costs are compared by the first value, and the second is only used if those are equal. This means we'll always prefer to crouch
	// as little as possible, even if that makes the path longer.
	using FlightCost = std::pair<double, double>; // Fallback distance, then total distance.
	using FlightQueueEntry = std::pair<FlightCost, int>;
	constexpr double Infinity = std::numeric_limits<double>::infinity();
	const unsigned int Hulls = AIFLIGHT_GetHullMask(PreferredHull) | AIFLIGHT_GetHullMask(FallbackHull);
	const auto IsHullAllowed = [&](int Hull)
	{
		return (AIFLIGHT_GetHullMask(Hull) & Hulls) != 0;
	};

	// Adds the distance travelled through a cell to the cost of a path
	const auto ExtendCost = [&](FlightCost NewCost, double Distance, int Cell)
	{
		if (Cells[Cell].Hull != PreferredHull)
		{
			NewCost.first += Distance;
		}

		NewCost.second += Distance;
		return NewCost;
	};

	// Each directed portal is a state. Also seed every allowed cell that contains the start.
	const int FirstStartState = 2 * int(Portals.size());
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
			return ShareComponent(StartCell, CellIndex, Hulls);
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
			return ShareComponent(StartCell, Goal.Index, Hulls);
		});
	});

	StartCells.erase(FirstUnusedStart, StartCells.end());

	// Goals have to be in order so they can be looked up quickly during the search
	std::sort(StartCells.begin(), StartCells.end());
	std::sort(Goals.begin(), Goals.end(), [](const GoalCell& GoalA, const GoalCell& GoalB)
	{
		return GoalA.Index < GoalB.Index;
	});

	const double GoalRadius = std::sqrt(BestGap);

	// Returns where the bot would be in this state. This is the middle of the portal, unless it hasn't gone through one yet.
	const auto GetStatePosition = [&](int State)
	{
		return State >= FirstStartState ? Start : Portals[State / 2].Center;
	};

	// Returns the cell that the bot would be in, which is the one on the far side of the portal
	const auto GetStateCell = [&](int State)
	{
		return State >= FirstStartState ? StartCells[State - FirstStartState] : Portals[State / 2].Cells[1 - State % 2];
	};

	// Estimates the total cost of a path going through this point, by adding the straight line distance to the end
	const auto GetPriority = [&](FlightCost NewCost, FlightPoint Point)
	{
		NewCost.second += std::sqrt(AIFLIGHT_DistanceSquared(Point, End));
		return NewCost;
	};

	// The lowest cost found so far to get to each state
	std::vector<FlightCost> StateCosts(FirstStartState + StartCells.size(), {Infinity, Infinity});

	// Which state we came from to get that cost, so we can trace the path back afterwards
	std::vector<int> PreviousStates(StateCosts.size(), -1);

	// States which still need to be looked at, with the lowest estimated cost first
	std::priority_queue<FlightQueueEntry, std::vector<FlightQueueEntry>, std::greater<FlightQueueEntry>> OpenList;
	for (int State = FirstStartState; State < int(StateCosts.size()); State++)
	{
		StateCosts[State] = {0, 0};
		OpenList.emplace(GetPriority(StateCosts[State], Start), State);
	}

	// The best way of getting to a goal so far
	int BestState = -1;
	FlightPoint BestPoint{};
	FlightCost BestCost{Infinity, Infinity};

	// Keep looking at the most promising state, until there are none left or none which could beat what we have
	while (!OpenList.empty())
	{
		const auto Estimate = OpenList.top().first;
		const int State = OpenList.top().second;
		OpenList.pop();
		if (BestState >= 0)
		{
			// Every candidate lies within GoalRadius of End. Subtract that radius from
			// the current heuristic to bound the remaining distance to even a partial goal.
			const FlightCost LowerBound{Estimate.first, Estimate.second - GoalRadius - kGeometryEpsilon};
			if (BestGap == 0 ? Estimate >= BestCost : LowerBound > BestCost) { break; }
		}

		const FlightPoint Position = GetStatePosition(State);

		// We've found a better way of getting here since this was added to the list, so ignore the old one
		if (Estimate > GetPriority(StateCosts[State], Position)) { continue; }

		const int Cell = GetStateCell(State);

		// Check if we've reached one of the goal cells
		const auto Goal = std::lower_bound(Goals.begin(), Goals.end(), Cell, [](const GoalCell& GoalCellData, int CellIndex)
		{
			return GoalCellData.Index < CellIndex;
		});

		if (Goal != Goals.end() && Goal->Index == Cell)
		{
			// Include the distance from here to the goal, as there could be a shorter path which enters somewhere else
			const auto GoalCost = ExtendCost(StateCosts[State], std::sqrt(AIFLIGHT_DistanceSquared(Position, Goal->Position)), Cell);
			if (GoalCost < BestCost)
			{
				BestCost = GoalCost;
				BestPoint = Goal->Position;
				BestState = State;
			}
		}

		// Look at everywhere we can get to from this cell
		for (const auto NextState : Cells[Cell].Exits)
		{
			if (!IsHullAllowed(Cells[GetStateCell(NextState)].Hull) || !Filter.Allows(Portals[NextState / 2])) { continue; }

			const FlightPoint Waypoint = GetStatePosition(NextState);
			const auto NewCost = ExtendCost(StateCosts[State], std::sqrt(AIFLIGHT_DistanceSquared(Position, Waypoint)), Cell);

			// We already have a way of getting there which is at least as good
			if (NewCost >= StateCosts[NextState]) { continue; }

			StateCosts[NextState] = NewCost;
			PreviousStates[NextState] = State;
			OpenList.emplace(GetPriority(NewCost, Waypoint), NextState);
		}
	}

	if (BestState < 0) { return false; }

	// Follow the path back from the goal to the start, then flip it to be the right way round
	std::vector<int> PathStates;
	for (int State = BestState; State >= 0; State = PreviousStates[State])
	{
		PathStates.push_back(State);
	}

	std::reverse(PathStates.begin(), PathStates.end());

	// Turn it into a list of points. The path is split into runs which each use a single hull, and each run is straightened out separately
	// as the bot has to go through the exact points where it changes between standing and crouching.
	std::vector<FlightWaypoint> CurrentRun{{Start, GetStateCell(PathStates.front())}};

	Vector CurrentFromPosition = AIFLIGHT_ToVector(Start);

	// Straightens out the current run, and adds it to the results
	const auto AppendRun = [&]
	{
		ShortcutPath(CurrentRun, Filter);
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

	for (size_t i = 1; i < PathStates.size(); i++)
	{
		const int CellBefore = GetStateCell(PathStates[i - 1]);
		const int CellAfter = GetStateCell(PathStates[i]);
		const auto Crossing = GetStatePosition(PathStates[i]);

		// We change hulls here, so finish the current run and start a new one from the same place
		if (Cells[CellBefore].Hull != Cells[CellAfter].Hull)
		{
			CurrentRun.push_back({Crossing, CellBefore});
			AppendRun();
			CurrentRun.clear();
		}

		CurrentRun.push_back({Crossing, CellAfter});
	}

	// Finish with the goal itself
	CurrentRun.push_back({BestPoint, GetStateCell(BestState)});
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

	// The movement flags which bots need to get past this
	unsigned int Flags = 0;

	// Portals which this is in the way of, in order from lowest to highest
	std::vector<int> AffectedPortals;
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
		unsigned int Flags = 0;
		for (const auto& Entry : Blockers)
		{
			const auto& Blocker = Entry.second;
			if (std::binary_search(Blocker.AffectedPortals.begin(), Blocker.AffectedPortals.end(), Id))
			{
				Flags |= Blocker.Flags;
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

void AIFLIGHT_UnloadNavMesh()
{
	ActiveFlightNav.reset();
}

FlightBlockerHandle AIFLIGHT_AddBlockingEdict(const edict_t* Entity, EAINavMovementFlag Flags)
{
	if (!ActiveFlightNav || !UTIL_IsEdictActive(Entity)) { return {}; }

	// Find out which portals it's blocking
	FlightBlocker Blocker{};
	Blocker.Flags = static_cast<unsigned int>(Flags);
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
	}

	// Finally, make it possible to look up cells and portals by location. Portals between two hulls are listed under both.
	auto& Graph = NewNav->Graph;
	Graph.CellIndex.Build(Graph.Cells, 0, [](const FlightCell& Cell)
	{
		return AIFLIGHT_GetHullMask(Cell.Hull);
	});

	Graph.PortalIndex.Build(Graph.Portals, 0, [&](const FlightPortal& Portal)
	{
		return AIFLIGHT_GetHullMask(Graph.Cells[Portal.Cells[0]].Hull) | AIFLIGHT_GetHullMask(Graph.Cells[Portal.Cells[1]].Hull);
	});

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
