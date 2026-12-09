//
// AvHAIFlightNav.cpp
//
// This is an AI-generated section for developing a 3D pathfinding system using the map's clipnodes
//

#include "AvHAIFlightNav.h"

#include <common/com_model.h>
#include "AvHConstants.h"
#include <dlls/enginecallback.h>

#undef min
#undef max

#include <algorithm>
#include <array>
#include <cmath>
#include <cstdio>
#include <cstring>
#include <functional>
#include <limits>
#include <map>
#include <memory>
#include <queue>
#include <sstream>
#include <string>
#include <utility>

namespace
{
constexpr int BSPVersion = 30;
constexpr size_t BSPLumpCount = 15;
constexpr size_t EntityLump = 0;
constexpr size_t PlaneLump = 1;
constexpr size_t ClipnodeLump = 9;
constexpr size_t ModelLump = 14;

bool ReportLoadError(const char* MapName, const char* Message)
{
	if (g_engfuncs.pfnAlertMessage)
	{
		char Format[] = "Could not load flight navigation for %s: %s\n";
		ALERT(at_console, Format, MapName, Message);
	}
	return false;
}

template <class T> T Clamp(T Value, T Minimum, T Maximum)
{
	return std::max(Minimum, std::min(Maximum, Value));
}

struct BSPLumpView
{
	const ::byte* data;
	size_t size;

	BSPLumpView Slice(size_t Offset, size_t Length) const
	{
		if (Offset > size || Length > size - Offset)
		{
			return {nullptr, 0};
		}
		return {data + Offset, Length};
	}

	template <class T> bool Read(size_t Index, T& Value) const
	{
		if (Index >= size / sizeof(T))
		{
			return false;
		}
		std::memcpy(&Value, data + Index * sizeof(T), sizeof(T));
		return true;
	}
};

bool GetBSPLumps(BSPLumpView BSP, std::array<BSPLumpView, BSPLumpCount>& Lumps)
{
	struct BSPLump
	{
		int Offset, Length;
	};
	int Version;
	if (!BSP.Read(0, Version) || Version != BSPVersion)
	{
		return false;
	}
	const auto Directory = BSP.Slice(sizeof(int), BSPLumpCount * sizeof(BSPLump));
	for (size_t Index = 0; Index < Lumps.size(); ++Index)
	{
		BSPLump Lump;
		if (!Directory.Read(Index, Lump))
		{
			return false;
		}
		Lumps[Index] = BSP.Slice(Lump.Offset, Lump.Length);
		if (!Lumps[Index].data)
		{
			return false;
		}
	}
	const auto IsEntityLump = [](BSPLumpView Lump) {
		const ::byte* First =
		    std::find_if(Lump.data, Lump.data + Lump.size, [](::byte Character) { return Character > ' '; });
		return First != Lump.data + Lump.size && *First == '{';
	};
	if (!IsEntityLump(Lumps[EntityLump]) && IsEntityLump(Lumps[PlaneLump]))
	{
		std::swap(Lumps[EntityLump], Lumps[PlaneLump]); // Blue Shift swaps these two lumps.
	}
	return true;
}

std::string Lowercase(std::string Value)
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

struct FlightBSPEntity
{
	std::map<std::string, std::string> fields;
};
bool ReadBSPEntities(BSPLumpView data, std::vector<FlightBSPEntity>& entities)
{
	std::string text(reinterpret_cast<const char*>(data.data), data.size);
	std::size_t p = 0;
	auto skip = [&] {
		for (;;)
		{
			while (p < text.size() && static_cast<unsigned char>(text[p]) <= ' ')
				++p;
			if (text.substr(p, 2) != "//")
				break;
			p = text.find('\n', p);
			if (p == text.npos)
				p = text.size();
		}
	};
	auto token = [&](std::string& Value) {
		skip();
		if (p >= text.size() || text[p++] != '"')
		{
			return false;
		}
		auto End = text.find('"', p);
		if (End == text.npos)
		{
			return false;
		}
		Value = text.substr(p, End - p);
		p = End + 1;
		return true;
	};
	skip();
	while (p < text.size())
	{
		if (text[p++] != '{')
		{
			return false;
		}
		FlightBSPEntity entity;
		skip();
		while (p < text.size() && text[p] != '}')
		{
			std::string Key, Value;
			if (!token(Key) || !token(Value))
			{
				return false;
			}
			entity.fields[Lowercase(std::move(Key))] = std::move(Value);
			skip();
		}
		if (p >= text.size())
		{
			return false;
		}
		++p;
		entities.push_back(std::move(entity));
		skip();
	}
	return true;
}

std::string GetEntityField(const FlightBSPEntity& e, const char* name)
{
	auto it = e.fields.find(name);
	return it == e.fields.end() ? "" : it->second;
}

Vector GetBrushOrigin(const FlightBSPEntity& entity)
{
	Vector point(0, 0, 0);
	std::istringstream input(GetEntityField(entity, "origin"));
	if (input >> point[0] >> point[1] >> point[2] && std::isfinite(point.x) && std::isfinite(point.y) &&
	    std::isfinite(point.z))
		return point;
	return Vector(0, 0, 0);
}

bool IsBlockingBrush(const FlightBSPEntity& entity, std::string type, AIFlightDynamicBrushFilter extraDynamic)
{
	static const std::string ignoredPrefixes[]{"trigger_",   "info_",      "cycler",   "light",     "func_door", "func_plat",
	                                           "func_train", "func_track", "func_rot", "func_tank", "momentary_"};
	for (const auto& prefix : ignoredPrefixes)
		if (type.substr(0, prefix.size()) == prefix)
			return false;
	static const std::string ignoredClasses[]{"",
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
	                                          "func_vehiclecontrols",
	                                          "func_vip_safetyzone",
	                                          "func_wall_toggle",
	                                          "func_water",
	                                          "func_buyzone",
	                                          "func_guntarget",
	                                          "func_pushable_breakable",
	                                          "func_elevator"};
	for (const auto& ignored : ignoredClasses)
		if (type == ignored)
			return false;
	int flags = 0;
	std::istringstream(GetEntityField(entity, "spawnflags")) >> flags;
	if ((type == "func_conveyor" && (flags & 2)) || (type == "monster_generic" && (flags & 4)))
		return false;
	return !extraDynamic || !extraDynamic(type.c_str());
}

using FlightPoint = std::array<double, 3>;
using FlightPolygon = std::vector<FlightPoint>;

FlightPoint AddScaled(FlightPoint a, FlightPoint b, double scale = 1)
{
	return {a[0] + b[0] * scale, a[1] + b[1] * scale, a[2] + b[2] * scale};
}
double Dot(FlightPoint a, FlightPoint b)
{
	return a[0] * b[0] + a[1] * b[1] + a[2] * b[2];
}
FlightPoint Cross(FlightPoint a, FlightPoint b)
{
	return {a[1] * b[2] - a[2] * b[1], a[2] * b[0] - a[0] * b[2], a[0] * b[1] - a[1] * b[0]};
}

struct FlightPlane
{
	FlightPoint Normal;
	double DistanceFromOrigin;
	double Distance(FlightPoint p) const
	{
		return Dot(Normal, p) - DistanceFromOrigin;
	}
	FlightPlane Reversed() const
	{
		return {AddScaled({}, Normal, -1), -DistanceFromOrigin};
	}
};
constexpr double PortalAreaEpsilon = 0.001;

bool IsTraversableContents(int contents)
{
	// Empty, water, and the six directional water currents.
	constexpr int CurrentDown = -14, CurrentStart = -9;
	return contents == CONTENTS_EMPTY || contents == CONTENTS_WATER || (contents >= CurrentDown && contents <= CurrentStart);
}

struct FlightClipTree
{
	std::vector<FlightPlane> Planes;
	std::vector<dclipnode_t> Nodes;
};

bool ReadClipTree(BSPLumpView PlaneData, BSPLumpView ClipnodeData, FlightClipTree& Tree)
{
	struct BSPDiskPlane
	{
		float Normal[3];
		float Distance;
		int Type;
	};
	static_assert(sizeof(dmodel_t) == 64, "Unexpected BSP model layout.");
	static_assert(sizeof(dclipnode_t) == 8 && sizeof(BSPDiskPlane) == 20, "Unexpected BSP collision layout.");
	if (PlaneData.size % sizeof(BSPDiskPlane) != 0 || ClipnodeData.size % sizeof(dclipnode_t) != 0)
	{
		return false;
	}
	for (size_t Index = 0; Index < PlaneData.size / sizeof(BSPDiskPlane); ++Index)
	{
		BSPDiskPlane diskPlane;
		if (!PlaneData.Read(Index, diskPlane))
		{
			return false;
		}
		const Vector Direction(diskPlane.Normal);
		// Use doubles for clipping so chains of oblique intersections keep their precision.
		const FlightPoint Normal{Direction.x, Direction.y, Direction.z};
		const double Length = std::sqrt(Dot(Normal, Normal));
		if (!std::isfinite(Length) || Length <= 0 || !std::isfinite(diskPlane.Distance))
		{
			return false;
		}
		Tree.Planes.push_back({AddScaled({}, Normal, 1 / Length), diskPlane.Distance / Length});
	}
	const size_t Count = ClipnodeData.size / sizeof(dclipnode_t);
	for (size_t Index = 0; Index < Count; ++Index)
	{
		dclipnode_t Node;
		if (!ClipnodeData.Read(Index, Node) || Node.planenum < 0 || size_t(Node.planenum) >= Tree.Planes.size())
		{
			return false;
		}
		Tree.Nodes.push_back(Node);
	}
	return true;
}

int GetClipnodeChild(const dclipnode_t& Node, int Side)
{
	// Extended BSP30 maps use unsigned indices up to the reserved contents range.
	const unsigned short Child = static_cast<unsigned short>(Node.children[Side]);
	return Child >= 0xfff0 ? Node.children[Side] : Child;
}

using ConvexVolume = std::vector<FlightPolygon>;
constexpr double GeometryEpsilon = 1e-8;

ConvexVolume MakeBoxVolume(FlightPoint Mins, FlightPoint Maxs)
{
	ConvexVolume box;
	for (int axis = 0; axis < 3; ++axis)
	{
		const int u = (axis + 1) % 3, v = (axis + 2) % 3;
		for (double side : {Mins[axis], Maxs[axis]})
		{
			auto a = Mins, b = Mins, c = Maxs, d = Mins;
			a[axis] = b[axis] = c[axis] = d[axis] = side;
			b[u] = Maxs[u];
			d[v] = Maxs[v];
			box.push_back({a, b, c, d});
		}
	}
	return box;
}

ConvexVolume ClipVolume(const ConvexVolume& Volume, const FlightPlane& plane, FlightPolygon* Separator = nullptr)
{
	ConvexVolume result;
	FlightPolygon cap;
	for (const auto& face : Volume)
	{
		FlightPolygon clipped;
		auto previous = face.back();
		auto before = plane.Distance(previous);
		for (auto point : face)
		{
			const auto after = plane.Distance(point);
			if ((before < 0) != (after < 0))
			{
				const auto crossing = AddScaled(previous, AddScaled(point, previous, -1), before / (before - after));
				clipped.push_back(crossing);
				if (std::none_of(cap.begin(), cap.end(), [&](FlightPoint p) {
					    const auto delta = AddScaled(p, crossing, -1);
					    return Dot(delta, delta) <= GeometryEpsilon * GeometryEpsilon;
				    }))
					cap.push_back(crossing);
			}
			if (after >= 0)
				clipped.push_back(point);
			previous = point;
			before = after;
		}
		if (clipped.size() >= 3)
			result.push_back(std::move(clipped));
	}
	if (cap.size() >= 3)
	{
		FlightPoint Center{};
		for (auto p : cap)
			Center = AddScaled(Center, p, 1.0 / cap.size());
		const FlightPoint axis = std::abs(plane.Normal[2]) > 0.9 ? FlightPoint{1, 0, 0} : FlightPoint{0, 0, 1};
		const auto u = Cross(plane.Normal, axis), v = Cross(plane.Normal, u);
		const auto angle = [&](FlightPoint p) {
			const auto d = AddScaled(p, Center, -1);
			return std::atan2(Dot(d, v), Dot(d, u));
		};
		std::sort(cap.begin(), cap.end(), [&](FlightPoint a, FlightPoint b) { return angle(a) < angle(b); });
		if (Separator)
			*Separator = cap;
		result.push_back(std::move(cap));
	}
	return result;
}

std::array<bool, 2> ClassifyVolume(const ConvexVolume& Volume, const FlightPlane& plane)
{
	std::array<bool, 2> sides{};
	for (const auto& face : Volume)
		for (auto point : face)
		{
			const auto Distance = plane.Distance(point);
			sides[0] |= Distance > GeometryEpsilon;
			sides[1] |= Distance < -GeometryEpsilon;
		}
	return sides;
}

double MeasureVolume(const ConvexVolume& Volume)
{
	if (Volume.empty())
		return 0;
	FlightPoint Center{};
	std::size_t count = 0;
	for (const auto& face : Volume)
		for (auto p : face)
		{
			Center = AddScaled(Center, p);
			++count;
		}
	Center = AddScaled({}, Center, 1.0 / count);
	double result = 0;
	for (const auto& face : Volume)
	{
		const auto base = AddScaled(face[0], Center, -1);
		for (std::size_t i = 1; i + 1 < face.size(); ++i)
			result += std::abs(Dot(base, Cross(AddScaled(face[i], Center, -1), AddScaled(face[i + 1], Center, -1))));
	}
	return result / 6.0;
}

FlightPolygon ClipPolygon(const FlightPolygon& polygon, const FlightPlane& plane, double epsilon = PortalAreaEpsilon)
{
	if (polygon.empty())
		return {};
	FlightPolygon result;
	auto prev = polygon.back();
	double before = plane.Distance(prev);
	for (auto p : polygon)
	{
		double after = plane.Distance(p);
		if (std::abs(before) > epsilon && std::abs(after) > epsilon && (before < 0) != (after < 0))
			result.push_back(AddScaled(prev, AddScaled(p, prev, -1), before / (before - after)));
		if (after >= -epsilon)
			result.push_back(p);
		prev = p;
		before = after;
	}
	return result;
}

double DistanceSquared(FlightPoint a, FlightPoint b)
{
	const auto delta = AddScaled(a, b, -1);
	return Dot(delta, delta);
}

Vector ToVector(FlightPoint p)
{
	return {float(p[0]), float(p[1]), float(p[2])};
}
FlightPoint ToFlightPoint(const Vector& p)
{
	return {p.x, p.y, p.z};
}

FlightPoint GetPolygonAreaNormal(const FlightPolygon& face)
{
	FlightPoint Normal{};
	for (std::size_t i = 1; i + 1 < face.size(); ++i)
		Normal = AddScaled(Normal, Cross(AddScaled(face[i], face[0], -1), AddScaled(face[i + 1], face[0], -1)));
	return Normal;
}

struct FlightBounds
{
	FlightPoint Mins, Maxs;

	bool Overlaps(const FlightBounds& other) const
	{
		for (int i = 0; i < 3; ++i)
			if (Maxs[i] < other.Mins[i] || Mins[i] > other.Maxs[i])
				return false;
		return true;
	}
	double Distance(FlightPoint p) const
	{
		FlightPoint nearest{};
		for (int i = 0; i < 3; ++i)
			nearest[i] = Clamp(p[i], Mins[i], Maxs[i]);
		return DistanceSquared(p, nearest);
	}
};

FlightBounds GetVolumeBounds(const ConvexVolume& Volume)
{
	FlightBounds Bounds{Volume.front().front(), Volume.front().front()};
	for (const auto& face : Volume)
		for (auto p : face)
			for (int i = 0; i < 3; ++i)
			{
				Bounds.Mins[i] = std::min(Bounds.Mins[i], p[i]);
				Bounds.Maxs[i] = std::max(Bounds.Maxs[i], p[i]);
			}
	return Bounds;
}

struct FlightCell
{
	FlightBounds Bounds;
	FlightPoint Interior{};
	ConvexVolume Faces;
	std::vector<FlightPlane> Planes;
	std::vector<int> Exits;
	int Hull;

	FlightCell(const ConvexVolume& Volume, int hullIndex) : Bounds(GetVolumeBounds(Volume)), Hull(hullIndex)
	{
		std::size_t count = 0;
		for (const auto& face : Volume)
			for (auto point : face)
			{
				Interior = AddScaled(Interior, point);
				++count;
			}
		Interior = AddScaled({}, Interior, 1.0 / count);
		for (const auto& face : Volume)
		{
			auto Normal = GetPolygonAreaNormal(face);
			const auto length = std::sqrt(Dot(Normal, Normal));
			if (length <= GeometryEpsilon)
				continue;
			Normal = AddScaled({}, Normal, 1 / length);
			FlightPlane plane{Normal, Dot(Normal, face.front())};
			Planes.push_back(plane.Distance(Interior) >= 0 ? plane : plane.Reversed());
			Faces.push_back(face);
		}
	}

	bool Contains(FlightPoint p) const
	{
		return std::all_of(Planes.begin(), Planes.end(),
		                   [&](const FlightPlane& plane) { return plane.Distance(p) >= -GeometryEpsilon; });
	}

	bool ClipSegment(FlightPoint Start, FlightPoint End, double& enter, double& exit) const
	{
		enter = 0;
		exit = 1;
		for (const auto& plane : Planes)
		{
			const auto From = plane.Distance(Start) + GeometryEpsilon;
			const auto To = plane.Distance(End) + GeometryEpsilon;
			if (From < 0 && To < 0)
				return false;
			if (From < 0)
				enter = std::max(enter, From / (From - To));
			else if (To < 0)
				exit = std::min(exit, From / (From - To));
			if (enter > exit)
				return false;
		}
		return true;
	}

	FlightPoint GetClosestPoint(FlightPoint p) const
	{
		if (Contains(p))
			return p;
		FlightPoint nearest = Faces.front().front();
		auto best = DistanceSquared(p, nearest);
		const auto consider = [&](FlightPoint candidate) {
			const auto Distance = DistanceSquared(p, candidate);
			if (Distance < best)
			{
				best = Distance;
				nearest = candidate;
			}
		};
		for (std::size_t i = 0; i < Faces.size(); ++i)
		{
			const auto& plane = Planes[i];
			const auto projection = AddScaled(p, plane.Normal, -plane.Distance(p));
			if (Contains(projection))
			{
				consider(projection);
				continue;
			}
			const auto& face = Faces[i];
			auto before = face.back();
			for (auto after : face)
			{
				const auto edge = AddScaled(after, before, -1);
				const auto length = Dot(edge, edge);
				if (length > GeometryEpsilon * GeometryEpsilon)
					consider(AddScaled(before, edge, Clamp(Dot(AddScaled(p, before, -1), edge) / length, 0., 1.)));
				before = after;
			}
		}
		return nearest;
	}

	bool GetClosestOutput(FlightPoint p, FlightPoint& result) const
	{
		const auto onHull = GetClosestPoint(p);
		const auto inward = AddScaled(Interior, onHull, -1);
		// Float rounding can put a point on an oblique boundary back inside solid space.
		for (double fraction = 0; fraction <= 1; fraction = fraction == 0 ? (1.0 / 1073741824) : 2 * fraction)
		{
			const auto candidate = ToVector(AddScaled(onHull, inward, fraction));
			const auto rounded = ToFlightPoint(candidate);
			if (Contains(rounded))
			{
				result = rounded;
				return true;
			}
		}
		return false;
	}
};

struct FlightPortal
{
	FlightPoint Center;
	std::array<int, 2> Cells;
	FlightPolygon Opening;
	FlightPoint Normal;

	bool CrossesInterior(FlightPoint From, FlightPoint To) const
	{
		const auto direction = AddScaled(To, From, -1);
		const auto denominator = Dot(direction, Normal);
		if (std::abs(denominator) <= GeometryEpsilon)
			return false;
		const auto t = Dot(AddScaled(Center, From, -1), Normal) / denominator;
		if (t < -GeometryEpsilon || t > 1 + GeometryEpsilon)
			return false;
		const auto crossing = AddScaled(From, direction, Clamp(t, 0., 1.));
		auto previous = Opening.back();
		for (auto point : Opening)
		{
			const auto edge = AddScaled(point, previous, -1);
			const auto length = std::sqrt(Dot(edge, edge));
			if (length > GeometryEpsilon)
			{
				const auto side = Cross(Normal, edge);
				const auto Distance = Dot(side, AddScaled(crossing, previous, -1));
				const auto inside = Dot(side, AddScaled(Center, previous, -1));
				if ((inside < 0 ? -Distance : Distance) <= GeometryEpsilon * length)
					return false;
			}
			previous = point;
		}
		return true;
	}
};

struct FlightWaypoint
{
	FlightPoint position;
	int Cell;
};

struct FlightGraph
{
	std::vector<FlightCell> Cells;
	std::vector<FlightPortal> Portals;

	void AddPortal(int a, int b, FlightPoint Center, FlightPolygon Opening = {}, FlightPoint Normal = {})
	{
		const int portal = int(Portals.size());
		Portals.push_back({Center, {a, b}, std::move(Opening), Normal});
		Cells[a].Exits.push_back(2 * portal);
		Cells[b].Exits.push_back(2 * portal + 1);
	}

	bool FindPath(FlightPoint Start, FlightPoint End, int PreferredHull, int FallbackHull, double MaxShortfall,
	              std::vector<FlightPathNode>& OutPoints) const;
	void ShortcutPath(std::vector<FlightWaypoint>& Path) const;
};

struct FlightModel
{
	int Root;
	FlightPoint Origin;
	FlightBounds Bounds;
};

FlightModel MakeFlightModel(const dmodel_t& model, const Vector& position, int Hull)
{
	FlightModel result{model.headnode[Hull], ToFlightPoint(position), {}};
	const auto& Mins = model.mins;
	const auto& Maxs = model.maxs;
	// Allow for the expanded hull and the padding around BSP model bounds.
	for (int i = 0; i < 3; ++i)
	{
		result.Bounds.Mins[i] = Mins[i] + result.Origin[i] - 64;
		result.Bounds.Maxs[i] = Maxs[i] + result.Origin[i] + 64;
	}
	return result;
}

struct FlightTree
{
	struct Branch
	{
		int Cell;
		FlightPlane plane;
		std::array<int, 2> Children;
		FlightPolygon Separator;

		Branch() : Cell(-1), plane(), Children()
		{
		}
		Branch(FlightPlane plane, std::array<int, 2> Children, FlightPolygon Separator)
		    : Cell(-1), plane(plane), Children(Children), Separator(std::move(Separator))
		{
		}
	};

	const FlightClipTree& Tree;
	const std::vector<FlightModel>& Models;
	FlightGraph& Graph;
	int Hull;
	std::vector<Branch> Branches;
	std::size_t visits = 0;
	bool bValid = true;

	FlightTree(const FlightClipTree& Tree, const std::vector<FlightModel>& Models, FlightGraph& Graph, int Hull)
	    : Tree(Tree), Models(Models), Graph(Graph), Hull(Hull)
	{
	}

	int Partition(std::size_t modelIndex, int index, const ConvexVolume& Volume, int depth)
	{
		if (!bValid || depth >= 512 || ++visits > 8000000)
		{
			bValid = false;
			return -1;
		}
		if (Volume.empty())
			return -1;
		if (index < 0)
		{
			if (modelIndex == 0 ? !IsTraversableContents(index) : index == CONTENTS_SOLID)
				return -1;
			const auto Bounds = GetVolumeBounds(Volume);
			while (++modelIndex < Models.size())
			{
				if (Bounds.Overlaps(Models[modelIndex].Bounds))
					return Partition(modelIndex, Models[modelIndex].Root, Volume, depth + 1);
			}
			const auto leaf = int(Branches.size());
			Branch branch;
			branch.Cell = int(Graph.Cells.size());
			Branches.push_back(std::move(branch));
			Graph.Cells.emplace_back(Volume, Hull);
			return leaf;
		}

		if (std::size_t(index) >= Tree.Nodes.size())
		{
			bValid = false;
			return -1;
		}
		const auto& node = Tree.Nodes[index];
		auto plane = Tree.Planes[node.planenum];
		plane.DistanceFromOrigin += Dot(plane.Normal, Models[modelIndex].Origin);
		const auto sides = ClassifyVolume(Volume, plane);
		const bool front = sides[0], back = sides[1];
		if (!(front && back))
			return Partition(modelIndex, GetClipnodeChild(node, back), Volume, depth + 1);

		FlightPolygon Separator;
		const auto frontChild =
		    Partition(modelIndex, GetClipnodeChild(node, 0), ClipVolume(Volume, plane, &Separator), depth + 1);
		const auto backChild =
		    Partition(modelIndex, GetClipnodeChild(node, 1), ClipVolume(Volume, plane.Reversed()), depth + 1);
		if (frontChild < 0 && backChild < 0)
			return -1;
		const auto branch = int(Branches.size());
		Branches.emplace_back(plane, std::array<int, 2>{{frontChild, backChild}}, std::move(Separator));
		return branch;
	}

	// Restrict each split face to the navigable cells touching both sides of it.
	void ConnectPortals(const FlightPolygon& Opening, std::array<int, 2> sides, FlightPoint Normal)
	{
		if (Opening.size() < 3 || sides[0] < 0 || sides[1] < 0)
			return;
		if (!bValid || ++visits > 8000000)
		{
			bValid = false;
			return;
		}
		for (int side = 0; side < 2; ++side)
		{
			const auto& branch = Branches[sides[side]];
			if (branch.Cell >= 0)
				continue;
			bool front = false, back = false;
			for (auto point : Opening)
			{
				const auto Distance = branch.plane.Distance(point);
				front |= Distance > GeometryEpsilon;
				back |= Distance < -GeometryEpsilon;
			}
			if (front && back)
			{
				sides[side] = branch.Children[0];
				ConnectPortals(ClipPolygon(Opening, branch.plane, GeometryEpsilon), sides, Normal);
				sides[side] = branch.Children[1];
				ConnectPortals(ClipPolygon(Opening, branch.plane.Reversed(), GeometryEpsilon), sides, Normal);
			}
			else
			{
				if (!front && !back)
					back = (Dot(branch.plane.Normal, Normal) < 0) != (side == 1);
				sides[side] = branch.Children[back];
				ConnectPortals(Opening, sides, Normal);
			}
			return;
		}
		const auto area = GetPolygonAreaNormal(Opening);
		if (Dot(area, area) <= PortalAreaEpsilon * PortalAreaEpsilon)
			return;
		FlightPoint Center{};
		for (auto point : Opening)
			Center = AddScaled(Center, point, 1.0 / Opening.size());
		Graph.AddPortal(Branches[sides[0]].Cell, Branches[sides[1]].Cell, Center, Opening, Normal);
	}

	void ConnectHulls(int sourceCell, int branchIndex, const ConvexVolume& Volume)
	{
		if (branchIndex < 0 || Volume.empty())
			return;
		if (!bValid || ++visits > 8000000)
		{
			bValid = false;
			return;
		}
		const auto& branch = Branches[branchIndex];
		if (branch.Cell >= 0)
		{
			if (MeasureVolume(Volume) <= GeometryEpsilon)
				return;
			FlightPoint Center{};
			std::size_t count = 0;
			for (const auto& face : Volume)
				for (auto point : face)
				{
					Center = AddScaled(Center, point);
					++count;
				}
			const auto position = ToVector(AddScaled({}, Center, 1.0 / count));
			const auto rounded = ToFlightPoint(position);
			if (Graph.Cells[sourceCell].Contains(rounded) && Graph.Cells[branch.Cell].Contains(rounded))
				Graph.AddPortal(sourceCell, branch.Cell, rounded);
			return;
		}
		const auto sides = ClassifyVolume(Volume, branch.plane);
		const bool front = sides[0], back = sides[1];
		if (front && back)
		{
			ConnectHulls(sourceCell, branch.Children[0], ClipVolume(Volume, branch.plane));
			ConnectHulls(sourceCell, branch.Children[1], ClipVolume(Volume, branch.plane.Reversed()));
		}
		else if (front || back)
		{
			ConnectHulls(sourceCell, branch.Children[back], Volume);
		}
	}

	bool Build()
	{
		const int previousCells = int(Graph.Cells.size());
		const auto& world = Models.front();
		const int Root = Partition(0, world.Root, MakeBoxVolume(world.Bounds.Mins, world.Bounds.Maxs), 0);
		if (!bValid)
		{
			return false;
		}
		for (const auto& branch : Branches)
			if (branch.Cell < 0)
				ConnectPortals(branch.Separator, branch.Children, branch.plane.Normal);
		for (int Cell = 0; Cell < previousCells; ++Cell)
			ConnectHulls(Cell, Root, Graph.Cells[Cell].Faces);
		return bValid;
	}
};

void FlightGraph::ShortcutPath(std::vector<FlightWaypoint>& Path) const
{
	if (Path.size() < 3)
		return;

	struct Visit
	{
		std::size_t query;
		double enter;
	};
	struct Span
	{
		int Cell;
		double enter, exit;
	};
	std::vector<Visit> visits(Cells.size());
	std::vector<Span> pending;
	std::size_t query = 0;
	const int Hull = Cells[Path.front().Cell].Hull;
	const auto canFlyDirect = [&](const FlightWaypoint& From, const FlightWaypoint& To) {
		if (From.Cell == To.Cell)
			return true;
		++query;
		pending.clear();
		double startEnter, startExit;
		if (!Cells[From.Cell].ClipSegment(From.position, To.position, startEnter, startExit))
			return false;
		pending.push_back({From.Cell, startEnter, startExit});
		visits[From.Cell] = {query, 0};

		// Cover the segment in order through portal-linked cells. A mere edge or point contact
		// between cells cannot connect two spans.
		for (std::size_t i = 0; i < pending.size(); ++i)
		{
			const auto span = pending[i];
			if (span.Cell == To.Cell && span.exit == 1)
				return true;
			for (const auto outgoing : Cells[span.Cell].Exits)
			{
				const auto& portal = Portals[outgoing / 2];
				const int neighbor = portal.Cells[1 - outgoing % 2];
				if (Cells[neighbor].Hull != Hull)
					continue;
				auto& visit = visits[neighbor];
				if (visit.query == query && visit.enter <= span.enter)
					continue;
				double lo, hi;
				if (!Cells[neighbor].ClipSegment(From.position, To.position, lo, hi))
					continue;
				const auto enter = std::max(span.enter, lo);
				if (enter > std::min(span.exit, hi) || (visit.query == query && visit.enter <= enter))
					continue;
				if (!portal.CrossesInterior(From.position, To.position))
					continue;
				visit = {query, enter};
				pending.push_back({neighbor, enter, hi});
			}
		}
		return false;
	};

	if (canFlyDirect(Path.front(), Path.back()))
	{
		Path.erase(Path.begin() + 1, Path.end() - 1);
		return;
	}

	// Find the shortest subsequence of the A* waypoints that can be joined by straight segments.
	const auto last = Path.size() - 1;
	std::vector<double> remaining(Path.size());
	std::vector<std::size_t> next(last);
	const auto length = [&](std::size_t a, std::size_t b) {
		return std::sqrt(DistanceSquared(Path[a].position, Path[b].position));
	};
	for (std::size_t From = last; From-- > 0;)
	{
		next[From] = From + 1;
		remaining[From] = length(From, From + 1) + remaining[From + 1];
		for (std::size_t To = From == 0 ? last - 1 : last; To > From + 1; --To)
		{
			const double Distance = length(From, To) + remaining[To];
			if (Distance > remaining[From] || (Distance == remaining[From] && To < next[From]))
				continue;
			if (!canFlyDirect(Path[From], Path[To]))
				continue;
			remaining[From] = Distance;
			next[From] = To;
			if (To == last)
				break;
		}
	}
	std::size_t count = 1;
	for (std::size_t i = next[0];; i = next[i])
	{
		Path[count++] = Path[i];
		if (i == last)
			break;
	}
	Path.resize(count);
}

bool FlightGraph::FindPath(FlightPoint Start, FlightPoint End, int PreferredHull, int FallbackHull, double MaxShortfall,
                           std::vector<FlightPathNode>& OutPoints) const
{
	using Cost = std::pair<double, double>; // Fallback distance, then total distance.
	using Entry = std::pair<Cost, int>;
	constexpr double infinity = std::numeric_limits<double>::infinity();
	const auto allowed = [&](int Hull) { return Hull == PreferredHull || Hull == FallbackHull; };
	const auto ContainsEndpoint = [&](const FlightCell& Cell, const FlightPoint& Point)
	{
		return allowed(Cell.Hull) && Cell.Bounds.Distance(Point) <= GeometryEpsilon * GeometryEpsilon &&
			Cell.Contains(Point);
	};
	const auto SnapEndpoint = [&](FlightPoint& Point)
	{
		FlightPoint Snapped{};
		double BestDistance = infinity;
		int BestCell = -1;
		for (int CellIndex = 0; CellIndex < int(Cells.size()); ++CellIndex)
		{
			const auto& Cell = Cells[CellIndex];
			if (!allowed(Cell.Hull) || Cell.Bounds.Distance(Point) > BestDistance) { continue; }

			FlightPoint Candidate;
			if (!Cell.GetClosestOutput(Point, Candidate)) { continue; }

			const double Distance = DistanceSquared(Point, Candidate);
			const bool bPreferCandidate = BestCell >= 0 && Cell.Hull == PreferredHull &&
				Cells[BestCell].Hull != PreferredHull;
			if (Distance < BestDistance || (Distance == BestDistance && bPreferCandidate))
			{
				Snapped = Candidate;
				BestDistance = Distance;
				BestCell = CellIndex;
			}
		}
		if (BestCell >= 0) { Point = Snapped; }
		return BestCell;
	};
	const auto extend = [&](Cost cost, double Distance, int Cell) {
		if (Cells[Cell].Hull != PreferredHull)
			cost.first += Distance;
		cost.second += Distance;
		return cost;
	};

	// Each directed portal is a state. Also seed every allowed cell that contains the start.
	const int firstStart = 2 * int(Portals.size());
	std::vector<int> starts;
	const auto CollectStartCells = [&]
	{
		for (int CellIndex = 0; CellIndex < int(Cells.size()); ++CellIndex)
		{
			if (ContainsEndpoint(Cells[CellIndex], Start))
			{
				starts.push_back(CellIndex);
			}
		}
	};
	CollectStartCells();
	if (starts.empty())
	{
		// A point on the floor can be inside the expanded collision hull.
		const int BestCell = SnapEndpoint(Start);
		if (BestCell < 0) { return false; }

		CollectStartCells();
		if (starts.empty()) { starts.push_back(BestCell); }
	}

	// A target placed just inside a vent wall still resolves to flight space.
	const bool bTargetFits = std::any_of(Cells.begin(), Cells.end(),
		[&](const FlightCell& Cell) { return ContainsEndpoint(Cell, End); });
	if (!bTargetFits && SnapEndpoint(End) < 0) { return false; }

	const auto position = [&](int state) { return state >= firstStart ? Start : Portals[state / 2].Center; };
	const auto cellFor = [&](int state) {
		return state >= firstStart ? starts[state - firstStart] : Portals[state / 2].Cells[1 - state % 2];
	};
	const auto priority = [&](Cost cost, FlightPoint p) {
		cost.second += std::sqrt(DistanceSquared(p, End));
		return cost;
	};

	std::vector<Cost> costs(firstStart + starts.size(), {infinity, infinity});
	std::vector<int> previous(costs.size(), -1);
	struct Endpoint
	{
		bool checked, valid;
		FlightPoint point;
	};
	std::vector<Endpoint> nearest(Cells.size());
	std::priority_queue<Entry, std::vector<Entry>, std::greater<Entry>> open;
	for (int state = firstStart; state < int(costs.size()); ++state)
	{
		costs[state] = {0, 0};
		open.emplace(priority(costs[state], Start), state);
	}
	int bestState = -1;
	FlightPoint bestPoint{};
	double bestGap = MaxShortfall * MaxShortfall;
	Cost bestCost{infinity, infinity};
	while (!open.empty())
	{
		const auto estimate = open.top().first;
		const int state = open.top().second;
		open.pop();
		if (bestGap == 0 && estimate >= bestCost)
			break;
		const FlightPoint pos = position(state);
		if (estimate > priority(costs[state], pos))
			continue;
		const int Cell = cellFor(state);
		if (Cells[Cell].Bounds.Distance(End) <= bestGap + GeometryEpsilon * GeometryEpsilon)
		{
			auto& endpoint = nearest[Cell];
			if (!endpoint.checked)
			{
				endpoint.valid = Cells[Cell].GetClosestOutput(End, endpoint.point);
				endpoint.checked = true;
			}
			if (endpoint.valid)
			{
				const auto& point = endpoint.point;
				const double gap = DistanceSquared(point, End);
				const auto cost = extend(costs[state], std::sqrt(DistanceSquared(pos, point)), Cell);
				if (gap < bestGap || (gap == bestGap && cost < bestCost))
				{
					bestGap = gap;
					bestCost = cost;
					bestPoint = point;
					bestState = state;
				}
			}
		}
		for (const auto next : Cells[Cell].Exits)
		{
			if (!allowed(Cells[cellFor(next)].Hull))
				continue;
			const FlightPoint Waypoint = position(next);
			const auto cost = extend(costs[state], std::sqrt(DistanceSquared(pos, Waypoint)), Cell);
			if (cost >= costs[next])
				continue;
			costs[next] = cost;
			previous[next] = state;
			open.emplace(priority(cost, Waypoint), next);
		}
	}
	if (bestState < 0)
		return false;

	std::vector<int> states;
	for (int state = bestState; state >= 0; state = previous[state])
		states.push_back(state);
	std::reverse(states.begin(), states.end());
	std::vector<FlightWaypoint> run{{Start, cellFor(states.front())}};

	Vector CurrentFromPosition = ToVector(Start);

	const auto appendRun = [&] {
		ShortcutPath(run);
		const int Hull = Cells[run.front().Cell].Hull;
		for (const auto& Waypoint : run)
		{
			const auto p = ToVector(Waypoint.position);
			if (p == CurrentFromPosition)
				continue;

			FlightPathNode NewNode;

			NewNode.FromLocation = CurrentFromPosition;
			NewNode.ToLocation = p;
			NewNode.bCrouch = (Hull == FallbackHull);

			OutPoints.push_back(NewNode);

			CurrentFromPosition = p;
		}
	};
	for (std::size_t i = 1; i < states.size(); ++i)
	{
		const int before = cellFor(states[i - 1]), after = cellFor(states[i]);
		const auto crossing = position(states[i]);
		if (Cells[before].Hull != Cells[after].Hull)
		{
			run.push_back({crossing, before});
			appendRun();
			run.clear();
		}
		run.push_back({crossing, after});
	}
	run.push_back({bestPoint, cellFor(bestState)});
	appendRun();
	return true;
}

std::unique_ptr<FlightGraph> ActiveFlightGraph;
} // namespace

void AIFLIGHT_UnloadNavMesh()
{
	ActiveFlightGraph.reset();
}

bool AIFLIGHT_LoadNavMesh(const char* MapName, AIFlightDynamicBrushFilter ExtraDynamicBrush)
{
	AIFLIGHT_UnloadNavMesh();

	if (!MapName || !*MapName) { return false; }

	const std::string BSPPath = std::string(getModDirectory()) + "/maps/" + MapName + ".bsp";
	std::unique_ptr<FILE, decltype(&fclose)> BSPFile(fopen(BSPPath.c_str(), "rb"), fclose);
	if (!BSPFile)
	{
		return false;
	}

	if (fseek(BSPFile.get(), 0, SEEK_END) != 0)
	{
		return ReportLoadError(MapName, "Could not seek in BSP.");
	}
	const long FileSize = ftell(BSPFile.get());
	if (FileSize <= 0 || FileSize > 512 * 1024 * 1024)
	{
		return ReportLoadError(MapName, "Empty or oversized BSP.");
	}
	rewind(BSPFile.get());
	std::vector<::byte> BSPBytes(static_cast<size_t>(FileSize));
	if (fread(BSPBytes.data(), 1, BSPBytes.size(), BSPFile.get()) != BSPBytes.size())
	{
		return ReportLoadError(MapName, "Incomplete BSP file read.");
	}

	std::array<BSPLumpView, BSPLumpCount> Lumps;
	FlightClipTree Tree;
	std::vector<FlightBSPEntity> Entities;
	if (!GetBSPLumps({BSPBytes.data(), BSPBytes.size()}, Lumps))
	{
		return ReportLoadError(MapName, "Invalid GoldSrc BSP30 header or lump offsets.");
	}
	if (!ReadClipTree(Lumps[PlaneLump], Lumps[ClipnodeLump], Tree) || !ReadBSPEntities(Lumps[EntityLump], Entities))
	{
		return ReportLoadError(MapName, "Invalid BSP clipnodes, planes, or entities.");
	}

	const auto ModelData = Lumps[ModelLump];
	std::vector<std::pair<dmodel_t, Vector>> Brushes;
	const auto AddBrush = [&](unsigned ModelIndex, const Vector& Origin) {
		dmodel_t Model;
		if (!ModelData.Read(ModelIndex, Model))
		{
			return false;
		}
		for (int Axis = 0; Axis < 3; ++Axis)
		{
			if (!std::isfinite(Model.mins[Axis]) || !std::isfinite(Model.maxs[Axis]) || Model.mins[Axis] > Model.maxs[Axis])
			{
				return false;
			}
		}
		Brushes.emplace_back(Model, Origin);
		return true;
	};
	if (ModelData.size % sizeof(dmodel_t) != 0 || !AddBrush(0, Vector(0, 0, 0)))
	{
		return ReportLoadError(MapName, "Invalid BSP world model.");
	}

	for (const auto& EntityData : Entities)
	{
		const auto ModelName = GetEntityField(EntityData, "model");
		if (ModelName.empty() || ModelName.front() != '*')
		{
			continue;
		}

		const auto Classname = Lowercase(GetEntityField(EntityData, "classname"));
		if (!IsBlockingBrush(EntityData, Classname, ExtraDynamicBrush))
		{
			continue;
		}

		unsigned ModelIndex = 0;
		std::istringstream Number(ModelName.substr(1));
		if (Number >> ModelIndex && ModelIndex > 0 && !AddBrush(ModelIndex, GetBrushOrigin(EntityData)))
		{
			return ReportLoadError(MapName, "Invalid BSP brush model.");
		}
	}

	std::unique_ptr<FlightGraph> NewGraph(new FlightGraph);
	for (int HullIndex = 1; HullIndex < MAX_MAP_HULLS; ++HullIndex)
	{
		std::vector<FlightModel> Models;
		Models.reserve(Brushes.size());
		for (const auto& Brush : Brushes)
		{
			Models.push_back(MakeFlightModel(Brush.first, Brush.second, HullIndex));
		}
		if (!FlightTree(Tree, Models, *NewGraph, HullIndex).Build())
		{
			return ReportLoadError(MapName, "Invalid or overly complex flight navigation graph.");
		}
	}
	ActiveFlightGraph = std::move(NewGraph);
	return true;
}

bool AIFLIGHT_FindPath(const Vector& FromLocation, const Vector& ToLocation, int PreferredHull, int FallbackHull,
                       float MaxShortfall, std::vector<FlightPathNode>& OutPoints)
{
	const auto Start = ToFlightPoint(FromLocation);
	const auto End = ToFlightPoint(ToLocation);
	OutPoints.clear();

	const auto IsValidHull = [](int HullIndex) { return HullIndex > 0 && HullIndex < MAX_MAP_HULLS; };

	const auto IsFinite = [](const FlightPoint& Position) {
		return std::all_of(Position.begin(), Position.end(), [](double Value) { return std::isfinite(Value); });
	};

	if (!ActiveFlightGraph || !IsValidHull(PreferredHull) || !IsValidHull(FallbackHull) || !IsFinite(Start) ||
	    !IsFinite(End) || !std::isfinite(MaxShortfall) || MaxShortfall < 0)
	{
		return false;
	}

	return ActiveFlightGraph->FindPath(Start, End, PreferredHull, FallbackHull, MaxShortfall, OutPoints);
}
