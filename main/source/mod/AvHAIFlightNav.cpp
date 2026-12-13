//
// AvHAIFlightNav.cpp
//
// This is an AI-generated section for developing a 3D pathfinding system using the map's clipnodes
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
	                                          "func_wall_toggle",
	                                          "func_water",
	                                          "func_guntarget",
	                                          "func_pushable_breakable",
	                                          "func_elevator",
											  "func_weldable" };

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

bool IsSwimmingContents(int contents)
{
	// Empty, water, and the six directional water currents.
	constexpr int CurrentDown = -14, CurrentStart = -9;
	return contents == CONTENTS_WATER || (contents >= CurrentDown && contents <= CurrentStart);
}

bool IsTraversableContents(int Contents)
{
	return Contents == CONTENTS_EMPTY || IsSwimmingContents(Contents);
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

		for (const auto& point : face)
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

		for (const auto& p : cap)
		{
			Center = AddScaled(Center, p, 1.0 / cap.size());
		}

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
	{
		for (const auto& point : face)
		{
			const auto Distance = plane.Distance(point);
			sides[0] |= Distance > GeometryEpsilon;
			sides[1] |= Distance < -GeometryEpsilon;
		}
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
	{
		for (const auto& p : face)
		{
			Center = AddScaled(Center, p);
			++count;
		}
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

	for (const auto& p : polygon)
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

	bool Overlaps(const FlightBounds& other, double Epsilon = 0) const
	{
		for (int i = 0; i < 3; ++i)
			if (Maxs[i] + Epsilon < other.Mins[i] || Mins[i] > other.Maxs[i] + Epsilon)
				return false;
		return true;
	}
	double Distance(const FlightPoint& Point) const
	{
		double DistanceSquared = 0;
		for (int Axis = 0; Axis < 3; ++Axis)
		{
			const double Delta = Point[Axis] - Clamp(Point[Axis], Mins[Axis], Maxs[Axis]);
			DistanceSquared += Delta * Delta;
		}
		return DistanceSquared;
	}

	void Include(const FlightBounds& Other)
	{
		for (int Axis = 0; Axis < 3; ++Axis)
		{
			Mins[Axis] = std::min(Mins[Axis], Other.Mins[Axis]);
			Maxs[Axis] = std::max(Maxs[Axis], Other.Maxs[Axis]);
		}
	}
};

struct FlightBoundsIndex
{
	template <class Items, class Mask>
	void Build(const Items& Objects, int First, const Mask& GetMask)
	{
		for (int Id = First; Id < int(Objects.size()); ++Id)
			Order.push_back(Id);
		if (!Order.empty())
			BuildNode(0, int(Order.size()), Objects, GetMask);
	}

	template <class Test, class Visitor, class Nearer>
	bool Visit(const Test& Match, const Visitor& VisitItem, const Nearer& RightFirst, int Id = 0) const
	{
		if (Nodes.empty())
			return false;
		const auto& Node = Nodes[Id];
		if (!Match(Node.Bounds, Node.Hulls))
			return false;
		if (Node.Children[0] < 0)
		{
			for (int Index = Node.First; Index < Node.Last; ++Index)
				if (VisitItem(Order[Index]))
					return true;
			return false;
		}
		const bool Right = RightFirst(Nodes[Node.Children[0]].Bounds, Nodes[Node.Children[1]].Bounds);
		return Visit(Match, VisitItem, RightFirst, Node.Children[Right]) ||
			Visit(Match, VisitItem, RightFirst, Node.Children[!Right]);
	}

	template <class Visitor>
	void VisitOverlaps(const FlightBounds& Bounds, unsigned Hulls, const Visitor& VisitItem) const
	{
		Visit([&](const FlightBounds& NodeBounds, unsigned Mask) {
			return (Mask & Hulls) && NodeBounds.Overlaps(Bounds);
		}, VisitItem, [](const FlightBounds&, const FlightBounds&) { return false; });
	}

private:
	struct Node
	{
		FlightBounds Bounds;
		unsigned Hulls;
		int First, Last;
		std::array<int, 2> Children;
	};
	std::vector<Node> Nodes;
	std::vector<int> Order;

	template <class Items, class Mask>
	int BuildNode(int First, int Last, const Items& Objects, const Mask& GetMask)
	{
		Node Entry{Objects[Order[First]].Bounds, 0, First, Last, {-1, -1}};
		for (int Index = First; Index < Last; ++Index)
		{
			const auto& Object = Objects[Order[Index]];
			Entry.Bounds.Include(Object.Bounds);
			Entry.Hulls |= GetMask(Object);
		}
		const int Id = int(Nodes.size());
		Nodes.push_back(Entry);
		if (Last - First <= 8)
			return Id;
		const auto Extent = AddScaled(Entry.Bounds.Maxs, Entry.Bounds.Mins, -1);
		const int Axis = int(std::max_element(Extent.begin(), Extent.end()) - Extent.begin());
		const int Middle = First + (Last - First) / 2;
		std::nth_element(Order.begin() + First, Order.begin() + Middle, Order.begin() + Last, [&](int Left, int Right) {
			const auto& A = Objects[Left].Bounds;
			const auto& B = Objects[Right].Bounds;
			return A.Mins[Axis] + A.Maxs[Axis] < B.Mins[Axis] + B.Maxs[Axis];
		});
		const int Left = BuildNode(First, Middle, Objects, GetMask);
		const int Right = BuildNode(Middle, Last, Objects, GetMask);
		Nodes[Id].Children = {Left, Right};
		return Id;
	}
};

FlightBounds GetVolumeBounds(const ConvexVolume& Volume)
{
	FlightBounds Bounds{Volume.front().front(), Volume.front().front()};
	for (const auto& face : Volume)
	{
		for (const auto& p : face)
		{
			for (int i = 0; i < 3; ++i)
			{
				Bounds.Mins[i] = std::min(Bounds.Mins[i], p[i]);
				Bounds.Maxs[i] = std::max(Bounds.Maxs[i], p[i]);
			}
		}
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
	bool bWater;

	FlightCell(const ConvexVolume& Volume, int HullIndex, bool bWater)
	    : Bounds(GetVolumeBounds(Volume)), Hull(HullIndex), bWater(bWater)
	{
		std::size_t count = 0;

		for (const auto& face : Volume)
		{
			for (const auto& point : face)
			{
				Interior = AddScaled(Interior, point);
				++count;
			}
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

			for (const auto& after : face)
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
	FlightBounds Bounds;
	unsigned MovementFlag = 0;
	unsigned ObstacleFlags = 0;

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

		for (const auto& point : Opening)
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

struct FlightPortalFilter
{
	unsigned IncludeFlags = 0;
	unsigned ExcludeFlags = 0;

	bool Allows(const FlightPortal& Portal) const
	{
		const unsigned RequiredFlags = Portal.MovementFlag | Portal.ObstacleFlags;
		return (RequiredFlags & IncludeFlags) == RequiredFlags &&
			(RequiredFlags & ExcludeFlags) == 0 &&
			(RequiredFlags & static_cast<unsigned>(EAINavMovementFlag::NAV_FLAG_DISABLED)) == 0;
	}
};

struct FlightWaypoint
{
	FlightPoint position;
	int Cell;
};

constexpr unsigned FlightHullMask(int Hull) { return 1U << Hull; }

struct FlightGraph
{
	std::vector<FlightCell> Cells;
	std::vector<FlightPortal> Portals;
	FlightBoundsIndex CellIndex;
	FlightBoundsIndex PortalIndex;

	void AddPortal(FlightPortal Portal)
	{
		const int A = Portal.Cells[0], B = Portal.Cells[1];
		// A crossing at the water surface also requires swimming.
		const bool bWater = Cells[A].bWater || Cells[B].bWater ||
			(g_engfuncs.pfnPointContents && UTIL_IsPointInSwimArea(ToVector(Portal.Center)));
		Portal.MovementFlag = static_cast<unsigned>(bWater ? EAINavMovementFlag::NAV_FLAG_SWIM : EAINavMovementFlag::NAV_FLAG_FLY);

		const int Id = int(Portals.size());
		Portals.push_back(std::move(Portal));
		Cells[A].Exits.push_back(2 * Id);
		Cells[B].Exits.push_back(2 * Id + 1);
	}

	void SetObstacleFlags(int PortalId, unsigned Flags)
	{
		auto& Portal = Portals[PortalId];
		if (Portal.ObstacleFlags != Flags)
		{
			const bool bAllowed = ComponentFilter.Allows(Portal);
			Portal.ObstacleFlags = Flags;
			if (bAllowed != ComponentFilter.Allows(Portal))
				InvalidateConnection(Portal.Cells[0], Portal.Cells[1]);
		}
	}

	void AddOpeningPortal(int A, int B, FlightPolygon Opening, FlightPoint Normal)
	{
		if (Opening.size() < 3)
			return;
		const auto Area = GetPolygonAreaNormal(Opening);
		if (Dot(Area, Area) <= PortalAreaEpsilon * PortalAreaEpsilon)
			return;
		FlightPoint Center{};
		FlightBounds Bounds{Opening.front(), Opening.front()};

		for (const auto& Point : Opening)
		{
			Center = AddScaled(Center, Point, 1.0 / Opening.size());
			Bounds.Include({Point, Point});
		}

		AddPortal({Center, {A, B}, std::move(Opening), Normal, Bounds});
	}

	void AddHullPortal(int A, int B, const ConvexVolume& Overlap)
	{
		if (MeasureVolume(Overlap) <= GeometryEpsilon)
			return;
		FlightPoint Sum{};
		std::size_t Count = 0;
		FlightBounds Bounds{Overlap.front().front(), Overlap.front().front()};

		for (const auto& Face : Overlap)
		{
			for (const auto& Point : Face)
			{
				Sum = AddScaled(Sum, Point);
				Bounds.Include({Point, Point});
				++Count;
			}
		}

		const auto Center = ToFlightPoint(ToVector(AddScaled({}, Sum, 1.0 / Count)));
		if (Cells[A].Contains(Center) && Cells[B].Contains(Center))
			AddPortal({Center, {A, B}, {}, {}, Bounds});
	}

	bool FindPath(FlightPoint Start, FlightPoint End, int PreferredHull, int FallbackHull, double MaxShortfall,
	              const FlightPortalFilter& Filter, std::vector<FlightPathNode>& OutPoints) const;
	bool IsPointReachable(FlightPoint Start, FlightPoint End, int PreferredHull, int FallbackHull,
	                      double MaxShortfall, const FlightPortalFilter& Filter) const;

private:
	struct Component
	{
		bool bValid = true;
	};
	mutable FlightPortalFilter ComponentFilter;
	mutable std::array<std::vector<std::shared_ptr<Component>>, 1U << MAX_MAP_HULLS> Components;
	mutable unsigned CachedHullMasks = 0;

	void SetComponentFilter(const FlightPortalFilter& Filter) const;
	void InvalidateConnection(int A, int B);
	const Component* GetComponent(int Cell, unsigned Hulls) const;
	bool ShareComponent(int A, int B, unsigned Hulls) const
	{
		if (A == B)
			return true;
		const auto* Label = GetComponent(A, Hulls);
		const auto& Labels = Components[Hulls];
		return B < int(Labels.size()) && Labels[B].get() == Label;
	}
	bool ResolveEndpoint(FlightPoint& Point, int PreferredHull, unsigned Hulls, int& SnappedCell) const;
	int SnapEndpoint(FlightPoint& Point, int PreferredHull, unsigned Hulls) const;
	void ShortcutPath(std::vector<FlightWaypoint>& Path, const FlightPortalFilter& Filter) const;

	// Distance limits are squared. A nearest-cell visitor can shrink the limit as it searches.
	template <class Visitor>
	bool VisitNearbyCells(const FlightPoint& Point, unsigned Hulls, const double& Limit,
	                      const Visitor& Visit) const
	{
		return CellIndex.Visit([&](const FlightBounds& Bounds, unsigned Mask) {
			return (Mask & Hulls) && Bounds.Distance(Point) <= Limit;
		}, [&](int Id) {
			const auto& Cell = Cells[Id];
			return (FlightHullMask(Cell.Hull) & Hulls) && Cell.Bounds.Distance(Point) <= Limit && Visit(Id);
		}, [&](const FlightBounds& Left, const FlightBounds& Right) {
			return Right.Distance(Point) < Left.Distance(Point);
		});
	}

	template <class Visitor>
	bool VisitContainingCells(const FlightPoint& Point, unsigned Hulls, const Visitor& Visit) const
	{
		return VisitNearbyCells(Point, Hulls, GeometryEpsilon * GeometryEpsilon, [&](int CellIndex)
		{
			return Cells[CellIndex].Contains(Point) && Visit(CellIndex);
		});
	}

	template <class Visitor>
	bool VisitStartCells(const FlightPoint& Start, unsigned Hulls, int SnappedCell, const Visitor& Visit) const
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

struct FlightModel
{
	int Root;
	FlightPoint Origin;
	FlightBounds Bounds;
	std::array<FlightPoint, 3> Axes;
	bool bRotated = false;

	FlightPlane ToWorld(FlightPlane Plane) const
	{
		if (!bRotated)
		{
			Plane.DistanceFromOrigin += Dot(Plane.Normal, Origin);
			return Plane;
		}
		FlightPoint Normal{};
		for (int Axis = 0; Axis < 3; ++Axis)
			Normal = AddScaled(Normal, Axes[Axis], Plane.Normal[Axis]);
		return {Normal, Plane.DistanceFromOrigin + Dot(Normal, Origin)};
	}
};

const std::array<FlightPoint, 3> IdentityAxes{{{1, 0, 0}, {0, 1, 0}, {0, 0, 1}}};

FlightModel MakeFlightModel(const dmodel_t& model, const Vector& position, int Hull,
                            const std::array<FlightPoint, 3>& Axes = IdentityAxes)
{
	FlightModel result{model.headnode[Hull], ToFlightPoint(position), {}, Axes, Axes != IdentityAxes};
	const auto& Mins = model.mins;
	const auto& Maxs = model.maxs;
	// Allow for the expanded hull and the padding around BSP model bounds.
	for (int i = 0; i < 3; ++i)
	{
		result.Bounds.Mins[i] = result.Bounds.Maxs[i] = result.Origin[i];
		for (int Axis = 0; Axis < 3; ++Axis)
		{
			const double Lower = (Mins[Axis] - 64.0) * Axes[Axis][i];
			const double Upper = (Maxs[Axis] + 64.0) * Axes[Axis][i];
			result.Bounds.Mins[i] += std::min(Lower, Upper);
			result.Bounds.Maxs[i] += std::max(Lower, Upper);
		}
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
	FlightBoundsIndex BrushIndex;
	bool bIndexBrushes = false;
	std::size_t visits = 0;
	bool bValid = true;

	FlightTree(const FlightClipTree& Tree, const std::vector<FlightModel>& Models, FlightGraph& Graph, int Hull)
	    : Tree(Tree), Models(Models), Graph(Graph), Hull(Hull)
	{
	}

	int Partition(std::size_t modelIndex, int index, const ConvexVolume& Volume, int depth,
	              const std::vector<int>* Eligible = nullptr, bool bWater = false)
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
			if (modelIndex == 0)
				bWater = IsSwimmingContents(index);
			if (bIndexBrushes && modelIndex == 0)
			{
				const auto Bounds = GetVolumeBounds(Volume);
				std::vector<int> Nearby;
				BrushIndex.VisitOverlaps(Bounds, 1, [&](int Model) {
					if (Models[Model].Bounds.Overlaps(Bounds))
						Nearby.push_back(Model);
					return false;
				});
				if (!Nearby.empty())
				{
					std::sort(Nearby.begin(), Nearby.end());
					const int First = Nearby.front();
					return Partition(First, Models[First].Root, Volume, depth + 1, &Nearby, bWater);
				}
			}
			else if (Eligible)
			{
				const auto Next = std::upper_bound(Eligible->begin(), Eligible->end(), int(modelIndex));
				if (Next != Eligible->end())
				{
					const auto Bounds = GetVolumeBounds(Volume);
					for (auto It = Next; It != Eligible->end(); ++It)
						if (Bounds.Overlaps(Models[*It].Bounds))
							return Partition(*It, Models[*It].Root, Volume, depth + 1, Eligible, bWater);
				}
			}
			else if (modelIndex + 1 < Models.size())
			{
				const auto Bounds = GetVolumeBounds(Volume);
				while (++modelIndex < Models.size())
					if (Bounds.Overlaps(Models[modelIndex].Bounds))
						return Partition(modelIndex, Models[modelIndex].Root, Volume, depth + 1, nullptr, bWater);
			}
			const auto leaf = int(Branches.size());
			Branch branch;
			branch.Cell = int(Graph.Cells.size());
			Branches.push_back(std::move(branch));
			Graph.Cells.emplace_back(Volume, Hull, bWater);
			return leaf;
		}

		if (std::size_t(index) >= Tree.Nodes.size())
		{
			bValid = false;
			return -1;
		}
		const auto& node = Tree.Nodes[index];
		const auto plane = Models[modelIndex].ToWorld(Tree.Planes[node.planenum]);
		const auto sides = ClassifyVolume(Volume, plane);
		const bool front = sides[0], back = sides[1];
		if (!(front && back))
			return Partition(modelIndex, GetClipnodeChild(node, back), Volume, depth + 1, Eligible, bWater);

		const auto Blocks = [&](int Child) {
			return Child < 0 &&
				(modelIndex == 0 ? !IsTraversableContents(Child) : Child == CONTENTS_SOLID);
		};
		const int Front = GetClipnodeChild(node, 0), Back = GetClipnodeChild(node, 1);
		const bool FrontBlocked = Blocks(Front), BackBlocked = Blocks(Back);
		FlightPolygon Separator;
		const int frontChild = FrontBlocked ? -1 :
			Partition(modelIndex, Front, ClipVolume(Volume, plane, BackBlocked ? nullptr : &Separator), depth + 1, Eligible, bWater);
		const int backChild = BackBlocked ? -1 :
			Partition(modelIndex, Back, ClipVolume(Volume, plane.Reversed()), depth + 1, Eligible, bWater);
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

			for (const auto& point : Opening)
			{
				const auto Distance = branch.plane.Distance(point);
				front |= Distance > GeometryEpsilon;
				back |= Distance < -GeometryEpsilon;
			}

			if (front && back)
			{
				sides[side] = branch.Children[0];
				if (sides[side] >= 0)
					ConnectPortals(ClipPolygon(Opening, branch.plane, GeometryEpsilon), sides, Normal);
				sides[side] = branch.Children[1];
				if (sides[side] >= 0)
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
		Graph.AddOpeningPortal(Branches[sides[0]].Cell, Branches[sides[1]].Cell, Opening, Normal);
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
			Graph.AddHullPortal(sourceCell, branch.Cell, Volume);
			return;
		}
		const auto sides = ClassifyVolume(Volume, branch.plane);
		const bool front = sides[0], back = sides[1];
		if (front && back)
		{
			if (branch.Children[0] >= 0)
				ConnectHulls(sourceCell, branch.Children[0], ClipVolume(Volume, branch.plane));
			if (branch.Children[1] >= 0)
				ConnectHulls(sourceCell, branch.Children[1], ClipVolume(Volume, branch.plane.Reversed()));
		}
		else if (front || back)
		{
			ConnectHulls(sourceCell, branch.Children[back], Volume);
		}
	}

	bool Build()
	{
		bIndexBrushes = Models.size() > 8;
		if (bIndexBrushes)
			BrushIndex.Build(Models, 1, [](const FlightModel&) { return 1U; });
		const int previousCells = int(Graph.Cells.size());
		const auto& world = Models.front();
		const int Root = Partition(0, world.Root, MakeBoxVolume(world.Bounds.Mins, world.Bounds.Maxs), 0);
		if (!bValid)
		{
			return false;
		}
		ConnectInternalPortals();
		for (int Cell = 0; Cell < previousCells; ++Cell)
			ConnectHulls(Cell, Root, Graph.Cells[Cell].Faces);
		return bValid;
	}

	void ConnectInternalPortals()
	{
		for (const auto& branch : Branches)
			if (branch.Cell < 0)
				ConnectPortals(branch.Separator, branch.Children, branch.plane.Normal);
	}
};

void FlightGraph::ShortcutPath(std::vector<FlightWaypoint>& Path, const FlightPortalFilter& Filter) const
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
				if (Cells[neighbor].Hull != Hull || !Filter.Allows(portal))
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

void FlightGraph::SetComponentFilter(const FlightPortalFilter& Filter) const
{
	if (ComponentFilter.IncludeFlags == Filter.IncludeFlags && ComponentFilter.ExcludeFlags == Filter.ExcludeFlags)
		return;

	Components = {};
	CachedHullMasks = 0;
	ComponentFilter = Filter;
}

void FlightGraph::InvalidateConnection(int A, int B)
{
	if (!CachedHullMasks)
		return;
	const unsigned Required = FlightHullMask(Cells[A].Hull) | FlightHullMask(Cells[B].Hull);
	for (unsigned Mask = Required; Mask < Components.size(); ++Mask)
	{
		if (!(CachedHullMasks & (1U << Mask)) || (Mask & Required) != Required)
			continue;
		auto& Labels = Components[Mask];
		for (int Id : {A, B})
			if (Id < int(Labels.size()) && Labels[Id])
				Labels[Id]->bValid = false;
	}
}

const FlightGraph::Component* FlightGraph::GetComponent(int Cell, unsigned Hulls) const
{
	auto& Labels = Components[Hulls];
	if (Cell < int(Labels.size()) && Labels[Cell] && Labels[Cell]->bValid)
		return Labels[Cell].get();

	// An edit marks only components incident to changed edges. Label a dirty component
	// when a query actually needs it, including any remote cells reachable from the seed.
	CachedHullMasks |= 1U << Hulls;
	Labels.resize(Cells.size());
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
			if (!ComponentFilter.Allows(Portal) || !(FlightHullMask(Cells[Next].Hull) & Hulls) ||
				(Labels[Next] && Labels[Next]->bValid))
				continue;
			Labels[Next] = Label;
			Pending.push_back(Next);
		}
	}
	return Label.get();
}

int FlightGraph::SnapEndpoint(FlightPoint& Point, int PreferredHull, unsigned Hulls) const
{
	FlightPoint Snapped{};
	double BestDistance = std::numeric_limits<double>::infinity();
	int BestCell = -1;
	VisitNearbyCells(Point, Hulls, BestDistance, [&](int CellIndex)
	{
		const auto& Cell = Cells[CellIndex];
		FlightPoint Candidate;
		if (!Cell.GetClosestOutput(Point, Candidate)) { return false; }

		const double Distance = DistanceSquared(Point, Candidate);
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
	if (BestCell >= 0) { Point = Snapped; }
	return BestCell;
}

bool FlightGraph::ResolveEndpoint(FlightPoint& Point, int PreferredHull, unsigned Hulls, int& SnappedCell) const
{
	SnappedCell = -1;
	if (VisitContainingCells(Point, Hulls, [](int) { return true; })) { return true; }
	SnappedCell = SnapEndpoint(Point, PreferredHull, Hulls);
	return SnappedCell >= 0;
}

bool GetReachableGoalPoint(const FlightCell& Cell, const FlightPoint& End, double GapLimit,
                           FlightPoint& Goal, double& Gap)
{
	if (Cell.Contains(End))
	{
		Goal = End;
		Gap = 0;
		return true;
	}
	if (GapLimit == 0 || !Cell.GetClosestOutput(End, Goal)) { return false; }

	Gap = DistanceSquared(Goal, End);
	return Gap <= GapLimit;
}

bool FlightGraph::IsPointReachable(FlightPoint Start, FlightPoint End, int PreferredHull, int FallbackHull,
                                  double MaxShortfall, const FlightPortalFilter& Filter) const
{
	SetComponentFilter(Filter);
	const unsigned Hulls = FlightHullMask(PreferredHull) | FlightHullMask(FallbackHull);
	int SnappedStart, SnappedEnd;
	if (!ResolveEndpoint(Start, PreferredHull, Hulls, SnappedStart) ||
	    !ResolveEndpoint(End, PreferredHull, Hulls, SnappedEnd)) { return false; }

	const double ShortfallSquared = MaxShortfall * MaxShortfall;
	return VisitStartCells(Start, Hulls, SnappedStart, [&](int StartCell)
	{
		return VisitNearbyCells(End, Hulls, ShortfallSquared + GeometryEpsilon * GeometryEpsilon, [&](int EndCell)
		{
			FlightPoint Closest;
			double Gap;
			return GetReachableGoalPoint(Cells[EndCell], End, ShortfallSquared, Closest, Gap) &&
				ShareComponent(StartCell, EndCell, Hulls);
		});
	});
}

bool FlightGraph::FindPath(FlightPoint Start, FlightPoint End, int PreferredHull, int FallbackHull, double MaxShortfall,
                           const FlightPortalFilter& Filter, std::vector<FlightPathNode>& OutPoints) const
{
	SetComponentFilter(Filter);
	using Cost = std::pair<double, double>; // Fallback distance, then total distance.
	using Entry = std::pair<Cost, int>;
	constexpr double infinity = std::numeric_limits<double>::infinity();
	const unsigned Hulls = FlightHullMask(PreferredHull) | FlightHullMask(FallbackHull);
	const auto allowed = [&](int Hull) { return (FlightHullMask(Hull) & Hulls) != 0; };
	const auto extend = [&](Cost cost, double Distance, int Cell) {
		if (Cells[Cell].Hull != PreferredHull)
			cost.first += Distance;
		cost.second += Distance;
		return cost;
	};

	// Each directed portal is a state. Also seed every allowed cell that contains the start.
	const int firstStart = 2 * int(Portals.size());
	int SnappedStart, SnappedEnd;
	if (!ResolveEndpoint(Start, PreferredHull, Hulls, SnappedStart) ||
	    !ResolveEndpoint(End, PreferredHull, Hulls, SnappedEnd)) { return false; }

	std::vector<int> starts;
	VisitStartCells(Start, Hulls, SnappedStart, [&](int CellIndex)
	{
		starts.push_back(CellIndex);
		return false;
	});

	// Find the closest goal cells in the starting regions before allocating the A* search.
	struct GoalCell { int Index; FlightPoint Position; };
	std::vector<GoalCell> Goals;
	double BestGap = MaxShortfall * MaxShortfall;
	double GoalLimit = BestGap + GeometryEpsilon * GeometryEpsilon;
	VisitNearbyCells(End, Hulls, GoalLimit, [&](int CellIndex)
	{
		FlightPoint Goal;
		double Gap;
		if (!GetReachableGoalPoint(Cells[CellIndex], End, BestGap, Goal, Gap)) { return false; }
		if (std::none_of(starts.begin(), starts.end(),
			[&](int StartCell) { return ShareComponent(StartCell, CellIndex, Hulls); })) { return false; }
		if (Gap < BestGap)
		{
			Goals.clear();
			BestGap = Gap;
			GoalLimit = BestGap + GeometryEpsilon * GeometryEpsilon;
		}
		Goals.push_back({CellIndex, Goal});
		return false;
	});
	if (Goals.empty()) { return false; }

	starts.erase(std::remove_if(starts.begin(), starts.end(), [&](int StartCell)
	{
		return std::none_of(Goals.begin(), Goals.end(),
			[&](const GoalCell& Goal) { return ShareComponent(StartCell, Goal.Index, Hulls); });
	}), starts.end());
	std::sort(starts.begin(), starts.end());
	std::sort(Goals.begin(), Goals.end(), [](const GoalCell& A, const GoalCell& B) { return A.Index < B.Index; });
	const double GoalRadius = std::sqrt(BestGap);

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
	std::priority_queue<Entry, std::vector<Entry>, std::greater<Entry>> open;
	for (int state = firstStart; state < int(costs.size()); ++state)
	{
		costs[state] = {0, 0};
		open.emplace(priority(costs[state], Start), state);
	}
	int bestState = -1;
	FlightPoint bestPoint{};
	Cost bestCost{infinity, infinity};
	while (!open.empty())
	{
		const auto estimate = open.top().first;
		const int state = open.top().second;
		open.pop();
		if (bestState >= 0)
		{
			// Every candidate lies within GoalRadius of End. Subtract that radius from
			// the current heuristic to bound the remaining distance to even a partial goal.
			const Cost LowerBound{estimate.first, estimate.second - GoalRadius - GeometryEpsilon};
			if (BestGap == 0 ? estimate >= bestCost : LowerBound > bestCost)
			{
				break;
			}
		}
		const FlightPoint pos = position(state);
		if (estimate > priority(costs[state], pos))
			continue;
		const int Cell = cellFor(state);
		const auto Goal = std::lower_bound(Goals.begin(), Goals.end(), Cell,
			[](const GoalCell& GoalCellData, int CellIndex) { return GoalCellData.Index < CellIndex; });
		if (Goal != Goals.end() && Goal->Index == Cell)
		{
			const auto GoalCost = extend(costs[state], std::sqrt(DistanceSquared(pos, Goal->Position)), Cell);
			if (GoalCost < bestCost)
			{
				bestCost = GoalCost;
				bestPoint = Goal->Position;
				bestState = state;
			}
		}
		for (const auto next : Cells[Cell].Exits)
		{
			if (!allowed(Cells[cellFor(next)].Hull) || !Filter.Allows(Portals[next / 2]))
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
		ShortcutPath(run, Filter);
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

bool IsFinitePoint(const FlightPoint& Point)
{
	return std::all_of(Point.begin(), Point.end(), [](double Value) { return std::isfinite(Value); });
}

bool HasValidBounds(const dmodel_t& Model)
{
	for (int Axis = 0; Axis < 3; ++Axis)
	{
		if (!std::isfinite(Model.mins[Axis]) || !std::isfinite(Model.maxs[Axis]) || Model.mins[Axis] > Model.maxs[Axis])
			return false;
	}
	return true;
}

// Test a shared face against the brush clip tree. Hull changes use the portal's
// single transition point, so probe that point against both hulls.
struct FlightBrushProbe
{
	const FlightClipTree& Tree;
	const FlightModel& Model;
	std::size_t Visits = 0;
	bool bValid = true;

	bool IntersectsSolid(int Node, const FlightPolygon& Opening, bool bPoint, int Depth = 0)
	{
		if (!bValid || Depth >= 512 || ++Visits > 8000000)
		{
			bValid = false;
			return false;
		}
		if (!bPoint && Opening.size() < 3)
			return false;
		if (Node < 0)
		{
			if (Node != CONTENTS_SOLID)
				return false;
			if (bPoint)
				return true;
			const auto Area = GetPolygonAreaNormal(Opening);
			return Dot(Area, Area) > PortalAreaEpsilon * PortalAreaEpsilon;
		}
		if (std::size_t(Node) >= Tree.Nodes.size())
		{
			bValid = false;
			return false;
		}

		const auto& Clipnode = Tree.Nodes[Node];
		const auto Plane = Model.ToWorld(Tree.Planes[Clipnode.planenum]);
		bool bFront = false, bBack = false;
		for (const auto& Point : Opening)
		{
			const double Distance = Plane.Distance(Point);
			bFront |= Distance > GeometryEpsilon;
			bBack |= Distance < -GeometryEpsilon;
		}
		const int Front = GetClipnodeChild(Clipnode, 0), Back = GetClipnodeChild(Clipnode, 1);
		if (bFront && bBack)
			return IntersectsSolid(Front, ClipPolygon(Opening, Plane, GeometryEpsilon), bPoint, Depth + 1) ||
				IntersectsSolid(Back, ClipPolygon(Opening, Plane.Reversed(), GeometryEpsilon), bPoint, Depth + 1);
		return (!bBack && IntersectsSolid(Front, Opening, bPoint, Depth + 1)) ||
			(!bFront && IntersectsSolid(Back, Opening, bPoint, Depth + 1));
	}
};

struct FlightBlocker
{
	std::uintptr_t EdictAddress = 0; // Identity for updates to the same edict.
	int SerialNumber = 0;
	unsigned Flags = 0;
	std::vector<int> AffectedPortals;
};

struct FlightNavigation
{
	FlightClipTree Tree;
	std::vector<dmodel_t> Models;
	FlightGraph Graph;
	std::map<std::uint32_t, FlightBlocker> Blockers;
	std::uint32_t NextObstacleId = 1;

	bool ReadBlocker(const edict_t& Entity, FlightBlocker& Blocker);
	void RefreshPortalFlags(const std::vector<int>& AffectedPortals);
};

bool FlightNavigation::ReadBlocker(const edict_t& Entity, FlightBlocker& Blocker)
{
	if (Entity.free || !Entity.v.model || !gpGlobals || !gpGlobals->pStringBase)
		return false;

	const char* Name = STRING(Entity.v.model);
	if (Name[0] != '*' || Name[1] < '0' || Name[1] > '9')
		return false;
	std::size_t ModelIndex = 0;
	std::istringstream Number(Name + 1);
	if (!(Number >> ModelIndex) || Number.peek() != EOF || ModelIndex == 0 || ModelIndex >= Models.size() ||
		!HasValidBounds(Models[ModelIndex]))
		return false;

	const auto& Origin = Entity.v.origin;
	const auto& Angles = Entity.v.angles;
	if (!IsFinitePoint(ToFlightPoint(Origin)) || !IsFinitePoint(ToFlightPoint(Angles)))
		return false;

	auto Axes = IdentityAxes;
	if (Angles.x || Angles.y || Angles.z)
	{
		if (!g_engfuncs.pfnAngleVectors)
			return false;
		Vector Forward, Right, Up;
		UTIL_MakeVectorsPrivate(Angles, Forward, Right, Up);
		Axes = {ToFlightPoint(Forward), ToFlightPoint(-Right), ToFlightPoint(Up)};
	}
	Blocker.EdictAddress = reinterpret_cast<std::uintptr_t>(&Entity);
	Blocker.SerialNumber = Entity.serialnumber;
	for (int Hull = 1; Hull < MAX_MAP_HULLS; ++Hull)
	{
		const auto Brush = MakeFlightModel(Models[ModelIndex], Origin, Hull, Axes);
		if (Brush.Root < 0 && Brush.Root != CONTENTS_SOLID)
			continue;

		FlightBrushProbe Probe{Tree, Brush};
		Graph.PortalIndex.VisitOverlaps(Brush.Bounds, FlightHullMask(Hull), [&](int Id) {
			const auto& Portal = Graph.Portals[Id];
			if ((Graph.Cells[Portal.Cells[0]].Hull != Hull && Graph.Cells[Portal.Cells[1]].Hull != Hull) ||
				!Portal.Bounds.Overlaps(Brush.Bounds))
				return false;

			const bool bHullChange = Portal.Opening.empty();
			if (bHullChange ? Probe.IntersectsSolid(Brush.Root, {Portal.Center}, true)
			                : Probe.IntersectsSolid(Brush.Root, Portal.Opening, false))
				Blocker.AffectedPortals.push_back(Id);
			return !Probe.bValid;
		});
		if (!Probe.bValid)
			return false;
	}
	auto& Affected = Blocker.AffectedPortals;
	std::sort(Affected.begin(), Affected.end());
	Affected.erase(std::unique(Affected.begin(), Affected.end()), Affected.end());
	return true;
}

void FlightNavigation::RefreshPortalFlags(const std::vector<int>& AffectedPortals)
{
	for (const int Id : AffectedPortals)
	{
		unsigned Flags = 0;
		for (const auto& Entry : Blockers)
		{
			const auto& Blocker = Entry.second;
			if (std::binary_search(Blocker.AffectedPortals.begin(), Blocker.AffectedPortals.end(), Id))
				Flags |= Blocker.Flags;
		}
		Graph.SetObstacleFlags(Id, Flags);
	}
}

std::unique_ptr<FlightNavigation> ActiveFlightNav;
std::uint32_t CurrentFlightNavGeneration = 0;

bool IsFlightQueryValid(const FlightPoint& Start, const FlightPoint& End, int PreferredHull, int FallbackHull,
                        float MaxShortfall)
{
	const auto IsValidHull = [](int HullIndex) { return HullIndex > 0 && HullIndex < MAX_MAP_HULLS; };

	return ActiveFlightNav && IsValidHull(PreferredHull) && IsValidHull(FallbackHull) &&
		IsFinitePoint(Start) && IsFinitePoint(End) && std::isfinite(MaxShortfall) && MaxShortfall >= 0;
}
} // namespace

bool FlightBlockerHandle::IsValid() const
{
	return ActiveFlightNav && Generation == CurrentFlightNavGeneration &&
		ActiveFlightNav->Blockers.find(ObstacleId) != ActiveFlightNav->Blockers.end();
}

void AIFLIGHT_UnloadNavMesh()
{
	ActiveFlightNav.reset();
}

FlightBlockerHandle AIFLIGHT_AddBlockingEdict(const edict_t* Entity, EAINavMovementFlag Flags)
{
	if (!ActiveFlightNav || !UTIL_IsEdictActive(Entity)) { return {}; }

	FlightBlocker Blocker{};
	Blocker.Flags = static_cast<unsigned>(Flags);
	if (!ActiveFlightNav->ReadBlocker(*Entity, Blocker)) { return {}; }

	auto& Blockers = ActiveFlightNav->Blockers;
	const auto Existing = std::find_if(Blockers.begin(), Blockers.end(), [&](const auto& Entry) {
		return Entry.second.EdictAddress == Blocker.EdictAddress && Entry.second.SerialNumber == Blocker.SerialNumber;
	});
	const bool bNewObstacle = Existing == Blockers.end();
	const auto ObstacleId = bNewObstacle ? ActiveFlightNav->NextObstacleId : Existing->first;
	if (ObstacleId == 0) { return {}; }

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
		++ActiveFlightNav->NextObstacleId;

	return {ObstacleId, CurrentFlightNavGeneration};
}

bool AIFLIGHT_RemoveBlockingEdict(FlightBlockerHandle& ObstacleToRemove)
{
	if (!ObstacleToRemove.IsValid())
	{
		return false;
	}

	auto& Blockers = ActiveFlightNav->Blockers;
	const auto Existing = Blockers.find(ObstacleToRemove.ObstacleId);
	const auto Affected = std::move(Existing->second.AffectedPortals);
	Blockers.erase(Existing);
	ActiveFlightNav->RefreshPortalFlags(Affected);
	ObstacleToRemove.Invalidate();

	return true;
}

bool AIFLIGHT_LoadNavMesh(const char* MapName, AIFlightDynamicBrushFilter ExtraDynamicBrush)
{
	AIFLIGHT_UnloadNavMesh();

	CurrentFlightNavGeneration = AIMESH_GetNavMeshGeneration();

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
	std::unique_ptr<FlightNavigation> NewNav(new FlightNavigation);
	std::vector<FlightBSPEntity> Entities;
	if (!GetBSPLumps({BSPBytes.data(), BSPBytes.size()}, Lumps))
	{
		return ReportLoadError(MapName, "Invalid GoldSrc BSP30 header or lump offsets.");
	}
	if (!ReadClipTree(Lumps[PlaneLump], Lumps[ClipnodeLump], NewNav->Tree) || !ReadBSPEntities(Lumps[EntityLump], Entities))
	{
		return ReportLoadError(MapName, "Invalid BSP clipnodes, planes, or entities.");
	}

	const auto ModelData = Lumps[ModelLump];
	if (ModelData.size % sizeof(dmodel_t) != 0)
		return ReportLoadError(MapName, "Invalid BSP model lump.");
	NewNav->Models.resize(ModelData.size / sizeof(dmodel_t));
	for (std::size_t Index = 0; Index < NewNav->Models.size(); ++Index)
		ModelData.Read(Index, NewNav->Models[Index]);

	std::vector<std::pair<dmodel_t, Vector>> Brushes;
	const auto AddBrush = [&](unsigned ModelIndex, const Vector& Origin) {
		if (ModelIndex >= NewNav->Models.size() || !HasValidBounds(NewNav->Models[ModelIndex]))
			return false;
		Brushes.emplace_back(NewNav->Models[ModelIndex], Origin);
		return true;
	};
	if (!AddBrush(0, Vector(0, 0, 0)))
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

	for (int HullIndex = 1; HullIndex < MAX_MAP_HULLS; ++HullIndex)
	{
		std::vector<FlightModel> Models;
		Models.reserve(Brushes.size());
		for (const auto& Brush : Brushes)
		{
			Models.push_back(MakeFlightModel(Brush.first, Brush.second, HullIndex));
		}
		if (!FlightTree(NewNav->Tree, Models, NewNav->Graph, HullIndex).Build())
		{
			return ReportLoadError(MapName, "Invalid or overly complex flight navigation graph.");
		}
	}
	auto& Graph = NewNav->Graph;
	Graph.CellIndex.Build(Graph.Cells, 0, [](const FlightCell& Cell) {
		return FlightHullMask(Cell.Hull);
	});
	Graph.PortalIndex.Build(Graph.Portals, 0, [&](const FlightPortal& Portal) {
		return FlightHullMask(Graph.Cells[Portal.Cells[0]].Hull) | FlightHullMask(Graph.Cells[Portal.Cells[1]].Hull);
	});
	ActiveFlightNav = std::move(NewNav);
	return true;
}

bool AIFLIGHT_FindPath(const Vector& FromLocation, const Vector& ToLocation, const NavAgentProfile& Profile,
                       float MaxShortfall, std::vector<FlightPathNode>& OutPoints)
{
	const auto Start = ToFlightPoint(FromLocation);
	const auto End = ToFlightPoint(ToLocation);
	OutPoints.clear();
	const int PreferredHull = Profile.AgentStandHullIndex, FallbackHull = Profile.AgentCrouchHullIndex;

	if (!IsFlightQueryValid(Start, End, PreferredHull, FallbackHull, MaxShortfall))
	{
		return false;
	}

	const FlightPortalFilter Filter{Profile.Filters.getIncludeFlags(), Profile.Filters.getExcludeFlags()};
	return ActiveFlightNav->Graph.FindPath(Start, End, PreferredHull, FallbackHull, MaxShortfall, Filter, OutPoints);
}

bool AIFLIGHT_IsPointReachable(const Vector& FromLocation, const Vector& ToLocation, const NavAgentProfile& Profile,
                              float MaxShortfall)
{
	const auto Start = ToFlightPoint(FromLocation);
	const auto End = ToFlightPoint(ToLocation);
	const int PreferredHull = Profile.AgentStandHullIndex, FallbackHull = Profile.AgentCrouchHullIndex;
	const FlightPortalFilter Filter{Profile.Filters.getIncludeFlags(), Profile.Filters.getExcludeFlags()};
	return IsFlightQueryValid(Start, End, PreferredHull, FallbackHull, MaxShortfall) &&
		ActiveFlightNav->Graph.IsPointReachable(Start, End, PreferredHull, FallbackHull, MaxShortfall, Filter);
}
