class_name ShipFactory
extends RefCounted
## Procedural Expanse-flavoured ships.  Nose points along local +X.
## Classes by job priority: low = ore skiff, normal = hauler, high = medical
## frigate, critical = warship.  `variant` (e.g. the job id) varies colours.

const HAULER_COLORS := [
	Color(0.7, 0.35, 0.12), Color(0.25, 0.4, 0.55), Color(0.62, 0.52, 0.2),
	Color(0.35, 0.45, 0.35), Color(0.55, 0.55, 0.6)]
const ORANGE := Color(0.85, 0.38, 0.08)
const GUNMETAL := Color(0.26, 0.28, 0.31)


static func make(priority: String, size: float, variant: int) -> Node3D:
	var slot := "ship_%s" % priority
	var ship: Node3D = ModelSlots.instance(slot, func() -> Node3D: return _procedural(priority, variant))
	var s := 0.85 + 0.2 * size
	ship.scale = Vector3.ONE * s
	return ship


static func _procedural(priority: String, variant: int) -> Node3D:
	var root := Node3D.new()
	match priority:
		"critical":
			_warship(root)
		"high":
			_medical(root)
		"low":
			_skiff(root)
		_:
			_hauler(root, variant)
	return root


static func _engine(root: Node3D, x: float, y: float, z: float, r: float, plume: float) -> void:
	var bell := Prim.mat(Color(0.15, 0.15, 0.17), 0.9, 0.35)
	Prim.cyl(root, r, r * 1.3, Vector3(x, y, z), bell, Vector3(0, 0, 90), r * 0.7)
	var flame := Prim.glow(Color(0.55, 0.8, 1.0), 2.5)
	flame.albedo_color.a = 0.7
	flame.transparency = BaseMaterial3D.TRANSPARENCY_ALPHA
	Prim.cyl(root, r * 0.75, plume, Vector3(x - r * 0.65 - plume * 0.5, y, z), flame,
		Vector3(0, 0, 90), 0.0)


## Ring of cylindrical tanks around the X axis.
static func _tank_ring(root: Node3D, x: float, length: float, ring_r: float, n: int,
		tank_r: float, material: Material, cap: Material) -> void:
	for i in n:
		var a := TAU * i / n
		var p := Vector3(x, sin(a) * ring_r, cos(a) * ring_r)
		Prim.cyl(root, tank_r, length, p, material, Vector3(0, 0, 90))
		Prim.sphere(root, tank_r * 0.98, p + Vector3(length * 0.5, 0, 0), material, Vector3(0.5, 1, 1))
		Prim.box(root, Vector3(0.05, tank_r * 0.5, tank_r * 0.5), p, cap)
	# retaining rings
	for k in [-0.35, 0.35]:
		_torus(root, Vector3(x + k * length, 0, 0), ring_r, tank_r * 0.18, cap)


static func _torus(root: Node3D, pos: Vector3, r: float, thick: float, material: Material) -> void:
	var t := TorusMesh.new()
	t.inner_radius = r - thick
	t.outer_radius = r + thick
	Prim.add(root, t, material, pos, Vector3(0, 0, 90))


static func _dish(root: Node3D, pos: Vector3, mat_: Material) -> void:
	Prim.cyl(root, 0.015, 0.2, pos + Vector3(0, 0.1, 0), mat_)
	var d := SphereMesh.new()
	d.radius = 0.1
	d.height = 0.08
	Prim.add(root, d, mat_, pos + Vector3(0, 0.22, 0))


static func _hauler(root: Node3D, variant: int) -> void:
	# ice/ore hauler: central spine, ring of fat tanks, crew module and a big engine
	var hull := Prim.mat(GUNMETAL, 0.75, 0.5)
	var accent: Color = HAULER_COLORS[variant % HAULER_COLORS.size()]
	var tank := Prim.mat(accent, 0.45, 0.55)
	var dark := Prim.mat(Color(0.1, 0.1, 0.12), 0.8, 0.5)
	var orange := Prim.mat(ORANGE, 0.4, 0.5)
	Prim.cyl(root, 0.17, 3.2, Vector3(0, 0, 0), hull, Vector3(0, 0, 90))            # spine
	_tank_ring(root, -0.25, 1.7, 0.42, 6, 0.2, tank, dark)
	# crew module with windows
	Prim.cyl(root, 0.3, 0.9, Vector3(1.35, 0, 0), hull, Vector3(0, 0, 90), 0.22)
	Prim.cyl(root, 0.31, 0.12, Vector3(1.05, 0, 0), orange, Vector3(0, 0, 90))
	Prim.sphere(root, 0.2, Vector3(1.8, 0, 0), hull, Vector3(1.0, 1.0, 1.0))
	for z in [-0.1, 0.1]:
		Prim.box(root, Vector3(0.15, 0.05, 0.07), Vector3(1.72, 0.14, z), Prim.glow(Color(1.0, 0.85, 0.5), 1.5))
	_dish(root, Vector3(1.35, 0.3, 0), hull)
	# engine section
	Prim.cyl(root, 0.32, 0.5, Vector3(-1.45, 0, 0), dark, Vector3(0, 0, 90), 0.2)
	Prim.cyl(root, 0.1, 0.7, Vector3(-1.45, 0, 0), hull, Vector3(0, 0, 90))
	_engine(root, -1.75, 0.0, 0.0, 0.26, 1.0)
	Prim.sphere(root, 0.04, Vector3(1.2, 0.0, 0.32), Prim.glow(Color(0.2, 1.0, 0.3)))
	Prim.sphere(root, 0.04, Vector3(1.2, 0.0, -0.32), Prim.glow(Color(1.0, 0.2, 0.2)))


static func _medical(root: Node3D) -> void:
	# white medical frigate: red stripe, habitat drum, stubby wings
	var white := Prim.mat(Color(0.9, 0.91, 0.93), 0.35, 0.45)
	var red := Prim.mat(Color(0.8, 0.1, 0.1), 0.3, 0.5)
	var grey := Prim.mat(Color(0.35, 0.37, 0.4), 0.8, 0.5)
	Prim.capsule_x(root, 0.3, 2.6, Vector3.ZERO, white)
	Prim.cyl(root, 0.34, 0.12, Vector3(0.3, 0, 0), red, Vector3(0, 0, 90))
	Prim.cyl(root, 0.34, 0.12, Vector3(-0.5, 0, 0), red, Vector3(0, 0, 90))
	Prim.box(root, Vector3(0.12, 0.05, 0.42), Vector3(0.9, 0.3, 0), red)
	Prim.box(root, Vector3(0.42, 0.05, 0.12), Vector3(0.9, 0.3, 0), red)
	Prim.sphere(root, 0.17, Vector3(1.2, 0.14, 0), Prim.glow(Color(0.6, 0.9, 1.0), 1.2), Vector3(1.4, 0.8, 1.0))
	# rotating habitat ring
	_torus(root, Vector3(-0.1, 0, 0), 0.5, 0.09, white)
	for a in 4:
		Prim.box(root, Vector3(0.04, 1.0, 0.04), Vector3(-0.1, 0, 0), grey, Vector3(a * 45.0, 0, 0))
	for side in [-1.0, 1.0]:
		Prim.box(root, Vector3(0.6, 0.05, 0.5), Vector3(-0.7, 0.0, side * 0.5), grey)
		Prim.capsule_x(root, 0.1, 1.0, Vector3(-0.8, 0.0, side * 0.78), white)
		_engine(root, -1.35, 0.0, side * 0.78, 0.09, 0.5)
	_engine(root, -1.45, 0.0, 0.0, 0.18, 0.7)
	Prim.sphere(root, 0.05, Vector3(0.1, 0.34, 0), Prim.glow(Color(1.0, 0.3, 0.3), 3.0))
	_dish(root, Vector3(0.6, 0.28, 0), grey)


static func _warship(root: Node3D) -> void:
	# Rocinante-flavoured corvette: gunmetal wedge, orange panels, chin radar, railguns
	var steel := Prim.mat(GUNMETAL, 0.85, 0.4)
	var dark := Prim.mat(Color(0.12, 0.13, 0.15), 0.9, 0.4)
	var orange := Prim.mat(ORANGE, 0.4, 0.45)
	Prim.box(root, Vector3(2.6, 0.38, 0.7), Vector3(-0.1, 0, 0), steel)
	var prism := PrismMesh.new()
	prism.size = Vector3(0.9, 0.38, 0.7)
	Prim.add(root, prism, steel, Vector3(1.65, 0.0, 0), Vector3(0, 0, -90))
	# orange armour panels top and sides
	Prim.box(root, Vector3(1.0, 0.03, 0.5), Vector3(0.1, 0.2, 0), orange)
	Prim.box(root, Vector3(0.7, 0.03, 0.4), Vector3(-1.0, 0.2, 0), orange)
	for side in [-1.0, 1.0]:
		Prim.box(root, Vector3(1.1, 0.26, 0.04), Vector3(-0.2, 0.0, side * 0.36), orange)
	# lower hull and chin radar
	Prim.box(root, Vector3(2.0, 0.16, 0.9), Vector3(-0.2, -0.2, 0), dark)
	Prim.sphere(root, 0.13, Vector3(1.55, -0.14, 0), Prim.mat(Color(0.5, 0.52, 0.55), 0.6, 0.4), Vector3(1.4, 0.7, 1.0))
	# dorsal railguns and bridge
	for side in [-1.0, 1.0]:
		Prim.cyl(root, 0.035, 1.2, Vector3(1.0, 0.27, side * 0.18), dark, Vector3(0, 0, 90))
		Prim.box(root, Vector3(0.3, 0.1, 0.16), Vector3(0.45, 0.25, side * 0.18), dark)
	Prim.box(root, Vector3(0.5, 0.2, 0.34), Vector3(-0.5, 0.28, 0), steel)
	Prim.box(root, Vector3(0.18, 0.05, 0.28), Vector3(-0.28, 0.33, 0), Prim.glow(Color(1.0, 0.8, 0.5), 1.4))
	# four engines
	for z in [-0.28, -0.1, 0.1, 0.28]:
		_engine(root, -1.5, -0.02, z, 0.11, 0.8)
	Prim.sphere(root, 0.04, Vector3(1.4, 0.22, 0), Prim.glow(Color(1.0, 0.25, 0.2), 3.0))


static func _skiff(root: Node3D) -> void:
	# belter ore skiff: scavenged cylinder, hanging pods, scaffold frame
	var rust := Prim.mat(Color(0.5, 0.38, 0.28), 0.5, 0.85)
	var grey := Prim.mat(Color(0.35, 0.35, 0.38), 0.7, 0.6)
	var dark := Prim.mat(Color(0.14, 0.14, 0.16), 0.7, 0.6)
	Prim.cyl(root, 0.2, 1.7, Vector3.ZERO, rust, Vector3(0, 0, 90))
	Prim.sphere(root, 0.2, Vector3(0.85, 0, 0), rust, Vector3(0.9, 1.0, 1.0))
	Prim.sphere(root, 0.1, Vector3(0.88, 0.12, 0), Prim.glow(Color(1.0, 0.8, 0.4), 1.0), Vector3(1.3, 0.8, 1.0))
	for side in [-1.0, 1.0]:
		Prim.box(root, Vector3(1.0, 0.03, 0.03), Vector3(-0.1, 0.0, side * 0.32), grey)
		Prim.sphere(root, 0.17, Vector3(-0.35, -0.05, side * 0.42), grey)
		Prim.sphere(root, 0.13, Vector3(0.15, -0.03, side * 0.4), rust)
	Prim.box(root, Vector3(0.03, 0.5, 0.03), Vector3(-0.2, 0.0, 0), dark)
	Prim.box(root, Vector3(0.03, 0.03, 0.8), Vector3(-0.2, 0.0, 0), dark)
	_engine(root, -0.95, 0.0, 0.0, 0.12, 0.45)
