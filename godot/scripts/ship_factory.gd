class_name ShipFactory
extends RefCounted
## Procedural Expanse-flavoured ships.  Nose points along local +X.
## Classes by job priority: low = ore skiff, normal = hauler, high = medical
## frigate, critical = warship.  `variant` (e.g. the job id) varies colours.

const HAULER_COLORS := [
	Color(0.62, 0.32, 0.2), Color(0.25, 0.4, 0.55), Color(0.6, 0.5, 0.2),
	Color(0.35, 0.45, 0.35), Color(0.5, 0.5, 0.55)]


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


static func _hauler(root: Node3D, variant: int) -> void:
	var hull := Prim.mat(Color(0.42, 0.43, 0.46), 0.7, 0.55)
	var accent: Color = HAULER_COLORS[variant % HAULER_COLORS.size()]
	var cargo := Prim.mat(accent, 0.3, 0.7)
	var dark := Prim.mat(Color(0.12, 0.12, 0.14), 0.8, 0.5)
	# spine
	Prim.box(root, Vector3(2.2, 0.22, 0.28), Vector3(0, 0, 0), hull)
	# cockpit
	Prim.sphere(root, 0.2, Vector3(1.2, 0.02, 0), hull, Vector3(1.5, 0.9, 1.0))
	Prim.box(root, Vector3(0.12, 0.08, 0.2), Vector3(1.35, 0.1, 0), Prim.glow(Color(1.0, 0.85, 0.5), 1.5))
	# cargo containers hung on both sides
	for i in 3:
		var x := -0.7 + i * 0.62
		Prim.box(root, Vector3(0.52, 0.34, 0.34), Vector3(x, 0.0, 0.36), cargo)
		Prim.box(root, Vector3(0.52, 0.34, 0.34), Vector3(x, 0.0, -0.36), cargo)
		Prim.box(root, Vector3(0.54, 0.05, 0.36), Vector3(x, 0.19, 0.36), dark)
		Prim.box(root, Vector3(0.54, 0.05, 0.36), Vector3(x, 0.19, -0.36), dark)
	# engine block
	Prim.box(root, Vector3(0.45, 0.4, 0.5), Vector3(-1.25, 0, 0), hull)
	_engine(root, -1.55, 0.0, 0.0, 0.2, 0.7)
	# nav lights
	Prim.sphere(root, 0.04, Vector3(0.5, 0.0, 0.55), Prim.glow(Color(0.2, 1.0, 0.3)))
	Prim.sphere(root, 0.04, Vector3(0.5, 0.0, -0.55), Prim.glow(Color(1.0, 0.2, 0.2)))


static func _medical(root: Node3D) -> void:
	var white := Prim.mat(Color(0.88, 0.9, 0.92), 0.4, 0.45)
	var red := Prim.mat(Color(0.8, 0.12, 0.12), 0.3, 0.5)
	var grey := Prim.mat(Color(0.35, 0.37, 0.4), 0.8, 0.5)
	Prim.capsule_x(root, 0.3, 2.2, Vector3.ZERO, white)
	# red stripe and cross
	Prim.box(root, Vector3(1.0, 0.04, 0.62), Vector3(-0.1, 0.27, 0), red)
	Prim.box(root, Vector3(0.1, 0.05, 0.4), Vector3(0.45, 0.3, 0), red)
	Prim.box(root, Vector3(0.4, 0.05, 0.1), Vector3(0.45, 0.3, 0), red)
	# cockpit glass
	Prim.sphere(root, 0.18, Vector3(0.95, 0.12, 0), Prim.glow(Color(0.6, 0.9, 1.0), 1.2), Vector3(1.4, 0.8, 1.0))
	# side pods + struts
	for side in [-1.0, 1.0]:
		Prim.capsule_x(root, 0.12, 1.1, Vector3(-0.5, 0.0, side * 0.55), grey)
		Prim.box(root, Vector3(0.1, 0.06, 0.3), Vector3(-0.3, 0.0, side * 0.38), grey)
		_engine(root, -1.05, 0.0, side * 0.55, 0.1, 0.45)
	_engine(root, -1.2, 0.0, 0.0, 0.16, 0.55)
	Prim.sphere(root, 0.05, Vector3(0.1, 0.32, 0), Prim.glow(Color(1.0, 0.3, 0.3), 3.0))


static func _warship(root: Node3D) -> void:
	var steel := Prim.mat(Color(0.3, 0.32, 0.36), 0.85, 0.4)
	var dark := Prim.mat(Color(0.14, 0.15, 0.18), 0.9, 0.4)
	var red := Prim.mat(Color(0.7, 0.1, 0.1), 0.4, 0.5)
	# long armoured hull
	Prim.box(root, Vector3(3.0, 0.4, 0.7), Vector3.ZERO, steel)
	Prim.box(root, Vector3(2.4, 0.2, 0.9), Vector3(-0.1, -0.1, 0), dark)
	# prow wedge
	var prism := PrismMesh.new()
	prism.size = Vector3(0.8, 0.4, 0.7)
	Prim.add(root, prism, steel, Vector3(1.75, 0.0, 0), Vector3(0, 0, -90))
	# armour ribs
	for i in 5:
		Prim.box(root, Vector3(0.08, 0.46, 0.76), Vector3(-1.0 + i * 0.5, 0.0, 0), dark)
	Prim.box(root, Vector3(1.0, 0.03, 0.2), Vector3(0.3, 0.215, 0), red)
	# turrets + bridge
	Prim.cyl(root, 0.16, 0.12, Vector3(0.7, 0.26, 0.2), dark)
	Prim.cyl(root, 0.16, 0.12, Vector3(0.7, 0.26, -0.2), dark)
	Prim.box(root, Vector3(0.7, 0.14, 0.04), Vector3(1.05, 0.29, 0.2), dark)
	Prim.box(root, Vector3(0.7, 0.14, 0.04), Vector3(1.05, 0.29, -0.2), dark)
	Prim.box(root, Vector3(0.4, 0.22, 0.3), Vector3(-0.4, 0.3, 0), steel)
	# engines
	for z in [-0.25, 0.0, 0.25]:
		_engine(root, -1.5, 0.0, z, 0.15, 0.8)
	Prim.sphere(root, 0.05, Vector3(1.5, 0.22, 0), Prim.glow(Color(1.0, 0.25, 0.2), 3.0))


static func _skiff(root: Node3D) -> void:
	var rust := Prim.mat(Color(0.5, 0.4, 0.3), 0.5, 0.85)
	var grey := Prim.mat(Color(0.35, 0.35, 0.38), 0.7, 0.6)
	Prim.capsule_x(root, 0.22, 1.5, Vector3.ZERO, rust)
	Prim.box(root, Vector3(0.5, 0.06, 0.9), Vector3(-0.2, 0.0, 0), grey)
	Prim.sphere(root, 0.14, Vector3(0.6, 0.1, 0), Prim.glow(Color(1.0, 0.8, 0.4), 1.0), Vector3(1.3, 0.8, 1.0))
	_engine(root, -0.85, 0.0, 0.0, 0.12, 0.45)
