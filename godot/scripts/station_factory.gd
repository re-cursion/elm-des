class_name StationFactory
extends RefCounted
## Procedural Tycho Station dockyard parts.  Builders return
## {"node": Node3D, "status": StandardMaterial3D} where `status` is the beacon
## material the replay recolours (idle / busy / halted).

const GRID_SHADER := """
shader_type spatial;
uniform vec3 base_col = vec3(0.045, 0.05, 0.06);
uniform vec3 hole_col = vec3(0.012, 0.014, 0.02);
varying vec3 wp;
void vertex() { wp = (MODEL_MATRIX * vec4(VERTEX, 1.0)).xyz; }
void fragment() {
	// perforated grating: small square holes, plus faint big panel seams
	vec2 f = fract(wp.xz * 3.0);
	float hole = step(0.2, f.x) * step(f.x, 0.8) * step(0.2, f.y) * step(f.y, 0.8);
	vec2 p = wp.xz / 6.0;
	vec2 g = abs(fract(p - 0.5) - 0.5) / fwidth(p);
	float seam = 1.0 - min(min(g.x, g.y), 1.0);
	vec3 c = mix(base_col, hole_col, hole);
	c += vec3(0.05, 0.06, 0.08) * seam;
	ALBEDO = c;
	ROUGHNESS = 0.5;
	METALLIC = 0.8;
}
"""

const DRUM_SHADER := """
shader_type spatial;
varying vec2 uv;
void vertex() { uv = UV; }
void fragment() {
	vec2 cell = vec2(floor(uv.x * 90.0), floor(uv.y * 40.0));
	float r = fract(sin(dot(cell, vec2(12.9, 78.2))) * 43758.5);
	vec3 hull = vec3(0.34, 0.31, 0.26) * (0.75 + 0.35 * r);
	float seam = step(0.94, fract(uv.x * 90.0)) + step(0.94, fract(uv.y * 40.0));
	hull *= 1.0 - 0.5 * clamp(seam, 0.0, 1.0);
	float band = step(0.47, uv.y) * step(uv.y, 0.5);
	float win = step(0.8, fract(uv.x * 180.0)) * step(0.55, fract(uv.y * 40.0)) * step(0.6, r);
	ALBEDO = mix(hull, vec3(0.1, 0.3, 0.6), band);
	ROUGHNESS = 0.7;
	METALLIC = 0.3;
	EMISSION = vec3(1.0, 0.8, 0.5) * win * 1.2 + vec3(0.1, 0.4, 1.0) * band * 0.8;
}
"""

const IDLE := Color(1.0, 0.7, 0.2)
const HALL_IDLE := Color(0.15, 0.7, 1.0)


static func _shader_mat(code: String) -> ShaderMaterial:
	var sh := Shader.new()
	sh.code = code
	var m := ShaderMaterial.new()
	m.shader = sh
	return m


static func _beacon() -> StandardMaterial3D:
	return Prim.glow(IDLE, 0.6)


static func deck(width: float, depth: float, center: Vector3) -> Node3D:
	var root := Node3D.new()
	var floor_mesh := BoxMesh.new()
	floor_mesh.size = Vector3(width, 0.4, depth)
	Prim.add(root, floor_mesh, _shader_mat(GRID_SHADER), center + Vector3(0, -0.2, 0))
	# glowing safety edge along the open (space-facing) side and the front
	var edge := Prim.glow(Color(0.15, 0.75, 1.0), 1.4)
	Prim.box(root, Vector3(width, 0.08, 0.12), center + Vector3(0, 0.04, -depth * 0.5 + 0.06), edge)
	Prim.box(root, Vector3(width, 0.08, 0.12), center + Vector3(0, 0.04, depth * 0.5 - 0.06), edge)
	return root


## Landing berth; `scale_f` grows the pad for bigger ship classes.
static func berth(scale_f: float) -> Dictionary:
	var root := Node3D.new()
	var pad_w := 2.6 + scale_f * 0.9
	var pad_d := 2.2 + scale_f * 0.6
	var steel := Prim.mat(Color(0.2, 0.22, 0.26), 0.8, 0.45)
	var red := Prim.mat(Color(0.65, 0.09, 0.07), 0.5, 0.55)
	var white := Prim.mat(Color(0.85, 0.85, 0.85), 0.3, 0.6)
	var dark := Prim.mat(Color(0.1, 0.11, 0.13), 0.8, 0.5)
	var hazard := Prim.mat(Color(0.9, 0.7, 0.1), 0.3, 0.6)
	Prim.box(root, Vector3(pad_w, 0.16, pad_d), Vector3(0, 0.08, 0), steel)
	# hazard rim
	for sz in [-1.0, 1.0]:
		Prim.box(root, Vector3(pad_w, 0.18, 0.1), Vector3(0, 0.09, sz * (pad_d * 0.5 - 0.05)), hazard)
	for sx in [-1.0, 1.0]:
		Prim.box(root, Vector3(0.1, 0.18, pad_d), Vector3(sx * (pad_w * 0.5 - 0.05), 0.09, 0), hazard)
	# centre marking
	Prim.cyl(root, minf(pad_w, pad_d) * 0.3, 0.02, Vector3(0, 0.17, 0), dark)
	Prim.cyl(root, minf(pad_w, pad_d) * 0.22, 0.03, Vector3(0, 0.17, 0), Prim.glow(Color(0.15, 0.75, 1.0), 0.8))
	# service gantries (arch-shaped)
	var status := _beacon()
	var post_h := 1.6 + scale_f * 0.6
	for sz in [-1.0, 1.0]:
		var z: float = sz * (pad_d * 0.5 + 0.1)
		Prim.box(root, Vector3(0.18, post_h, 0.18), Vector3(-pad_w * 0.3, post_h * 0.5, z), red)
		Prim.box(root, Vector3(0.18, post_h, 0.18), Vector3(pad_w * 0.3, post_h * 0.5, z), red)
		Prim.box(root, Vector3(pad_w * 0.7, 0.16, 0.2), Vector3(0, post_h, z), red)
		for k in 4:
			Prim.box(root, Vector3(0.2, 0.12, 0.2), Vector3(-pad_w * 0.3, 0.3 + k * post_h * 0.24, z), white)
			Prim.box(root, Vector3(0.2, 0.12, 0.2), Vector3(pad_w * 0.3, 0.3 + k * post_h * 0.24, z), white)
		Prim.sphere(root, 0.12, Vector3(0, post_h + 0.16, z), status)
		# crane arm reaching over the pad
		Prim.box(root, Vector3(0.1, 0.1, pad_d * 0.45), Vector3(pad_w * 0.3, post_h - 0.1, z - sz * pad_d * 0.22), dark)
	var lamp := SpotLight3D.new()
	lamp.position = Vector3(0, 6.5, 0)
	lamp.rotation_degrees = Vector3(-90, 0, 0)
	lamp.light_color = Color(0.8, 0.9, 1.0)
	lamp.light_energy = 6.0
	lamp.spot_range = 9.0
	lamp.spot_angle = 38.0
	root.add_child(lamp)
	return {"node": root, "status": status}


## Docking ring gate (arrivals / departure).
static func gate(color: Color) -> Dictionary:
	var root := Node3D.new()
	var steel := Prim.mat(Color(0.22, 0.24, 0.28), 0.8, 0.4)
	var ring := TorusMesh.new()
	ring.inner_radius = 1.5
	ring.outer_radius = 1.9
	Prim.add(root, ring, steel, Vector3(0, 1.9, 0), Vector3(0, 0, 90))
	var status := Prim.glow(color, 1.4)
	var lights := TorusMesh.new()
	lights.inner_radius = 1.38
	lights.outer_radius = 1.5
	Prim.add(root, lights, status, Vector3(0, 1.9, 0), Vector3(0, 0, 90))
	for sz in [-1.0, 1.0]:
		Prim.box(root, Vector3(0.5, 1.9, 0.4), Vector3(0, 0.95, sz * 2.0), steel)
	return {"node": root, "status": status}


static func tower(h: float) -> Dictionary:
	var root := Node3D.new()
	var steel := Prim.mat(Color(0.25, 0.27, 0.3), 0.8, 0.45)
	var height := 2.6 * h
	Prim.cyl(root, 0.7, height, Vector3(0, height * 0.5, 0), steel, Vector3.ZERO, 0.45)
	var glass := Prim.mat(Color(0.3, 0.7, 0.9, 0.7), 0.1, 0.1, Color(0.2, 0.6, 0.8), 1.2)
	glass.transparency = BaseMaterial3D.TRANSPARENCY_ALPHA
	Prim.cyl(root, 0.9, 0.5, Vector3(0, height + 0.25, 0), glass)
	Prim.cyl(root, 1.0, 0.1, Vector3(0, height + 0.55, 0), steel)
	Prim.cyl(root, 0.03, 0.9, Vector3(0, height + 1.0, 0), steel)
	var status := _beacon()
	Prim.sphere(root, 0.09, Vector3(0, height + 1.5, 0), status)
	return {"node": root, "status": status}


const HALL_W := 5.8
const HALL_D := 4.4
const WALK_Y := 0.3

## Bosmang's assembly hall: open to the front and east side.  Origin = hall centre on the floor.
static func hall() -> Dictionary:
	var root := Node3D.new()
	var steel := Prim.mat(Color(0.2, 0.21, 0.24), 0.8, 0.5)
	var dark := Prim.mat(Color(0.1, 0.11, 0.13), 0.8, 0.5)
	var status := Prim.glow(HALL_IDLE, 1.2)
	Prim.box(root, Vector3(HALL_W, WALK_Y, HALL_D), Vector3(0, WALK_Y * 0.5, 0), steel)
	# octagon-style shell: solid back panel, glazed chamfered corners and west side
	var glass := Prim.glow(Color(0.25, 0.6, 0.9), 0.5)
	glass.albedo_color.a = 0.22
	glass.transparency = BaseMaterial3D.TRANSPARENCY_ALPHA
	var ch := 1.3   # chamfer size
	Prim.box(root, Vector3(HALL_W - 2.0 * ch, 2.6, 0.2), Vector3(0, 1.6, -HALL_D * 0.5), steel)
	Prim.box(root, Vector3(0.2, 2.6, HALL_D - 2.0 * ch), Vector3(-HALL_W * 0.5, 1.6, 0), steel)
	var diag := sqrt(2.0) * ch
	for sx in [-1.0, 1.0]:
		var c := Vector3(sx * (HALL_W * 0.5 - ch * 0.5), 1.6, -HALL_D * 0.5 + ch * 0.5)
		var rot := Vector3(0, 45.0 * sx, 0)
		Prim.box(root, Vector3(diag, 2.6, 0.06), c, glass, rot)
		for e in [-0.5, 0.5]:
			Prim.box(root, Vector3(0.07, 2.6, 0.1), c + Vector3(0, 0, 0) + Vector3(cos(deg_to_rad(45.0 * sx)), 0, -sin(deg_to_rad(45.0 * sx))) * e * diag, dark)
	# glazed front-west corner
	var fc := Vector3(-HALL_W * 0.5 + ch * 0.5, 1.6, HALL_D * 0.5 - ch * 0.5)
	Prim.box(root, Vector3(diag, 2.6, 0.06), fc, glass, Vector3(0, -45.0, 0))
	Prim.box(root, Vector3(0.1, 2.6, 0.1), Vector3(-HALL_W * 0.5, 1.6, HALL_D * 0.5 - ch), dark)
	# window band across the solid walls
	Prim.box(root, Vector3(HALL_W - 2.0 * ch, 0.35, 0.22), Vector3(0, 2.2, -HALL_D * 0.5), Prim.glow(Color(0.2, 0.6, 1.0), 0.8))
	# roof frame (rafters only, so the camera can see inside)
	for i in 5:
		var x := -HALL_W * 0.5 + i * (HALL_W / 4.0)
		Prim.box(root, Vector3(0.14, 0.14, HALL_D), Vector3(x, 2.95, 0), dark)
	Prim.box(root, Vector3(HALL_W, 0.14, 0.14), Vector3(0, 2.95, HALL_D * 0.5), dark)
	for sx in [-1.0, 1.0]:
		Prim.box(root, Vector3(0.2, 2.6, 0.2), Vector3(sx * HALL_W * 0.5, 1.6, HALL_D * 0.5), steel)
	# podium + screen on the back wall
	Prim.box(root, Vector3(1.8, 0.55, 0.7), Vector3(0, WALK_Y + 0.27, -HALL_D * 0.5 + 0.7), dark)
	Prim.box(root, Vector3(1.7, 0.04, 0.6), Vector3(0, WALK_Y + 0.56, -HALL_D * 0.5 + 0.7), status)
	Prim.box(root, Vector3(3.4, 1.3, 0.06), Vector3(0, 1.8, -HALL_D * 0.5 + 0.13), Prim.glow(Color(0.1, 0.35, 0.8), 1.3))
	# LED edge lines (floor border + roof frame), the Ops-room look
	for sx in [-1.0, 1.0]:
		Prim.box(root, Vector3(0.05, 0.05, HALL_D), Vector3(sx * (HALL_W * 0.5 - 0.1), WALK_Y + 0.03, 0), status)
		Prim.box(root, Vector3(0.05, 0.05, HALL_D), Vector3(sx * (HALL_W * 0.5 - 0.1), 2.88, 0), status)
	Prim.box(root, Vector3(HALL_W, 0.05, 0.05), Vector3(0, 2.88, HALL_D * 0.5 - 0.1), status)
	# benches (3 rows x 2)
	for row in 3:
		for side in [-1.0, 1.0]:
			Prim.box(root, Vector3(2.1, 0.12, 0.3), Vector3(side * 1.2, WALK_Y + 0.2, -0.3 + row * 0.75 + 0.0), dark)
	return {"node": root, "status": status}


## Seat position (world offset from hall centre) for crew slot k of n.
static func hall_seat(k: int) -> Vector3:
	var row := k / 4
	var col := k % 4
	return Vector3((col - 1.5) * 0.9, WALK_Y, -0.1 + row * 0.75)


## Raised walkway strip between two points (axis-aligned), width w.
static func walkway(a: Vector3, b: Vector3, w: float) -> Node3D:
	var root := Node3D.new()
	var mid := (a + b) * 0.5
	var size := Vector3(absf(b.x - a.x) + w, WALK_Y, absf(b.z - a.z) + w)
	var plate := Prim.mat(Color(0.2, 0.19, 0.18), 0.6, 0.6)
	Prim.box(root, size, Vector3(mid.x, WALK_Y * 0.5, mid.z), plate)
	var stripe := Prim.glow(Color(1.0, 0.7, 0.2), 0.9)
	if absf(b.x - a.x) > absf(b.z - a.z):
		Prim.box(root, Vector3(size.x, 0.02, 0.06), Vector3(mid.x, WALK_Y + 0.01, mid.z), stripe)
	else:
		Prim.box(root, Vector3(0.06, 0.02, size.z), Vector3(mid.x, WALK_Y + 0.01, mid.z), stripe)
	return root


## Ramp from `from` (walkway level) up to `to` (ship hatch).
static func gangway(from: Vector3, to: Vector3) -> Node3D:
	var root := Node3D.new()
	var dir := to - from
	var len := dir.length()
	var holder := Node3D.new()
	holder.position = (from + to) * 0.5
	root.add_child(holder)
	holder.basis = Basis.looking_at(dir.normalized(), Vector3.UP)
	var steel := Prim.mat(Color(0.3, 0.3, 0.33), 0.8, 0.45)
	Prim.box(holder, Vector3(0.7, 0.06, len), Vector3.ZERO, steel)
	for sx in [-1.0, 1.0]:
		Prim.box(holder, Vector3(0.04, 0.3, len), Vector3(sx * 0.34, 0.16, 0), Prim.glow(Color(1.0, 0.7, 0.2), 0.8))
	return root


## Back wall of the bay: pillars + lintel with open window bays to space.
static func back_wall(x0: float, x1: float, z: float) -> Node3D:
	var root := Node3D.new()
	var steel := Prim.mat(Color(0.16, 0.16, 0.18), 0.8, 0.5)
	var trim := Prim.glow(Color(0.15, 0.75, 1.0), 1.2)
	var red := Prim.mat(Color(0.6, 0.08, 0.06), 0.5, 0.55)
	Prim.box(root, Vector3(x1 - x0, 1.2, 0.5), Vector3((x0 + x1) * 0.5, 0.6, z), steel)
	Prim.box(root, Vector3(x1 - x0, 0.7, 0.5), Vector3((x0 + x1) * 0.5, 6.4, z), steel)
	Prim.box(root, Vector3(x1 - x0, 0.06, 0.06), Vector3((x0 + x1) * 0.5, 6.0, z + 0.28), trim)
	var n := int((x1 - x0) / 6.0)
	for i in n + 1:
		var x := x0 + i * ((x1 - x0) / n)
		Prim.box(root, Vector3(0.6, 6.8, 0.7), Vector3(x, 3.4, z), red)
		for k in 6:
			Prim.box(root, Vector3(0.64, 0.4, 0.74), Vector3(x, 0.8 + k * 1.0, z), Prim.mat(Color(0.85, 0.85, 0.85), 0.3, 0.6))
	return root


## Flat marked holding bay.
static func queue_strip(length: float, width: float) -> Node3D:
	var root := Node3D.new()
	Prim.box(root, Vector3(length, 0.06, width), Vector3(0, 0.03, 0), Prim.mat(Color(0.14, 0.16, 0.2), 0.7, 0.5))
	var light := Prim.glow(Color(0.2, 0.8, 0.9), 1.0)
	var n := int(length / 0.8)
	for i in n:
		var x := -length * 0.5 + (i + 0.5) * (length / n)
		Prim.box(root, Vector3(0.25, 0.04, 0.05), Vector3(x, 0.08, width * 0.5 - 0.06), light)
		Prim.box(root, Vector3(0.25, 0.04, 0.05), Vector3(x, 0.08, -width * 0.5 + 0.06), light)
	return root


## Overhead structural arch across the deck (z span), standing on the deck at x.
static func arch(span: float, height: float) -> Node3D:
	var root := Node3D.new()
	var steel := Prim.mat(Color(0.16, 0.17, 0.2), 0.8, 0.5)
	var light := Prim.glow(Color(0.9, 0.95, 1.0), 1.6)
	for sz in [-1.0, 1.0]:
		Prim.box(root, Vector3(0.35, height, 0.35), Vector3(0, height * 0.5, sz * span * 0.5), steel)
	Prim.box(root, Vector3(0.35, 0.4, span + 0.35), Vector3(0, height, 0), steel)
	Prim.box(root, Vector3(0.1, 0.06, span * 0.8), Vector3(0, height - 0.23, 0), light)
	return root


## The big rotating habitat drum behind the dockyard (axis along X).
static func drum(radius: float, length: float) -> Node3D:
	var root := Node3D.new()
	var m := CylinderMesh.new()
	m.top_radius = radius
	m.bottom_radius = radius
	m.height = length
	m.radial_segments = 48
	var mi := Prim.add(root, m, _shader_mat(DRUM_SHADER), Vector3.ZERO, Vector3(0, 0, 90))
	mi.name = "Drum"
	var cap := Prim.mat(Color(0.2, 0.21, 0.25), 0.85, 0.4)
	for sx in [-1.0, 1.0]:
		Prim.cyl(root, radius * 1.04, 6.0, Vector3(sx * length * 0.5, 0, 0), cap, Vector3(0, 0, 90))
	return root


static func stars(count: int, radius: float) -> Node3D:
	var mm := MultiMesh.new()
	mm.transform_format = MultiMesh.TRANSFORM_3D
	var q := SphereMesh.new()
	q.radius = 0.5
	q.height = 1.0
	q.radial_segments = 4
	q.rings = 2
	mm.mesh = q
	mm.instance_count = count
	var rng := RandomNumberGenerator.new()
	rng.seed = 7
	for i in count:
		var dir := Vector3(rng.randf_range(-1, 1), rng.randf_range(-1, 1), rng.randf_range(-1, 1)).normalized()
		var s := rng.randf_range(0.4, 1.4)
		mm.set_instance_transform(i, Transform3D(Basis.from_scale(Vector3.ONE * s), dir * radius))
	var mmi := MultiMeshInstance3D.new()
	mmi.multimesh = mm
	mmi.material_override = Prim.glow(Color(0.9, 0.95, 1.0), 1.5)
	mmi.cast_shadow = GeometryInstance3D.SHADOW_CASTING_SETTING_OFF
	return mmi


## Open steel-truss roof (beams + cold white lamp panels) like the Tycho dock halls.
static func truss(x0: float, x1: float, z0: float, z1: float, y: float) -> Node3D:
	var root := Node3D.new()
	var steel := Prim.mat(Color(0.12, 0.13, 0.15), 0.8, 0.5)
	var lamp := Prim.glow(Color(0.85, 0.92, 1.0), 2.2)
	var cx := (x0 + x1) * 0.5
	var cz := (z0 + z1) * 0.5
	var n := int((x1 - x0) / 7.0)
	for i in n + 1:
		var x := x0 + i * ((x1 - x0) / n)
		Prim.box(root, Vector3(0.22, 0.4, z1 - z0), Vector3(x, y, cz), steel)
		Prim.box(root, Vector3(0.7, 0.05, 2.2), Vector3(x + 1.5, y - 0.25, cz - 4.0), lamp)
		Prim.box(root, Vector3(0.7, 0.05, 2.2), Vector3(x + 1.5, y - 0.25, cz + 4.0), lamp)
	Prim.box(root, Vector3(x1 - x0, 0.3, 0.22), Vector3(cx, y + 0.05, z0), steel)
	return root


## Stack of cargo crates and gas cylinders.
static func props(seed_v: int) -> Node3D:
	var root := Node3D.new()
	var rng := RandomNumberGenerator.new()
	rng.seed = seed_v
	var crate := Prim.mat(Color(0.2, 0.22, 0.25), 0.6, 0.55)
	var stripe := Prim.mat(Color(0.9, 0.7, 0.1), 0.3, 0.6)
	var steel := Prim.mat(Color(0.7, 0.72, 0.75), 0.9, 0.3)
	for i in 4:
		var w := rng.randf_range(0.7, 1.1)
		var h := rng.randf_range(0.5, 0.9)
		var x := (i % 2) * 1.0
		var z := (i / 2) * 0.9
		Prim.box(root, Vector3(w, h, 0.8), Vector3(x, h * 0.5, z), crate)
		Prim.box(root, Vector3(w + 0.02, 0.06, 0.82), Vector3(x, h * 0.7, z), stripe)
	for i in 3:
		Prim.cyl(root, 0.17, 0.95, Vector3(-0.8 - i * 0.4, 0.48, 0.2), steel)
		Prim.sphere(root, 0.17, Vector3(-0.8 - i * 0.4, 0.97, 0.2), steel)
	return root
