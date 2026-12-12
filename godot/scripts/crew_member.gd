class_name CrewMember
extends Node3D
## A suited mechanic.  Pure presentation: follows a queue of waypoints in
## wall-clock time (scaled by `time_scale`).  Model faces local +X.

var path: Array = []
var speed := 2.6
var time_scale := 1.0
var delay := 0.0
var on_arrive: Callable = Callable()
var _body: Node3D
var _phase := 0.0


static func make(variant: int) -> CrewMember:
	var m := CrewMember.new()
	m._phase = float(variant) * 1.7
	m._body = Node3D.new()
	m.add_child(m._body)
	var suits := [Color(0.9, 0.45, 0.1), Color(0.85, 0.8, 0.7), Color(0.25, 0.5, 0.75), Color(0.75, 0.2, 0.15)]
	var suit := Prim.mat(suits[variant % suits.size()], 0.2, 0.7)
	var dark := Prim.mat(Color(0.12, 0.12, 0.14), 0.5, 0.6)
	var b := m._body
	Prim.capsule_v(b, 0.1, 0.42, Vector3(0, 0.38, 0), suit)               # torso
	Prim.capsule_v(b, 0.06, 0.34, Vector3(0.0, 0.14, 0.06), suit)         # legs
	Prim.capsule_v(b, 0.06, 0.34, Vector3(0.0, 0.14, -0.06), suit)
	Prim.capsule_v(b, 0.045, 0.3, Vector3(0.0, 0.4, 0.15), suit)          # arms
	Prim.capsule_v(b, 0.045, 0.3, Vector3(0.0, 0.4, -0.15), suit)
	Prim.sphere(b, 0.095, Vector3(0.0, 0.64, 0), Prim.mat(Color(0.9, 0.9, 0.92), 0.3, 0.4))  # helmet
	Prim.sphere(b, 0.07, Vector3(0.05, 0.645, 0), Prim.glow(Color(1.0, 0.8, 0.4), 1.2), Vector3(0.8, 0.9, 1.0))  # visor
	Prim.box(b, Vector3(0.1, 0.26, 0.2), Vector3(-0.12, 0.4, 0), dark)    # backpack
	return m


func go(points: Array, wait: float = 0.0, cb: Callable = Callable()) -> void:
	path = points.duplicate()
	delay = wait
	on_arrive = cb


func face(dir: Vector3) -> void:
	rotation.y = atan2(-dir.z, dir.x)


func _process(delta: float) -> void:
	if delay > 0.0:
		delay -= delta
		return
	if path.is_empty():
		_body.position.y = 0.0
		return
	var target: Vector3 = path[0]
	var to := target - position
	var step := speed * time_scale * delta
	rotation.y = lerp_angle(rotation.y, atan2(-to.z, to.x), minf(1.0, delta * 10.0))
	_body.position.y = absf(sin(_phase + Time.get_ticks_msec() * 0.012 * time_scale)) * 0.05
	if to.length() <= step:
		position = target
		path.pop_front()
		if path.is_empty() and on_arrive.is_valid():
			var cb := on_arrive
			on_arrive = Callable()
			cb.call()
	else:
		position += to.normalized() * step
