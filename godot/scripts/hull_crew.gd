class_name HullCrew
extends Node3D
## A suited mechanic walking on the outside of the cylindrical hull.
## Position is (x along the axis, s = arc length around the hull, h = height above it).
## Same interface as CrewMember (go / face_dir / time_scale) so the replay logic is shared in spirit.

var radius := 16.0
var x := 0.0
var s := 0.0
var h := 0.0
var phi := 0.0
var path: Array = []          # Vector3(x, s, h)
var speed := 2.6
var time_scale := 1.0
var delay := 0.0
var on_arrive: Callable = Callable()
var model: CrewMember
var _phase := 0.0


static func make(variant: int, hull_radius: float) -> HullCrew:
	var c := HullCrew.new()
	c.radius = hull_radius
	c._phase = variant * 1.7
	c.model = CrewMember.make(variant)
	c.model.scale = Vector3.ONE * 1.5
	c.model.set_process(false)
	c.add_child(c.model)
	return c


func place(p: Vector3) -> void:
	x = p.x
	s = p.y
	h = p.z
	_apply()


func face_dir(dx: float, ds: float) -> void:
	phi = atan2(-ds, dx)
	_apply()


func go(points: Array, wait: float = 0.0, cb: Callable = Callable()) -> void:
	path = points.duplicate()
	delay = wait
	on_arrive = cb


func _apply() -> void:
	var th := s / radius
	var r := radius + h
	position = Vector3(x, r * cos(th), r * sin(th))
	basis = Basis(Vector3.RIGHT, th) * Basis(Vector3.UP, phi)


func _process(delta: float) -> void:
	if delay > 0.0:
		delay -= delta
		return
	if path.is_empty():
		model.position.y = 0.0
		return
	var t: Vector3 = path[0]
	var to := Vector3(t.x - x, t.y - s, t.z - h)
	var step := speed * time_scale * delta
	phi = lerp_angle(phi, atan2(-to.y, to.x), minf(1.0, delta * 10.0))
	model.position.y = absf(sin(_phase + Time.get_ticks_msec() * 0.012 * time_scale)) * 0.05
	if to.length() <= step:
		x = t.x
		s = t.y
		h = t.z
		path.pop_front()
		_apply()
		if path.is_empty() and on_arrive.is_valid():
			var cb := on_arrive
			on_arrive = Callable()
			cb.call()
	else:
		var d := to.normalized() * step
		x += d.x
		s += d.y
		h += d.z
		_apply()
