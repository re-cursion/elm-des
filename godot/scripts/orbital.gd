extends Node3D
## Orbital replay of an elm-des run log: the station is a drum seen from outside, docks
## sit on its hull, ships wait in a holding zone far out, mechanics in suits walk on the
## hull to an assembly module.  Pure presentation: no simulation logic here.
##
## Run:  godot --path godot res://orbital.tscn -- --log=<file> [--speed=N] [--cam=0..5]
## Keys: Space pause, Up/Down speed, R restart, C or 1-6 camera.

const R := 14.0                 # drum radius
const L := 40.0                 # drum length (axis = world X)
const X_D := 6.0                # x of the dock column
const X_H := -11.0              # x of the assembly module
const CONC_OFF := 4.0           # concourse x = X_D - CONC_OFF
const CREW_PER_DOCK := 4
const SLOT_X := 7.6
const SLOT_Z := 4.8
const ARR := Vector3(-40, 8, 32)
const DEP := Vector3(40, 8, 32)
const HOLD := Vector3(-27, 8, 32)
const OUT := Vector3(27, 8, 32)
const DEFAULT_LOG := "../fixtures/dockyard-allhands-seed1.runlog.json"
const CAM_NAMES := ["overview", "docks", "hall", "chase", "crew FPV", "orbit"]

var run_log: RunLog
var speed := 10.0
var paused := false
var quit_at_end := false
var sim_t := 0.0
var next_idx := 0
var cam_mode := 0
var cam: Camera3D
var cam_look := Vector3.ZERO
var quality := "low"
var hud: Label

var workers: Array = []
var dock_theta := {}       # worker id -> theta
var dock_info := {}        # worker id -> {foot, hatch, standby}
var crew := {}
var crew_seat := {}
var node_pos := {}
var node_status := {}
var queue_role := {}       # queue id -> {"kind", "center", "worker", "cap"}
var queue_jobs := {}
var job_vis := {}
var job_moves := {}       # job id -> pending flights
var job_running := {}
var chase_job := -1
var halted := {}
var busy := {}
var completed := 0
var meeting_active := false
var conc_x := X_D - CONC_OFF
var s_hall := 0.0


func _ready() -> void:
	var path := DEFAULT_LOG
	for arg in OS.get_cmdline_user_args():
		if arg.begins_with("--log="):
			path = arg.substr(6)
		elif arg.begins_with("--speed="):
			speed = float(arg.substr(8))
		elif arg.begins_with("--quality="):
			quality = arg.substr(10)
		elif arg.begins_with("--cam="):
			cam_mode = int(arg.substr(6))
		elif arg == "--quit-at-end":
			quit_at_end = true
	run_log = RunLog.load_file(path)
	if run_log == null:
		get_tree().quit(1)
		return
	_build_environment()
	_build_scene()
	_build_hud()


func _process(delta: float) -> void:
	if run_log == null or paused:
		return
	_place_camera(delta)
	var ts := clampf(speed / 10.0, 1.0, 4.0)
	for g in get_tree().get_nodes_in_group("crew"):
		g.time_scale = ts
	sim_t += delta * speed
	while next_idx < run_log.events.size() and float(run_log.events[next_idx]["t"]) <= sim_t:
		_apply(run_log.events[next_idx])
		next_idx += 1
	if sim_t >= run_log.duration and next_idx >= run_log.events.size():
		sim_t = run_log.duration
		if quit_at_end:
			await get_tree().create_timer(1.0).timeout
			get_tree().quit()
	_update_hud()


func _unhandled_key_input(event: InputEvent) -> void:
	if not (event is InputEventKey and event.pressed):
		return
	match event.keycode:
		KEY_SPACE:
			paused = not paused
			get_tree().call_group("crew", "set_process", not paused)
		KEY_UP:
			speed *= 2.0
		KEY_DOWN:
			speed = max(0.5, speed / 2.0)
		KEY_C:
			cam_mode = (cam_mode + 1) % CAM_NAMES.size()
		KEY_1, KEY_2, KEY_3, KEY_4, KEY_5, KEY_6:
			cam_mode = event.keycode - KEY_1
		KEY_R:
			get_tree().reload_current_scene()


# ── Geometry helpers ─────────────────────────────────────────────────────────

## World point at axial position x, angle theta (0 = +Y, PI/2 = +Z, towards the camera), height h.
func _hull_pos(x: float, theta: float, h: float) -> Vector3:
	return Vector3(x, (R + h) * cos(theta), (R + h) * sin(theta))


## A frame standing on the hull: local Y = outward, local X = along the axis, local Z = around.
func _frame(x: float, theta: float) -> Node3D:
	var f := Node3D.new()
	f.position = _hull_pos(x, theta, 0.0)
	f.rotation.x = theta
	add_child(f)
	return f


func _arc_s(theta: float) -> float:
	return theta * R


# ── Scene construction ───────────────────────────────────────────────────────

func _build_environment() -> void:
	var env := Environment.new()
	env.background_mode = Environment.BG_COLOR
	env.background_color = Color(0.004, 0.006, 0.012)
	env.ambient_light_source = Environment.AMBIENT_SOURCE_COLOR
	env.ambient_light_color = Color(0.25, 0.3, 0.42)
	env.ambient_light_energy = 0.5
	env.tonemap_mode = Environment.TONE_MAPPER_FILMIC
	env.glow_enabled = true
	env.glow_intensity = 0.8
	env.glow_bloom = 0.12
	get_viewport().msaa_3d = Viewport.MSAA_4X if quality == "high" else Viewport.MSAA_DISABLED
	var we := WorldEnvironment.new()
	we.environment = env
	add_child(we)
	var sun := DirectionalLight3D.new()
	sun.rotation_degrees = Vector3(-35, -35, 0)
	sun.light_color = Color(1.0, 0.95, 0.88)
	sun.light_energy = 1.1
	add_child(sun)
	var fill := DirectionalLight3D.new()
	fill.rotation_degrees = Vector3(-20, 150, 0)
	fill.light_color = Color(0.5, 0.65, 1.0)
	fill.light_energy = 0.4
	add_child(fill)


func _build_scene() -> void:
	workers = run_log.worker_ids()
	workers.sort()
	add_child(StationFactory.stars(1400, 1500.0))
	_build_drum()
	s_hall = _arc_s(PI * 0.5)
	for i in workers.size():
		dock_theta[workers[i]] = PI * 0.5 + (i - (workers.size() - 1) * 0.5) * deg_to_rad(32.0)
	for id in run_log.nodes:
		_add_node_visual(id, run_log.nodes[id])
	_build_queues()
	_build_crew()
	_build_camera()


func _build_drum() -> void:
	add_child(StationFactory.drum(R, L))
	var rib := Prim.mat(Color(0.18, 0.2, 0.24), 0.85, 0.4)
	for k in 6:
		var x := -L * 0.5 + 4.0 + k * (L - 8.0) / 5.0
		var t := TorusMesh.new()
		t.inner_radius = R + 0.02
		t.outer_radius = R + 0.32
		t.rings = 48
		Prim.add(self, t, rib, Vector3(x, 0, 0), Vector3(0, 0, 90))
	# long window strips along the hull, glowing warm
	var win := Prim.glow(Color(1.0, 0.8, 0.45), 1.2)
	for k in 8:
		var th := PI * 0.5 + (k - 3.5) * deg_to_rad(14.0)
		if absf(th - PI * 0.5) < deg_to_rad(44.0):
			continue   # keep the dock side clear
		var f := _frame(0.0, th)
		Prim.box(f, Vector3(L * 0.8, 0.05, 0.25), Vector3(0, 0.02, 0), win)


func _add_node_visual(id: int, n: Dictionary) -> void:
	var kind := String(n.get("kind", ""))
	var label := String(n.get("label", ""))
	match kind:
		"source", "sink":
			var built := StationFactory.gate(Color(0.25, 0.6, 1.0) if kind == "source" else Color(0.3, 0.9, 0.5))
			var p := ARR if kind == "source" else DEP
			var root: Node3D = built["node"]
			root.scale = Vector3.ONE * 1.6
			root.position = p - Vector3(0, 3.0, 0)
			add_child(root)
			node_pos[id] = p
			node_status[id] = built["status"]
			_add_label(label, p + Vector3(0, 6.0, 0))
		"dispatcher":
			pass   # routing happens in the background: no visual
		"interrupt":
			var f := _frame(X_H, PI * 0.5)
			var built := StationFactory.hall()
			f.add_child(built["node"])
			node_pos[id] = f.position
			node_status[id] = built["status"]
			_add_label(label, _hull_pos(X_H, PI * 0.5, 7.0), 0.6)
		"worker":
			var th: float = dock_theta[id]
			var f := _frame(X_D, th)
			var built := StationFactory.berth(float(n.get("h", 1.0)))
			f.add_child(built["node"])
			node_pos[id] = _hull_pos(X_D, th, 1.4)
			node_status[id] = built["status"]
			_add_label(label, _hull_pos(X_D, th, 6.5))


func _build_queues() -> void:
	var worker_of_queue := {}
	for e in run_log.edges:
		var fr := String(e.get("from", ""))
		var to := String(e.get("to", ""))
		if fr.begins_with("queue:") and to.begins_with("node:"):
			worker_of_queue[int(fr.substr(6))] = int(to.substr(5))
	var feeder_kind := {}
	for e in run_log.edges:
		var fr := String(e.get("from", ""))
		var to := String(e.get("to", ""))
		if fr.begins_with("node:") and to.begins_with("queue:"):
			var nid := int(fr.substr(5))
			var k := String(run_log.nodes.get(nid, {}).get("kind", ""))
			var qid := int(to.substr(6))
			# a queue fed by several workers is the outbound one; keep the first non-worker feeder
			if not feeder_kind.has(qid) or k == "source" or k == "dispatcher":
				feeder_kind[qid] = k
	for id in run_log.queues:
		var q: Dictionary = run_log.queues[id]
		var cap := int(q.get("capacity", 4))
		var kind := "holding"
		var center := HOLD
		var wk := -1
		match String(feeder_kind.get(id, "source")):
			"dispatcher":
				wk = int(worker_of_queue.get(id, workers[0] if not workers.is_empty() else -1))
				kind = "bay"
			"worker":
				kind = "outbound"
				center = OUT
		queue_role[id] = {"kind": kind, "center": center, "worker": wk, "cap": cap}
		queue_jobs[id] = []
		if kind == "bay":
			var th: float = dock_theta.get(wk, PI * 0.5)
			var c := _hull_pos(X_D - 5.0, th, 9.0)
			queue_role[id]["center"] = c
			queue_role[id]["theta"] = th
			_add_label(String(q.get("label", "")), c + Vector3(0, 2.2, 0), 0.7)
		else:
			var g := _queue_grid(cap)
			var len_x := g.x * SLOT_X + 0.6
			var wid_z := g.y * SLOT_Z + 0.6
			var pad := StationFactory.queue_strip(len_x, wid_z)
			pad.position = center - Vector3(0, 0.5, 0)
			add_child(pad)
			for sx in [-1.0, 1.0]:
				for sz in [-1.0, 1.0]:
					var post := Node3D.new()
					post.position = center + Vector3(sx * len_x * 0.5, -0.5, sz * wid_z * 0.5)
					add_child(post)
					Prim.cyl(post, 0.07, 2.6, Vector3(0, 1.3, 0), Prim.mat(Color(0.3, 0.3, 0.34), 0.8, 0.4))
					Prim.sphere(post, 0.2, Vector3(0, 2.7, 0), Prim.glow(Color(0.2, 0.85, 0.95), 2.0))
			_add_label(String(q.get("label", "")), center + Vector3(0, 4.0, wid_z * 0.5 + 1.0), 1.0)


func _build_crew() -> void:
	if workers.is_empty():
		return
	var wy := StationFactory.WALK_Y
	var th_h := PI * 0.5
	var s_walk := s_hall - 0.2
	# hall walkway along the axis, concourse as an arc around the hull
	var hf := _frame(0.0, th_h)
	var door_x := X_H + StationFactory.HALL_W * 0.5
	hf.add_child(StationFactory.walkway(Vector3(door_x, 0, -0.2), Vector3(conc_x, 0, -0.2), 1.6))
	var s_min := INF
	var s_max := -INF
	for w in workers:
		var s_w := _arc_s(dock_theta[w]) + 0.6
		s_min = minf(s_min, s_w)
		s_max = maxf(s_max, s_w)
	var s0 := minf(s_min, s_walk) - 1.2
	var s1 := maxf(s_max, s_walk) + 1.2
	var seg := 1.0
	var n := int(ceil((s1 - s0) / seg))
	for k in n:
		var sc := s0 + (k + 0.5) * seg
		var f := _frame(conc_x, sc / R)
		f.add_child(StationFactory.walkway(Vector3(0, 0, -0.52), Vector3(0, 0, 0.52), 2.2))
	for di in workers.size():
		var w: int = workers[di]
		var th: float = dock_theta[w]
		var s_h := _arc_s(th) + 0.6
		var hatch := Vector3(X_D - 0.1, s_h, 0.85)
		var foot := Vector3(conc_x + 1.0, s_h, wy)
		var df := _frame(X_D, th)
		df.add_child(StationFactory.gangway(Vector3(foot.x - X_D, wy, 0.6), Vector3(hatch.x - X_D, 0.85, 0.6)))
		var standby: Array = []
		var seats: Array = []
		var members: Array = []
		for i in CREW_PER_DOCK:
			var sp := Vector3(conc_x - 0.1 - 0.4 * (i % 2), s_h - 0.5 + 0.45 * i, wy)
			standby.append(sp)
			var k := di * CREW_PER_DOCK + i
			var seat := StationFactory.hall_seat(k)
			seats.append(Vector3(X_H + seat.x, s_hall + seat.z, wy))
			var m := HullCrew.make(k, R)
			m.place(sp)
			m.add_to_group("crew")
			add_child(m)
			members.append(m)
		dock_info[w] = {"foot": foot, "hatch": hatch, "standby": standby}
		crew[w] = members
		crew_seat[w] = seats


func _add_label(text: String, pos: Vector3, scale_f: float = 1.0) -> void:
	var l := Label3D.new()
	l.text = text
	l.billboard = BaseMaterial3D.BILLBOARD_ENABLED
	l.pixel_size = 0.02 * scale_f
	l.position = pos
	l.no_depth_test = true
	l.outline_size = 10
	add_child(l)


# ── Camera ───────────────────────────────────────────────────────────────────

func _build_camera() -> void:
	cam = Camera3D.new()
	cam.fov = 40.0
	cam.far = 4000.0
	add_child(cam)
	cam.position = Vector3(0, 32, 100)
	cam_look = Vector3(0, 4, 20)


func _place_camera(delta: float) -> void:
	var pos: Vector3
	var look: Vector3
	var fov := 40.0
	match cam_mode:
		1:  # docks: close on the dock column, drifting slowly
			var sway := sin(Time.get_ticks_msec() * 0.00007) * 4.0
			pos = Vector3(X_D - 12.0 + sway, 12.0, 44.0)
			look = Vector3(X_D - 2.0, 5.0, 18.0)
			fov = 50.0
		2:  # hall: above the assembly module, looking down into it
			pos = _hull_pos(X_H + 3.0, PI * 0.5, 9.0) + Vector3(0, 0, 3.0)
			look = _hull_pos(X_H, PI * 0.5, 0.8)
			fov = 55.0
		3:  # chase a ship
			var j: Node3D = job_vis.get(chase_job)
			if j == null and not job_vis.is_empty():
				chase_job = job_vis.keys()[0]
				j = job_vis[chase_job]
			if j != null:
				pos = j.position + Vector3(-6.0, 3.5, 9.0)
				look = j.position + Vector3(2.0, 0.0, 0)
			else:
				pos = cam.position
				look = cam_look
			fov = 55.0
		4:  # crew FPV
			var m: Node3D = crew[workers[0]][0] if not workers.is_empty() else null
			if m != null:
				var fwd: Vector3 = m.global_transform.basis.x
				var up: Vector3 = m.global_transform.basis.y
				pos = m.position + up * 1.0 + fwd * 0.1
				look = pos + fwd * 4.0 - up * 0.1
			else:
				pos = cam.position
				look = cam_look
			fov = 75.0
		5:  # slow orbit around the station
			var a := Time.get_ticks_msec() * 0.00008
			pos = Vector3(sin(a) * 90.0, 28.0, cos(a) * 90.0)
			look = Vector3(0, 4, 20) * 0.5
		_:
			pos = Vector3(0, 32, 100)
			look = Vector3(0, 4, 16)
	var k := minf(1.0, delta * 3.0) if cam_mode != 4 else minf(1.0, delta * 8.0)
	cam.position = cam.position.lerp(pos, k)
	cam_look = cam_look.lerp(look, k)
	cam.fov = lerpf(cam.fov, fov, k)
	var up_vec := Vector3.UP
	if cam_mode == 4:
		up_vec = (crew[workers[0]][0] as Node3D).global_transform.basis.y if not workers.is_empty() else Vector3.UP
	cam.look_at(cam_look, up_vec)


func _build_hud() -> void:
	var layer := CanvasLayer.new()
	add_child(layer)
	hud = Label.new()
	hud.position = Vector2(16, 12)
	hud.size = Vector2(900, 150)
	hud.horizontal_alignment = HORIZONTAL_ALIGNMENT_LEFT
	hud.add_theme_font_size_override("font_size", 22)
	hud.add_theme_constant_override("outline_size", 6)
	hud.add_theme_color_override("font_outline_color", Color(0, 0, 0, 0.8))
	layer.add_child(hud)


func _crews_away() -> int:
	var n := 0
	for g in get_tree().get_nodes_in_group("crew"):
		if g.visible and (g as HullCrew).x < conc_x - 3.0:
			n += 1
	return n


func _update_hud() -> void:
	var nw := workers.size()
	var phase := "working"
	if meeting_active:
		phase = "ALL-HANDS: gathering %d/%d" % [halted.size(), nw] if halted.size() < nw else "ALL-HANDS: in meeting"
	elif _crews_away() > 0:
		phase = "crews walking back to the docks (%d)" % _crews_away()
	elif halted.size() > 0:
		phase = "halted (%d/%d)" % [halted.size(), nw]
	hud.text = "%s\nt = %.0f / %.0f   completed: %d   x%.1f%s\n%s\ncamera [C/1-6]: %s" % [
		run_log.title, sim_t, run_log.duration, completed, speed,
		"  [paused]" if paused else "", phase, CAM_NAMES[cam_mode]]


# ── Events ───────────────────────────────────────────────────────────────────

func _apply(e: Dictionary) -> void:
	match String(e["type"]):
		"job-arrived":
			_on_job_arrived(int(e["node"]), int(e["job"]))
		"job-enqueued":
			_on_enqueued(int(e["queue"]), int(e["job"]))
		"job-dequeued":
			_free_slot(int(e["queue"]), int(e["job"]))
		"service-started":
			var w := int(e["node"])
			if not dock_theta.has(w):
				return   # dispatcher: nothing to show
			busy[w] = true
			_crew_board(w)
			_fly(int(e["job"]), node_pos[w], float(dock_theta.get(w, 0.0)))
			_refresh_node(w)
		"service-complete", "service-preempted":
			busy.erase(int(e["node"]))
			_crew_unboard(int(e["node"]))
			_refresh_node(int(e["node"]))
		"job-dropped":
			_free_slot(int(e["queue"]), int(e["job"]))
			_remove_job_later(int(e["job"]))
		"worker-halted":
			halted[int(e["node"])] = true
			_crew_to_hall(int(e["node"]))
			_refresh_node(int(e["node"]))
		"worker-resumed":
			halted.erase(int(e["node"]))
			_crew_back(int(e["node"]))
			_refresh_node(int(e["node"]))
		"meeting-start":
			meeting_active = true
			_refresh_hall()
		"meeting-end":
			meeting_active = false
			_refresh_hall()


func _priority(job_id: int) -> String:
	return String(run_log.jobs.get(job_id, {}).get("priority", "normal"))


func _ensure_job(job_id: int, at: Vector3) -> Node3D:
	if job_vis.has(job_id):
		return job_vis[job_id]
	var size: float = float(run_log.jobs.get(job_id, {}).get("size", 1.0))
	var ship := ShipFactory.make(_priority(job_id), size, job_id)
	ship.position = at
	ship.scale *= 1.5
	add_child(ship)
	job_vis[job_id] = ship
	return ship


## Queue a flight for a ship: turn towards the motion, glide, then settle nose-east, rolled so
## its "up" points away from the hull (roll = hull angle at docks, 0 elsewhere).  Flights run
## one after another, so a short dock visit is really flown to the dock before the ship leaves;
## at most 3 are kept pending so playback never lags far behind the log.
## `free_at_end` makes the ship fly off and disappear (departure).
func _fly(job_id: int, target: Vector3, roll: float = 0.0, free_at_end: bool = false) -> void:
	var j := _ensure_job(job_id, target)
	var moves: Array = job_moves.get(job_id, [])
	moves.append({"target": target, "roll": roll, "free": free_at_end})
	while moves.size() > 3:
		moves.remove_at(0)
	job_moves[job_id] = moves
	if not job_running.get(job_id, false):
		job_running[job_id] = true
		_run_moves(job_id, j)


func _run_moves(job_id: int, j: Node3D) -> void:
	var moves: Array = job_moves[job_id]
	while not moves.is_empty():
		if not is_instance_valid(j):
			break
		var m: Dictionary = moves.pop_front()
		var ts := clampf(speed / 10.0, 1.0, 4.0)
		var target: Vector3 = m["target"]
		var d := target - j.position
		var from_yaw := j.rotation.y
		var from_roll := j.rotation.x
		var travel_yaw := atan2(-d.z, d.x) if Vector2(d.x, d.z).length() > 0.6 else from_yaw
		var dur := clampf(d.length() / 16.0, 0.4, 2.5) / ts
		var tw := create_tween()
		tw.tween_method(_turn.bind(j, false, from_yaw, travel_yaw), 0.0, 1.0, 0.25 / ts)
		tw.tween_property(j, "position", target, dur).set_trans(Tween.TRANS_SINE).set_ease(Tween.EASE_IN_OUT)
		tw.parallel().tween_method(_turn.bind(j, true, from_roll, float(m["roll"])), 0.0, 1.0, dur)
		tw.tween_method(_turn.bind(j, false, travel_yaw, 0.0), 0.0, 1.0, 0.4 / ts)
		if m["free"]:
			tw.tween_property(j, "position", target + Vector3(16, 1, 0), 1.2 / ts).set_delay(0.3 / ts)\
				.set_trans(Tween.TRANS_QUAD).set_ease(Tween.EASE_IN)
		await tw.finished
		if m["free"] and is_instance_valid(j):
			j.queue_free()
			break
	job_running[job_id] = false


func _turn(a: float, j: Node3D, roll: bool, from_a: float, to_a: float) -> void:
	if not is_instance_valid(j):
		return
	if roll:
		j.rotation.x = lerp_angle(from_a, to_a, a)
	else:
		j.rotation.y = lerp_angle(from_a, to_a, a)


func _on_job_arrived(node_id: int, job_id: int) -> void:
	var kind := String(run_log.nodes.get(node_id, {}).get("kind", ""))
	var p: Vector3 = node_pos.get(node_id, ARR)
	if kind == "sink":
		completed += 1
		_fly(job_id, p, 0.0, true)
		job_vis.erase(job_id)
	elif kind == "source":
		_ensure_job(job_id, p)

func _slot_pos(queue_id: int, slot: int) -> Vector3:
	var role: Dictionary = queue_role[queue_id]
	var center: Vector3 = role["center"]
	if role["kind"] == "bay":
		return center
	var cap: int = role["cap"]
	var g := _queue_grid(cap)
	var j := mini(slot, cap - 1)
	var col := j / g.y
	var row := j % g.y
	return center + Vector3((g.x * 0.5 - 0.5 - col) * SLOT_X, 0.0, (row - (g.y - 1) * 0.5) * SLOT_Z)


func _queue_grid(cap: int) -> Vector2i:
	var rows := mini(cap, 4)
	return Vector2i(int(ceil(float(cap) / rows)), rows)


func _on_enqueued(queue_id: int, job_id: int) -> void:
	var list: Array = queue_jobs[queue_id]
	var slot := list.find(-1)
	if slot < 0:
		list.append(job_id)
		slot = list.size() - 1
	else:
		list[slot] = job_id
	var role: Dictionary = queue_role[queue_id]
	var roll := float(role.get("theta", 0.0))
	_fly(job_id, _slot_pos(queue_id, slot), roll)


func _free_slot(queue_id: int, job_id: int) -> void:
	var list: Array = queue_jobs[queue_id]
	var i := list.find(job_id)
	if i >= 0:
		list[i] = -1


func _remove_job_later(job_id: int) -> void:
	var j: Node3D = job_vis.get(job_id)
	job_vis.erase(job_id)
	if j == null:
		return
	await get_tree().create_timer(0.6).timeout
	if is_instance_valid(j):
		j.queue_free()


# ── Crews ────────────────────────────────────────────────────────────────────

func _junction() -> Vector3:
	return Vector3(conc_x, s_hall - 0.2, StationFactory.WALK_Y)


func _hall_door() -> Vector3:
	return Vector3(X_H + StationFactory.HALL_W * 0.5 + 0.5, s_hall - 0.2, StationFactory.WALK_Y)


func _hall_zone(m: HullCrew) -> bool:
	return m.x < conc_x - 1.5 and absf(m.s - (s_hall - 0.2)) < 1.5


func _crew_board(w: int) -> void:
	if not crew.has(w):
		return
	var info: Dictionary = dock_info[w]
	var members: Array = crew[w]
	for i in members.size():
		var m: HullCrew = members[i]
		m.visible = true
		var route: Array = [info["foot"], info["hatch"]]
		if _hall_zone(m):
			route = [_hall_door(), _junction()] + route
		m.go(route, 0.15 * i, func() -> void: m.visible = false)


func _crew_unboard(w: int) -> void:
	if not crew.has(w):
		return
	var info: Dictionary = dock_info[w]
	var members: Array = crew[w]
	for i in members.size():
		var m: HullCrew = members[i]
		if not m.visible:
			m.place(info["hatch"])
			m.visible = true
		m.go([info["foot"], info["standby"][i]], 0.15 * i)


func _crew_to_hall(w: int) -> void:
	if not crew.has(w):
		return
	var info: Dictionary = dock_info[w]
	var members: Array = crew[w]
	for i in members.size():
		var m: HullCrew = members[i]
		if not m.visible:
			m.place(info["hatch"])
			m.visible = true
		m.go([info["foot"], _junction(), _hall_door(), crew_seat[w][i]], 0.2 * i,
			func() -> void: m.face_dir(0.0, -1.0))


func _crew_back(w: int) -> void:
	if not crew.has(w):
		return
	var info: Dictionary = dock_info[w]
	var members: Array = crew[w]
	for i in members.size():
		var m: HullCrew = members[i]
		m.go([_hall_door(), _junction(), info["foot"], info["standby"][i]], 0.2 * i)


# ── Status colours ───────────────────────────────────────────────────────────

func _set_status(node_id: int, color: Color, energy: float) -> void:
	var mat: StandardMaterial3D = node_status.get(node_id)
	if mat == null:
		return
	mat.albedo_color = color
	mat.emission = color
	mat.emission_energy_multiplier = energy


func _refresh_node(node_id: int) -> void:
	if not node_status.has(node_id):
		return
	if halted.has(node_id):
		_set_status(node_id, Color(1.0, 0.15, 0.1), 3.0)
	elif busy.has(node_id):
		_set_status(node_id, Color(0.2, 1.0, 0.4), 2.2)
	else:
		_set_status(node_id, StationFactory.IDLE, 0.6)


func _refresh_hall() -> void:
	for id in run_log.nodes:
		if String(run_log.nodes[id].get("kind", "")) == "interrupt":
			if meeting_active:
				_set_status(id, Color(1.0, 0.55, 0.1), 3.0)
			else:
				_set_status(id, StationFactory.HALL_IDLE, 1.2)
