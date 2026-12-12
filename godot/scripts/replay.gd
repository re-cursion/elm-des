extends Node3D
## Replays an elm-des run log in 3D.  Pure presentation: every visual change is
## driven by an event from the log; there is no simulation logic here.
##
## Run:    godot --path godot -- --log=../fixtures/dockyard-allhands-seed1.runlog.json
## Record: godot --path godot --write-movie renders/clip.avi --fixed-fps 30 \
##              -- --log=<file> --speed=12 --quit-at-end
## Keys:   Space pause/resume, Up/Down speed x2, R restart.

const WORLD_X := 1.0 / 19.0       # scenario pixels -> world units (x)
const WORLD_Z := 1.7 / 25.0       # (y -> z; stretched so docks don't hide each other)
const CREW_PER_DOCK := 4
const DEFAULT_LOG := "../fixtures/dockyard-allhands-seed1.runlog.json"

var run_log: RunLog
var speed := 10.0          # simulated time units per real second
var paused := false
var quit_at_end := false
var sim_t := 0.0
var next_idx := 0

var node_pos := {}         # node id -> Vector3
var queue_pos := {}        # queue id -> Vector3
var node_status := {}      # node id -> beacon StandardMaterial3D
var queue_cap := {}
var queue_len := {}
var job_moves := {}
var job_running := {}
var job_heading := {}      # job id -> last heading (radians)
var cam: Camera3D
var cam_target := Vector3.ZERO
var cam_dist := 40.0
var cam_angle := 0.0
var orbit := false
var cam_mode := 0   # 0 overview, 1 cinematic, 2 hall, 3 chase ship, 4 crew FPV
const CAM_NAMES := ["overview", "cinematic", "hall", "chase", "crew FPV"]
var chase_job := -1
var cam_center := Vector3.ZERO
var cam_extent := Vector3.ONE
var quality := "low"   # low | high  (high enables SSAO + soft shadows)
var drum: Node3D
var hall_pos := Vector3.ZERO
var walk_z := 1.0
var conc_x := 0.0
var dock_info := {}        # worker id -> {foot, hatch, standby: Array}
var crew := {}             # worker id -> Array[CrewMember]
var crew_seat := {}        # worker id -> Array[Vector3]
var job_vis := {}          # job id -> Node3D
var queue_jobs := {}       # queue id -> Array of job ids
var halted := {}           # worker id -> true
var busy := {}             # node id -> true
var completed := 0
var meeting_active := false
var meeting_started_at := 0.0

var hud: Label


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
		elif arg == "--orbit":
			orbit = true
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
	if drum != null:
		drum.rotate_x(delta * 0.02)
	if orbit and cam != null:
		cam_angle += delta * 0.08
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
		KEY_R:
			get_tree().reload_current_scene()


# ── Scene construction ───────────────────────────────────────────────────────

func _build_environment() -> void:
	var env := Environment.new()
	env.background_mode = Environment.BG_COLOR
	env.background_color = Color(0.008, 0.01, 0.02)
	env.ambient_light_source = Environment.AMBIENT_SOURCE_COLOR
	env.ambient_light_color = Color(0.2, 0.27, 0.4)
	env.ambient_light_energy = 0.45
	env.tonemap_mode = Environment.TONE_MAPPER_FILMIC
	env.glow_enabled = true
	env.glow_intensity = 0.9
	env.glow_bloom = 0.15
	env.ssao_enabled = quality == "high"
	get_viewport().msaa_3d = Viewport.MSAA_4X if quality == "high" else Viewport.MSAA_DISABLED
	var we := WorldEnvironment.new()
	we.environment = env
	add_child(we)
	var sun := DirectionalLight3D.new()
	sun.rotation_degrees = Vector3(-52, -28, 0)
	sun.light_color = Color(0.8, 0.88, 1.0)
	sun.light_energy = 0.7
	sun.shadow_enabled = true
	sun.directional_shadow_max_distance = 90.0
	sun.directional_shadow_mode = DirectionalLight3D.SHADOW_ORTHOGONAL
	if quality != "high":
		sun.light_angular_distance = 0.0
	add_child(sun)
	var fill := DirectionalLight3D.new()
	fill.rotation_degrees = Vector3(-30, 150, 0)
	fill.light_color = Color(0.5, 0.65, 1.0)
	fill.light_energy = 0.35
	add_child(fill)


func _to_world(n: Dictionary) -> Vector3:
	return Vector3(float(n["x"]) * WORLD_X, 0.0, float(n["y"]) * WORLD_Z)


func _build_scene() -> void:
	var minp := Vector3(INF, 0, INF)
	var maxp := Vector3(-INF, 0, -INF)
	for id in run_log.nodes:
		var p := _to_world(run_log.nodes[id])
		minp = Vector3(minf(minp.x, p.x), 0, minf(minp.z, p.z))
		maxp = Vector3(maxf(maxp.x, p.x), 0, maxf(maxp.z, p.z))
	var center := (minp + maxp) * 0.5
	var extent := maxp - minp

	var x0 := minp.x - 6.0
	var x1 := maxp.x + 8.0
	var z_back := -3.5
	var z_front := maxp.z + 7.5
	add_child(StationFactory.deck(x1 - x0 + 2.0, z_front - z_back, Vector3((x0 + x1) * 0.5, 0, (z_back + z_front) * 0.5)))
	add_child(StationFactory.back_wall(x0, x1, z_back - 0.2))
	add_child(StationFactory.truss(x0, x1, z_back, (z_back + z_front) * 0.45, 12.0))
	for k in 5:
		var pr := StationFactory.props(k + 3)
		pr.position = Vector3(x0 + 4.0 + k * (x1 - x0 - 8.0) / 4.0, 0, z_back + 1.2)
		add_child(pr)
	for id in run_log.nodes:
		var n: Dictionary = run_log.nodes[id]
		var p := _to_world(n)
		node_pos[id] = p
		_add_node_visual(id, n, p)
	for id in run_log.queues:
		var q: Dictionary = run_log.queues[id]
		var p := _to_world(q)
		queue_pos[id] = p
		queue_jobs[id] = []
		queue_cap[id] = int(q.get("capacity", 4))
		var qg := _queue_grid(queue_cap[id])
		var strip_len := 2.6 if queue_cap[id] <= 2 else qg.x * SLOT_X + 0.4
		var strip_w := 2.0 if queue_cap[id] <= 2 else qg.y * SLOT_Z + 0.4
		queue_len[id] = strip_len
		var strip := StationFactory.queue_strip(strip_len, strip_w)
		strip.position = p
		add_child(strip)
		_add_label(String(q.get("label", "")), p + Vector3(0, 0.7, strip_w * 0.5 + 0.5), 0.7)
	_build_crew(minp, maxp)
	_build_backdrop(center, minp, extent)
	_build_camera(center, extent)


func _build_crew(minp: Vector3, maxp: Vector3) -> void:
	var workers := run_log.worker_ids()
	workers.sort()
	if workers.is_empty():
		return
	if hall_pos == Vector3.ZERO:
		hall_pos = Vector3(minp.x, 0, minp.z - 3.0)
	var dock_x := 0.0
	var last_z := 0.0
	for w in workers:
		dock_x = maxf(dock_x, node_pos[w].x)
		last_z = maxf(last_z, node_pos[w].z)
	conc_x = dock_x + 3.6
	walk_z = hall_pos.z - 0.2
	var hall_east := hall_pos.x + StationFactory.HALL_W * 0.5
	add_child(StationFactory.walkway(Vector3(conc_x, 0, walk_z), Vector3(conc_x, 0, last_z + 1.2), 2.2))
	add_child(StationFactory.walkway(Vector3(hall_east, 0, walk_z), Vector3(conc_x, 0, walk_z), 1.6))
	var wy := StationFactory.WALK_Y
	for di in workers.size():
		var w: int = workers[di]
		var dp: Vector3 = node_pos[w]
		var hatch := Vector3(dp.x + 0.1, 0.85, dp.z + 0.6)
		var foot := Vector3(conc_x - 1.0, wy, hatch.z)
		add_child(StationFactory.gangway(foot, hatch))
		var standby: Array = []
		var seats: Array = []
		var members: Array = []
		for i in CREW_PER_DOCK:
			var sp := Vector3(conc_x + 0.1 + 0.4 * (i % 2), wy, hatch.z - 0.5 + 0.45 * i)
			standby.append(sp)
			var k := di * CREW_PER_DOCK + i
			seats.append(hall_pos + StationFactory.hall_seat(k))
			var m := CrewMember.make(k)
			m.scale = Vector3.ONE * 1.5
			m.position = sp
			m.add_to_group("crew")
			add_child(m)
			members.append(m)
		dock_info[w] = {"foot": foot, "hatch": hatch, "standby": standby}
		crew[w] = members
		crew_seat[w] = seats


func _hall_door() -> Vector3:
	return Vector3(hall_pos.x + StationFactory.HALL_W * 0.5 + 0.5, StationFactory.WALK_Y, walk_z)


func _junction() -> Vector3:
	return Vector3(conc_x, StationFactory.WALK_Y, walk_z)


func _crew_board(w: int) -> void:
	if not crew.has(w):
		return
	var info: Dictionary = dock_info[w]
	var members: Array = crew[w]
	for i in members.size():
		var m: CrewMember = members[i]
		m.visible = true
		var route: Array = [info["foot"], info["hatch"]]
		if _in_hall_zone(m.position):   # still back at the hall: walk the whole way
			route = [_hall_door(), _junction()] + route
		m.go(route, 0.15 * i, func() -> void: m.visible = false)


func _crew_unboard(w: int) -> void:
	if not crew.has(w):
		return
	var info: Dictionary = dock_info[w]
	var members: Array = crew[w]
	for i in members.size():
		var m: CrewMember = members[i]
		if not m.visible:
			m.position = info["hatch"]
			m.visible = true
		m.go([info["foot"], info["standby"][i]], 0.15 * i)


func _crew_to_hall(w: int) -> void:
	if not crew.has(w):
		return
	var info: Dictionary = dock_info[w]
	var members: Array = crew[w]
	for i in members.size():
		var m: CrewMember = members[i]
		if not m.visible:
			m.position = info["hatch"]
			m.visible = true
		var seat: Vector3 = crew_seat[w][i]
		m.go([info["foot"], _junction(), _hall_door(), seat], 0.2 * i,
			func() -> void: m.face(Vector3(0, 0, -1)))


func _crew_back(w: int) -> void:
	if not crew.has(w):
		return
	var info: Dictionary = dock_info[w]
	var members: Array = crew[w]
	for i in members.size():
		var m: CrewMember = members[i]
		m.go([_hall_door(), _junction(), info["foot"], info["standby"][i]], 0.2 * i)


func _build_backdrop(center: Vector3, minp: Vector3, extent: Vector3) -> void:
	drum = StationFactory.drum(130.0, 420.0)
	drum.position = Vector3(center.x + 20.0, -80.0, minp.z - 330.0)
	add_child(drum)
	var st := StationFactory.stars(1200, 1500.0)
	st.position = center
	add_child(st)


func _add_node_visual(id: int, n: Dictionary, p: Vector3) -> void:
	var kind := String(n.get("kind", ""))
	var h := float(n.get("h", 1.0))
	var built: Dictionary
	match kind:
		"source":
			built = StationFactory.gate(Color(0.25, 0.6, 1.0))
		"sink":
			built = StationFactory.gate(Color(0.3, 0.9, 0.5))
		"dispatcher":
			return   # routing is invisible
		"interrupt":
			built = StationFactory.hall()
		_:
			built = StationFactory.berth(h)
	var root: Node3D = built["node"]
	root.position = p
	if kind == "interrupt":
		root.position = p + Vector3(0, 0, -0.4)
		hall_pos = root.position
	add_child(root)
	node_status[id] = built["status"]
	_add_label(String(n.get("label", "")), p + Vector3(0, 3.6 if kind != "worker" else 3.4, 0), 1.0)


func _add_label(text: String, pos: Vector3, scale_f: float = 1.0) -> void:
	var l := Label3D.new()
	l.text = text
	l.billboard = BaseMaterial3D.BILLBOARD_ENABLED
	l.pixel_size = 0.009 * scale_f
	l.position = pos
	l.no_depth_test = true
	l.outline_size = 10
	add_child(l)


func _build_camera(center: Vector3, extent: Vector3) -> void:
	cam = Camera3D.new()
	cam.fov = 36.0
	cam.far = 3000.0
	add_child(cam)
	cam_target = center
	cam_center = center
	cam_extent = extent
	cam_dist = maxf(maxf(extent.x * 1.05, extent.z * 2.3), 34.0)
	cam_angle = 0.0
	_place_camera(1.0)


## Desired camera pose per mode; eased towards so mode switches glide.
func _place_camera(delta: float) -> void:
	var pos: Vector3
	var look: Vector3
	var fov := 36.0
	match cam_mode:
		1:  # cinematic: low and wide, drifting along the dock line
			var sway := sin(Time.get_ticks_msec() * 0.00006) * cam_extent.x * 0.35
			pos = cam_center + Vector3(sway, 3.2, cam_extent.z * 0.5 + 15.0)
			look = cam_center + Vector3(sway * 0.5, 1.4, 0.0)
			fov = 48.0
		2:  # hall: inside looking at the assembly crowd
			pos = hall_pos + Vector3(3.6, 3.0, 5.2)
			look = hall_pos + Vector3(0, 0.9, -0.5)
			fov = 55.0
		3:  # chase: follow a ship (latest arrival, else first)
			var j: Node3D = job_vis.get(chase_job)
			if j == null and not job_vis.is_empty():
				chase_job = job_vis.keys()[0]
				j = job_vis[chase_job]
			if j != null:
				pos = j.position + Vector3(-3.5, 2.2, 4.8)
				look = j.position + Vector3(1.0, 0.2, 0)
			else:
				pos = cam.position
				look = cam_center
			fov = 55.0
		4:  # crew FPV: eyes of the first mechanic
			var ws := run_log.worker_ids()
			ws.sort()
			var m: Node3D = crew[ws[0]][0] if not ws.is_empty() else null
			if m != null:
				var fwd := Vector3(cos(m.rotation.y), 0, -sin(m.rotation.y))
				pos = m.position + Vector3(0, 1.0, 0) + fwd * 0.1
				look = pos + fwd * 4.0 + Vector3(0, -0.1, 0)
			else:
				pos = cam.position
				look = cam_center
			fov = 75.0
		_:  # overview
			var dir := Vector3(sin(cam_angle) * 0.3, 0.62, cos(cam_angle) * 0.8).normalized()
			pos = cam_center + dir * cam_dist
			look = cam_center + Vector3(0, 0.5, 0)
	var k := minf(1.0, delta * 3.0) if cam_mode != 4 else minf(1.0, delta * 8.0)
	cam.position = cam.position.lerp(pos, k)
	cam_target = cam_target.lerp(look, k)
	cam.fov = lerpf(cam.fov, fov, k)
	cam.look_at(cam_target, Vector3.UP)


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


func _in_hall_zone(p: Vector3) -> bool:
	return p.x < conc_x - 4.2 and absf(p.z - walk_z) < 1.5


func _crews_away() -> int:
	var n := 0
	for g in get_tree().get_nodes_in_group("crew"):
		if g.visible and _in_hall_zone(g.position):
			n += 1
	return n


func _update_hud() -> void:
	var workers := run_log.worker_ids().size()
	var phase := "working"
	if meeting_active:
		phase = "ALL-HANDS: gathering %d/%d" % [halted.size(), workers] if halted.size() < workers else "ALL-HANDS: in meeting"
	elif _crews_away() > 0:
		phase = "crews walking back to the docks (%d)" % _crews_away()
	elif halted.size() > 0:
		phase = "halted (%d/%d)" % [halted.size(), workers]
	hud.text = "%s\nt = %.0f / %.0f   completed: %d   x%.1f%s\n%s\ncamera [C/1-5]: %s" % [
		run_log.title, sim_t, run_log.duration, completed, speed,
		"  [paused]" if paused else "", phase, CAM_NAMES[cam_mode]]


# ── Event application ────────────────────────────────────────────────────────

func _apply(e: Dictionary) -> void:
	match String(e["type"]):
		"job-arrived":
			_on_job_arrived(int(e["node"]), int(e["job"]))
		"job-enqueued":
			_on_enqueued(int(e["queue"]), int(e["job"]))
		"job-dequeued":
			_on_dequeued(int(e["queue"]), int(e["node"]), int(e["job"]))
		"service-started":
			if String(run_log.nodes.get(int(e["node"]), {}).get("kind", "")) != "worker":
				return
			busy[int(e["node"])] = true
			_crew_board(int(e["node"]))
			_move_job(int(e["job"]), _berth_spot(int(e["node"])))
			_refresh_node(int(e["node"]))
		"service-complete", "service-preempted":
			busy.erase(int(e["node"]))
			_crew_unboard(int(e["node"]))
			_refresh_node(int(e["node"]))
		"job-dropped":
			_on_dropped(int(e["queue"]), int(e["job"]))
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
			meeting_started_at = float(e["t"])
			_refresh_hall()
		"meeting-end":
			meeting_active = false
			_refresh_hall()
		# unknown / not yet visualised types are ignored on purpose (forward compatible)


func _priority(job_id: int) -> String:
	return String(run_log.jobs.get(job_id, {}).get("priority", "normal"))


func _ensure_job(job_id: int, at: Vector3) -> Node3D:
	if job_vis.has(job_id):
		return job_vis[job_id]
	var size: float = float(run_log.jobs.get(job_id, {}).get("size", 1.0))
	var ship := ShipFactory.make(_priority(job_id), size, job_id)
	ship.position = at
	add_child(ship)
	job_vis[job_id] = ship
	job_heading[job_id] = 0.0
	return ship


## Queue a move for a ship.  Moves run one after another (a short dock visit is really
## flown before the ship leaves) and are speed-scaled; at most 3 stay pending.
## `final_yaw` (radians, NAN = keep the travel heading) settles the ship; `free_at_end`
## makes it fly on to `far` and disappear.
func _move_job(job_id: int, target: Vector3, final_yaw: float = NAN, free_at_end: bool = false,
		far: Vector3 = Vector3.ZERO) -> void:
	var j := _ensure_job(job_id, target)
	var moves: Array = job_moves.get(job_id, [])
	moves.append({"target": target, "yaw": final_yaw, "free": free_at_end, "far": far})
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
		var tw := create_tween()
		var from_a: float = j.rotation.y
		var want := from_a
		if Vector2(d.x, d.z).length() > 0.3:
			want = atan2(-d.z, d.x)
		tw.tween_method(_yaw.bind(j, from_a, want), 0.0, 1.0, 0.3 / ts)
		tw.tween_property(j, "position", target, clampf(d.length() / 9.0, 0.25, 1.4) / ts)\
			.set_trans(Tween.TRANS_SINE).set_ease(Tween.EASE_IN_OUT)
		if not is_nan(float(m["yaw"])):
			tw.tween_method(_yaw.bind(j, want, float(m["yaw"])), 0.0, 1.0, 0.3 / ts)
		if m["free"]:
			tw.tween_property(j, "position", m["far"], 1.2 / ts).set_delay(0.4 / ts)\
				.set_trans(Tween.TRANS_QUAD).set_ease(Tween.EASE_IN)
		await tw.finished
		if m["free"] and is_instance_valid(j):
			j.queue_free()
			break
	job_running[job_id] = false


func _yaw(a: float, j: Node3D, from_a: float, to_a: float) -> void:
	if is_instance_valid(j):
		j.rotation.y = lerp_angle(from_a, to_a, a)


func _berth_spot(node_id: int) -> Vector3:
	return node_pos.get(node_id, Vector3.ZERO) + Vector3(0, 0.8, 0)


func _on_job_arrived(node_id: int, job_id: int) -> void:
	var kind := String(run_log.nodes.get(node_id, {}).get("kind", ""))
	var p := _berth_spot(node_id)
	if kind == "sink":
		completed += 1
		_move_job(job_id, p, NAN, true, p + Vector3(9, 1.0, 0))
		job_vis.erase(job_id)
	elif kind == "source":
		_ensure_job(job_id, p)


func _on_enqueued(queue_id: int, job_id: int) -> void:
	# Slot-based parking: a ship keeps its slot until it leaves, so nobody shuffles.
	var list: Array = queue_jobs[queue_id]
	var slot := list.find(-1)
	if slot < 0:
		list.append(job_id)
	else:
		list[slot] = job_id
	_layout_queue(queue_id)


func _on_dequeued(queue_id: int, _node_id: int, job_id: int) -> void:
	_free_slot(queue_id, job_id)


func _on_dropped(queue_id: int, job_id: int) -> void:
	_free_slot(queue_id, job_id)
	_remove_job_later(job_id)


func _free_slot(queue_id: int, job_id: int) -> void:
	var list: Array = queue_jobs[queue_id]
	var i := list.find(job_id)
	if i >= 0:
		list[i] = -1


const SLOT_X := 3.9   # parking slot size for waiting ships (ships are ~3.5 long)
const SLOT_Z := 2.0


func _queue_grid(cap: int) -> Vector2i:
	var rows := mini(cap, 4)
	return Vector2i(int(ceil(float(cap) / rows)), rows)   # (cols, rows)


func _layout_queue(queue_id: int) -> void:
	var list: Array = queue_jobs[queue_id]
	var base: Vector3 = queue_pos[queue_id]
	var cap: int = queue_cap[queue_id]
	var g := _queue_grid(cap)
	for i in list.size():
		if list[i] < 0:
			continue
		var off := Vector3.ZERO
		if cap > 2:
			var j := mini(i, cap - 1)
			# front of the queue sits nearest the exit (east), rows filled in turn
			var col := j / g.y
			var row := j % g.y
			off = Vector3((g.x * 0.5 - 0.5 - col) * SLOT_X, 0, (row - (g.y - 1) * 0.5) * SLOT_Z)
		_move_job(list[i], base + off + Vector3(0, 0.45, 0), 0.0 if cap > 2 else NAN)   # park nose-east


func _remove_job_later(job_id: int) -> void:
	var j: Node3D = job_vis.get(job_id)
	job_vis.erase(job_id)
	if j == null:
		return
	await get_tree().create_timer(0.6).timeout
	if is_instance_valid(j):
		j.queue_free()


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
