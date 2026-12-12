extends Node3D
## Replays an elm-des run log in 3D.  Pure presentation: every visual change is
## driven by an event from the log; there is no simulation logic here.
##
## Run:    godot --path godot -- --log=../fixtures/dockyard-allhands-seed3.runlog.json
## Record: godot --path godot --write-movie renders/clip.avi --fixed-fps 30 \
##              -- --log=<file> --speed=12 --quit-at-end
## Keys:   Space pause/resume, Up/Down speed x2, R restart.

const WORLD_SCALE := 1.0 / 60.0   # scenario pixels -> world units
const DEFAULT_LOG := "../fixtures/dockyard-allhands-seed3.runlog.json"

var run_log: RunLog
var speed := 10.0          # simulated time units per real second
var paused := false
var quit_at_end := false
var sim_t := 0.0
var next_idx := 0

var node_pos := {}         # node id -> Vector3
var queue_pos := {}        # queue id -> Vector3
var node_mat := {}         # node id -> StandardMaterial3D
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
	env.background_color = Color(0.02, 0.03, 0.06)
	env.ambient_light_source = Environment.AMBIENT_SOURCE_COLOR
	env.ambient_light_color = Color(0.35, 0.4, 0.5)
	var we := WorldEnvironment.new()
	we.environment = env
	add_child(we)
	var sun := DirectionalLight3D.new()
	sun.rotation_degrees = Vector3(-50, -35, 0)
	sun.light_energy = 1.2
	add_child(sun)


func _to_world(n: Dictionary) -> Vector3:
	return Vector3(float(n["x"]) * WORLD_SCALE, 0.0, float(n["y"]) * WORLD_SCALE)


func _build_scene() -> void:
	var minp := Vector3(INF, 0, INF)
	var maxp := Vector3(-INF, 0, -INF)
	for id in run_log.nodes:
		var n: Dictionary = run_log.nodes[id]
		var p := _to_world(n)
		node_pos[id] = p
		_add_node_visual(id, n, p)
		minp = Vector3(min(minp.x, p.x), 0, min(minp.z, p.z))
		maxp = Vector3(max(maxp.x, p.x), 0, max(maxp.z, p.z))
	for id in run_log.queues:
		var q: Dictionary = run_log.queues[id]
		var p := _to_world(q)
		queue_pos[id] = p
		queue_jobs[id] = []
		_add_queue_visual(q, p)
	_add_deck(minp, maxp)
	_build_camera((minp + maxp) * 0.5, maxp - minp)


func _kind_color(kind: String) -> Color:
	match kind:
		"source": return Color(0.25, 0.55, 0.9)
		"dispatcher": return Color(0.7, 0.55, 0.2)
		"worker": return Color(0.45, 0.5, 0.55)
		"sink": return Color(0.3, 0.7, 0.45)
		"interrupt": return Color(0.6, 0.3, 0.6)
	return Color(0.5, 0.5, 0.5)


func _add_node_visual(id: int, n: Dictionary, p: Vector3) -> void:
	var kind := String(n.get("kind", ""))
	var h: float = float(n.get("h", 1.0)) * 0.6
	var mesh := BoxMesh.new()
	mesh.size = Vector3(1.0, h, 1.0)
	var mat := StandardMaterial3D.new()
	mat.albedo_color = _kind_color(kind)
	mat.emission_enabled = true
	mat.emission = Color.BLACK
	var mi := MeshInstance3D.new()
	mi.mesh = mesh
	mi.material_override = mat
	mi.position = p + Vector3(0, h * 0.5, 0)
	add_child(mi)
	node_mat[id] = mat
	_add_label(String(n.get("label", "")), p + Vector3(0, h + 0.5, 0))


func _add_queue_visual(q: Dictionary, p: Vector3) -> void:
	var mesh := BoxMesh.new()
	mesh.size = Vector3(1.6, 0.08, 0.7)
	var mat := StandardMaterial3D.new()
	mat.albedo_color = Color(0.18, 0.2, 0.26)
	var mi := MeshInstance3D.new()
	mi.mesh = mesh
	mi.material_override = mat
	mi.position = p + Vector3(0, 0.04, 0)
	add_child(mi)
	_add_label(String(q.get("label", "")), p + Vector3(0, 0.45, 0.55), 0.6)


func _add_label(text: String, pos: Vector3, scale_f: float = 1.0) -> void:
	var l := Label3D.new()
	l.text = text
	l.billboard = BaseMaterial3D.BILLBOARD_ENABLED
	l.pixel_size = 0.006 * scale_f
	l.position = pos
	l.no_depth_test = true
	add_child(l)


func _add_deck(minp: Vector3, maxp: Vector3) -> void:
	var mesh := BoxMesh.new()
	var size := maxp - minp + Vector3(4, 0, 4)
	mesh.size = Vector3(size.x, 0.1, size.z)
	var mat := StandardMaterial3D.new()
	mat.albedo_color = Color(0.1, 0.12, 0.16)
	var mi := MeshInstance3D.new()
	mi.mesh = mesh
	mi.material_override = mat
	mi.position = (minp + maxp) * 0.5 + Vector3(0, -0.05, 0)
	add_child(mi)


func _build_camera(center: Vector3, extent: Vector3) -> void:
	var cam := Camera3D.new()
	cam.projection = Camera3D.PROJECTION_ORTHOGONAL
	cam.size = max(extent.x, extent.z * 1.8) + 4.0
	add_child(cam)
	cam.position = center + Vector3(10, 10, 10)
	cam.look_at(center, Vector3.UP)


func _build_hud() -> void:
	var layer := CanvasLayer.new()
	add_child(layer)
	hud = Label.new()
	hud.position = Vector2(16, 12)
	hud.add_theme_font_size_override("font_size", 22)
	layer.add_child(hud)


func _update_hud() -> void:
	var workers := run_log.worker_ids().size()
	var phase := "working"
	if meeting_active:
		phase = "ALL-HANDS: gathering %d/%d" % [halted.size(), workers] if halted.size() < workers else "ALL-HANDS: in meeting"
	elif halted.size() > 0:
		phase = "halted (%d/%d)" % [halted.size(), workers]
	hud.text = "%s\nt = %.0f / %.0f   completed: %d   x%.1f%s\n%s" % [
		run_log.title, sim_t, run_log.duration, completed, speed,
		"  [paused]" if paused else "", phase]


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
			busy[int(e["node"])] = true
			_move_job(int(e["job"]), node_pos.get(int(e["node"]), Vector3.ZERO) + Vector3(0, 0.9, 0))
			_refresh_node(int(e["node"]))
		"service-complete", "service-preempted":
			busy.erase(int(e["node"]))
			_refresh_node(int(e["node"]))
		"job-dropped":
			_on_dropped(int(e["queue"]), int(e["job"]))
		"worker-halted":
			halted[int(e["node"])] = true
			_refresh_node(int(e["node"]))
		"worker-resumed":
			halted.erase(int(e["node"]))
			_refresh_node(int(e["node"]))
		"meeting-start":
			meeting_active = true
			meeting_started_at = float(e["t"])
		"meeting-end":
			meeting_active = false
		# unknown / not yet visualised types are ignored on purpose (forward compatible)


func _job_color(job_id: int) -> Color:
	match String(run_log.jobs.get(job_id, {}).get("priority", "normal")):
		"critical": return Color(0.9, 0.2, 0.2)
		"high": return Color(0.95, 0.65, 0.2)
		"low": return Color(0.6, 0.6, 0.7)
	return Color(0.85, 0.85, 0.9)


func _ensure_job(job_id: int, at: Vector3) -> Node3D:
	if job_vis.has(job_id):
		return job_vis[job_id]
	var size: float = float(run_log.jobs.get(job_id, {}).get("size", 1.0))
	var mesh := PrismMesh.new()
	var s := 0.25 + 0.15 * size
	mesh.size = Vector3(s, s * 0.5, s * 1.6)
	var mat := StandardMaterial3D.new()
	mat.albedo_color = _job_color(job_id)
	var mi := MeshInstance3D.new()
	mi.mesh = mesh
	mi.material_override = mat
	mi.position = at
	add_child(mi)
	job_vis[job_id] = mi
	return mi


func _move_job(job_id: int, target: Vector3) -> void:
	var j := _ensure_job(job_id, target)
	var t := create_tween()
	t.tween_property(j, "position", target, 0.35).set_trans(Tween.TRANS_SINE)


func _on_job_arrived(node_id: int, job_id: int) -> void:
	var kind := String(run_log.nodes.get(node_id, {}).get("kind", ""))
	var p: Vector3 = node_pos.get(node_id, Vector3.ZERO) + Vector3(0, 0.9, 0)
	if kind == "sink":
		completed += 1
		_move_job(job_id, p)
		_remove_job_later(job_id)
	else:
		_ensure_job(job_id, p)
		_move_job(job_id, p)


func _on_enqueued(queue_id: int, job_id: int) -> void:
	var list: Array = queue_jobs[queue_id]
	list.append(job_id)
	_layout_queue(queue_id)


func _on_dequeued(queue_id: int, _node_id: int, job_id: int) -> void:
	var list: Array = queue_jobs[queue_id]
	list.erase(job_id)
	_layout_queue(queue_id)


func _on_dropped(queue_id: int, job_id: int) -> void:
	var list: Array = queue_jobs[queue_id]
	list.erase(job_id)
	_layout_queue(queue_id)
	_remove_job_later(job_id)


func _layout_queue(queue_id: int) -> void:
	var list: Array = queue_jobs[queue_id]
	var base: Vector3 = queue_pos[queue_id]
	for i in list.size():
		_move_job(list[i], base + Vector3(-0.6 + 0.3 * i, 0.3, 0))


func _remove_job_later(job_id: int) -> void:
	var j: Node3D = job_vis.get(job_id)
	job_vis.erase(job_id)
	if j == null:
		return
	await get_tree().create_timer(0.6).timeout
	if is_instance_valid(j):
		j.queue_free()


func _refresh_node(node_id: int) -> void:
	var mat: StandardMaterial3D = node_mat.get(node_id)
	if mat == null:
		return
	var kind := String(run_log.nodes.get(node_id, {}).get("kind", ""))
	var base := _kind_color(kind)
	if halted.has(node_id):
		mat.albedo_color = Color(0.75, 0.2, 0.2)
		mat.emission = Color(0.3, 0.0, 0.0)
	elif busy.has(node_id):
		mat.albedo_color = base
		mat.emission = Color(0.0, 0.25, 0.1)
	else:
		mat.albedo_color = base
		mat.emission = Color.BLACK
