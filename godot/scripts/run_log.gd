class_name RunLog
extends RefCounted
## Loads an elm-des run log (docs/event-log-format.md, version 1).
## Read-only data holder: no simulation logic lives here.

var data: Dictionary = {}
var events: Array = []
var duration: float = 0.0
var nodes: Dictionary = {}    # int id -> node dict from the scenario
var queues: Dictionary = {}   # int id -> queue dict
var jobs: Dictionary = {}     # int id -> {priority, label, size, arrivedAt}
var edges: Array = []         # scenario edges: {"from": "node:1", "to": "queue:1"}
var summary: Dictionary = {}
var title: String = ""


static func load_file(path: String) -> RunLog:
	var f := FileAccess.open(path, FileAccess.READ)
	if f == null:
		push_error("RunLog: cannot open %s" % path)
		return null
	var parsed: Variant = JSON.parse_string(f.get_as_text())
	if typeof(parsed) != TYPE_DICTIONARY or parsed.get("format", "") != "elm-des-runlog":
		push_error("RunLog: %s is not an elm-des-runlog file" % path)
		return null
	if int(parsed.get("version", 0)) != 1:
		push_warning("RunLog: unsupported version %s (expected 1)" % str(parsed.get("version")))
	var log := RunLog.new()
	log.data = parsed
	log.events = parsed.get("events", [])
	log.duration = float(parsed.get("run", {}).get("duration", 0.0))
	log.summary = parsed.get("summary", {})
	var scenario: Dictionary = parsed.get("scenario", {})
	log.title = String(scenario.get("meta", {}).get("title", "elm-des run"))
	log.edges = scenario.get("edges", [])
	for n in scenario.get("nodes", []):
		log.nodes[int(n["id"])] = n
	for q in scenario.get("queues", []):
		log.queues[int(q["id"])] = q
	for key in parsed.get("jobs", {}):
		log.jobs[int(key)] = parsed["jobs"][key]
	return log


func worker_ids() -> Array:
	var ids: Array = []
	for id in nodes:
		if nodes[id].get("kind", "") == "worker":
			ids.append(id)
	return ids
