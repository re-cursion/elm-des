class_name ModelSlots
extends RefCounted
## Swappable model slots.  If `res://assets/models/<slot>.glb` exists it is used,
## otherwise the procedural fallback builds the model.  This lets hand-made or
## downloaded assets replace any procedural model later without code changes.


static func instance(slot: String, fallback: Callable) -> Node3D:
	var path := "res://assets/models/%s.glb" % slot
	if ResourceLoader.exists(path):
		var res: Variant = load(path)
		if res is PackedScene:
			return (res as PackedScene).instantiate()
	return fallback.call()
