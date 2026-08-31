type arm_state = Armed | Ready
type registration = Registered of arm_state | Existing of arm_state | Registration_conflict
type rearm = Rearmed of arm_state | Not_registered
type notification = { operation : Operation_id.t; shard : Shard_id.t }
