type part =
  | Admitting
  | Anchored of { key : Vll.Sort_key.t; decision : Message.decision }
  | Advancing of Vll.Registration_id.t
  | Queued of Vll.Registration_id.t
  | Granted of Message.grant

type stage = Anchoring of { missing : int } | Converged
type t = { split : Split.t; proposal : Vll.Sort_key.t; key : Vll.Sort_key.t; stage : stage; parts : part array }
type requests = (Cores.Core_id.t * Message.request) list

let unexpected what = invalid_arg ("Admission_round: " ^ what)

let with_part round part state =
  { round with parts = Array.mapi (fun other held -> if other = part then state else held) round.parts }

let start split key operations =
  let admit part shard = (shard, Message.Admit { key; operations = Split.part split operations part }) in
  let part_count = Split.part_count split in
  ( { split; proposal = key; key; stage = Anchoring { missing = part_count }; parts = Array.make part_count Admitting },
    List.mapi admit (Split.shards split) )

let ungranted round =
  Array.fold_left (fun ungranted part -> match part with Granted _ -> ungranted | _ -> ungranted + 1) 0 round.parts

let settled : Message.decision -> part = function Granted grant -> Granted grant | Queued registration -> Queued registration

let converge round =
  let align part anchored : part * (Cores.Core_id.t * Message.request) option =
    match anchored with
    | Anchored { key; decision } when Vll.Sort_key.equal key round.key -> (settled decision, None)
    | Anchored { decision; _ } ->
        let registration = match decision with Granted grant -> grant.registration | Queued registration -> registration in
        (Advancing registration, Some (Split.shard round.split part, Message.Advance { registration; key = round.key }))
    | Admitting | Advancing _ | Queued _ | Granted _ -> unexpected "every part is anchored when the round converges"
  in
  let aligned = Array.mapi align round.parts in
  ({ round with stage = Converged; parts = Array.map fst aligned }, List.filter_map snd (Array.to_list aligned))

let decide round clock ~from (verdict : Message.verdict) =
  Clock.observe clock verdict.watermark;
  Clock.observe clock verdict.key;
  let part = Split.part_on round.split from in
  match (round.stage, round.parts.(part)) with
  | Anchoring { missing }, Admitting ->
      if Vll.Sort_key.compare verdict.key round.proposal < 0 then unexpected "a part anchors no earlier than the proposal";
      let anchored =
        with_part
          { round with key = Vll.Sort_key.max round.key verdict.key }
          part
          (Anchored { key = verdict.key; decision = verdict.decision })
      in
      if missing = 1 then converge anchored else ({ anchored with stage = Anchoring { missing = missing - 1 } }, [])
  | Converged, Advancing _ -> (with_part round part (settled verdict.decision), [])
  | (Anchoring _ | Converged), _ -> unexpected "a verdict reaches only a part that awaits one"

let grant round ~from (grant : Message.grant) =
  let part = Split.part_on round.split from in
  match round.parts.(part) with
  | Anchored { key; decision = Queued _ } when Vll.Sort_key.equal key grant.key ->
      with_part round part (Anchored { key; decision = Granted grant })
  | Queued registration when Vll.Registration_id.equal registration grant.registration && Vll.Sort_key.equal grant.key round.key
    ->
      with_part round part (Granted grant)
  | Advancing registration
    when Vll.Registration_id.equal registration grant.registration && Vll.Sort_key.compare grant.key round.key < 0 ->
      round
  | Admitting | Anchored _ | Advancing _ | Queued _ | Granted _ ->
      unexpected "a grant reaches only the queued registration it names"

let lock round =
  let release part shard : Operation.outcome list option * (Cores.Core_id.t * Message.request) =
    match round.parts.(part) with
    | Granted { registration; reads = Some _ as reads; _ } -> (reads, (shard, Message.Depart registration))
    | Granted { registration; reads = None; _ } -> (None, (shard, Message.Proceed registration))
    | Admitting | Anchored _ | Advancing _ | Queued _ -> unexpected "every part is granted at the lock point"
  in
  let reads, requests = List.split (List.mapi release (Split.shards round.split)) in
  (Gathering.holding round.split reads, requests)
