type t = { marks : Bytes.t; mutable marked_bytes : int list }

let create ~index_count = { marks = Bytes.make ((index_count + 7) / 8) '\000'; marked_bytes = [] }
let locate index = (index lsr 3, 1 lsl (index land 7))

let is_marked scratch index =
  let byte, bit = locate index in
  Char.code (Bytes.get scratch.marks byte) land bit <> 0

let mark scratch access =
  let contended = ref false in
  Access.iter
    (fun index ->
      if List.exists (is_marked scratch) (Access.contenders index) then contended := true;
      let byte, bit = locate index in
      let marked = Char.code (Bytes.get scratch.marks byte) in
      if marked = 0 then scratch.marked_bytes <- byte :: scratch.marked_bytes;
      Bytes.set scratch.marks byte (Char.chr (marked lor bit)))
    access;
  !contended

let reset scratch =
  List.iter (fun byte -> Bytes.set scratch.marks byte '\000') scratch.marked_bytes;
  scratch.marked_bytes <- []

let is_clear scratch = Bytes.for_all (Char.equal '\000') scratch.marks

let marks_exactly scratch accesses =
  let expected = create ~index_count:(8 * Bytes.length scratch.marks) in
  List.iter (fun access -> ignore (mark expected access : bool)) accesses;
  Bytes.equal scratch.marks expected.marks
