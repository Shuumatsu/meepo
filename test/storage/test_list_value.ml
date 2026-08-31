module Value = Meepo_storage.List_value

let drain value =
  let rec collect collected =
    match Value.pop value with None -> List.rev collected | Some element -> collect (element :: collected)
  in
  collect []

let () =
  let value = Value.create () in
  assert (Value.is_empty value);
  assert (Value.length value = 0);
  assert (Value.pop value = None);

  Value.push value [ "a" ];
  Value.push value [ "b"; "c" ];
  Value.push value [];
  assert (Value.length value = 3);
  assert (not (Value.is_empty value));
  assert (Value.pop value = Some "a");
  assert (Value.length value = 2);
  assert (drain value = [ "b"; "c" ]);
  assert (Value.is_empty value);
  assert (Value.pop value = None);

  let wrapped = Value.create () in
  Value.push wrapped [ "0"; "1"; "2"; "3"; "4"; "5"; "6"; "7" ];
  for expected = 0 to 2 do
    assert (Value.pop wrapped = Some (string_of_int expected))
  done;
  Value.push wrapped [ "8"; "9"; "10"; "11"; "12"; "13"; "14"; "15" ];
  assert (Value.length wrapped = 13);
  assert (drain wrapped = [ "3"; "4"; "5"; "6"; "7"; "8"; "9"; "10"; "11"; "12"; "13"; "14"; "15" ]);

  let reused = Value.create () in
  Value.push reused [ "only" ];
  assert (Value.pop reused = Some "only");
  Value.push reused [ "again" ];
  assert (Value.pop reused = Some "again");
  assert (Value.is_empty reused)
