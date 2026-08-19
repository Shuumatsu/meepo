module Value = Meepo_storage.List_value

let () =
  let value = Value.of_list [ "b"; "c" ] in
  Value.push value Value.Left [ "a" ];
  Value.push value Value.Right [ "d"; "e" ];
  assert (Value.to_list value = [ "a"; "b"; "c"; "d"; "e" ]);
  assert (Value.length value = 5);
  assert (Value.get value (-1) = Some "e");
  assert (Value.get value 5 = None);
  assert (Value.set value (-2) "D");
  assert (not (Value.set value 8 "x"));
  assert (Value.range value ~start:1 ~stop:(-2) = [ "b"; "c"; "D" ]);
  assert (Value.pop value Value.Left = Some "a");
  assert (Value.pop value Value.Right = Some "e");
  assert (Value.to_list value = [ "b"; "c"; "D" ]);

  let wrapped = Value.create () in
  Value.push wrapped Value.Right [ "0"; "1"; "2"; "3"; "4"; "5"; "6"; "7" ];
  for expected = 0 to 2 do
    assert (Value.pop wrapped Value.Left = Some (string_of_int expected))
  done;
  Value.push wrapped Value.Right [ "8"; "9"; "10"; "11"; "12"; "13"; "14"; "15" ];
  Value.push wrapped Value.Left [ "1"; "2" ];
  assert (Value.to_list wrapped = [ "1"; "2"; "3"; "4"; "5"; "6"; "7"; "8"; "9"; "10"; "11"; "12"; "13"; "14"; "15" ]);

  let removable = Value.of_list [ "a"; "b"; "a"; "b"; "a" ] in
  assert (Value.remove removable ~element:"a" ~count:(-2) = 2);
  assert (Value.to_list removable = [ "a"; "b"; "b" ]);
  assert (Value.remove removable ~element:"b" ~count:0 = 2);
  assert (Value.to_list removable = [ "a" ]);

  let insertable = Value.of_list [ "a"; "b"; "b" ] in
  assert (Value.insert insertable ~position:Value.Before ~pivot:"b" ~element:"x");
  assert (Value.to_list insertable = [ "a"; "x"; "b"; "b" ]);
  assert (Value.insert insertable ~position:Value.After ~pivot:"b" ~element:"y");
  assert (Value.to_list insertable = [ "a"; "x"; "b"; "y"; "b" ]);
  assert (not (Value.insert insertable ~position:Value.After ~pivot:"missing" ~element:"z"));

  Value.trim insertable ~start:1 ~stop:(-2);
  assert (Value.to_list insertable = [ "x"; "b"; "y" ]);
  Value.trim insertable ~start:9 ~stop:10;
  assert (Value.is_empty insertable);
  assert (Value.pop insertable Value.Left = None);
  Value.push insertable Value.Right [ "value" ];
  Value.clear insertable;
  assert (Value.is_empty insertable)
