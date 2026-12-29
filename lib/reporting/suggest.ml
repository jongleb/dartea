let distance one other =
  let one = String.lowercase_ascii one and other = String.lowercase_ascii other in
  let these = String.length one and those = String.length other in
  let table = Array.make_matrix (these + 1) (those + 1) 0 in
  for index = 0 to these do
    table.(index).(0) <- index
  done;
  for index = 0 to those do
    table.(0).(index) <- index
  done;
  for row = 1 to these do
    for column = 1 to those do
      let cost = if Char.equal one.[row - 1] other.[column - 1] then 0 else 1 in
      let step =
        Int.min
          (Int.min (table.(row - 1).(column) + 1) (table.(row).(column - 1) + 1))
          (table.(row - 1).(column - 1) + cost)
      in
      let with_swap =
        if
          row > 1 && column > 1
          && Char.equal one.[row - 1] other.[column - 2]
          && Char.equal one.[row - 2] other.[column - 1]
        then Int.min step (table.(row - 2).(column - 2) + 1)
        else step
      in
      table.(row).(column) <- with_swap
    done
  done;
  table.(these).(those)

let nearest ~target written =
  List.map (fun name -> (distance target name, name)) written
  |> List.stable_sort (fun (one, _) (other, _) -> Int.compare one other)
  |> List.map snd
