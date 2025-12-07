let read_entry () = Scanf.scanf_opt "%d-%d%_[,]" (fun x y -> (x,y));;
let to_list (f : unit -> 'a option) =
  let [@tailmodcons] rec helper () =
    match f () with | None -> [] | Some x -> x :: helper ()
  in
  helper ();;

let _invalid (x : int) : bool =
  let s = Int.to_string x in
  let l = String.length s in 
  (l mod 2 = 0) &&
    let a = String.sub s 0 (l/2) in
    s = a ^ a

exception Break

let zmod (unit :'a) (binop : 'a -> 'a -> 'a) (n : int) (x : 'a) =
  if n <= 0 then unit else
  let ctr = ref unit in
  for _i = 1 to n do
    ctr := binop !ctr x
  done;
  !ctr

let nx_string = zmod "" (^);;

let invalid_pt_2 (x : int) : bool =
  let s = Int.to_string x in
  let l = String.length s in
  try
    for i = 1 to l/2 do
      if l mod i = 0 &&
         (let a = String.sub s 0 i in
          s = nx_string (l/i) a)
      then
        raise Break
    done;
    false
  with
  | Break -> true

let sum_invalid lower upper =
  let ctr = ref 0 in
  for i = lower to upper do
    if invalid_pt_2 i then ctr := !ctr + i
  done;
  !ctr

let input = to_list read_entry;;

let () = Printf.printf "%d\n" @@ List.fold_left (fun x (a,b) -> x + sum_invalid a b) 0 input;
