(* [RList.for_all] must agree with [List.for_all] on the current contents,
   whatever the patches applied to the list. *)

open ReactiveData

let fn x = x mod 3 <> 0

let check ~what l s =
  let expected = List.for_all fn (RList.value l) in
  if React.S.value s <> expected then
    failwith
      (Printf.sprintf "%s: for_all is %b on [%s]" what (React.S.value s)
         (String.concat "; " (List.map string_of_int (RList.value l))))

(* A move shifts the elements in between: [X (0, 2)] on [1; 3; 2] gives
   [3; 2; 1]. Removing the first element then leaves only valid
   elements. *)
let move_then_remove () =
  let l, h = RList.create [ 1; 3; 2 ] in
  let s = RList.for_all fn l in
  RList.move 0 2 h;
  check ~what:"move" l s;
  RList.remove 0 h;
  check ~what:"move then remove" l s

(* Negative indices count from the end. *)
let negative_indices () =
  let l, h = RList.create [ 1 ] in
  let s = RList.for_all fn l in
  RList.snoc 3 h;
  check ~what:"snoc" l s;
  RList.remove_last (l, h);
  check ~what:"snoc then remove_last" l s;
  RList.patch h [ RList.I (-1, 3); RList.I (-1, 2); RList.R (-2) ];
  check ~what:"negative insert and remove" l s;
  RList.patch h [ RList.I (0, 6); RList.X (-3, 2); RList.U (-1, 4) ];
  check ~what:"negative move and update" l s

(* An index in [0, n - 1] or in [-n, -1]. *)
let index st n =
  let i = Random.State.int st n in
  if Random.State.bool st then i else i - n

let random_op st n =
  let v = Random.State.int st 10 in
  match if n = 0 then 0 else Random.State.int st 4 with
  | 0 -> (RList.I (index st (n + 1), v), n + 1)
  | 1 -> (RList.R (index st n), n - 1)
  | 2 -> (RList.U (index st n, v), n)
  | _ ->
      let i = index st n in
      let pos = if i < 0 then n + i else i in
      let dest = Random.State.int st n in
      (RList.X (i, dest - pos), n)

let random_patch st n =
  let rec ops k n acc =
    if k = 0 then List.rev acc
    else
      let op, n = random_op st n in
      ops (k - 1) n (op :: acc)
  in
  ops (1 + Random.State.int st 4) n []

let random_sequences () =
  let st = Random.State.make [| 42 |] in
  for _ = 1 to 200 do
    let init =
      List.init (Random.State.int st 6) (fun _ -> Random.State.int st 10)
    in
    let l, h = RList.create init in
    let s = RList.for_all fn l in
    for _ = 1 to 50 do
      let n = List.length (RList.value l) in
      if Random.State.int st 20 = 0 then
        RList.set h
          (List.init (Random.State.int st 6) (fun _ -> Random.State.int st 10))
      else RList.patch h (random_patch st n);
      check ~what:"random patches" l s
    done
  done

let () =
  move_then_remove ();
  negative_indices ();
  random_sequences ()
