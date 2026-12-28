open Types

type t = {
  errors : int;
  caught : int;  (* flagged at all *)
  right_reason : int;  (* flagged as the kind of error it really was *)
  fine : int;
  false_alarms : int;
}

let zero = { errors = 0; caught = 0; right_reason = 0; fine = 0; false_alarms = 0 }

let right truth verdict =
  match ((truth : Sim.truth), verdict) with
  | Bad_price, Price_off _ | Bad_qty, Qty_off _ | Was_late, Late _
  | Not_printed, Missing -> true
  | _ -> false

let add s (truth, verdict) =
  let one b = if b then 1 else 0 in
  let flag = Matcher.flagged verdict in
  if Sim.is_error truth then
    { s with
      errors = s.errors + 1;
      caught = s.caught + one flag;
      right_reason = s.right_reason + one (right truth verdict) }
  else { s with fine = s.fine + 1; false_alarms = s.false_alarms + one flag }

(* Grade over several simulated days so one lucky seed can't set the result. *)
let days rules ~seeds ~trades ~noise =
  List.concat_map
    (fun seed ->
      let desk, tape = Sim.make ~seed ~trades ~noise in
      List.map2
        (fun (_, truth) (_, verdict) -> (truth, verdict))
        desk
        (Matcher.run rules (List.map fst desk) tape))
    seeds

let pct a b = if b = 0 then 0. else 100. *. float a /. float b
