open Tapecheck

let usage =
  "usage:\n\
  \  tapecheck check DESK.csv TAPE.csv   compare two files and list problems\n\
  \  tapecheck eval                      grade the rules on simulated days\n\
  \  tapecheck demo DIR                  write a simulated desk.csv and tape.csv"

let check desk tape =
  let rules = Rules.default in
  let results = Matcher.run rules (Parse.desk desk) (Parse.tape tape) in
  let bad = List.filter (fun (_, v) -> Matcher.flagged v) results in
  List.iter
    (fun ((t : Types.desk_trade), v) ->
      Printf.printf "%s  %s  %-4s %5d @ %s  %s\n" t.id (Parse.show_time t.time)
        t.symbol t.qty (Parse.show_price t.price)
        (Matcher.explain rules t v))
    bad;
  Printf.printf "%d trades checked, %d need a look\n" (List.length results)
    (List.length bad);
  if bad <> [] then exit 1

let seeds = List.init 20 (fun i -> i + 1)

let eval () =
  let trades = 300 and noise = 8_000 in
  Printf.printf
    "20 simulated days, %d desk trades a day hidden in %d other prints\n\n"
    trades noise;
  Printf.printf "%8s  %14s  %13s  %13s\n" "window" "errors caught"
    "right reason" "false alarms";
  List.iter
    (fun s ->
      let rules = { Rules.default with window = s * 1000 } in
      let r =
        List.fold_left Score.add Score.zero
          (Score.days rules ~seeds ~trades ~noise)
      in
      Printf.printf "%7ds  %13.1f%%  %12.1f%%  %12.1f%%\n" s
        (Score.pct r.caught r.errors)
        (Score.pct r.right_reason r.errors)
        (Score.pct r.false_alarms r.fine))
    [ 2; 5; 10; 15; 20; 30; 60; 120 ];
  Printf.printf "\nBy error type, at the default %ds window:\n"
    (Rules.default.window / 1000);
  let all = Score.days Rules.default ~seeds ~trades ~noise in
  List.iter
    (fun truth ->
      let r =
        List.filter (fun (t, _) -> t = truth) all
        |> List.fold_left Score.add Score.zero
      in
      Printf.printf "  %-14s caught %4d of %4d\n" (Sim.name truth) r.caught
        r.errors)
    [ Sim.Bad_price; Bad_qty; Was_late; Not_printed ]

let demo dir =
  let desk, tape = Sim.make ~seed:7 ~trades:60 ~noise:1_500 in
  let write name rows =
    let oc = open_out (Filename.concat dir name) in
    output_string oc "id,time,symbol,qty,price\n";
    List.iter
      (fun (id, t, s, q, p) ->
        Printf.fprintf oc "%s,%s,%s,%d,%s\n" id (Parse.show_time t) s q
          (Parse.show_price p))
      rows;
    close_out oc
  in
  write "desk.csv"
    (List.map
       (fun ((t : Types.desk_trade), _) -> (t.id, t.time, t.symbol, t.qty, t.price))
       desk);
  write "tape.csv"
    (List.map
       (fun (p : Types.print) -> (p.seq, p.time, p.symbol, p.qty, p.price))
       tape)

let () =
  try
    match List.tl (Array.to_list Sys.argv) with
    | [ "check"; desk; tape ] -> check desk tape
    | [ "eval" ] -> eval ()
    | [ "demo"; dir ] -> demo dir
    | _ -> prerr_endline usage; exit 2
  with Failure m | Sys_error m -> prerr_endline ("error: " ^ m); exit 2
