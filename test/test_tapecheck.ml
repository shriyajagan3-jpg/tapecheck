open Tapecheck
open Types

let failed = ref 0

let test name ok =
  if not ok then incr failed;
  Printf.printf "%s  %s\n" (if ok then "ok  " else "FAIL") name

let r = Rules.default
let sec = 1000

let t ?(id = "D1") ?(symbol = "AAA") ?(time = 0) qty price : desk_trade =
  { id; symbol; time; qty; price }

let p ?(symbol = "AAA") ?(time = 0) seq qty price : print =
  { seq; symbol; time; qty; price }

let one trade tape = snd (List.hd (Matcher.run r [ trade ] tape))
let fails f = match f () with _ -> false | exception Failure _ -> true

let () =
  let a = p "a" 100 5000 in
  test "exact match" (one (t 100 5000) [ a ] = Matched a);
  test "no prints at all is missing" (one (t 100 5000) [] = Missing);
  test "other symbols are ignored"
    (one (t 100 5000) [ p ~symbol:"BBB" "a" 100 5000 ] = Missing);
  test "picks the print closest in time"
    (let near = p ~time:sec "near" 100 5000 in
     one (t 100 5000) [ p ~time:(9 * sec) "far" 100 5000; near ] = Matched near);
  test "exactly on the window edge still matches"
    (let e = p ~time:r.window "e" 100 5000 in
     one (t 100 5000) [ e ] = Matched e);
  test "one ms past the window is late"
    (let e = p ~time:(r.window + 1) "e" 100 5000 in
     one (t 100 5000) [ e ] = Late e);

  let lo = p "lo" 100 4990 and hi = p "hi" 100 5010 in
  test "two prints averaging to the price are a split"
    (match one (t 200 5000) [ lo; hi ] with Split _ -> true | _ -> false);
  test "uneven split uses the weighted average"
    (match one (t 400 5000) [ p "x" 100 4970; p "y" 300 5010 ] with
     | Split _ -> true | _ -> false);
  test "right size but wrong average is not a split"
    (one (t 200 5005) [ lo; hi ] = Missing);
  test "a single exact print beats a split"
    (let whole = p ~time:(5 * sec) "w" 200 5000 in
     one (t 200 5000) [ lo; hi; whole ] = Matched whole);

  let b = p "b" 100 5002 in
  test "small price gap is a price error" (one (t 100 5000) [ b ] = Price_off b);
  test "huge price gap is not the same trade"
    (one (t 100 5000) [ p "c" 100 9000 ] = Missing);
  test "ten times the size is a size error" (one (t 1000 5000) [ a ] = Qty_off a);
  test "the reason is readable"
    (Matcher.explain r (t 100 5000) (Price_off b)
     = "PRICE OFF: desk is $0.02 lower than print b");

  test "one print can't explain two trades"
    (match Matcher.run r [ t 100 5000; t ~id:"D2" 100 5000 ] [ a ] with
     | [ (_, Matched _); (_, Missing) ] -> true | _ -> false);

  test "prices parse to cents"
    (List.map (Parse.price 1) [ "101"; "101.5"; "101.05" ] = [ 10100; 10150; 10105 ]);
  test "times parse to ms" (Parse.time 1 "09:30:05.250" = 34_205_250);
  test "times survive a round trip"
    (Parse.show_time (Parse.time 1 "15:59:59.007") = "15:59:59.007");
  test "bad input is rejected"
    (List.for_all
       (fun s -> fails (fun () -> Parse.row 1 s))
       [ "D1,09:30:00,AAA,0,5"; "D1,09:30:00,AAA,-5,5"; "D1,25:00:00,AAA,5,5";
         "D1,09:30:00,AAA,5,1.234"; "D1,09:30:00,AAA,5" ]);

  test "same seed gives the same day"
    (Sim.make ~seed:1 ~trades:50 ~noise:100 = Sim.make ~seed:1 ~trades:50 ~noise:100);
  test "with no other prints, every planted error is caught"
    (let s =
       List.fold_left Score.add Score.zero
         (Score.days r ~seeds:[ 1; 2; 3 ] ~trades:50 ~noise:0)
     in
     s.errors > 0 && s.caught = s.errors);

  if !failed > 0 then (Printf.printf "%d failed\n" !failed; exit 1)
