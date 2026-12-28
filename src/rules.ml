open Types

(* These are judgment calls. Run `tapecheck eval` to see what changing the
   window does before you edit them. *)
let default =
  { window = 15_000; late = 300_000; near_price = 100; split_spread = 50 }
