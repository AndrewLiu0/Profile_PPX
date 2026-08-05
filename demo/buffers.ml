(* Buffer and bytes workloads: amortized growth and flat blits — the fifth
   wall, which pushes the room figure onto a second room reached through the
   passages. *)

let%profile fill_buffer n =
  let b = Buffer.create 16 in
  for i = 0 to n - 1 do
    Buffer.add_string b (string_of_int i)
  done;
  Buffer.length b
;;

let%profile blit_bytes n =
  let src = Bytes.make n 'x' in
  let dst = Bytes.create n in
  Bytes.blit src 0 dst 0 n;
  Bytes.get dst (n - 1)
;;
