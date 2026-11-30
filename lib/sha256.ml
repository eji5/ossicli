(* SHA-256 (FIPS 180-4) and HMAC-SHA256 (RFC 2104), needed to verify AWS
   Signature V4 requests in the S3 gateway. OCaml's stdlib only has MD5.
   Arithmetic is done on native ints masked to 32 bits. *)

let k =
  [| 0x428a2f98; 0x71374491; 0xb5c0fbcf; 0xe9b5dba5; 0x3956c25b; 0x59f111f1; 0x923f82a4;
     0xab1c5ed5; 0xd807aa98; 0x12835b01; 0x243185be; 0x550c7dc3; 0x72be5d74; 0x80deb1fe;
     0x9bdc06a7; 0xc19bf174; 0xe49b69c1; 0xefbe4786; 0x0fc19dc6; 0x240ca1cc; 0x2de92c6f;
     0x4a7484aa; 0x5cb0a9dc; 0x76f988da; 0x983e5152; 0xa831c66d; 0xb00327c8; 0xbf597fc7;
     0xc6e00bf3; 0xd5a79147; 0x06ca6351; 0x14292967; 0x27b70a85; 0x2e1b2138; 0x4d2c6dfc;
     0x53380d13; 0x650a7354; 0x766a0abb; 0x81c2c92e; 0x92722c85; 0xa2bfe8a1; 0xa81a664b;
     0xc24b8b70; 0xc76c51a3; 0xd192e819; 0xd6990624; 0xf40e3585; 0x106aa070; 0x19a4c116;
     0x1e376c08; 0x2748774c; 0x34b0bcb5; 0x391c0cb3; 0x4ed8aa4a; 0x5b9cca4f; 0x682e6ff3;
     0x748f82ee; 0x78a5636f; 0x84c87814; 0x8cc70208; 0x90befffa; 0xa4506ceb; 0xbef9a3f7;
     0xc67178f2 |]
[@@ocamlformat "disable"]

let mask = 0xFFFFFFFF
let rotr x n = (x lsr n) lor (x lsl (32 - n)) land mask

type ctx = {
  h : int array;
  block : Bytes.t;  (** pending partial block *)
  mutable fill : int;
  mutable length : int;  (** total bytes fed *)
  w : int array;
}

let init () =
  {
    h =
      [| 0x6a09e667; 0xbb67ae85; 0x3c6ef372; 0xa54ff53a; 0x510e527f; 0x9b05688c; 0x1f83d9ab;
         0x5be0cd19 |];
    block = Bytes.create 64;
    fill = 0;
    length = 0;
    w = Array.make 64 0;
  }
[@@ocamlformat "disable"]

let compress c (b : Bytes.t) off =
  let w = c.w in
  for i = 0 to 15 do
    w.(i) <- Int32.to_int (Bytes.get_int32_be b (off + (4 * i))) land mask
  done;
  for i = 16 to 63 do
    let x = w.(i - 15) and y = w.(i - 2) in
    let s0 = rotr x 7 lxor rotr x 18 lxor (x lsr 3) in
    let s1 = rotr y 17 lxor rotr y 19 lxor (y lsr 10) in
    w.(i) <- (w.(i - 16) + s0 + w.(i - 7) + s1) land mask
  done;
  let h = c.h in
  let a = ref h.(0) and b' = ref h.(1) and cc = ref h.(2) and d = ref h.(3) in
  let e = ref h.(4) and f = ref h.(5) and g = ref h.(6) and hh = ref h.(7) in
  for i = 0 to 63 do
    let s1 = rotr !e 6 lxor rotr !e 11 lxor rotr !e 25 in
    let ch = !e land !f lxor (lnot !e land mask land !g) in
    let t1 = (!hh + s1 + ch + k.(i) + w.(i)) land mask in
    let s0 = rotr !a 2 lxor rotr !a 13 lxor rotr !a 22 in
    let maj = !a land !b' lxor (!a land !cc) lxor (!b' land !cc) in
    let t2 = (s0 + maj) land mask in
    hh := !g;
    g := !f;
    f := !e;
    e := (!d + t1) land mask;
    d := !cc;
    cc := !b';
    b' := !a;
    a := (t1 + t2) land mask
  done;
  h.(0) <- (h.(0) + !a) land mask;
  h.(1) <- (h.(1) + !b') land mask;
  h.(2) <- (h.(2) + !cc) land mask;
  h.(3) <- (h.(3) + !d) land mask;
  h.(4) <- (h.(4) + !e) land mask;
  h.(5) <- (h.(5) + !f) land mask;
  h.(6) <- (h.(6) + !g) land mask;
  h.(7) <- (h.(7) + !hh) land mask

let feed_bytes c (s : Bytes.t) off len =
  c.length <- c.length + len;
  let off = ref off and len = ref len in
  if c.fill > 0 then (
    let n = min !len (64 - c.fill) in
    Bytes.blit s !off c.block c.fill n;
    c.fill <- c.fill + n;
    off := !off + n;
    len := !len - n;
    if c.fill = 64 then (
      compress c c.block 0;
      c.fill <- 0));
  while !len >= 64 do
    compress c s !off;
    off := !off + 64;
    len := !len - 64
  done;
  if !len > 0 then (
    Bytes.blit s !off c.block 0 !len;
    c.fill <- !len)

let feed c s = feed_bytes c (Bytes.unsafe_of_string s) 0 (String.length s)

let finish c =
  let bits = c.length * 8 in
  let pad_len = if c.fill < 56 then 56 - c.fill else 120 - c.fill in
  let pad = Bytes.make (pad_len + 8) '\000' in
  Bytes.set pad 0 '\x80';
  Bytes.set_int64_be pad pad_len (Int64.of_int bits);
  feed_bytes c pad 0 (Bytes.length pad);
  let out = Bytes.create 32 in
  Array.iteri (fun i v -> Bytes.set_int32_be out (4 * i) (Int32.of_int v)) c.h;
  Bytes.to_string out

let digest s =
  let c = init () in
  feed c s;
  finish c

let file path =
  In_channel.with_open_bin path (fun ic ->
      let c = init () and buf = Bytes.create 65536 in
      let rec go () =
        match In_channel.input ic buf 0 65536 with
        | 0 -> ()
        | n ->
            feed_bytes c buf 0 n;
            go ()
      in
      go ();
      finish c)

let to_hex s =
  String.concat ""
    (List.map
       (fun c -> Printf.sprintf "%02x" (Char.code c))
       (List.of_seq (String.to_seq s)))

let hmac ~key msg =
  let key = if String.length key > 64 then digest key else key in
  let key = key ^ String.make (64 - String.length key) '\000' in
  let xor_with b = String.map (fun c -> Char.chr (Char.code c lxor b)) key in
  digest (xor_with 0x5c ^ digest (xor_with 0x36 ^ msg))
