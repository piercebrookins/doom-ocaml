type t = int

let fracbits = 16
let fracunit = 1 lsl fracbits
let min_int32 = Int32.to_int Int32.min_int
let max_int32 = Int32.to_int Int32.max_int

let of_int n = n lsl fracbits
let to_int n = n asr fracbits

let mul a b =
  Int64.(to_int (shift_right (mul (of_int a) (of_int b)) fracbits))

let div2 a b =
  if b = 0 then Doom_error.error "FixedDiv: divide by zero";
  let c = (float_of_int a /. float_of_int b) *. float_of_int fracunit in
  if c >= 2147483648.0 || c < -2147483648.0 then
    Doom_error.error "FixedDiv: divide by zero";
  int_of_float c

let div a b =
  if (abs a lsr 14) >= abs b then
    if (a lxor b) < 0 then min_int32 else max_int32
  else
    div2 a b
