let uint8 bytes off = Char.code (Bytes.get bytes off)

let int16_le bytes off =
  let b0 = uint8 bytes off in
  let b1 = uint8 bytes (off + 1) in
  let v = b0 lor (b1 lsl 8) in
  if v land 0x8000 = 0 then v else v - 0x10000

let int32_le bytes off =
  let open Int32 in
  logor
    (of_int (uint8 bytes off))
    (logor
       (shift_left (of_int (uint8 bytes (off + 1))) 8)
       (logor
          (shift_left (of_int (uint8 bytes (off + 2))) 16)
          (shift_left (of_int (uint8 bytes (off + 3))) 24)))

let int32_le_to_int bytes off =
  Int32.to_int (int32_le bytes off)

let fixed_name bytes off len =
  let raw = Bytes.sub_string bytes off len in
  match String.index_opt raw '\000' with
  | None -> raw
  | Some i -> String.sub raw 0 i
