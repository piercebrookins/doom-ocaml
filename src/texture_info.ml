let texture_lump_names = [ "TEXTURE1"; "TEXTURE2" ]

let valid_range bytes off len =
  off >= 0 && len >= 0 && off + len <= Bytes.length bytes

let parse_lump heights lump_name bytes =
  if not (valid_range bytes 0 4) then
    Doom_error.error "%s is shorter than a texture count" lump_name;
  let count = Byte_read.int32_le_to_int bytes 0 in
  if count < 0 then Doom_error.error "%s has a negative texture count" lump_name;
  let directory_end = 4 + (count * 4) in
  if not (valid_range bytes 4 (count * 4)) then
    Doom_error.error "%s has a truncated texture directory" lump_name;
  for i = 0 to count - 1 do
    let texture_off = Byte_read.int32_le_to_int bytes (4 + (i * 4)) in
    if not (valid_range bytes texture_off 22) then
      Doom_error.error "%s has a truncated texture record" lump_name;
    if texture_off < directory_end then
      Doom_error.error "%s has a texture offset inside the directory" lump_name;
    let name = Byte_read.fixed_name bytes texture_off 8 |> String.uppercase_ascii in
    let height = Byte_read.int16_le bytes (texture_off + 14) in
    if height < 0 then
      Doom_error.error "%s texture %s has a negative height" lump_name name;
    if name <> "" && name <> "-" then
      Hashtbl.replace heights name (height * Fixed.fracunit)
  done

let load_heights wad =
  let heights = Hashtbl.create 256 in
  List.iter
    (fun lump_name ->
      match Wad.check_num_for_name wad lump_name with
      | None -> ()
      | Some lump -> parse_lump heights lump_name (Wad.read_lump wad lump))
    texture_lump_names;
  heights

let height_for_name heights name =
  if name = "" || name = "-" then None
  else Hashtbl.find_opt heights (String.uppercase_ascii name)
