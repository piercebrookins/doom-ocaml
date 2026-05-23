type kind = IWAD | PWAD | Single_lump

type lump = {
  source : string;
  position : int;
  size : int;
  name : string;
}

type t = {
  files : string list;
  lumps : lump array;
}

let uppercase_ascii s = String.uppercase_ascii s

let extract_file_base path =
  let base = Filename.basename path in
  let stem =
    match String.rindex_opt base '.' with
    | None -> base
    | Some i -> String.sub base 0 i
  in
  if String.length stem > 8 then
    Doom_error.error "Filename base of %s >8 chars" path;
  uppercase_ascii stem

let has_wad_extension filename =
  String.length filename >= 3
  && String.lowercase_ascii
       (String.sub filename (String.length filename - 3) 3)
     = "wad"

let read_exact path =
  let ch = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ch)
    (fun () ->
      let len = in_channel_length ch in
      really_input_string ch len |> Bytes.of_string)

let parse_wad_file path bytes =
  if Bytes.length bytes < 12 then
    Doom_error.error "Wad file %s is shorter than a WAD header" path;
  let ident = Bytes.sub_string bytes 0 4 in
  let kind =
    match ident with
    | "IWAD" -> IWAD
    | "PWAD" -> PWAD
    | _ -> Doom_error.error "Wad file %s doesn't have IWAD or PWAD id" path
  in
  let numlumps = Byte_read.int32_le_to_int bytes 4 in
  let directory_offset = Byte_read.int32_le_to_int bytes 8 in
  if numlumps < 0 || directory_offset < 0 then
    Doom_error.error "Wad file %s has a negative directory field" path;
  let directory_size = numlumps * 16 in
  if directory_offset + directory_size > Bytes.length bytes then
    Doom_error.error "Wad file %s has a truncated directory" path;
  let lumps =
    Array.init numlumps (fun i ->
      let off = directory_offset + (i * 16) in
      {
        source = path;
        position = Byte_read.int32_le_to_int bytes off;
        size = Byte_read.int32_le_to_int bytes (off + 4);
        name = Byte_read.fixed_name bytes (off + 8) 8;
      })
  in
  (kind, lumps)

let add_file path =
  if not (Sys.file_exists path) then (
    Printf.eprintf " couldn't open %s\n%!" path;
    [||])
  else
    let bytes = read_exact path in
    if has_wad_extension path then (
      Printf.eprintf " adding %s\n%!" path;
      snd (parse_wad_file path bytes))
    else (
      Printf.eprintf " adding %s\n%!" path;
      [| { source = path; position = 0; size = Bytes.length bytes; name = extract_file_base path } |])

let init_multiple_files files =
  let lumps = files |> List.map add_file |> Array.concat in
  if Array.length lumps = 0 then Doom_error.error "W_InitFiles: no files found";
  { files; lumps }

let init_file file = init_multiple_files [ file ]
let num_lumps wad = Array.length wad.lumps

let normalize_name name =
  let name = uppercase_ascii name in
  if String.length name > 8 then String.sub name 0 8 else name

let check_num_for_name wad name =
  let target = normalize_name name in
  let rec loop i =
    if i < 0 then None
    else if normalize_name wad.lumps.(i).name = target then Some i
    else loop (i - 1)
  in
  loop (Array.length wad.lumps - 1)

let get_num_for_name wad name =
  match check_num_for_name wad name with
  | Some i -> i
  | None -> Doom_error.error "W_GetNumForName: %s not found!" name

let lump_length wad lump =
  if lump < 0 || lump >= Array.length wad.lumps then
    Doom_error.error "W_LumpLength: %i >= numlumps" lump;
  wad.lumps.(lump).size

let read_lump wad lump =
  if lump < 0 || lump >= Array.length wad.lumps then
    Doom_error.error "W_ReadLump: %i >= numlumps" lump;
  let info = wad.lumps.(lump) in
  let ch = open_in_bin info.source in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ch)
    (fun () ->
      seek_in ch info.position;
      really_input_string ch info.size |> Bytes.of_string)

let cache_lump_num = read_lump
let cache_lump_name wad name = cache_lump_num wad (get_num_for_name wad name)
