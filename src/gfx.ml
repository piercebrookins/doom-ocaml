type rgb = { r : int; g : int; b : int }

type patch = {
  width : int;
  height : int;
  leftoffset : int;
  topoffset : int;
  pixels : int option array;
}

type rgba_patch = {
  width : int;
  height : int;
  leftoffset : int;
  topoffset : int;
  indexes : int option array;
  rgba : bytes;
  flipped : bool;
}

type texture_patch = {
  originx : int;
  originy : int;
  patch_name : string;
}

type texture = {
  name : string;
  width : int;
  height : int;
  patches : texture_patch array;
  indexes : int option array;
  rgba : bytes;
}

type flat = { name : string; indexes : bytes; rgba : bytes }

let valid_range bytes off len =
  off >= 0 && len >= 0 && off + len <= Bytes.length bytes

let load_palette wad =
  let bytes = Wad.cache_lump_name wad "PLAYPAL" in
  if Bytes.length bytes < 256 * 3 then
    Doom_error.error "PLAYPAL is shorter than one 256-color palette";
  Array.init 256 (fun i ->
      let off = i * 3 in
      {
        r = Char.code (Bytes.get bytes off);
        g = Char.code (Bytes.get bytes (off + 1));
        b = Char.code (Bytes.get bytes (off + 2));
      })

let load_colormaps wad =
  let bytes = Wad.cache_lump_name wad "COLORMAP" in
  if Bytes.length bytes < 32 * 256 then
    Doom_error.error "COLORMAP is shorter than 32 color maps";
  Array.init (Bytes.length bytes / 256) (fun map ->
      Array.init 256 (fun i -> Char.code (Bytes.get bytes ((map * 256) + i))))

let colormap_for_light lightlevel =
  let lightnum = max 0 (min 15 (lightlevel lsr 4)) in
  max 0 (min 31 (((15 - lightnum) * 2) * 32 / 16))

let colormap_for_light_depth lightlevel depth =
  let lightnum = max 0 (min 15 (lightlevel lsr 4)) in
  let startmap = ((15 - lightnum) * 2) * 32 / 16 in
  let depth = max 1.0 depth in
  let scale_index = max 0 (min 47 (int_of_float (1536.0 /. depth))) in
  max 0 (min 31 (startmap - (scale_index / 2)))

let render_colormap ?depth ?(fixed_colormap = 0) ?(extralight = 0) lightlevel =
  if fixed_colormap <> 0 then fixed_colormap
  else
    let lightlevel = max 0 (min 255 (lightlevel + (extralight lsl 4))) in
    match depth with
    | None -> colormap_for_light lightlevel
    | Some depth -> colormap_for_light_depth lightlevel depth

let palette_color ?colormaps palette map index =
  let index =
    match colormaps with
    | None -> index land 0xff
    | Some colormaps ->
        let map = max 0 (min (Array.length colormaps - 1) map) in
        colormaps.(map).(index land 0xff)
  in
  palette.(index land 0xff)

let rgba_of_palette_indexes palette width height bytes =
  if Bytes.length bytes < width * height then
    Doom_error.error "palette-index image is shorter than dimensions";
  let rgba = Bytes.make (width * height * 4) '\000' in
  for i = 0 to (width * height) - 1 do
    let color = palette.(Char.code (Bytes.get bytes i)) in
    let off = i * 4 in
    Bytes.set rgba off (Char.chr color.r);
    Bytes.set rgba (off + 1) (Char.chr color.g);
    Bytes.set rgba (off + 2) (Char.chr color.b);
    Bytes.set rgba (off + 3) (Char.chr 255)
  done;
  rgba

let load_flat wad palette name =
  let name = String.uppercase_ascii name in
  if name = "" || name = "-" then None
  else
    match Wad.check_num_for_name wad name with
    | None -> None
    | Some lump ->
        let bytes = Wad.read_lump wad lump in
        if Bytes.length bytes <> 64 * 64 then None
        else Some { name; indexes = bytes; rgba = rgba_of_palette_indexes palette 64 64 bytes }

let parse_patch lump_name bytes =
  if not (valid_range bytes 0 8) then
    Doom_error.error "%s patch is shorter than a patch header" lump_name;
  let width = Byte_read.int16_le bytes 0 in
  let height = Byte_read.int16_le bytes 2 in
  let leftoffset = Byte_read.int16_le bytes 4 in
  let topoffset = Byte_read.int16_le bytes 6 in
  if width <= 0 || height <= 0 then
    Doom_error.error "%s patch has non-positive dimensions" lump_name;
  if not (valid_range bytes 8 (width * 4)) then
    Doom_error.error "%s patch has a truncated column directory" lump_name;
  let pixels = Array.make (width * height) None in
  for x = 0 to width - 1 do
    let column = ref (Byte_read.int32_le_to_int bytes (8 + (x * 4))) in
    let done_column = ref false in
    while not !done_column do
      if not (valid_range bytes !column 1) then
        Doom_error.error "%s patch column %d runs past lump" lump_name x;
      let topdelta = Char.code (Bytes.get bytes !column) in
      if topdelta = 0xff then done_column := true
      else (
        if not (valid_range bytes !column 3) then
          Doom_error.error "%s patch column %d has a truncated post" lump_name x;
        let length = Char.code (Bytes.get bytes (!column + 1)) in
        let source = !column + 3 in
        if not (valid_range bytes source length) then
          Doom_error.error "%s patch column %d post runs past lump" lump_name x;
        for y = 0 to length - 1 do
          let dest_y = topdelta + y in
          if dest_y >= 0 && dest_y < height then
            pixels.((dest_y * width) + x) <-
              Some (Char.code (Bytes.get bytes (source + y)))
        done;
        column := !column + length + 4)
    done
  done;
  { width; height; leftoffset; topoffset; pixels }

let rgba_of_patch palette (patch : patch) =
  let rgba = Bytes.make (patch.width * patch.height * 4) '\000' in
  Array.iteri
    (fun i pixel ->
      match pixel with
      | None -> ()
      | Some color ->
          let color = palette.(color land 0xff) in
          let off = i * 4 in
          Bytes.set rgba off (Char.chr color.r);
          Bytes.set rgba (off + 1) (Char.chr color.g);
          Bytes.set rgba (off + 2) (Char.chr color.b);
          Bytes.set rgba (off + 3) (Char.chr 255))
    patch.pixels;
  {
    width = patch.width;
    height = patch.height;
    leftoffset = patch.leftoffset;
    topoffset = patch.topoffset;
    indexes = patch.pixels;
    rgba;
    flipped = false;
  }

let flip_rgba_patch patch =
  if patch.flipped then patch
  else
    let rgba = Bytes.make (Bytes.length patch.rgba) '\000' in
    let indexes = Array.make (Array.length patch.indexes) None in
    for y = 0 to patch.height - 1 do
      for x = 0 to patch.width - 1 do
        let src = ((y * patch.width) + x) * 4 in
        let dst = ((y * patch.width) + (patch.width - 1 - x)) * 4 in
        Bytes.blit patch.rgba src rgba dst 4;
        indexes.((y * patch.width) + (patch.width - 1 - x)) <-
          patch.indexes.((y * patch.width) + x)
      done
    done;
    {
      patch with
      leftoffset = patch.width - patch.leftoffset;
      indexes;
      rgba;
      flipped = true;
    }

let patch_lump_name sprite frame =
  let base =
    if String.length sprite >= 4 && String.sub sprite 0 4 = "SPR_" then
      String.sub sprite 4 (String.length sprite - 4)
    else sprite
  in
  let frame = frame land 0x7fff land 0xff in
  if String.length base > 4 then None
  else
    let frame_char = Char.chr (Char.code 'A' + (frame mod 29)) in
    Some (String.uppercase_ascii (base ^ String.make 1 frame_char ^ "0"))

let sprite_base sprite =
  if String.length sprite >= 4 && String.sub sprite 0 4 = "SPR_" then
    String.sub sprite 4 (String.length sprite - 4)
  else sprite

let patch_lump_name_candidates ?rotation sprite frame =
  match patch_lump_name sprite frame with
  | None -> []
  | Some base ->
      let prefix = String.sub base 0 5 in
      let rotations =
        match rotation with
        | None -> List.init 8 (fun i -> i + 1)
        | Some rotation -> [ max 1 (min 8 rotation) ]
      in
      base :: List.map (fun rotation -> prefix ^ string_of_int rotation) rotations

let sprite_lump_matches base frame_char rotation name =
  String.length name >= 6
  && String.sub name 0 4 = base
  &&
  ((name.[4] = frame_char && name.[5] = Char.chr (Char.code '0' + rotation))
  || String.length name >= 8
     && name.[6] = frame_char
     && name.[7] = Char.chr (Char.code '0' + rotation))

let find_sprite_lump wad ?rotation sprite frame =
  let base = String.uppercase_ascii (sprite_base sprite) in
  if String.length base > 4 then None
  else
    let frame = frame land 0x7fff land 0xff in
    let frame_char = Char.chr (Char.code 'A' + (frame mod 29)) in
    let rot0 = base ^ String.make 1 frame_char ^ "0" in
    match Wad.check_num_for_name wad rot0 with
    | Some lump -> Some (rot0, lump, false)
    | None ->
        let rotations =
          match rotation with
          | None -> List.init 8 (fun i -> i + 1)
          | Some rotation -> [ max 1 (min 8 rotation) ]
        in
        let rec find_rotation = function
          | [] -> None
          | rotation :: rest ->
              let rec scan i =
                if i < 0 then None
                else
                  let name = String.uppercase_ascii wad.Wad.lumps.(i).name in
                  if sprite_lump_matches base frame_char rotation name then
                    Some
                      ( name,
                        i,
                        String.length name >= 8
                        && name.[6] = frame_char
                        && name.[7] = Char.chr (Char.code '0' + rotation) )
                  else scan (i - 1)
              in
              (match scan (Array.length wad.Wad.lumps - 1) with
              | Some _ as found -> found
              | None -> find_rotation rest)
        in
        find_rotation rotations

let load_patch wad palette lump_name =
  let lump = Wad.get_num_for_name wad lump_name in
  Wad.read_lump wad lump |> parse_patch lump_name |> rgba_of_patch palette

let load_sprite_patch ?rotation wad palette sprite frame =
  match find_sprite_lump wad ?rotation sprite frame with
  | None -> None
  | Some (lump_name, lump, flipped) ->
      let patch = Wad.read_lump wad lump |> parse_patch lump_name |> rgba_of_patch palette in
      if flipped then Some (flip_rgba_patch patch) else Some patch

let parse_pnames bytes =
  if not (valid_range bytes 0 4) then
    Doom_error.error "PNAMES is shorter than a patch-name count";
  let count = Byte_read.int32_le_to_int bytes 0 in
  if count < 0 then Doom_error.error "PNAMES has a negative patch-name count";
  if not (valid_range bytes 4 (count * 8)) then
    Doom_error.error "PNAMES has a truncated patch-name table";
  Array.init count (fun i ->
      Byte_read.fixed_name bytes (4 + (i * 8)) 8 |> String.uppercase_ascii)

let blit_patch pixels width height (patch : patch) originx originy =
  Array.iteri
    (fun i pixel ->
      match pixel with
      | None -> ()
      | Some color ->
          let src_x = i mod patch.width in
          let src_y = i / patch.width in
          let dest_x = originx + src_x in
          let dest_y = originy + src_y in
          if dest_x >= 0 && dest_x < width && dest_y >= 0 && dest_y < height
          then pixels.((dest_y * width) + dest_x) <- Some color)
    patch.pixels

let rgba_of_pixels palette width height pixels =
  let rgba = Bytes.make (width * height * 4) '\000' in
  Array.iteri
    (fun i pixel ->
      match pixel with
      | None -> ()
      | Some color ->
          let color = palette.(color land 0xff) in
          let off = i * 4 in
          Bytes.set rgba off (Char.chr color.r);
          Bytes.set rgba (off + 1) (Char.chr color.g);
          Bytes.set rgba (off + 2) (Char.chr color.b);
          Bytes.set rgba (off + 3) (Char.chr 255))
    pixels;
  rgba

let parse_texture_lump wad palette patch_names textures lump_name bytes =
  if not (valid_range bytes 0 4) then
    Doom_error.error "%s is shorter than a texture count" lump_name;
  let count = Byte_read.int32_le_to_int bytes 0 in
  if count < 0 then Doom_error.error "%s has a negative texture count" lump_name;
  let directory_end = 4 + (count * 4) in
  if not (valid_range bytes 4 (count * 4)) then
    Doom_error.error "%s has a truncated texture directory" lump_name;
  for i = 0 to count - 1 do
    let texture_off = Byte_read.int32_le_to_int bytes (4 + (i * 4)) in
    if texture_off < directory_end || not (valid_range bytes texture_off 22)
    then Doom_error.error "%s has a bad texture offset" lump_name;
    let name =
      Byte_read.fixed_name bytes texture_off 8 |> String.uppercase_ascii
    in
    let width = Byte_read.int16_le bytes (texture_off + 12) in
    let height = Byte_read.int16_le bytes (texture_off + 14) in
    let patch_count = Byte_read.int16_le bytes (texture_off + 20) in
    if width <= 0 || height <= 0 then
      Doom_error.error "%s texture %s has non-positive dimensions" lump_name name;
    if patch_count < 0 then
      Doom_error.error "%s texture %s has a negative patch count" lump_name name;
    if not (valid_range bytes (texture_off + 22) (patch_count * 10)) then
      Doom_error.error "%s texture %s has truncated patch records" lump_name name;
    let pixels = Array.make (width * height) None in
    let patches =
      Array.init patch_count (fun patch_index ->
          let off = texture_off + 22 + (patch_index * 10) in
          let originx = Byte_read.int16_le bytes off in
          let originy = Byte_read.int16_le bytes (off + 2) in
          let pnum = Byte_read.int16_le bytes (off + 4) in
          if pnum < 0 || pnum >= Array.length patch_names then
            Doom_error.error "%s texture %s references bad patch %d" lump_name
              name pnum;
          let patch_name = patch_names.(pnum) in
          let patch =
            match Wad.check_num_for_name wad patch_name with
            | None ->
                Doom_error.error "R_InitTextures: Missing patch in texture %s"
                  name
            | Some lump -> Wad.read_lump wad lump |> parse_patch patch_name
          in
          blit_patch pixels width height patch originx originy;
          { originx; originy; patch_name })
    in
    if name <> "" && name <> "-" then
      Hashtbl.replace textures name
        {
          name;
          width;
          height;
          patches;
          indexes = pixels;
          rgba = rgba_of_pixels palette width height pixels;
        }
  done

let load_textures wad palette =
  let patch_names = Wad.cache_lump_name wad "PNAMES" |> parse_pnames in
  let textures = Hashtbl.create 512 in
  List.iter
    (fun lump_name ->
      match Wad.check_num_for_name wad lump_name with
      | None -> ()
      | Some lump ->
          parse_texture_lump wad palette patch_names textures lump_name
            (Wad.read_lump wad lump))
    Texture_info.texture_lump_names;
  textures

let texture_for_name textures name =
  if name = "" || name = "-" then None
  else Hashtbl.find_opt textures (String.uppercase_ascii name)
