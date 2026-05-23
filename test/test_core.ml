let check label condition =
  if not condition then failwith label

let set_next_prandom rng value =
  let rec loop attempts =
    if attempts > Array.length Doomport.Random.table then
      failwith "requested P_Random value not found"
    else
      let next =
        Doomport.Random.table.((rng.Doomport.Random.prndindex + 1) land 0xff)
      in
      if next = value then ()
      else (
        ignore (Doomport.Random.p_random rng);
        loop (attempts + 1))
  in
  loop 0

let expect_error label f =
  match f () with
  | exception Doomport.Doom_error.Doom_error _ -> ()
  | _ -> failwith label

let le32 n =
  let open Int32 in
  let n = of_int n in
  String.init 4 (fun i ->
      to_int (logand (shift_right_logical n (i * 8)) 0xffl) |> Char.chr)

let le16 n =
  let n = n land 0xffff in
  String.init 2 (fun i -> Char.chr ((n lsr (i * 8)) land 0xff))

let lump_dir_entry position size name =
  let name8 = Bytes.make 8 '\000' in
  String.iteri (fun i c -> if i < 8 then Bytes.set name8 i c) name;
  le32 position ^ le32 size ^ Bytes.to_string name8

let build_wad lumps =
  let data_offset = 12 in
  let _, payload_rev, dir_entries =
    List.fold_left
      (fun (pos, payload, entries) (name, contents) ->
        let size = String.length contents in
        ( pos + size,
          contents :: payload,
          (pos, size, name) :: entries ))
      (data_offset, [], []) lumps
  in
  let payload = String.concat "" (List.rev payload_rev) in
  let dir_offset = data_offset + String.length payload in
  let directory =
    dir_entries |> List.rev
    |> List.map (fun (pos, size, name) -> lump_dir_entry pos size name)
    |> String.concat ""
  in
  "PWAD" ^ le32 (List.length lumps) ^ le32 dir_offset ^ payload ^ directory

let write_file path contents =
  let ch = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out_noerr ch)
    (fun () -> output_string ch contents)

let with_temp_file name contents f =
  let path = Filename.concat (Filename.get_temp_dir_name ()) name in
  write_file path contents;
  Fun.protect ~finally:(fun () -> Sys.remove path) (fun () -> f path)

let test_random () =
  let rng = Doomport.Random.create () in
  check "M_Random first values"
    (List.init 5 (fun _ -> Doomport.Random.m_random rng)
    = [ 8; 109; 220; 222; 241 ]);
  Doomport.Random.clear rng;
  check "P_Random independent stream" (Doomport.Random.p_random rng = 8);
  check "M_Random stream reset" (Doomport.Random.m_random rng = 8)

let test_fixed () =
  let open Doomport.Fixed in
  check "FixedMul 2*3"
    (mul (of_int 2) (of_int 3) = of_int 6);
  check "FixedDiv 6/3"
    (div (of_int 6) (of_int 3) = of_int 2);
  check "FixedDiv overflow positive"
    (div max_int32 1 = max_int32);
  check "FixedDiv overflow negative"
    (div min_int32 1 = min_int32)

let test_input () =
  let open Doomport in
      let command =
    Input.command_from_mask
      (Input.key_forward lor Input.key_right lor Input.key_run lor Input.key_attack)
  in
  check "GUI input maps run, strafe, and attack into Doom tic command"
    (command.forwardmove = 0x32 && command.sidemove = 0x28
   && command.buttons land Level.bt_attack <> 0);
  let turn = Input.command_from_mask ~mouse_dx:12 0 in
  check "GUI input maps relative mouse movement to Doom angle turn"
    (turn.angleturn = -96);
  let weapon = Input.command_from_mask Input.key_weapon_5 in
  check "GUI input maps number keys to weapon-change buttons"
    (weapon.buttons land Level.bt_change <> 0
    && (weapon.buttons land Level.bt_weaponmask) lsr Level.bt_weaponshift
       = Level.wp_missile)

let test_spawn_options_for_map_name () =
  let open Doomport in
  check "MAP labels infer commercial mode"
    (Level.spawn_options_for_map_name "MAP01").commercial;
  check "MAP labels infer commercial mode case-insensitively"
    (Level.spawn_options_for_map_name "map30").commercial;
  check "Doom episode labels keep non-commercial mode"
    (not (Level.spawn_options_for_map_name "E1M1").commercial);
  let base = { Level.default_spawn_options with deathmatch = true } in
  let inferred = Level.spawn_options_for_map_name ~base "MAP07" in
  check "map-name inference preserves caller spawn options"
    (inferred.commercial && inferred.deathmatch)

let test_wad () =
  let payload = "ABCDWXYZ" in
  let dir_offset = 12 + String.length payload in
  let dir =
    lump_dir_entry 12 4 "PLAYPAL" ^ lump_dir_entry 16 4 "playpal"
  in
  let contents = "PWAD" ^ le32 2 ^ le32 dir_offset ^ payload ^ dir in
  with_temp_file "doomport-test.wad" contents (fun path ->
      let wad = Doomport.Wad.init_file path in
      check "W_NumLumps" (Doomport.Wad.num_lumps wad = 2);
      check "W_CheckNumForName scans backwards"
        (Doomport.Wad.check_num_for_name wad "PLAYPAL" = Some 1);
      check "W_LumpLength" (Doomport.Wad.lump_length wad 0 = 4);
      check "W_ReadLump first lump"
        (Doomport.Wad.read_lump wad 0 |> Bytes.to_string = "ABCD");
      check "W_CacheLumpName later override"
        (Doomport.Wad.cache_lump_name wad "playpal" |> Bytes.to_string = "WXYZ"))

let texture_lump name height =
  let name8 s =
    let bytes = Bytes.make 8 '\000' in
    String.iteri (fun i c -> if i < 8 then Bytes.set bytes i c) s;
    Bytes.to_string bytes
  in
  le32 1 ^ le32 8 ^ name8 name ^ le32 0 ^ le16 64 ^ le16 height ^ le32 0
  ^ le16 0

let texture_lump_with_patches name width height patches =
  let name8 s =
    let bytes = Bytes.make 8 '\000' in
    String.iteri (fun i c -> if i < 8 then Bytes.set bytes i c) s;
    Bytes.to_string bytes
  in
  let patch_records =
    patches
    |> List.map (fun (originx, originy, patch) ->
           le16 originx ^ le16 originy ^ le16 patch ^ le16 0 ^ le16 0)
    |> String.concat ""
  in
  le32 1 ^ le32 8 ^ name8 name ^ le32 0 ^ le16 width ^ le16 height ^ le32 0
  ^ le16 (List.length patches)
  ^ patch_records

let pnames_lump names =
  let name8 s =
    let bytes = Bytes.make 8 '\000' in
    String.iteri (fun i c -> if i < 8 then Bytes.set bytes i c) s;
    Bytes.to_string bytes
  in
  le32 (List.length names) ^ (names |> List.map name8 |> String.concat "")

let test_texture_info () =
  let wad_bytes =
    build_wad [ ("TEXTURE1", texture_lump "LOWTEX" 24) ]
  in
  with_temp_file "doomport-texture-test.wad" wad_bytes (fun path ->
      let wad = Doomport.Wad.init_file path in
      let heights = Doomport.Texture_info.load_heights wad in
      check "TEXTURE1 height is loaded as fixed point"
        (Doomport.Texture_info.height_for_name heights "lowtex"
        = Some (24 * Doomport.Fixed.fracunit));
      check "dash texture has no height"
        (Doomport.Texture_info.height_for_name heights "-" = None))

let patch_lump () =
  le16 2 ^ le16 3 ^ le16 1 ^ le16 2 ^ le32 16 ^ le32 23
  ^ String.init 7 (fun i ->
        Char.chr
          (match i with
          | 0 -> 0
          | 1 -> 2
          | 2 -> 0
          | 3 -> 7
          | 4 -> 8
          | 5 -> 0
          | _ -> 0xff))
  ^ String.init 6 (fun i ->
        Char.chr
          (match i with 0 -> 1 | 1 -> 1 | 2 -> 0 | 3 -> 9 | _ -> 0xff))

let single_pixel_patch color =
  le16 1 ^ le16 1 ^ le16 0 ^ le16 0 ^ le32 12
  ^ String.init 6 (fun i ->
        Char.chr
          (match i with
          | 0 -> 0
          | 1 -> 1
          | 2 -> 0
          | 3 -> color
          | 4 -> 0
          | _ -> 0xff))

let playpal_lump () =
  String.init (256 * 3) (fun i ->
      match i with
      | i when i = 7 * 3 -> Char.chr 70
      | i when i = (7 * 3) + 1 -> Char.chr 71
      | i when i = (7 * 3) + 2 -> Char.chr 72
      | i when i = 8 * 3 -> Char.chr 80
      | i when i = (8 * 3) + 1 -> Char.chr 81
      | i when i = (8 * 3) + 2 -> Char.chr 82
      | i when i = 9 * 3 -> Char.chr 90
      | i when i = (9 * 3) + 1 -> Char.chr 91
      | i when i = (9 * 3) + 2 -> Char.chr 92
      | i when i = 10 * 3 -> Char.chr 100
      | i when i = (10 * 3) + 1 -> Char.chr 101
      | i when i = (10 * 3) + 2 -> Char.chr 102
      | _ -> '\000')

let flat_lump color =
  String.init (64 * 64) (fun _ -> Char.chr color)

let sound_lump ?(format = 3) ?(rate = 11025) samples =
  le16 format ^ le16 rate ^ le32 (String.length samples) ^ samples

let mus_lump ?(score_start = 20) ?(channels = 3) ?(secondary = 0) instruments
    score =
  "MUS\026" ^ le16 (String.length score) ^ le16 score_start ^ le16 channels
  ^ le16 secondary ^ le16 (List.length instruments) ^ le16 0
  ^ (instruments |> List.map le16 |> String.concat "")
  ^ String.make (max 0 (score_start - 16 - (List.length instruments * 2))) '\000'
  ^ score

let colormap_lump () =
  String.init (32 * 256) (fun i ->
      let map = i / 256 in
      let color = i mod 256 in
      Char.chr ((color + map) land 0xff))

let test_gfx () =
  check "sprite frame maps to Doom lump name"
    (Doomport.Gfx.patch_lump_name "SPR_PISG" 0 = Some "PISGA0");
  check "sprite frame candidates include rotations"
    (Doomport.Gfx.patch_lump_name_candidates "SPR_TROO" 0
    = [
        "TROOA0";
        "TROOA1";
        "TROOA2";
        "TROOA3";
        "TROOA4";
        "TROOA5";
        "TROOA6";
        "TROOA7";
        "TROOA8";
      ]);
  let wad_bytes =
    build_wad
      [
        ("PLAYPAL", playpal_lump ());
        ("COLORMAP", colormap_lump ());
        ("PISGA0", patch_lump ());
        ("TROOA2A8", single_pixel_patch 9);
        ("FLAT1", flat_lump 10);
        ("PAT1", single_pixel_patch 7);
        ("PAT2", single_pixel_patch 8);
        ("PNAMES", pnames_lump [ "PAT1"; "PAT2" ]);
        ("TEXTURE1", texture_lump_with_patches "TEXA" 2 1 [ (0, 0, 0); (1, 0, 1) ]);
      ]
  in
  with_temp_file "doomport-gfx-test.wad" wad_bytes (fun path ->
      let wad = Doomport.Wad.init_file path in
      let palette = Doomport.Gfx.load_palette wad in
      let colormaps = Doomport.Gfx.load_colormaps wad in
      check "COLORMAP loads 32 maps"
        (Array.length colormaps = 32 && colormaps.(3).(7) = 10);
      check "lightlevel maps to Doom colormap bucket"
        (Doomport.Gfx.colormap_for_light 255 = 0
        && Doomport.Gfx.colormap_for_light 0 = 31);
      check "near depth brightens relative to far depth"
        (Doomport.Gfx.colormap_for_light_depth 96 32.0
        < Doomport.Gfx.colormap_for_light_depth 96 2048.0);
      check "render colormap honors fixed powerup maps"
        (Doomport.Gfx.render_colormap ~fixed_colormap:Doomport.Level.inversecolormap
           96
        = Doomport.Level.inversecolormap);
      check "render colormap applies weapon flash extralight"
        (Doomport.Gfx.render_colormap ~extralight:2 96
        < Doomport.Gfx.render_colormap 96);
      let patch =
        Doomport.Gfx.load_patch wad palette "PISGA0"
      in
      check "patch dimensions and offsets"
        (patch.width = 2 && patch.height = 3 && patch.leftoffset = 1
       && patch.topoffset = 2);
      let pixel off =
        ( Char.code (Bytes.get patch.rgba off),
          Char.code (Bytes.get patch.rgba (off + 1)),
          Char.code (Bytes.get patch.rgba (off + 2)),
          Char.code (Bytes.get patch.rgba (off + 3)) )
      in
      check "transparent patch pixel stays transparent" (pixel 4 = (0, 0, 0, 0));
      check "patch post decodes first column color"
        (pixel ((1 * patch.width) * 4) = (80, 81, 82, 255));
      check "patch post decodes second column color"
        (pixel (((1 * patch.width) + 1) * 4) = (90, 91, 92, 255));
      (match Doomport.Gfx.load_sprite_patch ~rotation:8 wad palette "SPR_TROO" 0 with
      | None -> failwith "missing combined rotation sprite patch"
      | Some patch ->
          check "combined sprite rotation lump resolves"
            (patch.width = 1 && patch.height = 1 && patch.flipped));
      (match Doomport.Gfx.load_flat wad palette "flat1" with
      | None -> failwith "missing flat"
      | Some flat ->
          let rgba =
            ( Char.code (Bytes.get flat.rgba 0),
              Char.code (Bytes.get flat.rgba 1),
              Char.code (Bytes.get flat.rgba 2),
              Char.code (Bytes.get flat.rgba 3) )
          in
          check "flat decodes raw 64x64 palette indexes"
            (flat.name = "FLAT1" && rgba = (100, 101, 102, 255)));
      let textures = Doomport.Gfx.load_textures wad palette in
      match Doomport.Gfx.texture_for_name textures "texa" with
      | None -> failwith "missing composed texture"
      | Some texture ->
          check "composed texture metadata"
            (texture.width = 2 && texture.height = 1
           && Array.length texture.patches = 2
           && texture.patches.(1).patch_name = "PAT2");
          let texture_pixel off =
            ( Char.code (Bytes.get texture.rgba off),
              Char.code (Bytes.get texture.rgba (off + 1)),
              Char.code (Bytes.get texture.rgba (off + 2)),
              Char.code (Bytes.get texture.rgba (off + 3)) )
          in
          check "composed texture first patch pixel"
            (texture_pixel 0 = (70, 71, 72, 255));
          check "composed texture second patch pixel"
            (texture_pixel 4 = (80, 81, 82, 255)))

let test_sound () =
  let music_score = "\144\188\064\005\064\003\007\128\060\000\096" in
  let wad_bytes =
    build_wad
      [
        ("DSPISTOL", sound_lump "\000\127\255");
        ("DSBADFMT", sound_lump ~format:2 "\000");
        ("DSEMPTY", le16 3 ^ le16 11025 ^ le32 4 ^ "\000");
        ("D_E1M1", mus_lump [ 29; 30 ] music_score);
        ("D_BADMUS", "NOPE" ^ String.make 16 '\000');
        ("D_TRUNCM", "MUS\026" ^ le16 8 ^ le16 20 ^ le16 1 ^ le16 0 ^ le16 0 ^ le16 0);
        ("D_TRUNE", mus_lump [] "\144");
        ("D_TRUND", mus_lump [] "\144\188\064\128");
      ]
  in
  with_temp_file "doomport-sound-test.wad" wad_bytes (fun path ->
      let wad = Doomport.Wad.init_file path in
      check "sfx name maps to DS lump"
        (Doomport.Sound.lump_name_for_sfx "sfx_pistol" = "DSPISTOL");
      let sample = Doomport.Sound.load_sfx wad "sfx_pistol" in
      check "Doom sound lump parses header and payload"
        (sample.name = "DSPISTOL" && sample.format = 3
       && sample.sample_rate = 11025 && sample.sample_count = 3
       && Bytes.to_string sample.data = "\000\127\255");
      let pcm = Doomport.Sound.to_s16_stereo sample in
      let stats = Doomport.Sound.pcm_stats pcm in
      check "Doom sound sample converts to signed 16-bit stereo"
        (Bytes.length pcm = 12 && stats.frames = 3
       && stats.min_value = -32512 && stats.max_value = 32258);
      let pitched = Doomport.Sound.to_s16_stereo ~pitch:192 sample in
      check "Doom sound pitch changes output frame count"
        ((Doomport.Sound.pcm_stats pitched).frames = 2);
      check "normal sound pitch perturbation follows Doom random shape"
        (Doomport.Sound.perturbed_pitch 8 "sfx_pistol" = 136);
      check "saw sound pitch perturbation uses smaller range"
        (Doomport.Sound.perturbed_pitch 8 "sfx_sawhit" = 128);
      check "item pickup pitch is not perturbed"
        (Doomport.Sound.perturbed_pitch 8 "sfx_itemup" = 128);
      check "Doom sound priorities come from S_sfx"
        (Doomport.Sound.priority_for_name "sfx_telept" = 32
        && Doomport.Sound.priority_for_name "sfx_stnmov" = 119
        && Doomport.Sound.priority_for_name "sfx_chgun" = 64);
      let hard_left = Doomport.Sound.to_s16_stereo ~separation:0 sample in
      check "stereo separation can mute right channel"
        (Doomport.Sound.int16_le hard_left 2 = 0
        && Doomport.Sound.int16_le hard_left 6 = 0
        && Doomport.Sound.int16_le hard_left 10 = 0);
      let open Doomport in
      let params ?(angle = 0) x y =
        Sound.adjust_params ~listener_x:0 ~listener_y:0 ~listener_angle:angle
          ~source_x:x ~source_y:y ()
      in
      check "sound params keep close source at full volume"
        (match params (32 * Fixed.fracunit) 0 with
        | Some p -> p.Sound.volume = 127 && p.separation = 128
        | None -> false);
      check "sound params clip distant non-map8 source"
        (params (1300 * Fixed.fracunit) 0 = None);
      check "sound params attenuate distant map8 source"
        (match Sound.adjust_params ~map8:true ~listener_x:0 ~listener_y:0
                 ~listener_angle:0 ~source_x:(1300 * Fixed.fracunit) ~source_y:0
                 () with
        | Some p -> p.Sound.volume = 15
        | None -> false);
      check "sound params swing right-side source toward left speaker"
        (match params 0 (320 * Fixed.fracunit) with
        | Some p -> p.Sound.separation < 128 && p.volume < 127
        | None -> false);
      check "sound params swing left-side source toward right speaker"
        (match params 0 (-320 * Fixed.fracunit) with
        | Some p -> p.Sound.separation > 128 && p.volume < 127
        | None -> false);
      let mixer = Sound.create_mixer ~channels:2 () in
      check "sound mixer starts a channel"
        (Sound.start_channel ~origin:1 mixer pcm
        && Sound.active_channels mixer = 1);
      check "sound mixer replaces an existing origin"
        (Sound.start_channel ~origin:1 mixer pitched
        && Sound.active_channels mixer = 1);
      let mixed = Sound.mix mixer 1 in
      check "sound mixer emits fixed-size stereo PCM"
        (Bytes.length mixed = 4 && Sound.active_channels mixer = 1);
      ignore (Sound.mix mixer 8);
      check "sound mixer drops completed channels"
        (Sound.active_channels mixer = 0);
      let priority_mixer = Sound.create_mixer ~channels:1 () in
      check "sound mixer fills single priority channel"
        (Sound.start_channel ~origin:1 ~priority:32 priority_mixer pcm);
      check "sound mixer rejects lower-priority replacement when full"
        (not (Sound.start_channel ~origin:2 ~priority:64 priority_mixer pcm));
      check "sound mixer evicts lower-priority numeric channel"
        (Sound.start_channel ~origin:2 ~priority:16 priority_mixer pcm
        && Sound.active_channels priority_mixer = 1);
      let global_mixer = Sound.create_mixer ~channels:2 () in
      check "global sounds do not replace each other by null origin"
        (Sound.start_channel global_mixer pcm
        && Sound.start_channel global_mixer pcm
        && Sound.active_channels global_mixer = 2);
      let loud = Sound.to_s16_stereo ~volume:127 sample in
      let clip_mixer = Sound.create_mixer ~channels:2 () in
      ignore (Sound.start_channel ~origin:1 clip_mixer loud);
      ignore (Sound.start_channel ~origin:2 clip_mixer loud);
      let clipped = Sound.pcm_stats (Sound.mix clip_mixer 1) in
      check "sound mixer clamps summed channels"
        (clipped.min_value = -32768 || clipped.max_value = 32767);
      expect_error "unsupported sound format is rejected" (fun () ->
          ignore (Doomport.Sound.load_lump wad "DSBADFMT"));
      expect_error "truncated sound payload is rejected" (fun () ->
          ignore (Doomport.Sound.load_lump wad "DSEMPTY"));
      let music = Doomport.Sound.load_music wad "E1M1" in
      check "Doom MUS lump parses header and score"
        (music.name = "D_E1M1" && music.score_length = String.length music_score
        && music.score_start = 20 && music.primary_channels = 3
        && music.instrument_count = 2 && music.instruments = [| 29; 30 |]
        && Bytes.to_string music.score = music_score);
      let music_stats = Doomport.Sound.scan_music_score music in
      check "Doom MUS score scanner counts grouped events and delay"
        (music_stats.events = 4 && music_stats.note_on = 1
        && music_stats.note_off = 1 && music_stats.controllers = 1
        && music_stats.pitch_wheels = 0 && music_stats.system_events = 0
        && music_stats.end_events = 1 && music_stats.total_delay = 5
        && music_stats.max_channel = 0);
      let midi_events = Doomport.Sound.midi_events_of_music music in
      check "Doom MUS converts to MIDI channel events"
        (midi_events
        = [
            { Doomport.Sound.delta = 0; status = 0x90; data1 = 60; data2 = Some 64 };
            { Doomport.Sound.delta = 5; status = 0xb0; data1 = 7; data2 = Some 7 };
            { Doomport.Sound.delta = 0; status = 0x80; data1 = 60; data2 = Some 0 };
          ]);
      let midi = Doomport.Sound.music_to_midi music in
      check "Doom MUS converts to a single-track MIDI file"
        (String.sub midi 0 4 = "MThd"
        && String.sub midi 14 4 = "MTrk"
        && String.length midi > 24);
      expect_error "non-MUS music lump is rejected" (fun () ->
          ignore (Doomport.Sound.load_music_lump wad "D_BADMUS"));
      expect_error "truncated MUS score is rejected" (fun () ->
          ignore (Doomport.Sound.load_music_lump wad "D_TRUNCM"));
      expect_error "truncated MUS event is rejected" (fun () ->
          ignore
            (Doomport.Sound.load_music_lump wad "D_TRUNE"
            |> Doomport.Sound.scan_music_score));
      expect_error "truncated MUS delay is rejected" (fun () ->
          ignore
            (Doomport.Sound.load_music_lump wad "D_TRUND"
            |> Doomport.Sound.scan_music_score)))

let test_single_lump () =
  with_temp_file "DPORT.lmp" "DATA" (fun path ->
      let wad = Doomport.Wad.init_file path in
      check "single lump count" (Doomport.Wad.num_lumps wad = 1);
      check "single lump base name"
        (Doomport.Wad.(wad.lumps.(0).name) = "DPORT");
      check "single lump read"
        (Doomport.Wad.read_lump wad 0 |> Bytes.to_string = "DATA"));
  expect_error "single lump long base is rejected" (fun () ->
      ignore (Doomport.Wad.extract_file_base "/tmp/TOO_LONG_NAME.lmp"))

let test_tables () =
  let open Doomport in
  check "fine cosine east" (Tables.fine_cosine 0 > Fixed.fracunit - 32);
  check "fine sine east" (abs (Tables.fine_sine 0) < 64);
  check "point angle east"
    (Tables.point_to_angle2 0 0 Fixed.fracunit 0 = 0);
  check "point angle north"
    (abs (Tables.point_to_angle2 0 0 0 Fixed.fracunit - Tables.ang90) <= 1);
  check "point angle west"
    (abs (Tables.point_to_angle2 0 0 (-Fixed.fracunit) 0 - Tables.ang180)
    <= 1)

let name8 s =
  let bytes = Bytes.make 8 '\000' in
  String.iteri (fun i c -> if i < 8 then Bytes.set bytes i c) s;
  Bytes.to_string bytes

let test_map_data () =
  let open Doomport.Map_data in
  let vertices = parse_vertices (Bytes.of_string (le16 1 ^ le16 0xfffe)) in
  check "mapvertex_t" (vertices.(0).x = 1 && vertices.(0).y = -2);
  let linedefs =
    parse_linedefs
      (Bytes.of_string
         (le16 1 ^ le16 2 ^ le16 ml_twosided ^ le16 48 ^ le16 7 ^ le16 3
        ^ le16 0xffff))
  in
  check "maplinedef_t"
    (linedefs.(0).v1 = 1 && linedefs.(0).v2 = 2
   && linedefs.(0).flags = ml_twosided
   && linedefs.(0).sidenum = (3, -1));
  let sidedefs =
    parse_sidedefs
      (Bytes.of_string
         (le16 8 ^ le16 16 ^ name8 "TOP" ^ name8 "BOT" ^ name8 "MID"
        ^ le16 4))
  in
  check "mapsidedef_t"
    (sidedefs.(0).textureoffset = 8
   && sidedefs.(0).toptexture = "TOP"
   && sidedefs.(0).sector = 4);
  let sectors =
    parse_sectors
      (Bytes.of_string
         (le16 0xff80 ^ le16 128 ^ name8 "FLOOR" ^ name8 "CEIL" ^ le16 160
        ^ le16 9 ^ le16 3))
  in
  check "mapsector_t"
    (sectors.(0).floorheight = -128
   && sectors.(0).ceilingpic = "CEIL"
   && sectors.(0).lightlevel = 160);
  let nodes =
    parse_nodes
      (Bytes.of_string
         (le16 1 ^ le16 2 ^ le16 3 ^ le16 4
        ^ String.concat "" (List.init 8 (fun i -> le16 i))
        ^ le16 nf_subsector ^ le16 2))
  in
  check "mapnode_t"
    (nodes.(0).dx = 3
   && nodes.(0).bbox.(1).(3) = 7
   && nodes.(0).children = (nf_subsector, 2));
  let things =
    parse_things (Bytes.of_string (le16 10 ^ le16 20 ^ le16 90 ^ le16 1 ^ le16 7))
  in
  check "mapthing_t" (things.(0).angle = 90 && things.(0).type_ = 1);
  expect_error "bad record size rejected" (fun () ->
      ignore (parse_vertices (Bytes.of_string "\000")))

let test_level_loading () =
  let open Doomport in
  let bsp_node =
    {
      Level.x = 0;
      y = 0;
      dx = 2 * Fixed.fracunit;
      dy = 3 * Fixed.fracunit;
      bbox = [||];
      children = (0, 0);
    }
  in
  check "R_PointOnSide sign branch front side"
    (not (Level.point_on_side (Fixed.fracunit) (-Fixed.fracunit) bsp_node));
  check "R_PointOnSide sign branch back side"
    (Level.point_on_side (-Fixed.fracunit) Fixed.fracunit bsp_node);
  let blockmap =
    le16 0 ^ le16 0 ^ le16 1 ^ le16 1 ^ le16 5 ^ le16 0 ^ le16 1
    ^ le16 0xffff
  in
  let thing x y angle type_ options =
    le16 x ^ le16 y ^ le16 angle ^ le16 type_ ^ le16 options
  in
  let things =
    String.concat ""
      [
        thing 64 64 90 1 7;
        thing 32 32 0 11 7;
        thing 48 32 0 11 7;
        thing 64 32 0 11 7;
        thing 80 32 0 11 7;
        thing 96 64 180 3004 7;
        thing 112 64 0 2014 7;
        thing 128 64 0 68 7;
        thing 144 64 0 5 7;
        thing 32 96 0 3006 7;
        thing 20 112 0 2013 7;
        thing 40 112 0 2022 7;
        thing 60 112 0 8 7;
        thing 80 112 0 2001 7;
      ]
  in
  let linedefs =
    le16 0 ^ le16 1 ^ le16 Map_data.ml_blocking ^ le16 0 ^ le16 0 ^ le16 0
    ^ le16 0xffff
    ^ le16 1 ^ le16 2 ^ le16 Map_data.ml_twosided ^ le16 9 ^ le16 0 ^ le16 0
    ^ le16 1
  in
  let sidedefs =
    le16 0 ^ le16 0 ^ name8 "-" ^ name8 "-" ^ name8 "STARTAN" ^ le16 0
    ^ le16 0 ^ le16 0 ^ name8 "-" ^ name8 "-" ^ name8 "STARTAN" ^ le16 1
  in
  let vertexes = le16 0 ^ le16 0 ^ le16 128 ^ le16 0 ^ le16 128 ^ le16 128 in
  let segs = le16 0 ^ le16 1 ^ le16 0 ^ le16 0 ^ le16 0 ^ le16 0 in
  let ssectors = le16 1 ^ le16 0 in
  let nodes = "" in
  let sectors =
    le16 0 ^ le16 128 ^ name8 "FLOOR0_1" ^ name8 "CEIL1_1" ^ le16 160
    ^ le16 0 ^ le16 0
    ^ le16 24 ^ le16 96 ^ name8 "FLOOR0_1" ^ name8 "CEIL1_1" ^ le16 144
    ^ le16 0 ^ le16 0
  in
  let finale_sectors =
    le16 0 ^ le16 128 ^ name8 "FLOOR0_1" ^ name8 "CEIL1_1" ^ le16 160
    ^ le16 11 ^ le16 0
    ^ le16 24 ^ le16 96 ^ name8 "FLOOR0_1" ^ name8 "CEIL1_1" ^ le16 144
    ^ le16 0 ^ le16 0
  in
  let reject = "\000" in
  let wad_bytes =
    build_wad
      [
        ("E1M1", "");
        ("THINGS", things);
        ("LINEDEFS", linedefs);
        ("SIDEDEFS", sidedefs);
        ("VERTEXES", vertexes);
        ("SEGS", segs);
        ("SSECTORS", ssectors);
        ("NODES", nodes);
        ("SECTORS", sectors);
        ("REJECT", reject);
        ("BLOCKMAP", blockmap);
      ]
  in
  let two_player_wad_bytes =
    build_wad
      [
        ("E1M1", "");
        ("THINGS", thing 64 64 90 1 7 ^ thing 80 64 90 2 7);
        ("LINEDEFS", linedefs);
        ("SIDEDEFS", sidedefs);
        ("VERTEXES", vertexes);
        ("SEGS", segs);
        ("SSECTORS", ssectors);
        ("NODES", nodes);
        ("SECTORS", sectors);
        ("REJECT", reject);
        ("BLOCKMAP", blockmap);
      ]
  in
  let two_player_reborn_wad_bytes =
    build_wad
      [
        ("E1M1", "");
        ("THINGS", thing 64 64 90 1 7 ^ thing 112 64 90 2 7);
        ("LINEDEFS", linedefs);
        ("SIDEDEFS", sidedefs);
        ("VERTEXES", vertexes);
        ("SEGS", segs);
        ("SSECTORS", ssectors);
        ("NODES", nodes);
        ("SECTORS", sectors);
        ("REJECT", reject);
        ("BLOCKMAP", blockmap);
      ]
  in
  let finale_wad_bytes =
    build_wad
      [
        ("E1M1", "");
        ("THINGS", things);
        ("LINEDEFS", linedefs);
        ("SIDEDEFS", sidedefs);
        ("VERTEXES", vertexes);
        ("SEGS", segs);
        ("SSECTORS", ssectors);
        ("NODES", nodes);
        ("SECTORS", finale_sectors);
        ("REJECT", reject);
        ("BLOCKMAP", blockmap);
      ]
  in
  let soundblock_linedefs =
    le16 0 ^ le16 1
    ^ le16 (Map_data.ml_twosided lor Map_data.ml_soundblock)
    ^ le16 0 ^ le16 0 ^ le16 0 ^ le16 1 ^ le16 1 ^ le16 2
    ^ le16 (Map_data.ml_twosided lor Map_data.ml_soundblock)
    ^ le16 0 ^ le16 0 ^ le16 2 ^ le16 3
  in
  let soundblock_sidedefs =
    le16 0 ^ le16 0 ^ name8 "-" ^ name8 "-" ^ name8 "STARTAN" ^ le16 0
    ^ le16 0 ^ le16 0 ^ name8 "-" ^ name8 "-" ^ name8 "STARTAN" ^ le16 1
    ^ le16 0 ^ le16 0 ^ name8 "-" ^ name8 "-" ^ name8 "STARTAN" ^ le16 1
    ^ le16 0 ^ le16 0 ^ name8 "-" ^ name8 "-" ^ name8 "STARTAN" ^ le16 2
  in
  let soundblock_vertexes =
    le16 0 ^ le16 0 ^ le16 64 ^ le16 0 ^ le16 128 ^ le16 0
  in
  let soundblock_sectors =
    le16 0 ^ le16 128 ^ name8 "FLOOR0_1" ^ name8 "CEIL1_1" ^ le16 160
    ^ le16 0 ^ le16 0
    ^ le16 0 ^ le16 128 ^ name8 "FLOOR0_1" ^ name8 "CEIL1_1" ^ le16 160
    ^ le16 0 ^ le16 0
    ^ le16 0 ^ le16 128 ^ name8 "FLOOR0_1" ^ name8 "CEIL1_1" ^ le16 160
    ^ le16 0 ^ le16 0
  in
  let soundblock_wad_bytes =
    build_wad
      [
        ("E1M1", "");
        ("THINGS", thing 16 16 90 1 7 ^ thing 48 16 180 3004 7);
        ("LINEDEFS", soundblock_linedefs);
        ("SIDEDEFS", soundblock_sidedefs);
        ("VERTEXES", soundblock_vertexes);
        ("SEGS", segs);
        ("SSECTORS", ssectors);
        ("NODES", nodes);
        ("SECTORS", soundblock_sectors);
        ("REJECT", "\000\000");
        ("BLOCKMAP", blockmap);
      ]
  in
  let donut_linedefs =
    le16 0 ^ le16 1 ^ le16 Map_data.ml_twosided ^ le16 0 ^ le16 50 ^ le16 0
    ^ le16 1
    ^ le16 1 ^ le16 2 ^ le16 Map_data.ml_twosided ^ le16 0 ^ le16 0
    ^ le16 2 ^ le16 3
    ^ le16 2 ^ le16 3 ^ le16 Map_data.ml_blocking ^ le16 9 ^ le16 50
    ^ le16 4 ^ le16 0xffff
  in
  let donut_sidedefs =
    le16 0 ^ le16 0 ^ name8 "-" ^ name8 "-" ^ name8 "STARTAN" ^ le16 1
    ^ le16 0 ^ le16 0 ^ name8 "-" ^ name8 "-" ^ name8 "STARTAN" ^ le16 0
    ^ le16 0 ^ le16 0 ^ name8 "-" ^ name8 "-" ^ name8 "STARTAN" ^ le16 1
    ^ le16 0 ^ le16 0 ^ name8 "-" ^ name8 "-" ^ name8 "STARTAN" ^ le16 2
    ^ le16 0 ^ le16 0 ^ name8 "-" ^ name8 "-" ^ name8 "STARTAN" ^ le16 0
  in
  let donut_vertexes =
    le16 0 ^ le16 0 ^ le16 64 ^ le16 0 ^ le16 128 ^ le16 0 ^ le16 192 ^ le16 0
  in
  let donut_segs = le16 2 ^ le16 3 ^ le16 0 ^ le16 2 ^ le16 0 ^ le16 0 in
  let donut_sectors =
    le16 64 ^ le16 128 ^ name8 "FLOOR0_1" ^ name8 "CEIL1_1" ^ le16 160
    ^ le16 0 ^ le16 50
    ^ le16 0 ^ le16 128 ^ name8 "SLIME14" ^ name8 "CEIL1_1" ^ le16 160
    ^ le16 0 ^ le16 0
    ^ le16 24 ^ le16 128 ^ name8 "NUKAGE1" ^ name8 "CEIL1_1" ^ le16 160
    ^ le16 0 ^ le16 0
  in
  let donut_wad_bytes =
    build_wad
      [
        ("E1M1", "");
        ("THINGS", thing 16 16 90 1 7);
        ("LINEDEFS", donut_linedefs);
        ("SIDEDEFS", donut_sidedefs);
        ("VERTEXES", donut_vertexes);
        ("SEGS", donut_segs);
        ("SSECTORS", ssectors);
        ("NODES", nodes);
        ("SECTORS", donut_sectors);
        ("REJECT", "\000\000");
        ("BLOCKMAP", blockmap);
      ]
  in
  with_temp_file "doomport-level.wad" wad_bytes (fun path ->
      let wad = Wad.init_file path in
      let level = Level.setup_level wad ~commercial:false ~episode:1 ~map:1 in
      check "level name" (level.name = "E1M1");
      check "level vertex fixed conversion"
        (level.vertexes.(1).x = 128 * Fixed.fracunit);
      check "level line dx" (level.lines.(0).dx = 128 * Fixed.fracunit);
      check "level line slope" (level.lines.(0).slopetype = Level.ST_HORIZONTAL);
      check "level seg cross links"
        (level.segs.(0).sidedef = 0 && level.segs.(0).frontsector = 0);
      check "level subsector sector" (level.subsectors.(0).sector = Some 0);
      check "level sector grouped lines"
        (level.sectors.(0).line_indices = [| 0; 1 |]
        && level.sectors.(1).line_indices = [| 1 |]);
      check "level thing parsed" (level.things.(0).Map_data.type_ = 1);
      check "level player start captured"
        (Option.is_some level.setup.playerstarts.(0));
      check "level deathmatch starts captured"
        (Array.length level.setup.deathmatchstarts = 4);
      check "mobj spawn sprite and frame"
        (level.setup.mobjs.(1).sprite = "SPR_POSS"
        && level.setup.mobjs.(1).frame = 0);
      check "level spawned filtered things"
        (Array.length level.setup.spawned_things = 9);
      check "level counts"
        (level.setup.total_kills = 1 && level.setup.total_items = 3);
      check "runtime mobjs spawned" (Array.length level.setup.mobjs = 9);
      check "thinkers registered"
        (level.setup.thinkers = [| 0; 1; 2; 3; 4; 5; 6; 7; 8 |]);
      let player = level.setup.mobjs.(0) in
      check "player mobj placement"
        (player.x = 64 * Fixed.fracunit
       && player.y = 64 * Fixed.fracunit
       && player.z = level.sectors.(0).floorheight
       && player.info.name = "MT_PLAYER");
      check "P_SetupLevel leaves initial player viewz for P_PlayerThink"
        (match level.setup.players.(0) with
        | Some player -> player.viewz = Fixed.fracunit
        | None -> false);
      with_temp_file "doomport-two-player.wad" two_player_wad_bytes (fun path ->
          let two_player_wad = Wad.init_file path in
          let two_player_level =
            Level.setup_level two_player_wad ~commercial:false ~episode:1 ~map:1
          in
          check "P_SpawnPlayer applies player color translation flags"
            (match two_player_level.setup.players.(1) with
            | Some player2 ->
                let player2_mobj =
                  two_player_level.setup.mobjs.(player2.Level.mobj_index)
                in
                player2_mobj.flags land Mobj_info.mf_translation
                = 1 lsl Mobj_info.mf_transshift
            | None -> false));
      let secret_sectors =
        le16 64 ^ le16 128 ^ name8 "FLOOR0_1" ^ name8 "CEIL1_1" ^ le16 160
        ^ le16 9 ^ le16 50
        ^ le16 0 ^ le16 128 ^ name8 "SLIME14" ^ name8 "CEIL1_1" ^ le16 160
        ^ le16 0 ^ le16 0
        ^ le16 24 ^ le16 128 ^ name8 "NUKAGE1" ^ name8 "CEIL1_1" ^ le16 160
        ^ le16 9 ^ le16 0
      in
      let secret_wad_bytes =
        build_wad
          [
            ("E1M1", "");
            ("THINGS", thing 16 16 90 1 7);
            ("LINEDEFS", donut_linedefs);
            ("SIDEDEFS", donut_sidedefs);
            ("VERTEXES", donut_vertexes);
            ("SEGS", donut_segs);
            ("SSECTORS", ssectors);
            ("NODES", nodes);
            ("SECTORS", secret_sectors);
            ("REJECT", "\000\000");
            ("BLOCKMAP", blockmap);
          ]
      in
      with_temp_file "doomport-secret-level.wad" secret_wad_bytes (fun path ->
          let secret_wad = Wad.init_file path in
          let secret_level =
            Level.setup_level secret_wad ~commercial:false ~episode:1 ~map:1
          in
          check "P_SetupLevel counts secret sectors"
            (secret_level.setup.total_secret = 2));
      let monster = level.setup.mobjs.(1) in
      check "monster mobj info"
        (monster.info.name = "MT_POSSESSED"
       && monster.health = monster.info.spawnhealth
       && monster.reactiontime = monster.info.reactiontime
       && monster.subsector = 0
       && monster.sector = 0
       && monster.floorz = level.sectors.(0).floorheight
       && monster.ceilingz = level.sectors.(0).ceilingheight);
      check "P_SpawnMapThing randomizes map thing initial tics"
        (monster.tics = 1);
      check "sector thing links"
        (List.sort compare level.sectors.(0).thinglist
        = [ 0; 1; 2; 3; 4; 5; 6; 7; 8 ]);
      check "blockmap thing links"
        (List.sort compare level.setup.blocklinks.(0)
        = [ 0; 1; 2; 4; 5; 6; 7; 8 ]);
      check "approx distance"
        (Level.approx_distance (3 * Fixed.fracunit) (4 * Fixed.fracunit)
        = (11 * Fixed.fracunit / 2));
      check "point on horizontal line side"
        (Level.point_on_line_side level.vertexes (64 * Fixed.fracunit)
           (64 * Fixed.fracunit) level.lines.(0)
        = true);
      check "box crosses horizontal line"
        (Level.box_on_line_side level.vertexes
           [|
             64 * Fixed.fracunit;
             -64 * Fixed.fracunit;
             0;
             64 * Fixed.fracunit;
           |]
           level.lines.(0)
        = -1);
      let divline = Level.make_divline level.vertexes level.lines.(0) in
      check "point on divline side"
        (Level.point_on_divline_side (64 * Fixed.fracunit) (64 * Fixed.fracunit)
           divline
        = true);
      check "parallel intercept is zero"
        (Level.intercept_vector divline divline = 0);
      let two_sided =
        { level.lines.(0) with Level.sidenum = (0, 0); backsector = Some 0 }
      in
      let opening = Level.line_opening level.sectors two_sided in
      check "line opening"
        (opening.openbottom = 0
       && opening.opentop = 128 * Fixed.fracunit
       && opening.openrange = 128 * Fixed.fracunit
       && opening.lowfloor = 0);
      let closed = Level.line_opening level.sectors level.lines.(0) in
      check "one-sided line opening" (closed.openrange = 0);
      let iter_lines = ref [] in
      check "block lines iterator"
        (Level.block_lines_iterator level 0 0 (fun index _line ->
             iter_lines := index :: !iter_lines;
             true)
        && List.sort compare !iter_lines = [ 0; 1 ]);
      let iter_lines_stop = ref [] in
      check "block lines iterator stop"
        (not
           (Level.block_lines_iterator level 0 0 (fun index _line ->
                iter_lines_stop := index :: !iter_lines_stop;
                false))
        && !iter_lines_stop = [ 0 ]);
      let iter_things = ref [] in
      check "block things iterator"
        (Level.block_things_iterator level 0 0 (fun index _mobj ->
             iter_things := index :: !iter_things;
             true)
        && List.sort compare !iter_things = [ 0; 1; 2; 4; 5; 6; 7; 8 ]);
      let iter_things_stop = ref [] in
      check "block things iterator stop"
        (not
           (Level.block_things_iterator level 0 0 (fun index _mobj ->
                iter_things_stop := index :: !iter_things_stop;
                false))
        && List.length !iter_things_stop = 1);
      let line_hits = ref [] in
      check "path traverse line intercept"
        (Level.path_traverse level (64 * Fixed.fracunit) (-64 * Fixed.fracunit)
           (64 * Fixed.fracunit) (64 * Fixed.fracunit) Level.pt_addlines
           (function
             | Level.LineIntercept { frac; line_index } ->
                 line_hits := (frac, line_index) :: !line_hits;
                 true
             | _ -> false)
        && List.map snd !line_hits = [ 0 ]);
      let thing_hits = ref [] in
      check "path traverse thing intercepts"
        (Level.path_traverse level (64 * Fixed.fracunit) 0
           (64 * Fixed.fracunit) (127 * Fixed.fracunit) Level.pt_addthings
           (function
             | Level.ThingIntercept { frac; mobj_index } ->
                 thing_hits := (frac, mobj_index) :: !thing_hits;
                 true
             | _ -> false)
        && List.length !thing_hits >= 1);
      check "path traverse sorted intercepts"
        (let fracs = List.map fst (List.rev !thing_hits) in
         fracs = List.sort compare fracs);
      check "path traverse earlyout"
        (not
           (Level.path_traverse level (64 * Fixed.fracunit) (-64 * Fixed.fracunit)
              (64 * Fixed.fracunit) (64 * Fixed.fracunit)
              (Level.pt_addlines lor Level.pt_earlyout)
              (fun _ -> true)));
      Level.unset_thing_position level 1;
      check "unset removes sector link"
        (not (List.mem 1 level.sectors.(0).thinglist));
      check "unset removes block link"
        (not (List.mem 1 level.setup.blocklinks.(0)));
      Level.set_thing_position level 1;
      check "set restores sector link" (List.mem 1 level.sectors.(0).thinglist);
      check "set restores block link" (List.mem 1 level.setup.blocklinks.(0));
      Level.move_thing level 1 (200 * Fixed.fracunit) (64 * Fixed.fracunit);
      check "move updates fixed position"
        (level.setup.mobjs.(1).x = 200 * Fixed.fracunit);
      check "move keeps sector link" (List.mem 1 level.sectors.(0).thinglist);
      check "move outside blockmap clears block"
        (level.setup.mobjs.(1).blockx = None && not (List.mem 1 level.setup.blocklinks.(0)));
      let blocked = Level.check_position level 1 (64 * Fixed.fracunit) 0 in
      check "check position blocked by solid line" (not blocked.ok);
      let occupied =
        Level.check_position level 1 (64 * Fixed.fracunit) (64 * Fixed.fracunit)
      in
      check "check position blocked by thing" (not occupied.ok);
      let open_move =
        Level.check_position level 1 (124 * Fixed.fracunit) (110 * Fixed.fracunit)
      in
      check "check position open line adjusts floor ceiling"
        (open_move.ok
        && open_move.floorz = 24 * Fixed.fracunit
        && open_move.ceilingz = 96 * Fixed.fracunit
        && open_move.dropoffz = 0
        && open_move.special_lines = [ 1 ]);
      let duplicate_line_level = Level.load_by_name wad "E1M1" in
      duplicate_line_level.lines.(1) <-
        { duplicate_line_level.lines.(1) with Level.special = 2 };
      for i = 0 to Array.length duplicate_line_level.blockmap.offsets - 1 do
        duplicate_line_level.blockmap.offsets.(i) <- 0
      done;
      duplicate_line_level.blockmap.raw.(0) <- 1;
      duplicate_line_level.blockmap.raw.(1) <- -1;
      let duplicate_line_check =
        Level.check_position duplicate_line_level 1 (124 * Fixed.fracunit)
          (110 * Fixed.fracunit)
      in
      check "check position processes duplicate blockmap lines once"
        (duplicate_line_check.ok && duplicate_line_check.special_lines = [ 1 ]);
      let blocked_move = Level.try_move level 1 (64 * Fixed.fracunit) 0 in
      check "try move rejects blocked position" (blocked_move = (false, []));
      let slide_level = Level.load_by_name wad "E1M1" in
      Level.move_thing slide_level 0 (64 * Fixed.fracunit) (40 * Fixed.fracunit);
      let slide_player = slide_level.setup.mobjs.(0) in
      slide_player.momx <- 16 * Fixed.fracunit;
      slide_player.momy <- -48 * Fixed.fracunit;
      ignore (Level.xy_movement slide_level 0);
      check "player blocked movement slides along wall"
        (slide_player.Level.x > 64 * Fixed.fracunit
        && slide_player.y >= 16 * Fixed.fracunit);
      let moved, specials =
        Level.try_move level 1 (124 * Fixed.fracunit) (110 * Fixed.fracunit)
      in
      check "try move updates position and clip heights"
        (moved
        && specials = [ 1 ]
        && level.setup.mobjs.(1).x = 124 * Fixed.fracunit
        && level.setup.mobjs.(1).y = 110 * Fixed.fracunit
        && level.setup.mobjs.(1).floorz = 24 * Fixed.fracunit
        && level.setup.mobjs.(1).ceilingz = 96 * Fixed.fracunit
        && List.mem 1 level.sectors.(0).thinglist
        && List.mem 1 level.setup.blocklinks.(0));
      check "try move does not dispatch non-walkover special"
        (level.setup.special_events = []);
      let scroll_level = Level.load_by_name wad "E1M1" in
      scroll_level.lines.(1) <-
        { scroll_level.lines.(1) with Level.special = 48 };
      let scroll_side, _ = scroll_level.lines.(1).Level.sidenum in
      let scroll_start = scroll_level.sides.(scroll_side).Level.textureoffset in
      Level.spawn_line_specials scroll_level;
      Level.run_thinkers scroll_level;
      Level.run_thinkers scroll_level;
      check "P_UpdateSpecials scrolls special 48 front sidedef texture"
        (scroll_level.sides.(scroll_side).Level.textureoffset
         = scroll_start + (2 * Fixed.fracunit));
      let unregistered_scroll_level = Level.load_by_name wad "E1M1" in
      unregistered_scroll_level.lines.(1) <-
        { unregistered_scroll_level.lines.(1) with Level.special = 48 };
      let unregistered_side, _ = unregistered_scroll_level.lines.(1).Level.sidenum in
      let unregistered_start =
        unregistered_scroll_level.sides.(unregistered_side).Level.textureoffset
      in
      Level.run_thinkers unregistered_scroll_level;
      check "P_UpdateSpecials ignores runtime-added unregistered scroller"
        (unregistered_scroll_level.sides.(unregistered_side).Level.textureoffset
         = unregistered_start);
      let nonscroll_level = Level.load_by_name wad "E1M1" in
      let nonscroll_side, _ = nonscroll_level.lines.(1).Level.sidenum in
      let nonscroll_start =
        nonscroll_level.sides.(nonscroll_side).Level.textureoffset
      in
      Level.run_thinkers nonscroll_level;
      check "P_UpdateSpecials leaves ordinary sidedef texture offset unchanged"
        (nonscroll_level.sides.(nonscroll_side).Level.textureoffset
         = nonscroll_start);
      let timer_level = Level.load_by_name wad "E1M1" in
      timer_level.setup.level_time_count <- Some 2;
      Level.run_thinkers timer_level;
      check "P_UpdateSpecials level timer counts down without exiting early"
        (timer_level.setup.level_time_count = Some 1
        && timer_level.setup.special_events = []);
      Level.run_thinkers timer_level;
      check "P_UpdateSpecials level timer records normal exit at zero"
        (timer_level.setup.level_time_count = None
        &&
        match timer_level.setup.special_events with
        | Level.ExitLevel { source = None } :: _ -> true
        | _ -> false);
      Level.run_thinkers timer_level;
      check "P_UpdateSpecials level timer exits only once"
        (List.length timer_level.setup.special_events = 1);
      let cross_level = Level.load_by_name wad "E1M1" in
      cross_level.lines.(1) <-
        { cross_level.lines.(1) with Level.special = 2; tag = 7 };
      let player_crossed, player_crossed_specials =
        Level.try_move cross_level 0 (140 * Fixed.fracunit) (64 * Fixed.fracunit)
      in
      check "P_CrossSpecialLine records player walkover door trigger"
        (player_crossed
        && player_crossed_specials = [ 1 ]
        && cross_level.lines.(1).Level.special = 0
        &&
        match cross_level.setup.special_events with
        | Level.DoorOpen { tag = 7; source = Some 0 } :: _ -> true
        | _ -> false);
      let repeat_cross_level = Level.load_by_name wad "E1M1" in
      repeat_cross_level.lines.(1) <-
        { repeat_cross_level.lines.(1) with Level.special = 86; tag = 7 };
      let repeat_crossed, _ =
        Level.try_move repeat_cross_level 0 (140 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "P_CrossSpecialLine preserves repeatable walkover specials"
        (repeat_crossed && repeat_cross_level.lines.(1).Level.special = 86);
      let monster_cross_level = Level.load_by_name wad "E1M1" in
      monster_cross_level.lines.(1) <-
        { monster_cross_level.lines.(1) with Level.special = 2; tag = 7 };
      monster_cross_level.setup.mobjs.(1).x <- 64 * Fixed.fracunit;
      monster_cross_level.setup.mobjs.(1).y <- 96 * Fixed.fracunit;
      let monster_crossed, monster_crossed_specials =
        Level.try_move monster_cross_level 1 (140 * Fixed.fracunit)
          (96 * Fixed.fracunit)
      in
      check "P_CrossSpecialLine rejects disallowed monster walkover trigger"
        (monster_crossed
        && monster_crossed_specials = [ 1 ]
        && monster_cross_level.setup.special_events = []);
      let monster_door_level = Level.load_by_name wad "E1M1" in
      monster_door_level.lines.(1) <-
        { monster_door_level.lines.(1) with Level.special = 4; tag = 8 };
      monster_door_level.setup.mobjs.(1).x <- 64 * Fixed.fracunit;
      monster_door_level.setup.mobjs.(1).y <- 96 * Fixed.fracunit;
      let monster_door_crossed, _ =
        Level.try_move monster_door_level 1 (140 * Fixed.fracunit)
          (96 * Fixed.fracunit)
      in
      check "P_CrossSpecialLine allows monster door raise trigger"
        (monster_door_crossed
        &&
        match monster_door_level.setup.special_events with
        | Level.DoorOpen { tag = 8; source = Some 1 } :: _ -> true
        | _ -> false);
      let cross_exit_level = Level.load_by_name wad "E1M1" in
      cross_exit_level.lines.(1) <-
        { cross_exit_level.lines.(1) with Level.special = 52; tag = 0 };
      let cross_exit_moved, _ =
        Level.try_move cross_exit_level 0 (140 * Fixed.fracunit) (64 * Fixed.fracunit)
      in
      check "P_CrossSpecialLine records normal exit walkover"
        (cross_exit_moved
        && cross_exit_level.lines.(1).Level.special = 52
        &&
        match cross_exit_level.setup.special_events with
        | Level.ExitLevel { source = Some 0 } :: _ -> true
        | _ -> false);
      let cross_secret_exit_level = Level.load_by_name wad "E1M1" in
      cross_secret_exit_level.lines.(1) <-
        { cross_secret_exit_level.lines.(1) with Level.special = 124; tag = 0 };
      let cross_secret_exit_moved, _ =
        Level.try_move cross_secret_exit_level 0 (140 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "P_CrossSpecialLine records secret exit walkover"
        (cross_secret_exit_moved
        && cross_secret_exit_level.lines.(1).Level.special = 124
        &&
        match cross_secret_exit_level.setup.special_events with
        | Level.SecretExitLevel { source = Some 0 } :: _ -> true
        | _ -> false);
      level.setup.mobjs.(1).z <- 120 * Fixed.fracunit;
      check "thing height clip lowers z under ceiling"
        (Level.thing_height_clip level 1
        && level.setup.mobjs.(1).z
           = level.setup.mobjs.(1).ceilingz - level.setup.mobjs.(1).height);
      let monster_teleport =
        Level.teleport_move level 1 (64 * Fixed.fracunit) (64 * Fixed.fracunit)
      in
      check "teleport move rejects monster stomp off MAP30"
        (monster_teleport = (false, []));
      let nonshootable_teleport_level = Level.load_by_name wad "E1M1" in
      for i = 0 to Array.length nonshootable_teleport_level.setup.mobjs - 1 do
        if i <> 1 then
          Level.move_thing nonshootable_teleport_level i
            ((512 + (i * 32)) * Fixed.fracunit)
            (512 * Fixed.fracunit)
      done;
      let solid_decoration =
        Level.spawn_runtime_mobj nonshootable_teleport_level
          (Level.require_mobj_info "MT_MISC31")
          (64 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      let monster_decoration_teleport =
        Level.teleport_move nonshootable_teleport_level 1
          (64 * Fixed.fracunit) (64 * Fixed.fracunit)
      in
      check "teleport stomp ignores non-shootable solid things"
        (monster_decoration_teleport = (true, [])
        && not solid_decoration.removed
        && solid_decoration.health = solid_decoration.info.spawnhealth);
      let player_teleported, stomped =
        Level.teleport_move level 0 (124 * Fixed.fracunit) (110 * Fixed.fracunit)
      in
      check "teleport move updates player and stomps contacts"
        (player_teleported
        && stomped = [ 1 ]
        && level.setup.mobjs.(0).x = 124 * Fixed.fracunit
        && level.setup.mobjs.(0).y = 110 * Fixed.fracunit
        && level.setup.mobjs.(0).floorz = level.sectors.(0).floorheight
        && level.setup.mobjs.(0).ceilingz = level.sectors.(0).ceilingheight
        && level.setup.mobjs.(1).health <= 0
        && level.setup.mobjs.(1).flags land Level.mf_shootable = 0
        && level.setup.mobjs.(1).flags land Level.mf_corpse <> 0
        && level.setup.mobjs.(1).flags land Level.mf_dropoff <> 0
        && level.setup.mobjs.(1).height = level.setup.mobjs.(1).info.height / 4);
      let teleport_past_wall, stomped =
        Level.teleport_move level 0 (64 * Fixed.fracunit) 0
      in
      check "teleport move ignores normal line blocking"
        (teleport_past_wall && stomped = []);
      let teleport_level = Level.load_by_name wad "E1M1" in
      let teleport_dest =
        Level.spawn_runtime_mobj teleport_level
          (Level.require_mobj_info "MT_TELEPORTMAN")
          (96 * Fixed.fracunit) (96 * Fixed.fracunit) 0
          ~angle:Level.ang90
      in
      teleport_level.sectors.(teleport_dest.sector).tag <- 43;
      teleport_level.lines.(1) <-
        { teleport_level.lines.(1) with Level.special = 39; tag = 43 };
      let teleport_player = teleport_level.setup.mobjs.(0) in
      teleport_player.momx <- Fixed.fracunit;
      teleport_player.momy <- Fixed.fracunit;
      teleport_player.momz <- Fixed.fracunit;
      let teleport_used = Level.use_special_line teleport_level 0 1 false in
      check "teleport special moves player to teleportman"
        (teleport_used
        && teleport_player.x = teleport_dest.x
        && teleport_player.y = teleport_dest.y
        && teleport_player.z = teleport_player.floorz
        && teleport_player.angle = teleport_dest.angle
        && teleport_player.momx = 0
        && teleport_player.momy = 0
        && teleport_player.momz = 0
        && teleport_player.reactiontime = 18
        &&
        match teleport_level.setup.players.(0) with
        | Some player -> player.viewz = teleport_player.z + player.viewheight
        | None -> false);
      check "teleport special spawns fogs and sounds"
        (List.length
           (Array.to_list teleport_level.setup.mobjs
           |> List.filter (fun mobj -> mobj.Level.info.name = "MT_TFOG"))
         = 2
        && List.length
             (List.filter
                (fun event -> event.Level.sound_name = "sfx_telept")
                teleport_level.setup.sound_events)
           = 2
        &&
        match teleport_level.setup.special_events with
        | Level.Teleport { tag = 43; source = Some 0 } :: _ -> true
        | _ -> false);
      let teleport_back_level = Level.load_by_name wad "E1M1" in
      let back_dest =
        Level.spawn_runtime_mobj teleport_back_level
          (Level.require_mobj_info "MT_TELEPORTMAN")
          (96 * Fixed.fracunit) (96 * Fixed.fracunit) 0
      in
      teleport_back_level.sectors.(back_dest.sector).tag <- 44;
      teleport_back_level.lines.(1) <-
        { teleport_back_level.lines.(1) with Level.special = 39; tag = 44 };
      let back_x = teleport_back_level.setup.mobjs.(0).Level.x in
      Level.record_line_special teleport_back_level 1 true 0;
      check "teleport special ignores back-side crossings"
        (teleport_back_level.setup.mobjs.(0).Level.x = back_x
        && (Array.to_list teleport_back_level.setup.mobjs
           |> List.filter (fun mobj -> mobj.Level.info.name = "MT_TFOG")
           |> List.length)
           = 0);
      let missile_teleport_level = Level.load_by_name wad "E1M1" in
      let missile_dest =
        Level.spawn_runtime_mobj missile_teleport_level
          (Level.require_mobj_info "MT_TELEPORTMAN")
          (96 * Fixed.fracunit) (96 * Fixed.fracunit) 0
      in
      missile_teleport_level.sectors.(missile_dest.sector).tag <- 45;
      missile_teleport_level.lines.(1) <-
        { missile_teleport_level.lines.(1) with Level.special = 39; tag = 45 };
      let missile =
        Level.spawn_runtime_mobj missile_teleport_level
          (Level.require_mobj_info "MT_ROCKET")
          (64 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      Level.record_line_special missile_teleport_level 1 false missile.index;
      check "teleport special ignores missiles"
        (missile.x = 64 * Fixed.fracunit && missile.y = 64 * Fixed.fracunit);
      let missile_cross_level = Level.load_by_name wad "E1M1" in
      missile_cross_level.sectors.(1).tag <- 46;
      missile_cross_level.lines.(1) <-
        { missile_cross_level.lines.(1) with Level.special = 4; tag = 46 };
      let crossing_missile =
        Level.spawn_runtime_mobj missile_cross_level
          (Level.require_mobj_info "MT_ROCKET")
          (64 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      let missile_crossed =
        Level.cross_special_line missile_cross_level 1 false crossing_missile.index
      in
      check "P_CrossSpecialLine ignores projectile crossers"
        ((not missile_crossed)
        && missile_cross_level.setup.door_thinkers = []
        && missile_cross_level.setup.special_events = []);
      let monster_only_level = Level.load_by_name wad "E1M1" in
      let monster_only_dest =
        Level.spawn_runtime_mobj monster_only_level
          (Level.require_mobj_info "MT_TELEPORTMAN")
          (240 * Fixed.fracunit) (240 * Fixed.fracunit) 0
      in
      monster_only_level.sectors.(monster_only_dest.sector).tag <- 46;
      monster_only_level.lines.(1) <-
        { monster_only_level.lines.(1) with Level.special = 125; tag = 46 };
      let player_x = monster_only_level.setup.mobjs.(0).Level.x in
      Level.record_line_special monster_only_level 1 false 0;
      check "monster-only teleport ignores players"
        (monster_only_level.setup.mobjs.(0).Level.x = player_x);
      Level.record_line_special monster_only_level 1 false 1;
      check "monster-only teleport allows monsters"
        (monster_only_level.setup.mobjs.(1).Level.x = monster_only_dest.x
        && monster_only_level.setup.mobjs.(1).Level.y = monster_only_dest.y);
      let interaction_level = Level.load_by_name wad "E1M1" in
      Level.move_thing interaction_level 1 (240 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      Level.move_thing interaction_level 3 (20 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      Level.move_thing interaction_level 4 (240 * Fixed.fracunit)
        (96 * Fixed.fracunit);
      let pickup =
        Level.check_position interaction_level 0 (112 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      let player =
        match interaction_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      check "check position records pickup side effect"
        (pickup.ok
        && List.mem (Level.PickedUp 2) pickup.thing_interactions
        && interaction_level.setup.mobjs.(2).removed
        && not (List.mem 2 interaction_level.setup.blocklinks.(0))
        && player.health = 101
        && interaction_level.setup.mobjs.(0).health = 101
        && player.itemcount = 1
        && player.bonuscount = Level.bonusadd
        && player.message = Some "Picked up a health bonus.");
      let key_pickup =
        Level.check_position interaction_level 0 (20 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "check position records key pickup"
        (key_pickup.ok
        && List.mem (Level.PickedUp 3) key_pickup.thing_interactions
        && interaction_level.setup.mobjs.(3).removed
        && player.cards.(0)
        && player.itemcount = 1
        && player.bonuscount = (Level.bonusadd * 2)
        && player.message = Some "Picked up a blue keycard.");
      let duplicate_key_level = Level.load_by_name wad "E1M1" in
      let duplicate_key_player =
        match duplicate_key_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      duplicate_key_player.cards.(0) <- true;
      duplicate_key_player.message <- Some "previous message";
      let duplicate_key =
        Level.spawn_runtime_mobj duplicate_key_level
          (Level.require_mobj_info "MT_MISC4")
          (20 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      let duplicate_key_pickup =
        Level.check_position duplicate_key_level 0 (20 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "already-owned non-netgame key preserves existing message"
        (duplicate_key_pickup.ok
        && List.mem
             (Level.PickedUp duplicate_key.index)
             duplicate_key_pickup.thing_interactions
        && duplicate_key.removed
        && duplicate_key_player.cards.(0)
        && duplicate_key_player.bonuscount = Level.bonusadd
        && duplicate_key_player.message = Some "previous message");
      let net_key_level =
        Level.load_by_name
          ~spawn_options:{ Level.default_spawn_options with netgame = true }
          wad "E1M1"
      in
      let net_key_player =
        match net_key_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      let net_key =
        Level.spawn_runtime_mobj net_key_level
          (Level.require_mobj_info "MT_MISC4")
          (20 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      let net_key_pickup =
        Level.check_position net_key_level 0 (20 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "netgame key grants card but stays in map"
        (net_key_pickup.ok
        && not
             (List.mem (Level.PickedUp net_key.index)
                net_key_pickup.thing_interactions)
        && net_key_player.cards.(0)
        && net_key_player.bonuscount = Level.bonusadd
        && net_key_player.message = Some "Picked up a blue keycard."
        && not net_key.removed
        && net_key_level.setup.sound_events = []);
      let net_key_repeat =
        Level.check_position net_key_level 0 (20 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "netgame already-owned key stays quiet and present"
        (net_key_repeat.ok
        && not
             (List.mem (Level.PickedUp net_key.index)
                net_key_repeat.thing_interactions)
        && not net_key.removed
        && net_key_player.bonuscount = Level.bonusadd
        && net_key_level.setup.sound_events = []);
      let unknown_special_level = Level.load_by_name wad "E1M1" in
      let unknown_special =
        Level.spawn_runtime_mobj unknown_special_level
          (Level.require_mobj_info "MT_MISC29")
          (20 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      unknown_special.flags <- Mobj_info.mf_special;
      expect_error "unknown gettable special raises Doom error" (fun () ->
          ignore
            (Level.check_position unknown_special_level 0 (20 * Fixed.fracunit)
               (64 * Fixed.fracunit)));
      let high_bonus_level = Level.load_by_name wad "E1M1" in
      let high_bonus_player =
        match high_bonus_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      let high_bonus =
        Level.spawn_runtime_mobj high_bonus_level
          (Level.require_mobj_info "MT_MISC2")
          (20 * Fixed.fracunit) (64 * Fixed.fracunit)
          (high_bonus_level.setup.mobjs.(0).Level.height + Fixed.fracunit)
      in
      let high_bonus_pickup =
        Level.check_position high_bonus_level 0 (20 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "P_TouchSpecialThing ignores specials above toucher reach"
        (high_bonus_pickup.ok
        && not
             (List.mem
                (Level.PickedUp high_bonus.index)
                high_bonus_pickup.thing_interactions)
        && not high_bonus.removed
        && high_bonus_player.health = 100
        && high_bonus_player.bonuscount = 0
        && high_bonus_level.setup.sound_events = []);
      let low_bonus_level = Level.load_by_name wad "E1M1" in
      let low_bonus_player =
        match low_bonus_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      let low_bonus =
        Level.spawn_runtime_mobj low_bonus_level
          (Level.require_mobj_info "MT_MISC2")
          (20 * Fixed.fracunit) (64 * Fixed.fracunit)
          (-9 * Fixed.fracunit)
      in
      let low_bonus_pickup =
        Level.check_position low_bonus_level 0 (20 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "P_TouchSpecialThing ignores specials more than 8 units below"
        (low_bonus_pickup.ok
        && not
             (List.mem
                (Level.PickedUp low_bonus.index)
                low_bonus_pickup.thing_interactions)
        && not low_bonus.removed
        && low_bonus_player.health = 100
        && low_bonus_player.bonuscount = 0
        && low_bonus_level.setup.sound_events = []);
      let dead_touch_level = Level.load_by_name wad "E1M1" in
      let dead_touch_player =
        match dead_touch_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      dead_touch_level.setup.mobjs.(0).health <- 0;
      dead_touch_player.health <- 0;
      let dead_touch_bonus =
        Level.spawn_runtime_mobj dead_touch_level
          (Level.require_mobj_info "MT_MISC2")
          (20 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      let dead_touch_pickup =
        Level.check_position dead_touch_level 0 (20 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "P_TouchSpecialThing ignores dead toucher"
        (dead_touch_pickup.ok
        && not
             (List.mem
                (Level.PickedUp dead_touch_bonus.index)
                dead_touch_pickup.thing_interactions)
        && not dead_touch_bonus.removed
        && dead_touch_player.health = 0
        && dead_touch_player.bonuscount = 0
        && dead_touch_level.setup.sound_events = []);
      let worse_armor_level = Level.load_by_name wad "E1M1" in
      let worse_armor_player =
        match worse_armor_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      worse_armor_player.armorpoints <- 100;
      worse_armor_player.armortype <- 1;
      let worse_armor =
        Level.spawn_runtime_mobj worse_armor_level
          (Level.require_mobj_info "MT_MISC0")
          (20 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      let worse_armor_pickup =
        Level.check_position worse_armor_level 0 (20 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "P_TouchSpecialThing leaves worse armor untouched"
        (worse_armor_pickup.ok
        && not
             (List.mem
                (Level.PickedUp worse_armor.index)
                worse_armor_pickup.thing_interactions)
        && not worse_armor.removed
        && worse_armor_player.armorpoints = 100
        && worse_armor_player.armortype = 1
        && worse_armor_player.bonuscount = 0
        && worse_armor_level.setup.sound_events = []);
      let full_ammo_level = Level.load_by_name wad "E1M1" in
      let full_ammo_player =
        match full_ammo_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      full_ammo_player.ammo.(Level.am_clip) <-
        full_ammo_player.maxammo.(Level.am_clip);
      let full_clip =
        Level.spawn_runtime_mobj full_ammo_level
          (Level.require_mobj_info "MT_CLIP")
          (20 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      let full_clip_pickup =
        Level.check_position full_ammo_level 0 (20 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "P_TouchSpecialThing leaves full ammo pickup untouched"
        (full_clip_pickup.ok
        && not
             (List.mem
                (Level.PickedUp full_clip.index)
                full_clip_pickup.thing_interactions)
        && not full_clip.removed
        && full_ammo_player.ammo.(Level.am_clip)
           = full_ammo_player.maxammo.(Level.am_clip)
        && full_ammo_player.bonuscount = 0
        && full_ammo_player.message = None
        && full_ammo_level.setup.sound_events = []);
      let duplicate_map_level = Level.load_by_name wad "E1M1" in
      let duplicate_map_player =
        match duplicate_map_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      duplicate_map_player.powers.(Level.pw_allmap) <- 1;
      let duplicate_map =
        Level.spawn_runtime_mobj duplicate_map_level
          (Level.require_mobj_info "MT_MISC15")
          (20 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      let duplicate_map_pickup =
        Level.check_position duplicate_map_level 0 (20 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "P_TouchSpecialThing leaves duplicate computer map untouched"
        (duplicate_map_pickup.ok
        && not
             (List.mem
                (Level.PickedUp duplicate_map.index)
                duplicate_map_pickup.thing_interactions)
        && not duplicate_map.removed
        && duplicate_map_player.powers.(Level.pw_allmap) = 1
        && duplicate_map_player.bonuscount = 0
        && duplicate_map_level.setup.sound_events = []);
      let invis_pickup_level = Level.load_by_name wad "E1M1" in
      let invis_pickup_player =
        match invis_pickup_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      let invis_pickup =
        Level.spawn_runtime_mobj invis_pickup_level
          (Level.require_mobj_info "MT_INS")
          (20 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      let invis_pickup_result =
        Level.check_position invis_pickup_level 0 (20 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "P_TouchSpecialThing invisibility pickup sets shadow flag"
        (invis_pickup_result.ok
        && List.mem
             (Level.PickedUp invis_pickup.index)
             invis_pickup_result.thing_interactions
        && invis_pickup_player.powers.(Level.pw_invisibility) = Level.invistics
        && invis_pickup_player.message = Some "Partial Invisibility"
        && invis_pickup_level.setup.mobjs.(0).Level.flags land Level.mf_shadow <> 0);
      let medineed_level = Level.load_by_name wad "E1M1" in
      let medineed_player =
        match medineed_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      medineed_player.health <- -5;
      medineed_level.setup.mobjs.(0).health <- 1;
      let medineed =
        Level.spawn_runtime_mobj medineed_level
          (Level.require_mobj_info "MT_MISC11")
          (20 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      let medineed_pickup =
        Level.check_position medineed_level 0 (20 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "P_TouchSpecialThing medikit message uses post-pickup health"
        (medineed_pickup.ok
        && List.mem (Level.PickedUp medineed.index)
             medineed_pickup.thing_interactions
        && medineed_player.health = 20
        && medineed_player.message
           = Some "Picked up a medikit that you REALLY need!");
      Level.move_thing interaction_level 6 (100 * Fixed.fracunit)
        (20 * Fixed.fracunit);
      Level.move_thing interaction_level 7 (100 * Fixed.fracunit)
        (60 * Fixed.fracunit);
      Level.move_thing interaction_level 8 (100 * Fixed.fracunit)
        (100 * Fixed.fracunit);
      let soul_pickup =
        Level.check_position interaction_level 0 (20 * Fixed.fracunit)
          (100 * Fixed.fracunit)
      in
      check "soulsphere pickup position ok" soul_pickup.ok;
      check "soulsphere pickup interaction"
        (List.mem (Level.PickedUp 5) soul_pickup.thing_interactions);
      check "soulsphere pickup health"
        (player.health = 200 && interaction_level.setup.mobjs.(0).health = 200);
      check "soulsphere pickup item count" (player.itemcount = 2);
      check "power pickup records getpow sound"
        (match interaction_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginGlobal; sound_name = "sfx_getpow"; _ }
          :: _ ->
            true
        | _ -> false);
      let invul_pickup =
        Level.check_position interaction_level 0 (100 * Fixed.fracunit)
          (20 * Fixed.fracunit)
      in
      check "check position records invulnerability pickup"
        (invul_pickup.ok
        && List.mem (Level.PickedUp 6) invul_pickup.thing_interactions
        && player.powers.(Level.pw_invulnerability) = Level.invulntics
        && player.itemcount = 3);
      player.ammo.(Level.am_clip) <- 0;
      player.ammo.(Level.am_shell) <- 0;
      let backpack_pickup =
        Level.check_position interaction_level 0 (100 * Fixed.fracunit)
          (60 * Fixed.fracunit)
      in
      check "check position records backpack pickup"
        (backpack_pickup.ok
        && List.mem (Level.PickedUp 7) backpack_pickup.thing_interactions
        && player.backpack
        && player.maxammo.(Level.am_clip) = 400
        && player.ammo.(Level.am_clip) = 10
        && player.ammo.(Level.am_shell) = 4);
      let shotgun_pickup =
        Level.check_position interaction_level 0 (100 * Fixed.fracunit)
          (100 * Fixed.fracunit)
      in
      check "check position records shotgun pickup"
        (shotgun_pickup.ok
        && List.mem (Level.PickedUp 8) shotgun_pickup.thing_interactions
        && player.weaponowned.(Level.wp_shotgun)
        && player.pendingweapon = Level.wp_shotgun
        && player.ammo.(Level.am_shell) = 12
        && player.message = Some "You got the shotgun!");
      let mega_info = Level.require_mobj_info "MT_MEGA" in
      let noncommercial_mega_level = Level.load_by_name wad "E1M1" in
      let noncommercial_mega_player =
        match noncommercial_mega_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      noncommercial_mega_player.health <- 100;
      noncommercial_mega_player.armorpoints <- 0;
      noncommercial_mega_player.armortype <- 0;
      let noncommercial_mega =
        Level.spawn_runtime_mobj noncommercial_mega_level mega_info
          (20 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      let noncommercial_mega_pickup =
        Level.check_position noncommercial_mega_level 0 (20 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "non-commercial megasphere is ignored"
        (noncommercial_mega_pickup.ok
        && not
             (List.mem
                (Level.PickedUp noncommercial_mega.index)
                noncommercial_mega_pickup.thing_interactions)
        && not noncommercial_mega.removed
        && noncommercial_mega_player.health = 100
        && noncommercial_mega_player.armorpoints = 0
        && noncommercial_mega_player.armortype = 0);
      let commercial_mega_level =
        Level.load_by_name
          ~spawn_options:{ Level.default_spawn_options with commercial = true }
          wad "E1M1"
      in
      let commercial_mega_player =
        match commercial_mega_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      commercial_mega_player.health <- 100;
      commercial_mega_level.setup.mobjs.(0).health <- 100;
      commercial_mega_player.armorpoints <- 0;
      commercial_mega_player.armortype <- 0;
      let commercial_mega =
        Level.spawn_runtime_mobj commercial_mega_level mega_info
          (20 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      let commercial_mega_pickup =
        Level.check_position commercial_mega_level 0 (20 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "commercial megasphere is picked up"
        (commercial_mega_pickup.ok
        && List.mem
             (Level.PickedUp commercial_mega.index)
             commercial_mega_pickup.thing_interactions
        && commercial_mega.removed
        && commercial_mega_player.health = 200
        && commercial_mega_level.setup.mobjs.(0).health = 200
        && commercial_mega_player.armorpoints = 200
        && commercial_mega_player.armortype = 2
        && commercial_mega_player.message = Some "MegaSphere!");
      check "commercial megasphere records getpow sound"
        (match commercial_mega_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginGlobal; sound_name = "sfx_getpow"; _ }
          :: _ ->
            true
        | _ -> false);
      let ssg_level =
        Level.load_by_name
          ~spawn_options:{ Level.default_spawn_options with commercial = true }
          wad "E1M1"
      in
      let ssg_player =
        match ssg_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      ssg_player.weaponowned.(Level.wp_supershotgun) <- false;
      ssg_player.ammo.(Level.am_shell) <- 0;
      ssg_player.readyweapon <- Level.wp_pistol;
      ssg_player.pendingweapon <- Level.wp_nochange;
      let ssg =
        Level.spawn_runtime_mobj ssg_level
          (Level.require_mobj_info "MT_SUPERSHOTGUN")
          (20 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      let ssg_pickup =
        Level.check_position ssg_level 0 (20 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "super shotgun pickup grants commercial weapon"
        (ssg_pickup.ok
        && List.mem (Level.PickedUp ssg.index) ssg_pickup.thing_interactions
        && ssg.removed
        && ssg_player.weaponowned.(Level.wp_supershotgun)
        && ssg_player.pendingweapon = Level.wp_supershotgun
        && ssg_player.ammo.(Level.am_shell) = 8
        && ssg_player.message = Some "You got the super shotgun!");
      check "weapon pickup records wpnup sound"
        (match ssg_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginGlobal; sound_name = "sfx_wpnup"; _ }
          :: _ ->
            true
        | _ -> false);
      let net_weapon_level =
        Level.load_by_name
          ~spawn_options:{ Level.default_spawn_options with netgame = true }
          wad "E1M1"
      in
      let net_weapon_player =
        match net_weapon_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      net_weapon_player.weaponowned.(Level.wp_shotgun) <- false;
      net_weapon_player.ammo.(Level.am_shell) <- 0;
      net_weapon_player.pendingweapon <- Level.wp_nochange;
      let net_shotgun =
        Level.spawn_runtime_mobj net_weapon_level
          (Level.require_mobj_info "MT_SHOTGUN")
          (20 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      let net_shotgun_pickup =
        Level.check_position net_weapon_level 0 (20 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "netgame placed weapon grants but is not removed"
        (net_shotgun_pickup.ok
        && not
             (List.mem (Level.PickedUp net_shotgun.index)
                net_shotgun_pickup.thing_interactions)
        && not net_shotgun.removed
        && net_weapon_player.weaponowned.(Level.wp_shotgun)
        && net_weapon_player.pendingweapon = Level.wp_shotgun
        && net_weapon_player.ammo.(Level.am_shell) = 8
        && net_weapon_player.bonuscount = Level.bonusadd);
      check "netgame placed weapon records wpnup sound"
        (match net_weapon_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginGlobal; sound_name = "sfx_wpnup"; _ }
          :: _ ->
            true
        | _ -> false);
      let deathmatch_weapon_level =
        Level.load_by_name
          ~spawn_options:
            {
              Level.default_spawn_options with
              netgame = true;
              deathmatch_mode = 1;
            }
          wad "E1M1"
      in
      let deathmatch_weapon_player =
        match deathmatch_weapon_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      deathmatch_weapon_player.weaponowned.(Level.wp_shotgun) <- false;
      deathmatch_weapon_player.ammo.(Level.am_shell) <- 0;
      let deathmatch_shotgun =
        Level.spawn_runtime_mobj deathmatch_weapon_level
          (Level.require_mobj_info "MT_SHOTGUN")
          (20 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      ignore
        (Level.check_position deathmatch_weapon_level 0 (20 * Fixed.fracunit)
           (64 * Fixed.fracunit));
      check "deathmatch placed weapon stays and grants five ammo clips"
        ((not deathmatch_shotgun.removed)
        && deathmatch_weapon_player.weaponowned.(Level.wp_shotgun)
        && deathmatch_weapon_player.ammo.(Level.am_shell) = 20);
      let altdeath_weapon_level =
        Level.load_by_name
          ~spawn_options:
            {
              Level.default_spawn_options with
              netgame = true;
              deathmatch_mode = 2;
            }
          wad "E1M1"
      in
      let altdeath_weapon_player =
        match altdeath_weapon_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      altdeath_weapon_player.weaponowned.(Level.wp_shotgun) <- false;
      altdeath_weapon_player.ammo.(Level.am_shell) <- 0;
      let altdeath_shotgun =
        Level.spawn_runtime_mobj altdeath_weapon_level
          (Level.require_mobj_info "MT_SHOTGUN")
          (20 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      let altdeath_pickup =
        Level.check_position altdeath_weapon_level 0 (20 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "altdeath placed weapon follows normal pickup removal"
        (altdeath_pickup.ok
        && List.mem (Level.PickedUp altdeath_shotgun.index)
             altdeath_pickup.thing_interactions
        && altdeath_shotgun.removed
        && altdeath_weapon_player.weaponowned.(Level.wp_shotgun)
        && altdeath_weapon_player.ammo.(Level.am_shell) = 8);
      check "altdeath pickup queues item respawn"
        (altdeath_weapon_level.setup.item_respawn_head = 1
        && altdeath_weapon_level.setup.item_respawn_tail = 0);
      for _ = 1 to (30 * 35) - 1 do
        Level.run_thinkers altdeath_weapon_level
      done;
      check "altdeath item waits thirty seconds before respawn"
        (altdeath_weapon_level.setup.item_respawn_tail = 0);
      altdeath_weapon_level.setup.sound_events <- [];
      Level.run_thinkers altdeath_weapon_level;
      let respawned_shotgun =
        Array.exists
          (fun (mobj : Level.mobj) ->
            (not mobj.removed)
            && mobj.index <> altdeath_shotgun.index
            && mobj.info.name = "MT_SHOTGUN"
            && mobj.x = 20 * Fixed.fracunit
            && mobj.y = 64 * Fixed.fracunit)
          altdeath_weapon_level.setup.mobjs
      in
      check "altdeath item respawns with item fog sound after thirty seconds"
        (altdeath_weapon_level.setup.item_respawn_tail = 1
        && respawned_shotgun
        &&
        match altdeath_weapon_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginMobj _; sound_name = "sfx_itmbk"; _ }
          :: _ ->
            true
        | _ -> false);
      net_weapon_level.setup.sound_events <- [];
      let net_shotgun_repeat =
        Level.check_position net_weapon_level 0 (20 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "netgame already-owned placed weapon stays quiet"
        (net_shotgun_repeat.ok
        && not net_shotgun.removed
        && net_weapon_player.ammo.(Level.am_shell) = 8
        && net_weapon_level.setup.sound_events = []);
      let clip_info = Level.require_mobj_info "MT_CLIP" in
      let dropped_clip_level = Level.load_by_name wad "E1M1" in
      let dropped_clip_player =
        match dropped_clip_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      dropped_clip_player.ammo.(Level.am_clip) <- 0;
      let dropped_clip =
        Level.spawn_runtime_mobj dropped_clip_level clip_info
          (20 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      dropped_clip.flags <- dropped_clip.flags lor Level.mf_dropped;
      let dropped_clip_pickup =
        Level.check_position dropped_clip_level 0 (20 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "dropped clip pickup grants half clip"
        (dropped_clip_pickup.ok
        && List.mem
             (Level.PickedUp dropped_clip.index)
             dropped_clip_pickup.thing_interactions
        && dropped_clip_player.ammo.(Level.am_clip) = 5);
      check "ammo pickup records itemup sound"
        (match dropped_clip_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginGlobal; sound_name = "sfx_itemup"; _ }
          :: _ ->
            true
        | _ -> false);
      let baby_clip_level =
        Level.load_by_name
          ~spawn_options:{ Level.default_spawn_options with skill = Baby }
          wad "E1M1"
      in
      let baby_clip_player =
        match baby_clip_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      baby_clip_player.ammo.(Level.am_clip) <- 0;
      let baby_clip =
        Level.spawn_runtime_mobj baby_clip_level clip_info (20 * Fixed.fracunit)
          (64 * Fixed.fracunit) 0
      in
      let baby_clip_pickup =
        Level.check_position baby_clip_level 0 (20 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "baby skill doubles ammo pickups"
        (baby_clip_pickup.ok
        && List.mem (Level.PickedUp baby_clip.index)
             baby_clip_pickup.thing_interactions
        && baby_clip_player.ammo.(Level.am_clip) = 20);
      let nightmare_clip_level =
        Level.load_by_name
          ~spawn_options:{ Level.default_spawn_options with skill = Nightmare }
          wad "E1M1"
      in
      let nightmare_clip_player =
        match nightmare_clip_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      nightmare_clip_player.ammo.(Level.am_clip) <- 0;
      let nightmare_clip =
        Level.spawn_runtime_mobj nightmare_clip_level clip_info
          (20 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      nightmare_clip.flags <- nightmare_clip.flags lor Level.mf_dropped;
      let nightmare_clip_pickup =
        Level.check_position nightmare_clip_level 0 (20 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "nightmare skill doubles dropped ammo pickups"
        (nightmare_clip_pickup.ok
        && List.mem
             (Level.PickedUp nightmare_clip.index)
             nightmare_clip_pickup.thing_interactions
        && nightmare_clip_player.ammo.(Level.am_clip) = 10);
      let pickup_ammo_for_switch item_name ammo ready owned_weapon =
        let switch_level = Level.load_by_name wad "E1M1" in
        let switch_player =
          match switch_level.setup.players.(0) with
          | Some player -> player
          | None -> failwith "missing player state"
        in
        switch_player.readyweapon <- ready;
        switch_player.pendingweapon <- Level.wp_nochange;
        switch_player.weaponowned.(owned_weapon) <- true;
        switch_player.ammo.(ammo) <- 0;
        let item =
          Level.spawn_runtime_mobj switch_level
            (Level.require_mobj_info item_name)
            (20 * Fixed.fracunit) (64 * Fixed.fracunit) 0
        in
        let pickup =
          Level.check_position switch_level 0 (20 * Fixed.fracunit)
            (64 * Fixed.fracunit)
        in
        (pickup, item, switch_player)
      in
      let clip_switch_pickup, clip_switch_item, clip_switch_player =
        pickup_ammo_for_switch "MT_CLIP" Level.am_clip Level.wp_fist
          Level.wp_chaingun
      in
      check "P_GiveAmmo switches from fist to chaingun on clip from zero"
        (clip_switch_pickup.ok
        && List.mem (Level.PickedUp clip_switch_item.index)
             clip_switch_pickup.thing_interactions
        && clip_switch_player.pendingweapon = Level.wp_chaingun);
      let shell_switch_pickup, shell_switch_item, shell_switch_player =
        pickup_ammo_for_switch "MT_MISC22" Level.am_shell Level.wp_pistol
          Level.wp_shotgun
      in
      check "P_GiveAmmo switches from pistol to shotgun on shells from zero"
        (shell_switch_pickup.ok
        && List.mem (Level.PickedUp shell_switch_item.index)
             shell_switch_pickup.thing_interactions
        && shell_switch_player.pendingweapon = Level.wp_shotgun);
      let cell_switch_pickup, cell_switch_item, cell_switch_player =
        pickup_ammo_for_switch "MT_MISC20" Level.am_cell Level.wp_pistol
          Level.wp_plasma
      in
      check "P_GiveAmmo switches from pistol to plasma on cells from zero"
        (cell_switch_pickup.ok
        && List.mem (Level.PickedUp cell_switch_item.index)
             cell_switch_pickup.thing_interactions
        && cell_switch_player.pendingweapon = Level.wp_plasma);
      let rocket_switch_pickup, rocket_switch_item, rocket_switch_player =
        pickup_ammo_for_switch "MT_MISC18" Level.am_misl Level.wp_fist
          Level.wp_missile
      in
      check "P_GiveAmmo switches from fist to launcher on rockets from zero"
        (rocket_switch_pickup.ok
        && List.mem (Level.PickedUp rocket_switch_item.index)
             rocket_switch_pickup.thing_interactions
        && rocket_switch_player.pendingweapon = Level.wp_missile);
      let no_switch_level = Level.load_by_name wad "E1M1" in
      let no_switch_player =
        match no_switch_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      no_switch_player.readyweapon <- Level.wp_fist;
      no_switch_player.pendingweapon <- Level.wp_nochange;
      no_switch_player.weaponowned.(Level.wp_chaingun) <- true;
      no_switch_player.ammo.(Level.am_clip) <- 1;
      let no_switch_clip =
        Level.spawn_runtime_mobj no_switch_level clip_info (20 * Fixed.fracunit)
          (64 * Fixed.fracunit) 0
      in
      let no_switch_pickup =
        Level.check_position no_switch_level 0 (20 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "P_GiveAmmo leaves pending weapon alone when old ammo was nonzero"
        (no_switch_pickup.ok
        && List.mem (Level.PickedUp no_switch_clip.index)
             no_switch_pickup.thing_interactions
        && no_switch_player.pendingweapon = Level.wp_nochange);
      check "weapon enum matches Doom super shotgun slot"
        (Level.wp_shotgun = 2
        && Level.wp_chaingun = 3
        && Level.wp_supershotgun = 8
        && Level.wp_nochange = 9);
      let ammo_ok_level = Level.load_by_name wad "E1M1" in
      let ammo_ok_player =
        match ammo_ok_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      ammo_ok_player.readyweapon <- Level.wp_pistol;
      ammo_ok_player.pendingweapon <- Level.wp_nochange;
      check "P_CheckAmmo succeeds when current ammo is enough"
        (Level.check_player_ammo ammo_ok_level ammo_ok_player
        && ammo_ok_player.pendingweapon = Level.wp_nochange);
      let ammo_switch_level =
        Level.load_by_name
          ~spawn_options:{ Level.default_spawn_options with commercial = true }
          wad "E1M1"
      in
      let ammo_switch_player =
        match ammo_switch_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      Array.fill ammo_switch_player.ammo 0 (Array.length ammo_switch_player.ammo) 0;
      ammo_switch_player.readyweapon <- Level.wp_shotgun;
      ammo_switch_player.pendingweapon <- Level.wp_nochange;
      ammo_switch_player.weaponowned.(Level.wp_plasma) <- true;
      ammo_switch_player.ammo.(Level.am_cell) <- 1;
      ammo_switch_player.psprites.(Level.ps_weapon).sy <- Level.weapontop;
      check "P_CheckAmmo prefers plasma in commercial game"
        ((not (Level.check_player_ammo ammo_switch_level ammo_switch_player))
        && ammo_switch_player.pendingweapon = Level.wp_plasma
        && ammo_switch_player.psprites.(Level.ps_weapon).Level.ps_state_name
           = "S_SGUNDOWN");
      let ssg_switch_level =
        Level.load_by_name
          ~spawn_options:{ Level.default_spawn_options with commercial = true }
          wad "E1M1"
      in
      let ssg_switch_player =
        match ssg_switch_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      Array.fill ssg_switch_player.ammo 0 (Array.length ssg_switch_player.ammo) 0;
      ssg_switch_player.readyweapon <- Level.wp_bfg;
      ssg_switch_player.pendingweapon <- Level.wp_nochange;
      ssg_switch_player.weaponowned.(Level.wp_supershotgun) <- true;
      ssg_switch_player.ammo.(Level.am_shell) <- 3;
      ssg_switch_player.psprites.(Level.ps_weapon).sy <- Level.weapontop;
      check "P_CheckAmmo can select commercial super shotgun"
        ((not (Level.check_player_ammo ssg_switch_level ssg_switch_player))
        && ssg_switch_player.pendingweapon = Level.wp_supershotgun
        && ssg_switch_player.psprites.(Level.ps_weapon).Level.ps_state_name
           = "S_BFGDOWN");
      let registered_plasma_level = Level.load_by_name wad "E1M1" in
      let registered_plasma_player =
        match registered_plasma_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      Array.fill registered_plasma_player.ammo 0
        (Array.length registered_plasma_player.ammo) 0;
      registered_plasma_player.readyweapon <- Level.wp_shotgun;
      registered_plasma_player.pendingweapon <- Level.wp_nochange;
      registered_plasma_player.weaponowned.(Level.wp_plasma) <- true;
      registered_plasma_player.weaponowned.(Level.wp_chaingun) <- true;
      registered_plasma_player.ammo.(Level.am_cell) <- 20;
      registered_plasma_player.ammo.(Level.am_clip) <- 1;
      registered_plasma_player.psprites.(Level.ps_weapon).sy <- Level.weapontop;
      check "P_CheckAmmo allows plasma outside shareware"
        ((not
            (Level.check_player_ammo registered_plasma_level
               registered_plasma_player))
        && registered_plasma_player.pendingweapon = Level.wp_plasma);
      let noncommercial_level =
        Level.load_by_name
          ~spawn_options:{ Level.default_spawn_options with shareware = true }
          wad "E1M1"
      in
      let noncommercial_player =
        match noncommercial_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      Array.fill noncommercial_player.ammo 0 (Array.length noncommercial_player.ammo) 0;
      noncommercial_player.readyweapon <- Level.wp_shotgun;
      noncommercial_player.pendingweapon <- Level.wp_nochange;
      noncommercial_player.weaponowned.(Level.wp_plasma) <- true;
      noncommercial_player.weaponowned.(Level.wp_chaingun) <- true;
      noncommercial_player.ammo.(Level.am_cell) <- 20;
      noncommercial_player.ammo.(Level.am_clip) <- 1;
      noncommercial_player.psprites.(Level.ps_weapon).sy <- Level.weapontop;
      check "P_CheckAmmo skips plasma in shareware game"
        ((not (Level.check_player_ammo noncommercial_level noncommercial_player))
        && noncommercial_player.pendingweapon = Level.wp_chaingun);
      let bfg_boundary_level = Level.load_by_name wad "E1M1" in
      let bfg_boundary_player =
        match bfg_boundary_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      Array.fill bfg_boundary_player.ammo 0
        (Array.length bfg_boundary_player.ammo) 0;
      bfg_boundary_player.readyweapon <- Level.wp_shotgun;
      bfg_boundary_player.pendingweapon <- Level.wp_nochange;
      bfg_boundary_player.weaponowned.(Level.wp_bfg) <- true;
      bfg_boundary_player.ammo.(Level.am_cell) <- Level.bfgcells;
      bfg_boundary_player.psprites.(Level.ps_weapon).sy <- Level.weapontop;
      check "P_CheckAmmo does not choose BFG at exactly forty cells"
        ((not (Level.check_player_ammo bfg_boundary_level bfg_boundary_player))
        && bfg_boundary_player.pendingweapon = Level.wp_fist);
      let bfg_fallback_level = Level.load_by_name wad "E1M1" in
      let bfg_fallback_player =
        match bfg_fallback_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      Array.fill bfg_fallback_player.ammo 0
        (Array.length bfg_fallback_player.ammo) 0;
      bfg_fallback_player.readyweapon <- Level.wp_shotgun;
      bfg_fallback_player.pendingweapon <- Level.wp_nochange;
      bfg_fallback_player.weaponowned.(Level.wp_bfg) <- true;
      bfg_fallback_player.ammo.(Level.am_cell) <- Level.bfgcells + 1;
      bfg_fallback_player.psprites.(Level.ps_weapon).sy <- Level.weapontop;
      check "P_CheckAmmo chooses BFG only above forty cells"
        ((not (Level.check_player_ammo bfg_fallback_level bfg_fallback_player))
        && bfg_fallback_player.pendingweapon = Level.wp_bfg);
      let no_ammo_level = Level.load_by_name wad "E1M1" in
      let no_ammo_player =
        match no_ammo_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      Array.fill no_ammo_player.ammo 0 (Array.length no_ammo_player.ammo) 0;
      no_ammo_player.readyweapon <- Level.wp_shotgun;
      no_ammo_player.pendingweapon <- Level.wp_nochange;
      no_ammo_player.weaponowned.(Level.wp_chainsaw) <- true;
      no_ammo_player.psprites.(Level.ps_weapon).sy <- Level.weapontop;
      check "P_CheckAmmo falls back to chainsaw before fist"
        ((not (Level.check_player_ammo no_ammo_level no_ammo_player))
        && no_ammo_player.pendingweapon = Level.wp_chainsaw
        && no_ammo_player.psprites.(Level.ps_weapon).Level.ps_state_name
           = "S_SGUNDOWN");
      let setup_psprites_level = Level.load_by_name wad "E1M1" in
      let setup_psprites_player =
        match setup_psprites_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      check "P_SetupPsprites brings up ready weapon at level start"
        (setup_psprites_player.pendingweapon = Level.wp_nochange
        && setup_psprites_player.readyweapon = Level.wp_pistol
        && setup_psprites_player.psprites.(Level.ps_weapon).Level.ps_state_name
           = "S_PISTOLUP"
        && setup_psprites_player.psprites.(Level.ps_weapon).sy
           = Level.weaponbottom - Level.raisespeed
        && setup_psprites_player.psprites.(Level.ps_flash).Level.ps_state = 0);
      let bring_level = Level.load_by_name wad "E1M1" in
      let bring_player =
        match bring_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      bring_player.readyweapon <- Level.wp_pistol;
      bring_player.pendingweapon <- Level.wp_nochange;
      Level.bring_up_weapon bring_level bring_player;
      check "P_BringUpWeapon defaults nochange to ready weapon"
        (bring_player.pendingweapon = Level.wp_nochange
        && bring_player.psprites.(Level.ps_weapon).Level.ps_state_name
           = "S_PISTOLUP"
        && bring_player.psprites.(Level.ps_weapon).sy
           = Level.weaponbottom - Level.raisespeed);
      let chainsaw_bring_level = Level.load_by_name wad "E1M1" in
      let chainsaw_bring_player =
        match chainsaw_bring_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      chainsaw_bring_player.pendingweapon <- Level.wp_chainsaw;
      Level.bring_up_weapon chainsaw_bring_level chainsaw_bring_player;
      check "P_BringUpWeapon starts chainsaw raise sound"
        (chainsaw_bring_player.psprites.(Level.ps_weapon).Level.ps_state_name
         = "S_SAWUP"
        &&
        match chainsaw_bring_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginMobj 0; sound_name = "sfx_sawup"; _ }
          :: _ ->
            true
        | _ -> false);
      let lower_level = Level.load_by_name wad "E1M1" in
      let lower_player =
        match lower_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      lower_player.readyweapon <- Level.wp_pistol;
      lower_player.pendingweapon <- Level.wp_shotgun;
      lower_player.psprites.(Level.ps_weapon).sy <-
        Level.weaponbottom - Level.lowerspeed;
      Level.set_psprite lower_level lower_player Level.ps_weapon
        Level.weapon_downstate.(Level.wp_pistol);
      check "A_Lower switches to pending weapon and starts raise"
        (lower_player.readyweapon = Level.wp_shotgun
        && lower_player.pendingweapon = Level.wp_nochange
        && lower_player.psprites.(Level.ps_weapon).Level.ps_state_name
           = "S_SGUNUP");
      let dead_lower_level = Level.load_by_name wad "E1M1" in
      let dead_lower_player =
        match dead_lower_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      dead_lower_player.health <- 0;
      dead_lower_player.dead <- true;
      dead_lower_player.psprites.(Level.ps_weapon).sy <-
        Level.weaponbottom - Level.lowerspeed;
      Level.set_psprite dead_lower_level dead_lower_player Level.ps_weapon
        Level.weapon_downstate.(Level.wp_pistol);
      check "A_Lower parks dead player's weapon at bottom"
        (dead_lower_player.psprites.(Level.ps_weapon).Level.sy
         = Level.weaponbottom
        && dead_lower_player.psprites.(Level.ps_weapon).ps_state_name
           = "S_PISTOLDOWN");
      let zero_health_lower_level = Level.load_by_name wad "E1M1" in
      let zero_health_lower_player =
        match zero_health_lower_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      zero_health_lower_player.health <- 0;
      zero_health_lower_player.dead <- false;
      zero_health_lower_player.psprites.(Level.ps_weapon).sy <-
        Level.weaponbottom - Level.lowerspeed;
      Level.set_psprite zero_health_lower_level zero_health_lower_player
        Level.ps_weapon Level.weapon_downstate.(Level.wp_pistol);
      check "A_Lower clears weapon psprite for zero-health live player"
        (zero_health_lower_player.psprites.(Level.ps_weapon).Level.ps_state = 0
        && zero_health_lower_player.psprites.(Level.ps_weapon).ps_state_name
           = "S_NULL");
      let raise_level = Level.load_by_name wad "E1M1" in
      let raise_player =
        match raise_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      raise_player.readyweapon <- Level.wp_pistol;
      raise_player.pendingweapon <- Level.wp_nochange;
      raise_player.psprites.(Level.ps_weapon).sy <-
        Level.weapontop + Level.raisespeed;
      Level.set_psprite raise_level raise_player Level.ps_weapon
        Level.weapon_upstate.(Level.wp_pistol);
      check "A_Raise enters ready state at weapon top"
        (raise_player.psprites.(Level.ps_weapon).Level.sy = Level.weapontop
        && raise_player.psprites.(Level.ps_weapon).ps_state_name = "S_PISTOL");
      let ps_tick_level = Level.load_by_name wad "E1M1" in
      let ps_tick_player =
        match ps_tick_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      Level.set_psprite ps_tick_level ps_tick_player Level.ps_weapon 13;
      check "P_SetPsprite stores attack psprite state"
        (ps_tick_player.psprites.(Level.ps_weapon).Level.ps_state_name
         = "S_PISTOL1"
        && ps_tick_player.psprites.(Level.ps_weapon).ps_tics = 4);
      for _ = 1 to 4 do
        Level.move_psprites ps_tick_level ps_tick_player
      done;
      check "P_MovePsprites advances weapon nextstate on tic expiry"
        (ps_tick_player.psprites.(Level.ps_weapon).Level.ps_state_name
         = "S_PISTOL2"
        && ps_tick_player.psprites.(Level.ps_weapon).ps_tics = 6);
      let ps_null_level = Level.load_by_name wad "E1M1" in
      let ps_null_player =
        match ps_null_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      Level.set_psprite ps_null_level ps_null_player Level.ps_weapon 0;
      Level.move_psprites ps_null_level ps_null_player;
      check "P_MovePsprites leaves null psprite inactive"
        (ps_null_player.psprites.(Level.ps_weapon).Level.ps_state = 0
        && ps_null_player.psprites.(Level.ps_weapon).ps_tics = -1);
      let ps_flash_level = Level.load_by_name wad "E1M1" in
      let ps_flash_player =
        match ps_flash_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      ps_flash_player.psprites.(Level.ps_weapon).sx <- 7 * Fixed.fracunit;
      ps_flash_player.psprites.(Level.ps_weapon).sy <- 9 * Fixed.fracunit;
      ps_flash_player.psprites.(Level.ps_flash).sx <- 0;
      ps_flash_player.psprites.(Level.ps_flash).sy <- 0;
      Level.move_psprites ps_flash_level ps_flash_player;
      check "P_MovePsprites mirrors flash position from weapon"
        (ps_flash_player.psprites.(Level.ps_flash).Level.sx
         = ps_flash_player.psprites.(Level.ps_weapon).sx
        && ps_flash_player.psprites.(Level.ps_flash).sy
           = ps_flash_player.psprites.(Level.ps_weapon).sy);
      let player_think_level = Level.load_by_name wad "E1M1" in
      let think_player =
        match player_think_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      player_think_level.setup.mobjs.(0).state <- 149;
      player_think_level.setup.mobjs.(0).state_name <- "S_PLAY";
      think_player.cmd_forwardmove <- 10;
      think_player.cmd_sidemove <- 5;
      think_player.cmd_angleturn <- 7;
      think_player.cmd_buttons <- Level.bt_attack;
      let think_angle = player_think_level.setup.mobjs.(0).Level.angle in
      Level.run_thinkers player_think_level;
      check "P_PlayerThink applies angle, thrust, run state, and attack button"
        (player_think_level.setup.mobjs.(0).Level.angle
         = think_angle + (7 lsl 16)
        && player_think_level.setup.mobjs.(0).momx <> 0
        && player_think_level.setup.mobjs.(0).Level.state_name = "S_PLAY_RUN1"
        && think_player.attack_button
        && think_player.bob > 0
        && think_player.viewz > player_think_level.setup.mobjs.(0).z);
      let reaction_level = Level.load_by_name wad "E1M1" in
      let reaction_player =
        match reaction_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      reaction_player.cmd_forwardmove <- 20;
      reaction_level.setup.mobjs.(0).reactiontime <- 2;
      Level.run_thinkers reaction_level;
      check "P_PlayerThink reactiontime suppresses player thrust"
        (reaction_level.setup.mobjs.(0).reactiontime = 1
        && reaction_level.setup.mobjs.(0).momx = 0
        && reaction_level.setup.mobjs.(0).momy = 0);
      let airborne_view_level = Level.load_by_name wad "E1M1" in
      let airborne_view_player =
        match airborne_view_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      let airborne_view_mobj = airborne_view_level.setup.mobjs.(0) in
      airborne_view_mobj.z <- 64 * Fixed.fracunit;
      airborne_view_mobj.floorz <- 0;
      airborne_view_mobj.ceilingz <- 48 * Fixed.fracunit;
      airborne_view_player.viewheight <- 41 * Fixed.fracunit;
      airborne_view_player.deltaviewheight <- Fixed.fracunit;
      airborne_view_player.cmd_buttons <- 0;
      airborne_view_level.setup.thinkers <-
        Array.of_list
          (List.filter
             (fun index -> index <> airborne_view_player.mobj_index)
             (Array.to_list airborne_view_level.setup.thinkers));
      Level.run_thinkers airborne_view_level;
      check "P_CalcHeight airborne branch preserves source unclamped viewz"
        (airborne_view_player.viewz
         = airborne_view_mobj.z + airborne_view_player.viewheight
        && airborne_view_player.viewz
           > airborne_view_mobj.ceilingz - (4 * Fixed.fracunit)
        && airborne_view_player.deltaviewheight = Fixed.fracunit);
      let death_tick_level = Level.load_by_name wad "E1M1" in
      let death_tick_player =
        match death_tick_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      death_tick_player.dead <- true;
      death_tick_player.health <- 0;
      death_tick_player.viewheight <- 20 * Fixed.fracunit;
      death_tick_player.deltaviewheight <- Fixed.fracunit;
      death_tick_player.damagecount <- 2;
      Level.set_psprite death_tick_level death_tick_player Level.ps_weapon 13;
      Level.run_thinkers death_tick_level;
      check "P_DeathThink moves psprites and then lowers viewheight"
        (death_tick_player.psprites.(Level.ps_weapon).Level.ps_tics = 3
        && death_tick_player.viewheight = 19 * Fixed.fracunit
        && death_tick_player.deltaviewheight = 0
        && death_tick_player.damagecount = 1);
      let death_turn_level = Level.load_by_name wad "E1M1" in
      let death_turn_player =
        match death_turn_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      let death_turn_mobj = death_turn_level.setup.mobjs.(0) in
      let death_turn_attacker = death_turn_level.setup.mobjs.(1) in
      death_turn_level.setup.thinkers <-
        Array.of_list
          (List.filter
             (fun index -> index <> 0 && index <> 1)
             (Array.to_list death_turn_level.setup.thinkers));
      death_turn_player.dead <- true;
      death_turn_player.health <- 0;
      death_turn_player.attacker <- Some 1;
      death_turn_player.damagecount <- 2;
      death_turn_mobj.x <- 0;
      death_turn_mobj.y <- 0;
      death_turn_mobj.angle <- 0;
      death_turn_attacker.x <- 0;
      death_turn_attacker.y <- 64 * Fixed.fracunit;
      Level.run_thinkers death_turn_level;
      check "P_DeathThink turns toward attacker before fading damage"
        (death_turn_mobj.angle = Level.ang90 / 18
        && death_turn_player.damagecount = 2);
      let death_aligned_level = Level.load_by_name wad "E1M1" in
      let death_aligned_player =
        match death_aligned_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      let death_aligned_mobj = death_aligned_level.setup.mobjs.(0) in
      let death_aligned_attacker = death_aligned_level.setup.mobjs.(1) in
      death_aligned_level.setup.thinkers <-
        Array.of_list
          (List.filter
             (fun index -> index <> 0 && index <> 1)
             (Array.to_list death_aligned_level.setup.thinkers));
      death_aligned_player.dead <- true;
      death_aligned_player.health <- 0;
      death_aligned_player.attacker <- Some 1;
      death_aligned_player.damagecount <- 2;
      death_aligned_mobj.x <- 0;
      death_aligned_mobj.y <- 0;
      death_aligned_attacker.x <- 0;
      death_aligned_attacker.y <- 64 * Fixed.fracunit;
      let death_aligned_angle =
        Doomport.Tables.point_to_angle2 death_aligned_mobj.x
          death_aligned_mobj.y death_aligned_attacker.x death_aligned_attacker.y
      in
      death_aligned_mobj.angle <- death_aligned_angle;
      Level.run_thinkers death_aligned_level;
      check "P_DeathThink fades damage when facing attacker"
        (death_aligned_mobj.angle = death_aligned_angle
        && death_aligned_player.damagecount = 1);
      let death_use_level = Level.load_by_name wad "E1M1" in
      let death_use_player =
        match death_use_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      death_use_player.dead <- true;
      death_use_player.health <- 0;
      death_use_player.reborn <- false;
      death_use_player.cmd_buttons <- Level.bt_use;
      Level.run_thinkers death_use_level;
      check "P_DeathThink marks player reborn on use"
        death_use_player.reborn;
      let net_reborn_level =
        Level.load_by_name
          ~spawn_options:{ Level.default_spawn_options with netgame = true }
          wad "E1M1"
      in
      let net_reborn_player =
        match net_reborn_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      let net_reborn_mobj = net_reborn_level.setup.mobjs.(0) in
      net_reborn_player.dead <- true;
      net_reborn_player.reborn <- true;
      net_reborn_player.health <- 0;
      net_reborn_player.armorpoints <- 100;
      net_reborn_player.weaponowned.(Level.wp_shotgun) <- true;
      net_reborn_player.ammo.(Level.am_shell) <- 8;
      net_reborn_player.damagecount <- 5;
      net_reborn_player.bonuscount <- 6;
      net_reborn_player.message <- Some "Picked up a health bonus.";
      net_reborn_player.killcount <- 3;
      net_reborn_player.itemcount <- 4;
      net_reborn_player.secretcount <- 1;
      net_reborn_player.frags.(1) <- 2;
      net_reborn_player.attackdown <- false;
      net_reborn_player.usedown <- false;
      Level.move_thing net_reborn_level 0 (320 * Fixed.fracunit)
        (320 * Fixed.fracunit);
      net_reborn_mobj.health <- 0;
      net_reborn_mobj.flags <- net_reborn_mobj.flags lor Level.mf_shadow;
      Level.run_thinkers net_reborn_level;
      let start =
        match net_reborn_level.setup.playerstarts.(0) with
        | Some thing -> thing
        | None -> failwith "missing player start"
      in
      let net_reborn_new_mobj =
        net_reborn_level.setup.mobjs.(net_reborn_player.Level.mobj_index)
      in
      check "netgame reborn player respawns at start with source reset state"
        ((not net_reborn_player.dead)
        && not net_reborn_player.reborn
        && net_reborn_player.health = 100
        && net_reborn_new_mobj.health = 100
        && net_reborn_new_mobj.index <> net_reborn_mobj.index
        && net_reborn_new_mobj.x = start.Map_data.x * Fixed.fracunit
        && net_reborn_new_mobj.y = start.y * Fixed.fracunit
        && net_reborn_mobj.x = 320 * Fixed.fracunit
        && net_reborn_level.setup.body_queue.(0) = Some net_reborn_mobj.index
        && net_reborn_player.readyweapon = Level.wp_pistol
        && net_reborn_player.pendingweapon = Level.wp_nochange
        && net_reborn_player.weaponowned.(Level.wp_fist)
        && net_reborn_player.weaponowned.(Level.wp_pistol)
        && not net_reborn_player.weaponowned.(Level.wp_shotgun)
        && net_reborn_player.ammo.(Level.am_clip) = 50
        && net_reborn_player.ammo.(Level.am_shell) = 0
        && net_reborn_player.armorpoints = 0
        && net_reborn_player.damagecount = 0
        && net_reborn_player.bonuscount = 0
        && net_reborn_player.message = None
        && net_reborn_player.killcount = 3
        && net_reborn_player.itemcount = 4
        && net_reborn_player.secretcount = 1
        && net_reborn_player.frags.(1) = 2
        && net_reborn_player.attackdown
        && net_reborn_player.usedown
        && net_reborn_player.psprites.(Level.ps_weapon).Level.ps_state_name
           = "S_PISTOLUP");
      for i = 1 to 32 do
        let current_mobj =
          net_reborn_level.setup.mobjs.(net_reborn_player.Level.mobj_index)
        in
        net_reborn_player.dead <- true;
        net_reborn_player.reborn <- true;
        net_reborn_player.health <- 0;
        current_mobj.health <- 0;
        Level.move_thing net_reborn_level current_mobj.index
          ((320 + (i * 8)) * Fixed.fracunit)
          (320 * Fixed.fracunit);
        Level.run_thinkers net_reborn_level
      done;
      check "G_CheckSpot body queue removes oldest corpse after thirty two bodies"
        (net_reborn_level.setup.body_queue_slot = 33 && net_reborn_mobj.removed);
      let corpse_owner_level =
        Level.load_by_name
          ~spawn_options:{ Level.default_spawn_options with netgame = true }
          wad "E1M1"
      in
      let corpse_owner_player =
        match corpse_owner_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing corpse-owner player"
      in
      let corpse_owner_old_mobj =
        corpse_owner_level.setup.mobjs.(corpse_owner_player.Level.mobj_index)
      in
      corpse_owner_player.dead <- true;
      corpse_owner_player.reborn <- true;
      corpse_owner_player.health <- 0;
      corpse_owner_old_mobj.health <- 0;
      Level.move_thing corpse_owner_level corpse_owner_old_mobj.index
        (320 * Fixed.fracunit) (320 * Fixed.fracunit);
      Level.run_thinkers corpse_owner_level;
      let corpse_owner_live_mobj =
        corpse_owner_level.setup.mobjs.(corpse_owner_player.Level.mobj_index)
      in
      corpse_owner_old_mobj.health <- 100;
      corpse_owner_old_mobj.flags <-
        corpse_owner_old_mobj.flags lor Level.mf_shootable;
      ignore
        (Level.damage_mobj ~source_index:1 corpse_owner_level
           corpse_owner_old_mobj.index 30);
      let corpse_source_target =
        Level.spawn_runtime_mobj corpse_owner_level
          (Level.require_mobj_info "MT_POSSESSED")
          (192 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      ignore
        (Level.damage_mobj ~source_index:corpse_owner_old_mobj.index
           corpse_owner_level corpse_source_target.index 1000);
      check "reborn corpse is dissociated from player damage handling"
        (corpse_owner_player.health = 100
        && corpse_owner_live_mobj.health = 100
        && corpse_owner_old_mobj.health = 70
        && corpse_owner_player.damagecount = 0
        && corpse_owner_player.killcount = 0);
      with_temp_file "doomport-two-player-reborn.wad" two_player_reborn_wad_bytes
        (fun path ->
          let two_player_wad = Wad.init_file path in
          let spotcheck_level =
            Level.load_by_name
              ~spawn_options:{ Level.default_spawn_options with netgame = true }
              two_player_wad "E1M1"
          in
          let spotcheck_player =
            match spotcheck_level.setup.players.(0) with
            | Some player -> player
            | None -> failwith "missing player one state"
          in
          let blocker_player =
            match spotcheck_level.setup.players.(1) with
            | Some player -> player
            | None -> failwith "missing player two state"
          in
          let spotcheck_mobj =
            spotcheck_level.setup.mobjs.(spotcheck_player.Level.mobj_index)
          in
          let blocker_mobj =
            spotcheck_level.setup.mobjs.(blocker_player.Level.mobj_index)
          in
          let own_start =
            match spotcheck_level.setup.playerstarts.(0) with
            | Some thing -> thing
            | None -> failwith "missing player one start"
          in
          let other_start =
            match spotcheck_level.setup.playerstarts.(1) with
            | Some thing -> thing
            | None -> failwith "missing player two start"
          in
          spotcheck_player.dead <- true;
          spotcheck_player.reborn <- true;
          spotcheck_player.health <- 0;
          Level.move_thing spotcheck_level spotcheck_mobj.index
            (320 * Fixed.fracunit) (320 * Fixed.fracunit);
          Level.move_thing spotcheck_level blocker_mobj.index
            (own_start.Map_data.x * Fixed.fracunit)
            (own_start.y * Fixed.fracunit);
          Level.run_thinkers spotcheck_level;
          let spotcheck_new_mobj =
            spotcheck_level.setup.mobjs.(spotcheck_player.Level.mobj_index)
          in
          let fogs =
            spotcheck_level.setup.mobjs
            |> Array.to_list
            |> List.filter (fun mobj -> mobj.Level.info.name = "MT_TFOG")
          in
          check "G_CheckSpot skips occupied reborn start and spawns fog"
            (spotcheck_new_mobj.x = other_start.Map_data.x * Fixed.fracunit
            && spotcheck_new_mobj.y = other_start.y * Fixed.fracunit
            && List.length fogs = 1
            && List.exists
                 (fun event -> event.Level.sound_name = "sfx_telept")
                 spotcheck_level.setup.sound_events);
          let translation_level =
            Level.load_by_name
              ~spawn_options:{ Level.default_spawn_options with netgame = true }
              two_player_wad "E1M1"
          in
          let translation_player =
            match translation_level.setup.players.(1) with
            | Some player -> player
            | None -> failwith "missing player two state"
          in
          let translation_mobj =
            translation_level.setup.mobjs.(translation_player.Level.mobj_index)
          in
          translation_player.dead <- true;
          translation_player.reborn <- true;
          translation_player.health <- 0;
          translation_mobj.flags <- translation_mobj.info.flags;
          Level.move_thing translation_level translation_mobj.index
            (320 * Fixed.fracunit) (320 * Fixed.fracunit);
          Level.run_thinkers translation_level;
          let translation_new_mobj =
            translation_level.setup.mobjs.(translation_player.Level.mobj_index)
          in
          check "P_SpawnPlayer reapplies translation flags after reborn"
            (translation_new_mobj.flags land Mobj_info.mf_translation
            = 1 lsl Mobj_info.mf_transshift));
      let deathmatch_reborn_level =
        Level.load_by_name
          ~spawn_options:
            {
              Level.default_spawn_options with
              commercial = true;
              deathmatch = true;
              netgame = true;
            }
          wad "E1M1"
      in
      let deathmatch_reborn_player =
        match deathmatch_reborn_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing deathmatch player state"
      in
      let deathmatch_reborn_mobj =
        deathmatch_reborn_level.setup.mobjs.(deathmatch_reborn_player.mobj_index)
      in
      Array.fill deathmatch_reborn_player.cards 0
        (Array.length deathmatch_reborn_player.cards)
        false;
      deathmatch_reborn_player.dead <- true;
      deathmatch_reborn_player.reborn <- true;
      deathmatch_reborn_player.health <- 0;
      Level.move_thing deathmatch_reborn_level deathmatch_reborn_mobj.index
        (320 * Fixed.fracunit) (320 * Fixed.fracunit);
      Level.run_thinkers deathmatch_reborn_level;
      let deathmatch_reborn_new_mobj =
        deathmatch_reborn_level.setup.mobjs.(deathmatch_reborn_player.mobj_index)
      in
      check "deathmatch reborn uses deathmatch start and grants all cards"
        (Array.for_all (( = ) true) deathmatch_reborn_player.cards
        && Array.exists
             (fun start ->
               deathmatch_reborn_new_mobj.x = start.Map_data.x * Fixed.fracunit
               && deathmatch_reborn_new_mobj.y = start.y * Fixed.fracunit)
             deathmatch_reborn_level.setup.deathmatchstarts);
      let nomomentum_level = Level.load_by_name wad "E1M1" in
      let nomomentum_player =
        match nomomentum_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      let nomomentum_mobj = nomomentum_level.setup.mobjs.(0) in
      nomomentum_mobj.z <- 0;
      nomomentum_mobj.floorz <- 0;
      nomomentum_mobj.ceilingz <- 40 * Fixed.fracunit;
      nomomentum_player.nomomentum <- true;
      nomomentum_player.viewheight <- 41 * Fixed.fracunit;
      nomomentum_player.deltaviewheight <- Fixed.fracunit;
      Level.run_thinkers nomomentum_level;
      check "P_CalcHeight nomomentum cheat uses airborne view branch"
        (nomomentum_player.viewz
         = nomomentum_mobj.z + nomomentum_player.viewheight
        && nomomentum_player.viewz
           > nomomentum_mobj.ceilingz - (4 * Fixed.fracunit)
        && nomomentum_player.deltaviewheight = Fixed.fracunit);
      let noclip_level = Level.load_by_name wad "E1M1" in
      let noclip_player =
        match noclip_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      let noclip_mobj = noclip_level.setup.mobjs.(0) in
      noclip_player.noclip <- true;
      Level.run_thinkers noclip_level;
      let noclip_set = noclip_mobj.flags land Level.mf_noclip <> 0 in
      noclip_player.noclip <- false;
      Level.run_thinkers noclip_level;
      check "P_PlayerThink mirrors noclip cheat to MF_NOCLIP"
        (noclip_set && noclip_mobj.flags land Level.mf_noclip = 0);
      let power_level = Level.load_by_name wad "E1M1" in
      let power_player =
        match power_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      power_player.powers.(Level.pw_strength) <- 1;
      power_player.powers.(Level.pw_invulnerability) <- 9;
      power_player.powers.(Level.pw_invisibility) <- 1;
      power_player.powers.(Level.pw_infrared) <- 130;
      power_player.powers.(Level.pw_ironfeet) <- 3;
      power_player.damagecount <- 2;
      power_player.bonuscount <- 2;
      power_level.setup.mobjs.(0).flags <-
        power_level.setup.mobjs.(0).flags lor Level.mf_shadow;
      Level.run_thinkers power_level;
      check "P_PlayerThink updates power timers and colormap"
        (power_player.powers.(Level.pw_strength) = 2
        && power_player.powers.(Level.pw_invulnerability) = 8
        && power_player.powers.(Level.pw_invisibility) = 0
        && power_level.setup.mobjs.(0).Level.flags land Level.mf_shadow = 0
        && power_player.powers.(Level.pw_infrared) = 129
        && power_player.powers.(Level.pw_ironfeet) = 2
        && power_player.damagecount = 1
        && power_player.bonuscount = 1
        && power_player.fixedcolormap = Level.inversecolormap);
      let finish_level = Level.load_by_name wad "E1M1" in
      let finish_player =
        match finish_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      Array.fill finish_player.powers 0 (Array.length finish_player.powers) 7;
      Array.fill finish_player.cards 0 (Array.length finish_player.cards) true;
      finish_player.extralight <- 2;
      finish_player.fixedcolormap <- Level.inversecolormap;
      finish_player.damagecount <- 17;
      finish_player.bonuscount <- 19;
      finish_player.message <- Some "Picked up the armor.";
      finish_level.setup.mobjs.(0).flags <-
        finish_level.setup.mobjs.(0).flags lor Level.mf_shadow;
      Level.player_finish_level finish_level finish_player;
      check "G_PlayerFinishLevel clears powers, cards, palettes, and shadow"
        (Array.for_all (( = ) 0) finish_player.powers
        && Array.for_all (( = ) false) finish_player.cards
        && finish_level.setup.mobjs.(0).Level.flags land Level.mf_shadow = 0
        && finish_player.extralight = 0
        && finish_player.fixedcolormap = 0
        && finish_player.damagecount = 0
        && finish_player.bonuscount = 0
        && finish_player.message = None);
      let slime_level = Level.load_by_name wad "E1M1" in
      let slime_player =
        match slime_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      slime_level.sectors.(0).special <- 5;
      slime_level.setup.gametic <- 31;
      Level.run_thinkers slime_level;
      check "P_PlayerInSpecialSector damages player on 32-tic slime cadence"
        (slime_player.health = 90 && slime_level.setup.mobjs.(0).Level.health = 90);
      let suit_level = Level.load_by_name wad "E1M1" in
      let suit_player =
        match suit_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      suit_level.sectors.(0).special <- 7;
      suit_level.setup.gametic <- 31;
      suit_player.powers.(Level.pw_ironfeet) <- 5;
      Level.run_thinkers suit_level;
      check "P_PlayerInSpecialSector radsuit blocks ordinary sector damage"
        (suit_player.health = 100 && suit_level.setup.mobjs.(0).Level.health = 100);
      let secret_sector_level = Level.load_by_name wad "E1M1" in
      let secret_sector_player =
        match secret_sector_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      secret_sector_level.sectors.(0).special <- 9;
      Level.run_thinkers secret_sector_level;
      check "P_PlayerInSpecialSector counts secret and clears sector special"
        (secret_sector_player.secretcount = 1
        && secret_sector_level.sectors.(0).Level.special = 0);
      let finale_sector_level = Level.load_by_name wad "E1M1" in
      let finale_sector_player =
        match finale_sector_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      finale_sector_level.sectors.(0).special <- 11;
      finale_sector_level.setup.gametic <- 31;
      finale_sector_player.health <- 11;
      finale_sector_player.godmode <- true;
      finale_sector_level.setup.mobjs.(0).health <- 11;
      Level.run_thinkers finale_sector_level;
      check "P_PlayerInSpecialSector finale damage exits at low health"
        ((not finale_sector_player.godmode)
        && finale_sector_player.health = 1
        &&
        match finale_sector_level.setup.special_events with
        | Level.ExitLevel { source = Some 0 } :: _ -> true
        | _ -> false);
      let change_level =
        Level.load_by_name
          ~spawn_options:{ Level.default_spawn_options with commercial = true }
          wad "E1M1"
      in
      let change_player =
        match change_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      change_player.readyweapon <- Level.wp_pistol;
      change_player.pendingweapon <- Level.wp_nochange;
      change_player.weaponowned.(Level.wp_shotgun) <- true;
      change_player.weaponowned.(Level.wp_supershotgun) <- true;
      change_player.cmd_buttons <-
        Level.bt_change lor (Level.wp_shotgun lsl Level.bt_weaponshift);
      Level.run_thinkers change_level;
      check "P_PlayerThink records commercial super shotgun weapon change"
        (change_player.pendingweapon = Level.wp_supershotgun);
      let registered_change_level = Level.load_by_name wad "E1M1" in
      let registered_change_player =
        match registered_change_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      registered_change_player.readyweapon <- Level.wp_pistol;
      registered_change_player.pendingweapon <- Level.wp_nochange;
      registered_change_player.weaponowned.(Level.wp_plasma) <- true;
      registered_change_player.cmd_buttons <-
        Level.bt_change lor (Level.wp_plasma lsl Level.bt_weaponshift);
      Level.run_thinkers registered_change_level;
      check "P_PlayerThink allows plasma change outside shareware"
        (registered_change_player.pendingweapon = Level.wp_plasma);
      let shareware_change_level =
        Level.load_by_name
          ~spawn_options:{ Level.default_spawn_options with shareware = true }
          wad "E1M1"
      in
      let shareware_change_player =
        match shareware_change_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      shareware_change_player.readyweapon <- Level.wp_pistol;
      shareware_change_player.pendingweapon <- Level.wp_nochange;
      shareware_change_player.weaponowned.(Level.wp_plasma) <- true;
      shareware_change_player.cmd_buttons <-
        Level.bt_change lor (Level.wp_plasma lsl Level.bt_weaponshift);
      Level.run_thinkers shareware_change_level;
      check "P_PlayerThink blocks plasma change in shareware"
        (shareware_change_player.pendingweapon = Level.wp_nochange);
      let chainsaw_lunge_level = Level.load_by_name wad "E1M1" in
      let chainsaw_lunge_player =
        match chainsaw_lunge_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      chainsaw_lunge_level.setup.mobjs.(0).flags <-
        chainsaw_lunge_level.setup.mobjs.(0).flags lor Level.mf_justattacked;
      Level.run_thinkers chainsaw_lunge_level;
      check "P_PlayerThink converts JUSTATTACKED into chainsaw lunge command"
        (chainsaw_lunge_player.cmd_forwardmove = 0xc800 / 512
        && chainsaw_lunge_level.setup.mobjs.(0).Level.flags land Level.mf_justattacked
           = 0);
      let use_level = Level.load_by_name wad "E1M1" in
      let use_player =
        match use_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      use_level.setup.mobjs.(0).x <- 160 * Fixed.fracunit;
      use_level.setup.mobjs.(0).angle <- Level.ang180;
      use_player.cmd_buttons <- Level.bt_use;
      Level.run_thinkers use_level;
      check "P_UseLines activates first special line in range"
        (use_player.usedown
        &&
        match use_level.setup.special_events with
        | Level.DonutChange { tag = 0; source = Some 0 } :: _ ->
            true
        | _ -> false);
      Level.run_thinkers use_level;
      check "P_PlayerThink latches use button to avoid repeat activation"
        (List.length use_level.setup.special_events = 1);
      let switch_exit_level = Level.load_by_name wad "E1M1" in
      let switch_exit_player =
        match switch_exit_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      switch_exit_level.lines.(1) <-
        { switch_exit_level.lines.(1) with Level.special = 11; tag = 0 };
      let switch_exit_side, _ = switch_exit_level.lines.(1).Level.sidenum in
      switch_exit_level.sides.(switch_exit_side).midtexture <- "SW1EXIT";
      switch_exit_player.powers.(Level.pw_invisibility) <- 12;
      switch_exit_player.cards.(0) <- true;
      switch_exit_player.damagecount <- 7;
      switch_exit_player.bonuscount <- 9;
      switch_exit_level.setup.mobjs.(0).flags <-
        switch_exit_level.setup.mobjs.(0).flags lor Level.mf_shadow;
      let switch_exit_used =
        Level.use_special_line switch_exit_level 0 1 false
      in
      check "P_UseSpecialLine records normal exit switch"
        (switch_exit_used
        && switch_exit_level.lines.(1).Level.special = 0
        && switch_exit_level.sides.(switch_exit_side).Level.midtexture = "SW2EXIT"
        && List.exists
             (fun event -> event.Level.sound_name = "sfx_swtchx")
             switch_exit_level.setup.sound_events
        &&
        match switch_exit_level.setup.special_events with
        | Level.ExitLevel { source = Some 0 } :: _ -> true
        | _ -> false);
      check "exit switch runs G_PlayerFinishLevel cleanup"
        (switch_exit_player.powers.(Level.pw_invisibility) = 0
        && not switch_exit_player.cards.(0)
        && switch_exit_player.damagecount = 0
        && switch_exit_player.bonuscount = 0
        && switch_exit_level.setup.mobjs.(0).Level.flags land Level.mf_shadow = 0);
      let secret_exit_level = Level.load_by_name wad "E1M1" in
      secret_exit_level.lines.(1) <-
        { secret_exit_level.lines.(1) with Level.special = 51; tag = 0 };
      let secret_exit_used =
        Level.use_special_line secret_exit_level 0 1 false
      in
      check "P_UseSpecialLine records secret exit switch"
        (secret_exit_used
        && secret_exit_level.lines.(1).Level.special = 0
        &&
        match secret_exit_level.setup.special_events with
        | Level.SecretExitLevel { source = Some 0 } :: _ -> true
        | _ -> false);
      let noway_level = Level.load_by_name wad "E1M1" in
      let noway_player =
        match noway_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      noway_level.setup.mobjs.(0).y <- 48 * Fixed.fracunit;
      noway_level.setup.mobjs.(0).angle <- Level.ang270;
      noway_player.cmd_buttons <- Level.bt_use;
      Level.run_thinkers noway_level;
      check "P_UseLines plays noway sound on blocking non-special wall"
        (noway_player.usedown
        && noway_level.setup.special_events = []
        && List.exists
             (fun event -> event.Level.sound_name = "sfx_noway")
             noway_level.setup.sound_events);
      let manual_door_level = Level.load_by_name wad "E1M1" in
      let manual_door_player =
        match manual_door_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      manual_door_level.lines.(1) <-
        { manual_door_level.lines.(1) with Level.special = 31; tag = 0 };
      manual_door_level.setup.mobjs.(0).x <- 160 * Fixed.fracunit;
      manual_door_level.setup.mobjs.(0).angle <- Level.ang180;
      manual_door_player.cmd_buttons <- Level.bt_use;
      let manual_ceiling = manual_door_level.sectors.(1).Level.ceilingheight in
      Level.run_thinkers manual_door_level;
      check "manual vertical door use starts door thinker"
        (List.length manual_door_level.setup.door_thinkers = 1
        && manual_door_level.sectors.(1).Level.ceilingheight
           = manual_ceiling + (2 * Fixed.fracunit)
        && List.exists
             (fun event -> event.Level.sound_name = "sfx_doropn")
             manual_door_level.setup.sound_events);
      Level.run_thinkers manual_door_level;
      check "vertical door thinker raises manual door ceiling"
        (manual_door_level.sectors.(1).Level.ceilingheight
         = manual_ceiling + (4 * Fixed.fracunit));
      for _ = 1 to 20 do
        Level.run_thinkers manual_door_level
      done;
      check "vertical door thinker stops at surrounding ceiling minus lip"
        (manual_door_level.sectors.(1).Level.ceilingheight
         = (124 * Fixed.fracunit)
        && manual_door_level.setup.door_thinkers = []);
      let raise_door_level = Level.load_by_name wad "E1M1" in
      let raise_door_player =
        match raise_door_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      raise_door_level.lines.(1) <-
        { raise_door_level.lines.(1) with Level.special = 1; tag = 0 };
      raise_door_level.setup.mobjs.(0).x <- 160 * Fixed.fracunit;
      raise_door_level.setup.mobjs.(0).angle <- Level.ang180;
      raise_door_player.cmd_buttons <- Level.bt_use;
      Level.run_thinkers raise_door_level;
      for _ = 1 to 20 do
        Level.run_thinkers raise_door_level
      done;
      check "vertical raise door waits at top before closing"
        (match raise_door_level.setup.door_thinkers with
        | [ door ] ->
            door.Level.door_direction = 0 && door.door_topcountdown > 0
        | _ -> false);
      (match raise_door_level.setup.door_thinkers with
      | [ door ] -> door.Level.door_topcountdown <- 1
      | _ -> ());
      Level.run_thinkers raise_door_level;
      check "vertical raise door starts closing after top wait"
        (match raise_door_level.setup.door_thinkers with
        | [ door ] -> door.Level.door_direction = -1
        | _ -> false);
      Level.run_thinkers raise_door_level;
      check "vertical raise door lowers after wait"
        (raise_door_level.sectors.(1).Level.ceilingheight
         = (122 * Fixed.fracunit));
      let switch_raise_door_level = Level.load_by_name wad "E1M1" in
      switch_raise_door_level.sectors.(1).tag <- 29;
      switch_raise_door_level.lines.(1) <-
        { switch_raise_door_level.lines.(1) with Level.special = 29; tag = 29 };
      let switch_raise_used =
        Level.use_special_line switch_raise_door_level 0 1 false
      in
      check "switch raise door special starts raise door thinker"
        (switch_raise_used
        &&
        match
          ( switch_raise_door_level.setup.door_thinkers,
            switch_raise_door_level.setup.special_events )
        with
        | [ door ], Level.DoorOpen { tag = 29; source = Some 0 } :: _ ->
            door.Level.door_kind = Level.DoorRaiseThenClose
        | _ -> false);
      let switch_open_door_level = Level.load_by_name wad "E1M1" in
      switch_open_door_level.sectors.(1).tag <- 30;
      switch_open_door_level.lines.(1) <-
        { switch_open_door_level.lines.(1) with Level.special = 103; tag = 30 };
      let switch_open_used =
        Level.use_special_line switch_open_door_level 0 1 false
      in
      check "switch open door special starts open-stay door thinker"
        (switch_open_used
        &&
        match
          ( switch_open_door_level.setup.door_thinkers,
            switch_open_door_level.setup.special_events )
        with
        | [ door ], Level.DoorOpen { tag = 30; source = Some 0 } :: _ ->
            door.Level.door_kind = Level.DoorOpenStay
        | _ -> false);
      let blaze_door_level = Level.load_by_name wad "E1M1" in
      blaze_door_level.sectors.(1).tag <- 8;
      blaze_door_level.lines.(1) <-
        { blaze_door_level.lines.(1) with Level.special = 109; tag = 8 };
      let blaze_ceiling = blaze_door_level.sectors.(1).Level.ceilingheight in
      let blaze_moved, _ =
        Level.try_move blaze_door_level 0 (140 * Fixed.fracunit) (64 * Fixed.fracunit)
      in
      check "walkover blaze door starts tagged fast door"
        (blaze_moved
        && List.length blaze_door_level.setup.door_thinkers = 1
        && List.exists
             (fun event -> event.Level.sound_name = "sfx_bdopn")
             blaze_door_level.setup.sound_events);
      Level.run_thinkers blaze_door_level;
      check "blaze vertical door moves at four times normal speed"
        (blaze_door_level.sectors.(1).Level.ceilingheight
         = blaze_ceiling + (8 * Fixed.fracunit));
      let locked_blue_level = Level.load_by_name wad "E1M1" in
      locked_blue_level.lines.(1) <-
        { locked_blue_level.lines.(1) with Level.special = 26; tag = 0 };
      let locked_blue_used = Level.use_special_line locked_blue_level 0 1 false in
      check "manual blue locked door rejects player without key"
        (locked_blue_used
        && locked_blue_level.setup.door_thinkers = []
        && locked_blue_level.setup.special_events = []
        && List.exists
             (fun event -> event.Level.sound_name = "sfx_oof")
             locked_blue_level.setup.sound_events);
      let keyed_blue_level = Level.load_by_name wad "E1M1" in
      let keyed_blue_player =
        match keyed_blue_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      keyed_blue_player.cards.(0) <- true;
      keyed_blue_level.lines.(1) <-
        { keyed_blue_level.lines.(1) with Level.special = 26; tag = 0 };
      let keyed_blue_used = Level.use_special_line keyed_blue_level 0 1 false in
      check "manual blue locked door accepts blue keycard"
        (keyed_blue_used
        &&
        match
          (keyed_blue_level.setup.door_thinkers, keyed_blue_level.setup.special_events)
        with
        | [ door ], Level.DoorOpen { tag = 0; source = Some 0 } :: _ ->
            door.Level.door_kind = Level.DoorRaiseThenClose
        | _ -> false);
      let skull_red_level = Level.load_by_name wad "E1M1" in
      let skull_red_player =
        match skull_red_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      skull_red_player.cards.(5) <- true;
      skull_red_level.lines.(1) <-
        { skull_red_level.lines.(1) with Level.special = 33; tag = 0 };
      let skull_red_used = Level.use_special_line skull_red_level 0 1 false in
      check "manual red locked open door accepts red skull"
        (skull_red_used
        &&
        match
          (skull_red_level.setup.door_thinkers, skull_red_level.setup.special_events)
        with
        | [ door ], Level.DoorOpen { tag = 0; source = Some 0 } :: _ ->
            door.Level.door_kind = Level.DoorOpenStay
        | _ -> false);
      let tagged_locked_level = Level.load_by_name wad "E1M1" in
      tagged_locked_level.sectors.(1).tag <- 12;
      tagged_locked_level.lines.(1) <-
        { tagged_locked_level.lines.(1) with Level.special = 133; tag = 12 };
      let tagged_locked_used =
        Level.use_special_line tagged_locked_level 0 1 false
      in
      check "tagged blue locked blaze door rejects player without key"
        (tagged_locked_used
        && tagged_locked_level.setup.door_thinkers = []
        && tagged_locked_level.setup.special_events = []
        && List.exists
             (fun event -> event.Level.sound_name = "sfx_oof")
             tagged_locked_level.setup.sound_events);
      let tagged_skull_level = Level.load_by_name wad "E1M1" in
      let tagged_skull_player =
        match tagged_skull_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      tagged_skull_player.cards.(3) <- true;
      tagged_skull_level.sectors.(1).tag <- 13;
      tagged_skull_level.lines.(1) <-
        { tagged_skull_level.lines.(1) with Level.special = 133; tag = 13 };
      let tagged_skull_used =
        Level.use_special_line tagged_skull_level 0 1 false
      in
      check "tagged blue locked blaze door accepts blue skull"
        (tagged_skull_used
        &&
        match
          (tagged_skull_level.setup.door_thinkers, tagged_skull_level.setup.special_events)
        with
        | [ door ], Level.DoorBlazeOpen { tag = 13; source = Some 0 } :: _ ->
            door.Level.door_kind = Level.DoorBlazeOpenStay
            && door.door_speed = 8 * Fixed.fracunit
        | _ -> false);
      let close_door_level = Level.load_by_name wad "E1M1" in
      close_door_level.sectors.(1).tag <- 9;
      close_door_level.lines.(1) <-
        { close_door_level.lines.(1) with Level.special = 50; tag = 9 };
      let close_start = close_door_level.sectors.(1).Level.ceilingheight in
      let close_used = Level.use_special_line close_door_level 0 1 false in
      check "close door starts downward door thinker"
        (close_used
        && List.length close_door_level.setup.door_thinkers = 1
        &&
        match close_door_level.setup.special_events with
        | Level.DoorClose { tag = 9; source = Some 0 } :: _ -> true
        | _ -> false);
      Level.run_thinkers close_door_level;
      check "close door lowers ceiling at normal door speed"
        (close_door_level.sectors.(1).Level.ceilingheight
         = close_start - (2 * Fixed.fracunit));
      for _ = 1 to 40 do
        Level.run_thinkers close_door_level
      done;
      check "close door removes thinker at floor height"
        (close_door_level.sectors.(1).Level.ceilingheight
         = close_door_level.sectors.(1).Level.floorheight
        && close_door_level.setup.door_thinkers = []);
      let close30_level = Level.load_by_name wad "E1M1" in
      close30_level.sectors.(1).tag <- 10;
      close30_level.lines.(1) <-
        { close30_level.lines.(1) with Level.special = 16; tag = 10 };
      let close30_top = close30_level.sectors.(1).Level.ceilingheight in
      let close30_used, _ =
        Level.try_move close30_level 0 (140 * Fixed.fracunit) (64 * Fixed.fracunit)
      in
      check "close 30 then open starts close-wait-open door"
        (close30_used
        &&
        match close30_level.setup.special_events with
        | Level.DoorCloseThenOpen { tag = 10; source = Some 0 } :: _ -> true
        | _ -> false);
      for _ = 1 to 40 do
        Level.run_thinkers close30_level
      done;
      check "close 30 then open waits at floor"
        (match close30_level.setup.door_thinkers with
        | [ door ] ->
            close30_level.sectors.(1).Level.ceilingheight
            = close30_level.sectors.(1).Level.floorheight
            && door.Level.door_direction = 0
            && door.door_topcountdown > 0
        | _ -> false);
      (match close30_level.setup.door_thinkers with
      | [ door ] -> door.Level.door_topcountdown <- 1
      | _ -> ());
      Level.run_thinkers close30_level;
      check "close 30 then open restarts upward after wait"
        (match close30_level.setup.door_thinkers with
        | [ door ] -> door.Level.door_direction = 1
        | _ -> false);
      for _ = 1 to 40 do
        Level.run_thinkers close30_level
      done;
      check "close 30 then open removes at original top"
        (close30_level.sectors.(1).Level.ceilingheight = close30_top
        && close30_level.setup.door_thinkers = []);
      let blaze_close_level = Level.load_by_name wad "E1M1" in
      blaze_close_level.sectors.(1).tag <- 11;
      blaze_close_level.lines.(1) <-
        { blaze_close_level.lines.(1) with Level.special = 116; tag = 11 };
      let blaze_close_start = blaze_close_level.sectors.(1).Level.ceilingheight in
      let blaze_close_used = Level.use_special_line blaze_close_level 0 1 false in
      check "blaze close door starts fast close thinker"
        (blaze_close_used
        &&
        match blaze_close_level.setup.special_events with
        | Level.DoorBlazeClose { tag = 11; source = Some 0 } :: _ -> true
        | _ -> false);
      Level.run_thinkers blaze_close_level;
      check "blaze close door lowers at four times door speed"
        (blaze_close_level.sectors.(1).Level.ceilingheight
         = blaze_close_start - (8 * Fixed.fracunit));
      let switch_blaze_raise_level = Level.load_by_name wad "E1M1" in
      switch_blaze_raise_level.sectors.(1).tag <- 32;
      switch_blaze_raise_level.lines.(1) <-
        { switch_blaze_raise_level.lines.(1) with Level.special = 111; tag = 32 };
      let switch_blaze_raise_used =
        Level.use_special_line switch_blaze_raise_level 0 1 false
      in
      check "switch blaze raise door alias starts fast raise door"
        (switch_blaze_raise_used
        &&
        match
          ( switch_blaze_raise_level.setup.door_thinkers,
            switch_blaze_raise_level.setup.special_events )
        with
        | [ door ], Level.DoorBlazeOpen { tag = 32; source = Some 0 } :: _ ->
            door.Level.door_kind = Level.DoorBlazeRaiseThenClose
            && door.door_speed = 8 * Fixed.fracunit
        | _ -> false);
      let button_blaze_open_level = Level.load_by_name wad "E1M1" in
      button_blaze_open_level.sectors.(1).tag <- 33;
      button_blaze_open_level.lines.(1) <-
        { button_blaze_open_level.lines.(1) with Level.special = 115; tag = 33 };
      let button_blaze_open_used =
        Level.use_special_line button_blaze_open_level 0 1 false
      in
      check "button blaze open door alias starts fast open door"
        (button_blaze_open_used
        &&
        match
          ( button_blaze_open_level.setup.door_thinkers,
            button_blaze_open_level.setup.special_events )
        with
        | [ door ], Level.DoorBlazeOpen { tag = 33; source = Some 0 } :: _ ->
            door.Level.door_kind = Level.DoorBlazeOpenStay
            && door.door_speed = 8 * Fixed.fracunit
        | _ -> false);
      let switch_blaze_close_level = Level.load_by_name wad "E1M1" in
      switch_blaze_close_level.sectors.(1).tag <- 34;
      switch_blaze_close_level.lines.(1) <-
        { switch_blaze_close_level.lines.(1) with Level.special = 113; tag = 34 };
      let switch_blaze_close_used =
        Level.use_special_line switch_blaze_close_level 0 1 false
      in
      check "switch blaze close door alias starts fast close door"
        (switch_blaze_close_used
        &&
        match switch_blaze_close_level.setup.special_events with
        | Level.DoorBlazeClose { tag = 34; source = Some 0 } :: _ -> true
        | _ -> false);
      let button_normal_door_level = Level.load_by_name wad "E1M1" in
      button_normal_door_level.sectors.(1).tag <- 35;
      button_normal_door_level.lines.(1) <-
        { button_normal_door_level.lines.(1) with Level.special = 63; tag = 35 };
      let button_normal_side, _ = button_normal_door_level.lines.(1).Level.sidenum in
      button_normal_door_level.sides.(button_normal_side).midtexture <- "SW1BROWN";
      let button_normal_used =
        Level.use_special_line button_normal_door_level 0 1 false
      in
      check "button normal raise door alias starts raise door"
        (button_normal_used
        && button_normal_door_level.lines.(1).Level.special = 63
        && button_normal_door_level.sides.(button_normal_side).Level.midtexture
           = "SW2BROWN"
        && List.length button_normal_door_level.setup.button_thinkers = 1
        &&
        match
          ( button_normal_door_level.setup.door_thinkers,
            button_normal_door_level.setup.special_events )
        with
        | [ door ], Level.DoorOpen { tag = 35; source = Some 0 } :: _ ->
            door.Level.door_kind = Level.DoorRaiseThenClose
        | _ -> false);
      (match button_normal_door_level.setup.button_thinkers with
      | [ button ] -> button.Level.button_timer <- 1
      | _ -> ());
      Level.run_thinkers button_normal_door_level;
      check "button switch texture restores after button timer"
        (button_normal_door_level.sides.(button_normal_side).Level.midtexture
         = "SW1BROWN"
        && button_normal_door_level.setup.button_thinkers = []);
      let button_open_door_level = Level.load_by_name wad "E1M1" in
      button_open_door_level.sectors.(1).tag <- 36;
      button_open_door_level.lines.(1) <-
        { button_open_door_level.lines.(1) with Level.special = 61; tag = 36 };
      let button_open_used =
        Level.use_special_line button_open_door_level 0 1 false
      in
      check "button open door alias starts open-stay door"
        (button_open_used
        &&
        match
          (button_open_door_level.setup.door_thinkers, button_open_door_level.setup.special_events)
        with
        | [ door ], Level.DoorOpen { tag = 36; source = Some 0 } :: _ ->
            door.Level.door_kind = Level.DoorOpenStay
        | _ -> false);
      let timed_close_level = Level.load_by_name wad "E1M1" in
      timed_close_level.setup.door_thinkers <- [];
      timed_close_level.sectors.(1).special <- 10;
      Level.spawn_sector_specials timed_close_level;
      check "sector special 10 spawns close-in-30 door thinker"
        (timed_close_level.sectors.(1).Level.special = 0
        &&
        match timed_close_level.setup.door_thinkers with
        | [ door ] ->
            door.Level.door_kind = Level.DoorRaiseThenClose
            && door.door_direction = 0
            && door.door_topcountdown = 30 * 35
        | _ -> false);
      (match timed_close_level.setup.door_thinkers with
      | [ door ] -> door.Level.door_topcountdown <- 1
      | _ -> ());
      Level.run_thinkers timed_close_level;
      check "sector special 10 starts closing after countdown"
        (match timed_close_level.setup.door_thinkers with
        | [ door ] -> door.Level.door_direction = -1
        | _ -> false);
      Level.run_thinkers timed_close_level;
      check "sector special 10 door lowers at normal speed"
        (timed_close_level.sectors.(1).Level.ceilingheight
         = 94 * Fixed.fracunit);
      let timed_raise_level = Level.load_by_name wad "E1M1" in
      timed_raise_level.setup.door_thinkers <- [];
      timed_raise_level.sectors.(1).special <- 14;
      timed_raise_level.sectors.(1).ceilingheight <- 24 * Fixed.fracunit;
      Level.spawn_sector_specials timed_raise_level;
      check "sector special 14 spawns raise-in-5-mins door thinker"
        (timed_raise_level.sectors.(1).Level.special = 0
        &&
        match timed_raise_level.setup.door_thinkers with
        | [ door ] ->
            door.Level.door_kind = Level.DoorRaiseIn5MinsKind
            && door.door_direction = 2
            && door.door_topcountdown = 5 * 60 * 35
        | _ -> false);
      (match timed_raise_level.setup.door_thinkers with
      | [ door ] -> door.Level.door_topcountdown <- 1
      | _ -> ());
      Level.run_thinkers timed_raise_level;
      check "sector special 14 starts opening after countdown"
        (match timed_raise_level.setup.door_thinkers with
        | [ door ] ->
            door.Level.door_kind = Level.DoorRaiseThenClose
            && door.door_direction = 1
        | _ -> false);
      Level.run_thinkers timed_raise_level;
      check "sector special 14 door raises at normal speed"
        (timed_raise_level.sectors.(1).Level.ceilingheight
         = 26 * Fixed.fracunit);
      let lower_floor_level = Level.load_by_name wad "E1M1" in
      lower_floor_level.sectors.(1).tag <- 15;
      lower_floor_level.lines.(1) <-
        { lower_floor_level.lines.(1) with Level.special = 38; tag = 15 };
      let lower_start = lower_floor_level.sectors.(1).Level.floorheight in
      let lower_moved, _ =
        Level.try_move lower_floor_level 0 (140 * Fixed.fracunit) (64 * Fixed.fracunit)
      in
      check "lower floor to lowest starts floor thinker"
        (lower_moved && List.length lower_floor_level.setup.floor_thinkers = 1);
      Level.run_thinkers lower_floor_level;
      check "floor thinker lowers floor by floor speed"
        (lower_floor_level.sectors.(1).Level.floorheight
         = lower_start - Fixed.fracunit);
      for _ = 1 to 40 do
        Level.run_thinkers lower_floor_level
      done;
      check "lower floor to lowest stops at neighboring floor"
        (lower_floor_level.sectors.(1).Level.floorheight = 0
        && lower_floor_level.setup.floor_thinkers = []);
      let raise_floor_level = Level.load_by_name wad "E1M1" in
      raise_floor_level.sectors.(1).tag <- 17;
      raise_floor_level.lines.(1) <-
        { raise_floor_level.lines.(1) with Level.special = 5; tag = 17 };
      let raise_floor_start = raise_floor_level.sectors.(1).Level.floorheight in
      let raise_floor_moved, _ =
        Level.try_move raise_floor_level 0 (140 * Fixed.fracunit) (64 * Fixed.fracunit)
      in
      check "raise floor starts floor thinker"
        (raise_floor_moved
        && List.length raise_floor_level.setup.floor_thinkers = 1
        &&
        match raise_floor_level.setup.special_events with
        | Level.FloorRaise { tag = 17; source = Some 0 } :: _ -> true
        | _ -> false);
      Level.run_thinkers raise_floor_level;
      check "raise floor moves at floor speed"
        (raise_floor_level.sectors.(1).Level.floorheight
         = raise_floor_start + Fixed.fracunit);
      for _ = 1 to 80 do
        Level.run_thinkers raise_floor_level
      done;
      check "raise floor stops at lowest surrounding ceiling capped by own ceiling"
        (raise_floor_level.sectors.(1).Level.floorheight = 96 * Fixed.fracunit
        && raise_floor_level.setup.floor_thinkers = []);
      let crush_floor_level = Level.load_by_name wad "E1M1" in
      crush_floor_level.sectors.(1).tag <- 23;
      crush_floor_level.lines.(1) <-
        { crush_floor_level.lines.(1) with Level.special = 56; tag = 23 };
      Level.move_thing crush_floor_level 1 (112 * Fixed.fracunit) (64 * Fixed.fracunit);
      let crushed = crush_floor_level.setup.mobjs.(1) in
      Level.unset_thing_position crush_floor_level 1;
      crushed.sector <- 1;
      crushed.floorz <- crush_floor_level.sectors.(1).floorheight;
      crushed.ceilingz <- crush_floor_level.sectors.(1).ceilingheight;
      crushed.z <- crushed.floorz;
      Level.set_thing_position crush_floor_level 1;
      Level.unset_thing_position crush_floor_level 1;
      crushed.sector <- 1;
      crush_floor_level.sectors.(1).thinglist <-
        crushed.index :: crush_floor_level.sectors.(1).thinglist;
      let crush_start_health = crushed.health in
      let crush_start_mobjs = Array.length crush_floor_level.setup.mobjs in
      let crush_used = Level.use_special_line crush_floor_level 0 1 false in
      check "raise floor crush starts crushing floor thinker"
        (crush_used
        && List.length crush_floor_level.setup.floor_thinkers = 1
        &&
        match crush_floor_level.setup.special_events with
        | Level.FloorRaiseCrush { tag = 23; source = Some 0 } :: _ -> true
        | _ -> false);
      for _ = 1 to 24 do
        Level.run_thinkers crush_floor_level
      done;
      check "raise floor crush damages blocking shootable thing"
        (crushed.health < crush_start_health
        && crush_floor_level.sectors.(1).Level.floorheight < 88 * Fixed.fracunit);
      check "raise floor crush spawns Doom blood spray"
        (Array.exists
           (fun (blood : Level.mobj) ->
             blood.index >= crush_start_mobjs
             && blood.info.name = "MT_BLOOD"
             && blood.x = crushed.x && blood.y = crushed.y)
           crush_floor_level.setup.mobjs);
      let nearest_floor_level = Level.load_by_name wad "E1M1" in
      nearest_floor_level.sectors.(0).floorheight <- 64 * Fixed.fracunit;
      nearest_floor_level.sectors.(1).tag <- 21;
      nearest_floor_level.lines.(1) <-
        { nearest_floor_level.lines.(1) with Level.special = 119; tag = 21 };
      let nearest_moved = Level.use_special_line nearest_floor_level 0 1 false in
      check "raise floor to nearest starts floor thinker"
        (nearest_moved
        && List.length nearest_floor_level.setup.floor_thinkers = 1
        &&
        match nearest_floor_level.setup.special_events with
        | Level.FloorRaiseToNearest { tag = 21; source = Some 0 } :: _ -> true
        | _ -> false);
      for _ = 1 to 50 do
        Level.run_thinkers nearest_floor_level
      done;
      check "raise floor to nearest stops at next higher neighboring floor"
        (nearest_floor_level.sectors.(1).Level.floorheight = 64 * Fixed.fracunit
        && nearest_floor_level.setup.floor_thinkers = []);
      let switch_nearest_level = Level.load_by_name wad "E1M1" in
      switch_nearest_level.sectors.(0).floorheight <- 64 * Fixed.fracunit;
      switch_nearest_level.sectors.(1).tag <- 26;
      switch_nearest_level.lines.(1) <-
        { switch_nearest_level.lines.(1) with Level.special = 18; tag = 26 };
      let switch_nearest_used =
        Level.use_special_line switch_nearest_level 0 1 false
      in
      check "switch raise-to-nearest floor alias starts floor thinker"
        (switch_nearest_used
        &&
        match
          ( switch_nearest_level.setup.floor_thinkers,
            switch_nearest_level.setup.special_events )
        with
        | [ floor ], Level.FloorRaiseToNearest { tag = 26; source = Some 0 } :: _
          ->
            floor.Level.floor_kind = Level.FloorRaiseToNearestKind
        | _ -> false);
      let repeat_nearest_level = Level.load_by_name wad "E1M1" in
      repeat_nearest_level.sectors.(0).floorheight <- 64 * Fixed.fracunit;
      repeat_nearest_level.sectors.(1).tag <- 27;
      repeat_nearest_level.lines.(1) <-
        { repeat_nearest_level.lines.(1) with Level.special = 69; tag = 27 };
      let repeat_nearest_used =
        Level.use_special_line repeat_nearest_level 0 1 false
      in
      check "repeatable switch raise-to-nearest floor alias starts floor thinker"
        (repeat_nearest_used
        &&
        match repeat_nearest_level.setup.special_events with
        | Level.FloorRaiseToNearest { tag = 27; source = Some 0 } :: _ -> true
        | _ -> false);
      let turbo_raise_level = Level.load_by_name wad "E1M1" in
      turbo_raise_level.sectors.(0).floorheight <- 64 * Fixed.fracunit;
      turbo_raise_level.sectors.(1).tag <- 22;
      turbo_raise_level.lines.(1) <-
        { turbo_raise_level.lines.(1) with Level.special = 130; tag = 22 };
      let turbo_raise_moved = Level.use_special_line turbo_raise_level 0 1 false in
      check "turbo raise floor starts fast nearest-floor thinker"
        (turbo_raise_moved
        && List.length turbo_raise_level.setup.floor_thinkers = 1
        &&
        match turbo_raise_level.setup.special_events with
        | Level.FloorRaiseTurbo { tag = 22; source = Some 0 } :: _ -> true
        | _ -> false);
      Level.run_thinkers turbo_raise_level;
      check "turbo raise floor moves at four times floor speed"
        (turbo_raise_level.sectors.(1).Level.floorheight = 28 * Fixed.fracunit);
      for _ = 1 to 16 do
        Level.run_thinkers turbo_raise_level
      done;
      check "turbo raise floor stops at next higher neighboring floor"
        (turbo_raise_level.sectors.(1).Level.floorheight = 64 * Fixed.fracunit
        && turbo_raise_level.setup.floor_thinkers = []);
      let switch_turbo_raise_level = Level.load_by_name wad "E1M1" in
      switch_turbo_raise_level.sectors.(0).floorheight <- 64 * Fixed.fracunit;
      switch_turbo_raise_level.sectors.(1).tag <- 32;
      switch_turbo_raise_level.lines.(1) <-
        { switch_turbo_raise_level.lines.(1) with Level.special = 131; tag = 32 };
      let switch_turbo_raise_used =
        Level.use_special_line switch_turbo_raise_level 0 1 false
      in
      check "switch turbo raise floor alias starts fast floor thinker"
        (switch_turbo_raise_used
        &&
        match
          ( switch_turbo_raise_level.setup.floor_thinkers,
            switch_turbo_raise_level.setup.special_events )
        with
        | [ floor ], Level.FloorRaiseTurbo { tag = 32; source = Some 0 } :: _ ->
            floor.Level.floor_kind = Level.FloorRaiseTurboKind
            && floor.floor_speed = 4 * Fixed.fracunit
        | _ -> false);
      let button_turbo_raise_level = Level.load_by_name wad "E1M1" in
      button_turbo_raise_level.sectors.(0).floorheight <- 64 * Fixed.fracunit;
      button_turbo_raise_level.sectors.(1).tag <- 34;
      button_turbo_raise_level.lines.(1) <-
        { button_turbo_raise_level.lines.(1) with Level.special = 132; tag = 34 };
      let button_turbo_raise_used =
        Level.use_special_line button_turbo_raise_level 0 1 false
      in
      check "button turbo raise floor alias starts fast floor thinker"
        (button_turbo_raise_used
        &&
        match
          ( button_turbo_raise_level.setup.floor_thinkers,
            button_turbo_raise_level.setup.special_events )
        with
        | [ floor ], Level.FloorRaiseTurbo { tag = 34; source = Some 0 } :: _ ->
            floor.Level.floor_kind = Level.FloorRaiseTurboKind
            && floor.floor_speed = 4 * Fixed.fracunit
        | _ -> false);
      let turbo_floor_level = Level.load_by_name wad "E1M1" in
      turbo_floor_level.sectors.(1).tag <- 18;
      turbo_floor_level.lines.(1) <-
        { turbo_floor_level.lines.(1) with Level.special = 36; tag = 18 };
      let turbo_moved, _ =
        Level.try_move turbo_floor_level 0 (140 * Fixed.fracunit) (64 * Fixed.fracunit)
      in
      check "turbo lower floor starts fast floor thinker"
        (turbo_moved
        && List.length turbo_floor_level.setup.floor_thinkers = 1
        &&
        match turbo_floor_level.setup.special_events with
        | Level.FloorTurboLower { tag = 18; source = Some 0 } :: _ -> true
        | _ -> false);
      Level.run_thinkers turbo_floor_level;
      check "turbo lower floor moves at four times floor speed"
        (turbo_floor_level.sectors.(1).Level.floorheight = 20 * Fixed.fracunit);
      for _ = 1 to 8 do
        Level.run_thinkers turbo_floor_level
      done;
      check "turbo lower floor stops eight units above surrounding highest floor"
        (turbo_floor_level.sectors.(1).Level.floorheight = 8 * Fixed.fracunit
        && turbo_floor_level.setup.floor_thinkers = []);
      let switch_turbo_floor_level = Level.load_by_name wad "E1M1" in
      switch_turbo_floor_level.sectors.(1).tag <- 28;
      switch_turbo_floor_level.lines.(1) <-
        { switch_turbo_floor_level.lines.(1) with Level.special = 71; tag = 28 };
      let switch_turbo_used =
        Level.use_special_line switch_turbo_floor_level 0 1 false
      in
      check "switch turbo lower floor alias starts fast floor thinker"
        (switch_turbo_used
        &&
        match
          ( switch_turbo_floor_level.setup.floor_thinkers,
            switch_turbo_floor_level.setup.special_events )
        with
        | [ floor ], Level.FloorTurboLower { tag = 28; source = Some 0 } :: _ ->
            floor.Level.floor_kind = Level.FloorTurboLowerKind
            && floor.floor_speed = 4 * Fixed.fracunit
        | _ -> false);
      let repeat_turbo_floor_level = Level.load_by_name wad "E1M1" in
      repeat_turbo_floor_level.sectors.(1).tag <- 29;
      repeat_turbo_floor_level.lines.(1) <-
        { repeat_turbo_floor_level.lines.(1) with Level.special = 70; tag = 29 };
      let repeat_turbo_used =
        Level.use_special_line repeat_turbo_floor_level 0 1 false
      in
      check "repeatable switch turbo lower floor alias records turbo event"
        (repeat_turbo_used
        &&
        match repeat_turbo_floor_level.setup.special_events with
        | Level.FloorTurboLower { tag = 29; source = Some 0 } :: _ -> true
        | _ -> false);
      let switch_raise_floor_level = Level.load_by_name wad "E1M1" in
      switch_raise_floor_level.sectors.(1).tag <- 30;
      switch_raise_floor_level.lines.(1) <-
        { switch_raise_floor_level.lines.(1) with Level.special = 101; tag = 30 };
      let switch_raise_floor_used =
        Level.use_special_line switch_raise_floor_level 0 1 false
      in
      check "switch raise floor alias starts floor thinker"
        (switch_raise_floor_used
        &&
        match switch_raise_floor_level.setup.special_events with
        | Level.FloorRaise { tag = 30; source = Some 0 } :: _ -> true
        | _ -> false);
      let button_raise_floor_level = Level.load_by_name wad "E1M1" in
      button_raise_floor_level.sectors.(1).tag <- 33;
      button_raise_floor_level.lines.(1) <-
        { button_raise_floor_level.lines.(1) with Level.special = 64; tag = 33 };
      let button_raise_floor_used =
        Level.use_special_line button_raise_floor_level 0 1 false
      in
      check "button raise floor alias records floor raise"
        (button_raise_floor_used
        &&
        match button_raise_floor_level.setup.special_events with
        | Level.FloorRaise { tag = 33; source = Some 0 } :: _ -> true
        | _ -> false);
      let switch_lower_floor_level = Level.load_by_name wad "E1M1" in
      switch_lower_floor_level.sectors.(1).tag <- 31;
      switch_lower_floor_level.lines.(1) <-
        { switch_lower_floor_level.lines.(1) with Level.special = 102; tag = 31 };
      let switch_lower_floor_used =
        Level.use_special_line switch_lower_floor_level 0 1 false
      in
      check "switch lower floor alias starts floor thinker"
        (switch_lower_floor_used
        &&
        match switch_lower_floor_level.setup.special_events with
        | Level.FloorLower { tag = 31; source = Some 0 } :: _ -> true
        | _ -> false);
      let lower_change_level = Level.load_by_name wad "E1M1" in
      lower_change_level.sectors.(0).floorpic <- "NUKAGE1";
      lower_change_level.sectors.(0).special <- 7;
      lower_change_level.sectors.(1).tag <- 24;
      lower_change_level.lines.(1) <-
        { lower_change_level.lines.(1) with Level.special = 37; tag = 24 };
      let lower_change_moved, _ =
        Level.try_move lower_change_level 0 (140 * Fixed.fracunit) (64 * Fixed.fracunit)
      in
      check "lower and change starts floor thinker"
        (lower_change_moved
        && List.length lower_change_level.setup.floor_thinkers = 1
        &&
        match lower_change_level.setup.special_events with
        | Level.FloorLowerAndChange { tag = 24; source = Some 0 } :: _ -> true
        | _ -> false);
      for _ = 1 to 32 do
        Level.run_thinkers lower_change_level
      done;
      check "lower and change adopts destination neighboring floor metadata"
        (lower_change_level.sectors.(1).Level.floorheight = 0
        && lower_change_level.sectors.(1).floorpic = "NUKAGE1"
        && lower_change_level.sectors.(1).special = 7
        && lower_change_level.setup.floor_thinkers = []);
      let raise_24_level = Level.load_by_name wad "E1M1" in
      raise_24_level.sectors.(1).tag <- 19;
      raise_24_level.lines.(1) <-
        { raise_24_level.lines.(1) with Level.special = 58; tag = 19 };
      let raise_24_start = raise_24_level.sectors.(1).Level.floorheight in
      let raise_24_moved, _ =
        Level.try_move raise_24_level 0 (140 * Fixed.fracunit) (64 * Fixed.fracunit)
      in
      check "raise floor 24 starts fixed-height floor thinker"
        (raise_24_moved
        && List.length raise_24_level.setup.floor_thinkers = 1
        &&
        match raise_24_level.setup.special_events with
        | Level.FloorRaiseBy24 { tag = 19; source = Some 0 } :: _ -> true
        | _ -> false);
      for _ = 1 to 32 do
        Level.run_thinkers raise_24_level
      done;
      check "raise floor 24 stops exactly 24 units higher"
        (raise_24_level.sectors.(1).Level.floorheight
         = raise_24_start + (24 * Fixed.fracunit)
        && raise_24_level.setup.floor_thinkers = []);
      let raise_24_change_level = Level.load_by_name wad "E1M1" in
      raise_24_change_level.sectors.(0).floorpic <- "BLOOD1";
      raise_24_change_level.sectors.(0).special <- 5;
      raise_24_change_level.sectors.(1).tag <- 25;
      raise_24_change_level.lines.(1) <-
        { raise_24_change_level.lines.(1) with Level.special = 59; tag = 25 };
      let raise_24_change_start =
        raise_24_change_level.sectors.(1).Level.floorheight
      in
      let raise_24_change_moved, _ =
        Level.try_move raise_24_change_level 0 (140 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "raise floor 24 and change applies front sector metadata"
        (raise_24_change_moved
        && raise_24_change_level.sectors.(1).floorpic = "BLOOD1"
        && raise_24_change_level.sectors.(1).special = 5
        &&
        match raise_24_change_level.setup.special_events with
        | Level.FloorRaiseBy24AndChange { tag = 25; source = Some 0 } :: _ ->
            true
        | _ -> false);
      for _ = 1 to 32 do
        Level.run_thinkers raise_24_change_level
      done;
      check "raise floor 24 and change stops exactly 24 units higher"
        (raise_24_change_level.sectors.(1).Level.floorheight
         = raise_24_change_start + (24 * Fixed.fracunit)
        && raise_24_change_level.setup.floor_thinkers = []);
      let raise_512_level = Level.load_by_name wad "E1M1" in
      raise_512_level.sectors.(1).tag <- 20;
      raise_512_level.lines.(1) <-
        { raise_512_level.lines.(1) with Level.special = 140; tag = 20 };
      let raise_512_start = raise_512_level.sectors.(1).Level.floorheight in
      let raise_512_used = Level.use_special_line raise_512_level 0 1 false in
      check "raise floor 512 starts fixed-height floor thinker"
        (raise_512_used
        && List.length raise_512_level.setup.floor_thinkers = 1
        &&
        match raise_512_level.setup.special_events with
        | Level.FloorRaiseBy512 { tag = 20; source = Some 0 } :: _ -> true
        | _ -> false);
      for _ = 1 to 520 do
        Level.run_thinkers raise_512_level
      done;
      check "raise floor 512 stops exactly 512 units higher"
        (raise_512_level.sectors.(1).Level.floorheight
         = raise_512_start + (512 * Fixed.fracunit)
        && raise_512_level.setup.floor_thinkers = []);
      let raise_texture_level = Level.load_by_name wad "E1M1" in
      raise_texture_level.sectors.(1).tag <- 16;
      raise_texture_level.lines.(1) <-
        { raise_texture_level.lines.(1) with Level.special = 30; tag = 16 };
      raise_texture_level.sides.(1) <-
        { raise_texture_level.sides.(1) with Level.bottomtexture = "LOWTEX" };
      Hashtbl.replace raise_texture_level.texture_heights "LOWTEX"
        (16 * Fixed.fracunit);
      let raise_start = raise_texture_level.sectors.(1).Level.floorheight in
      let raise_moved, _ =
        Level.try_move raise_texture_level 0 (140 * Fixed.fracunit) (64 * Fixed.fracunit)
      in
      check "raise to texture starts floor thinker"
        (raise_moved && List.length raise_texture_level.setup.floor_thinkers = 1);
      Level.run_thinkers raise_texture_level;
      check "floor thinker raises floor by floor speed"
        (raise_texture_level.sectors.(1).Level.floorheight
         = raise_start + Fixed.fracunit);
      for _ = 1 to 80 do
        Level.run_thinkers raise_texture_level
      done;
      check "raise to texture uses the shortest neighboring bottom texture"
        (raise_texture_level.sectors.(1).Level.floorheight
         = raise_start + (16 * Fixed.fracunit)
        && raise_texture_level.setup.floor_thinkers = []);
      let stairs_level = Level.load_by_name wad "E1M1" in
      stairs_level.sectors.(1).tag <- 41;
      stairs_level.lines.(1) <-
        { stairs_level.lines.(1) with Level.special = 7; tag = 41 };
      let stairs_start = stairs_level.sectors.(1).Level.floorheight in
      let stairs_used = Level.use_special_line stairs_level 0 1 false in
      check "build stairs 8 starts stair floor thinker"
        (stairs_used
        && List.length stairs_level.setup.floor_thinkers = 1
        &&
        match stairs_level.setup.special_events with
        | Level.StairsBuild { tag = 41; step = 8; source = Some 0 } :: _ ->
            true
        | _ -> false);
      Level.run_thinkers stairs_level;
      check "build stairs 8 moves at quarter floor speed"
        (stairs_level.sectors.(1).Level.floorheight
         = stairs_start + (Fixed.fracunit / 4));
      for _ = 1 to 40 do
        Level.run_thinkers stairs_level
      done;
      check "build stairs 8 stops exactly one stair step higher"
        (stairs_level.sectors.(1).Level.floorheight
         = stairs_start + (8 * Fixed.fracunit)
        && stairs_level.setup.floor_thinkers = []);
      let turbo_stairs_level = Level.load_by_name wad "E1M1" in
      turbo_stairs_level.sectors.(1).tag <- 42;
      turbo_stairs_level.lines.(1) <-
        { turbo_stairs_level.lines.(1) with Level.special = 127; tag = 42 };
      let turbo_stairs_start =
        turbo_stairs_level.sectors.(1).Level.floorheight
      in
      let turbo_stairs_used =
        Level.use_special_line turbo_stairs_level 0 1 false
      in
      check "turbo build stairs starts stair floor thinker"
        (turbo_stairs_used
        && List.length turbo_stairs_level.setup.floor_thinkers = 1
        &&
        match turbo_stairs_level.setup.special_events with
        | Level.StairsBuild { tag = 42; step = 16; source = Some 0 } :: _ ->
            true
        | _ -> false);
      Level.run_thinkers turbo_stairs_level;
      check "turbo build stairs moves at four times floor speed"
        (turbo_stairs_level.sectors.(1).Level.floorheight
         = turbo_stairs_start + (4 * Fixed.fracunit));
      for _ = 1 to 8 do
        Level.run_thinkers turbo_stairs_level
      done;
      check "turbo build stairs stops exactly sixteen units higher"
        (turbo_stairs_level.sectors.(1).Level.floorheight
         = turbo_stairs_start + (16 * Fixed.fracunit)
        && turbo_stairs_level.setup.floor_thinkers = []);
      with_temp_file "doomport-donut.wad" donut_wad_bytes (fun donut_path ->
          let donut_wad = Wad.init_file donut_path in
          let donut_level = Level.load_by_name donut_wad "E1M1" in
          let donut_used = Level.use_special_line donut_level 0 2 false in
          check "donut special starts center and ring floor thinkers"
            (donut_used
            && List.length donut_level.setup.floor_thinkers = 2
            &&
            match donut_level.setup.special_events with
            | Level.DonutChange { tag = 50; source = Some 0 } :: _ -> true
            | _ -> false);
          Level.run_thinkers donut_level;
          check "donut movers use half floor speed in opposite directions"
            (donut_level.sectors.(0).Level.floorheight
             = 64 * Fixed.fracunit - (Fixed.fracunit / 2)
            && donut_level.sectors.(1).Level.floorheight = Fixed.fracunit / 2);
          for _ = 1 to 140 do
            Level.run_thinkers donut_level
          done;
          check "donut center lowers and ring rises to model sector"
            (donut_level.sectors.(0).Level.floorheight = 24 * Fixed.fracunit
            && donut_level.sectors.(1).Level.floorheight = 24 * Fixed.fracunit
            && donut_level.sectors.(1).floorpic = "NUKAGE1"
            && donut_level.sectors.(1).special = 0
            && donut_level.setup.floor_thinkers = []));
      let lower_ceiling_level = Level.load_by_name wad "E1M1" in
      lower_ceiling_level.sectors.(1).tag <- 26;
      lower_ceiling_level.lines.(1) <-
        { lower_ceiling_level.lines.(1) with Level.special = 43; tag = 26 };
      let lower_ceiling_start =
        lower_ceiling_level.sectors.(1).Level.ceilingheight
      in
      let lower_ceiling_used =
        Level.use_special_line lower_ceiling_level 0 1 false
      in
      check "lower ceiling to floor starts ceiling thinker"
        (lower_ceiling_used
        && List.length lower_ceiling_level.setup.ceiling_thinkers = 1
        &&
        match lower_ceiling_level.setup.special_events with
        | Level.CeilingLowerToFloor { tag = 26; source = Some 0 } :: _ -> true
        | _ -> false);
      Level.run_thinkers lower_ceiling_level;
      check "ceiling thinker lowers ceiling by ceiling speed"
        (lower_ceiling_level.sectors.(1).Level.ceilingheight
         = lower_ceiling_start - Fixed.fracunit);
      for _ = 1 to 120 do
        Level.run_thinkers lower_ceiling_level
      done;
      check "lower ceiling to floor stops at sector floor"
        (lower_ceiling_level.sectors.(1).Level.ceilingheight
         = lower_ceiling_level.sectors.(1).Level.floorheight
        && lower_ceiling_level.setup.ceiling_thinkers = []);
      let raise_ceiling_level = Level.load_by_name wad "E1M1" in
      raise_ceiling_level.sectors.(0).ceilingheight <- 160 * Fixed.fracunit;
      raise_ceiling_level.sectors.(1).ceilingheight <- 96 * Fixed.fracunit;
      raise_ceiling_level.sectors.(1).tag <- 27;
      raise_ceiling_level.lines.(1) <-
        { raise_ceiling_level.lines.(1) with Level.special = 40; tag = 27 };
      let raise_ceiling_start =
        raise_ceiling_level.sectors.(1).Level.ceilingheight
      in
      let raise_ceiling_moved, _ =
        Level.try_move raise_ceiling_level 0 (140 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "raise ceiling lower floor starts both thinkers"
        (raise_ceiling_moved
        && List.length raise_ceiling_level.setup.ceiling_thinkers = 1
        && List.length raise_ceiling_level.setup.floor_thinkers = 1
        &&
        match raise_ceiling_level.setup.special_events with
        | Level.CeilingRaiseToHighest { tag = 27; source = Some 0 } :: _ -> true
        | _ -> false);
      Level.run_thinkers raise_ceiling_level;
      check "raise ceiling to highest moves by ceiling speed"
        (raise_ceiling_level.sectors.(1).Level.ceilingheight
         = raise_ceiling_start + Fixed.fracunit);
      for _ = 1 to 80 do
        Level.run_thinkers raise_ceiling_level
      done;
      check "raise ceiling to highest stops at neighboring ceiling"
        (raise_ceiling_level.sectors.(1).Level.ceilingheight
         = 160 * Fixed.fracunit
        && raise_ceiling_level.setup.ceiling_thinkers = []);
      let fast_crush_level = Level.load_by_name wad "E1M1" in
      fast_crush_level.sectors.(1).tag <- 28;
      fast_crush_level.lines.(1) <-
        { fast_crush_level.lines.(1) with Level.special = 77; tag = 28 };
      let fast_start = fast_crush_level.sectors.(1).Level.ceilingheight in
      let fast_moved, _ =
        Level.try_move fast_crush_level 0 (140 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "fast ceiling crush and raise starts ceiling thinker"
        (fast_moved
        && List.length fast_crush_level.setup.ceiling_thinkers = 1
        &&
        match fast_crush_level.setup.special_events with
        | Level.CeilingFastCrushAndRaise { tag = 28; source = Some 0 } :: _ ->
            true
        | _ -> false);
      Level.run_thinkers fast_crush_level;
      check "fast ceiling crush moves at twice ceiling speed"
        (fast_crush_level.sectors.(1).Level.ceilingheight
         = fast_start - (2 * Fixed.fracunit));
      let crush_raise_level = Level.load_by_name wad "E1M1" in
      crush_raise_level.sectors.(1).tag <- 29;
      crush_raise_level.lines.(1) <-
        { crush_raise_level.lines.(1) with Level.special = 49; tag = 29 };
      let crush_raise_used = Level.use_special_line crush_raise_level 0 1 false in
      check "ceiling crush and raise starts switch ceiling thinker"
        (crush_raise_used
        && List.length crush_raise_level.setup.ceiling_thinkers = 1
        &&
        match crush_raise_level.setup.special_events with
        | Level.CeilingCrushAndRaise { tag = 29; source = Some 0 } :: _ -> true
        | _ -> false);
      for _ = 1 to 80 do
        Level.run_thinkers crush_raise_level
      done;
      check "ceiling crush and raise reverses upward after bottom"
        (match crush_raise_level.setup.ceiling_thinkers with
        | ceiling :: _ ->
            ceiling.Level.ceiling_direction = 1
            && crush_raise_level.sectors.(1).Level.ceilingheight
               > crush_raise_level.sectors.(1).Level.floorheight
                 + (8 * Fixed.fracunit)
        | _ -> false);
      let lower_crush_level = Level.load_by_name wad "E1M1" in
      lower_crush_level.sectors.(1).tag <- 30;
      lower_crush_level.lines.(1) <-
        { lower_crush_level.lines.(1) with Level.special = 72; tag = 30 };
      Level.move_thing lower_crush_level 1 (112 * Fixed.fracunit) (64 * Fixed.fracunit);
      let ceiling_crushed = lower_crush_level.setup.mobjs.(1) in
      ceiling_crushed.tics <- -1;
      Level.unset_thing_position lower_crush_level 1;
      ceiling_crushed.sector <- 1;
      ceiling_crushed.floorz <- lower_crush_level.sectors.(1).floorheight;
      ceiling_crushed.ceilingz <- lower_crush_level.sectors.(1).ceilingheight;
      ceiling_crushed.z <- ceiling_crushed.floorz;
      Level.set_thing_position lower_crush_level 1;
      Level.unset_thing_position lower_crush_level 1;
      ceiling_crushed.sector <- 1;
      lower_crush_level.sectors.(1).thinglist <-
        ceiling_crushed.index :: lower_crush_level.sectors.(1).thinglist;
      let ceiling_crush_start_health = ceiling_crushed.health in
      let lower_crush_moved, _ =
        Level.try_move lower_crush_level 0 (140 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "lower and crush starts crushing ceiling thinker"
        (lower_crush_moved
        && List.length lower_crush_level.setup.ceiling_thinkers = 1
        &&
        match lower_crush_level.setup.special_events with
        | Level.CeilingLowerAndCrush { tag = 30; source = Some 0 } :: _ -> true
        | _ -> false);
      for _ = 1 to 48 do
        Level.run_thinkers lower_crush_level
      done;
      check "lower and crush damages blocking shootable thing"
        (ceiling_crushed.health < ceiling_crush_start_health);
      let stop_crush_level = Level.load_by_name wad "E1M1" in
      stop_crush_level.sectors.(1).tag <- 31;
      stop_crush_level.lines.(1) <-
        { stop_crush_level.lines.(1) with Level.special = 73; tag = 31 };
      let stop_crush_moved, _ =
        Level.try_move stop_crush_level 0 (140 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "retriggered ceiling crush and raise starts thinker"
        (stop_crush_moved
        && List.length stop_crush_level.setup.ceiling_thinkers = 1);
      Level.run_thinkers stop_crush_level;
      stop_crush_level.lines.(1) <-
        { stop_crush_level.lines.(1) with Level.special = 74; tag = 31 };
      let stopped = Level.use_special_line stop_crush_level 0 1 false in
      let stasis_height = stop_crush_level.sectors.(1).Level.ceilingheight in
      Level.run_thinkers stop_crush_level;
      check "ceiling crush stop puts active ceiling in stasis"
        (stopped
        && stop_crush_level.sectors.(1).Level.ceilingheight = stasis_height
        &&
        match stop_crush_level.setup.ceiling_thinkers with
        | ceiling :: _ -> ceiling.Level.ceiling_direction = 0
        | _ -> false);
      let plat_level = Level.load_by_name wad "E1M1" in
      plat_level.sectors.(1).tag <- 32;
      plat_level.lines.(1) <-
        { plat_level.lines.(1) with Level.special = 21; tag = 32 };
      let plat_start = plat_level.sectors.(1).Level.floorheight in
      let plat_used = Level.use_special_line plat_level 0 1 false in
      check "down wait up stay starts platform thinker"
        (plat_used
        && List.length plat_level.setup.plat_thinkers = 1
        &&
        match plat_level.setup.special_events with
        | Level.PlatDownWaitUpStay { tag = 32; source = Some 0 } :: _ -> true
        | _ -> false);
      Level.run_thinkers plat_level;
      check "platform lowers at four times plat speed"
        (plat_level.sectors.(1).Level.floorheight
         = plat_start - (4 * Fixed.fracunit));
      for _ = 1 to 16 do
        Level.run_thinkers plat_level
      done;
      check "platform waits at lowest surrounding floor"
        (plat_level.sectors.(1).Level.floorheight = 0
        &&
        match plat_level.setup.plat_thinkers with
        | plat :: _ -> plat.Level.plat_status = Level.PlatWaiting
        | _ -> false);
      for _ = 1 to 94 do
        Level.run_thinkers plat_level
      done;
      check "platform resumes upward after wait"
        (match plat_level.setup.plat_thinkers with
        | plat :: _ -> plat.Level.plat_status = Level.PlatUp
        | _ -> false);
      for _ = 1 to 8 do
        Level.run_thinkers plat_level
      done;
      check "down wait up stay removes platform at original height"
        (plat_level.sectors.(1).Level.floorheight = plat_start
        && plat_level.setup.plat_thinkers = []);
      let blaze_plat_level = Level.load_by_name wad "E1M1" in
      blaze_plat_level.sectors.(1).tag <- 33;
      blaze_plat_level.lines.(1) <-
        { blaze_plat_level.lines.(1) with Level.special = 121; tag = 33 };
      let blaze_plat_start = blaze_plat_level.sectors.(1).Level.floorheight in
      let blaze_plat_moved, _ =
        Level.try_move blaze_plat_level 0 (140 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "blazing platform down wait up stay starts thinker"
        (blaze_plat_moved
        && List.length blaze_plat_level.setup.plat_thinkers = 1
        &&
        match blaze_plat_level.setup.special_events with
        | Level.PlatBlazeDownWaitUpStay { tag = 33; source = Some 0 } :: _ ->
            true
        | _ -> false);
      Level.run_thinkers blaze_plat_level;
      check "blazing platform lowers at eight times plat speed"
        (blaze_plat_level.sectors.(1).Level.floorheight
         = blaze_plat_start - (8 * Fixed.fracunit));
      let plat_change_level = Level.load_by_name wad "E1M1" in
      plat_change_level.sectors.(0).floorpic <- "SLIME16";
      plat_change_level.sectors.(1).tag <- 34;
      plat_change_level.lines.(1) <-
        { plat_change_level.lines.(1) with Level.special = 15; tag = 34 };
      let plat_change_start = plat_change_level.sectors.(1).Level.floorheight in
      let plat_change_used = Level.use_special_line plat_change_level 0 1 false in
      check "raise and change starts platform thinker and copies floor flat"
        (plat_change_used
        && plat_change_level.sectors.(1).floorpic = "SLIME16"
        &&
        match plat_change_level.setup.special_events with
        | Level.PlatRaiseAndChange { tag = 34; amount = 24; source = Some 0 }
          :: _ ->
            true
        | _ -> false);
      for _ = 1 to 60 do
        Level.run_thinkers plat_change_level
      done;
      check "raise and change removes at fixed target height"
        (plat_change_level.sectors.(1).Level.floorheight
         = plat_change_start + (24 * Fixed.fracunit)
        && plat_change_level.setup.plat_thinkers = []);
      let nearest_plat_level = Level.load_by_name wad "E1M1" in
      nearest_plat_level.sectors.(0).floorheight <- 64 * Fixed.fracunit;
      nearest_plat_level.sectors.(0).floorpic <- "BLOOD3";
      nearest_plat_level.sectors.(1).special <- 7;
      nearest_plat_level.sectors.(1).tag <- 35;
      nearest_plat_level.lines.(1) <-
        { nearest_plat_level.lines.(1) with Level.special = 20; tag = 35 };
      let nearest_plat_used =
        Level.use_special_line nearest_plat_level 0 1 false
      in
      check "raise to nearest and change starts platform thinker"
        (nearest_plat_used
        && nearest_plat_level.sectors.(1).floorpic = "BLOOD3"
        && nearest_plat_level.sectors.(1).special = 0
        &&
        match nearest_plat_level.setup.special_events with
        | Level.PlatRaiseToNearestAndChange { tag = 35; source = Some 0 } :: _
          ->
            true
        | _ -> false);
      for _ = 1 to 100 do
        Level.run_thinkers nearest_plat_level
      done;
      check "raise to nearest and change removes at next highest floor"
        (nearest_plat_level.sectors.(1).Level.floorheight = 64 * Fixed.fracunit
        && nearest_plat_level.setup.plat_thinkers = []);
      let walk_nearest_plat_level = Level.load_by_name wad "E1M1" in
      walk_nearest_plat_level.sectors.(0).floorheight <- 64 * Fixed.fracunit;
      walk_nearest_plat_level.sectors.(0).floorpic <- "BLOOD2";
      walk_nearest_plat_level.sectors.(1).special <- 5;
      walk_nearest_plat_level.sectors.(1).tag <- 37;
      walk_nearest_plat_level.lines.(1) <-
        { walk_nearest_plat_level.lines.(1) with Level.special = 22; tag = 37 };
      Level.record_line_special walk_nearest_plat_level 1 false 0;
      check "walkover raise to nearest and change starts platform thinker"
        (List.length walk_nearest_plat_level.setup.plat_thinkers = 1
        &&
        match walk_nearest_plat_level.setup.special_events with
        | Level.PlatRaiseToNearestAndChange { tag = 37; source = Some 0 } :: _
          ->
            true
        | _ -> false);
      let perpetual_plat_level = Level.load_by_name wad "E1M1" in
      perpetual_plat_level.sectors.(0).floorheight <- 64 * Fixed.fracunit;
      perpetual_plat_level.sectors.(1).tag <- 36;
      perpetual_plat_level.lines.(1) <-
        { perpetual_plat_level.lines.(1) with Level.special = 53; tag = 36 };
      let perpetual_moved =
        Level.use_special_line perpetual_plat_level 0 1 false
      in
      check "perpetual raise starts platform thinker"
        (perpetual_moved
        && List.length perpetual_plat_level.setup.plat_thinkers = 1
        &&
        match perpetual_plat_level.setup.special_events with
        | Level.PlatPerpetualRaise { tag = 36; source = Some 0 } :: _ -> true
        | _ -> false);
      Level.run_thinkers perpetual_plat_level;
      perpetual_plat_level.lines.(1) <-
        { perpetual_plat_level.lines.(1) with Level.special = 54; tag = 36 };
      let stopped_plat = Level.use_special_line perpetual_plat_level 0 1 false in
      let stopped_plat_height =
        perpetual_plat_level.sectors.(1).Level.floorheight
      in
      Level.run_thinkers perpetual_plat_level;
      check "platform stop puts active platform in stasis"
        (stopped_plat
        && perpetual_plat_level.sectors.(1).Level.floorheight
           = stopped_plat_height
        &&
        match perpetual_plat_level.setup.plat_thinkers with
        | plat :: _ -> plat.Level.plat_status = Level.PlatInStasis
        | _ -> false);
      let light_on_level = Level.load_by_name wad "E1M1" in
      light_on_level.sectors.(0).lightlevel <- 192;
      light_on_level.sectors.(1).lightlevel <- 64;
      light_on_level.sectors.(1).tag <- 37;
      light_on_level.lines.(1) <-
        { light_on_level.lines.(1) with Level.special = 12; tag = 37 };
      let light_on_used = Level.use_special_line light_on_level 0 1 false in
      check "light turn on uses highest neighboring light"
        (light_on_used
        && light_on_level.sectors.(1).Level.lightlevel = 192
        &&
        match light_on_level.setup.special_events with
        | Level.LightTurnOn { tag = 37; bright = 0; source = Some 0 } :: _ ->
            true
        | _ -> false);
      let light_full_level = Level.load_by_name wad "E1M1" in
      light_full_level.sectors.(1).lightlevel <- 64;
      light_full_level.sectors.(1).tag <- 38;
      light_full_level.lines.(1) <-
        { light_full_level.lines.(1) with Level.special = 13; tag = 38 };
      let light_full_used =
        Level.use_special_line light_full_level 0 1 false
      in
      check "light turn on 255 sets fixed brightness"
        (light_full_used
        && light_full_level.sectors.(1).Level.lightlevel = 255
        &&
        match light_full_level.setup.special_events with
        | Level.LightTurnOn { tag = 38; bright = 255; source = Some 0 } :: _ ->
            true
        | _ -> false);
      let button_light_full_level = Level.load_by_name wad "E1M1" in
      button_light_full_level.sectors.(1).lightlevel <- 64;
      button_light_full_level.sectors.(1).tag <- 41;
      button_light_full_level.lines.(1) <-
        { button_light_full_level.lines.(1) with Level.special = 138; tag = 41 };
      let button_light_full_used =
        Level.use_special_line button_light_full_level 0 1 false
      in
      check "button light turn on 255 alias sets fixed brightness"
        (button_light_full_used
        && button_light_full_level.sectors.(1).Level.lightlevel = 255
        &&
        match button_light_full_level.setup.special_events with
        | Level.LightTurnOn { tag = 41; bright = 255; source = Some 0 } :: _ ->
            true
        | _ -> false);
      let button_light_dim_level = Level.load_by_name wad "E1M1" in
      button_light_dim_level.sectors.(1).lightlevel <- 192;
      button_light_dim_level.sectors.(1).tag <- 42;
      button_light_dim_level.lines.(1) <-
        { button_light_dim_level.lines.(1) with Level.special = 139; tag = 42 };
      let button_light_dim_used =
        Level.use_special_line button_light_dim_level 0 1 false
      in
      check "button light turn on 35 alias sets dim brightness"
        (button_light_dim_used
        && button_light_dim_level.sectors.(1).Level.lightlevel = 35
        &&
        match button_light_dim_level.setup.special_events with
        | Level.LightTurnOn { tag = 42; bright = 35; source = Some 0 } :: _ ->
            true
        | _ -> false);
      let light_off_level = Level.load_by_name wad "E1M1" in
      light_off_level.sectors.(0).lightlevel <- 48;
      light_off_level.sectors.(1).lightlevel <- 192;
      light_off_level.sectors.(1).tag <- 39;
      light_off_level.lines.(1) <-
        { light_off_level.lines.(1) with Level.special = 104; tag = 39 };
      let light_off_moved, _ =
        Level.try_move light_off_level 0 (140 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "light turn off uses lowest neighboring light"
        (light_off_moved
        && light_off_level.sectors.(1).Level.lightlevel = 48
        &&
        match light_off_level.setup.special_events with
        | Level.LightTurnOff { tag = 39; source = Some 0 } :: _ -> true
        | _ -> false);
      let strobe_level = Level.load_by_name wad "E1M1" in
      strobe_level.sectors.(0).lightlevel <- 32;
      strobe_level.sectors.(1).lightlevel <- 192;
      strobe_level.sectors.(1).tag <- 40;
      strobe_level.lines.(1) <-
        { strobe_level.lines.(1) with Level.special = 17; tag = 40 };
      let strobe_moved, _ =
        Level.try_move strobe_level 0 (140 * Fixed.fracunit) (64 * Fixed.fracunit)
      in
      check "start light strobing creates light thinker"
        (strobe_moved
        && List.length strobe_level.setup.light_thinkers = 1
        &&
        match strobe_level.setup.special_events with
        | Level.LightStartStrobing { tag = 40; source = Some 0 } :: _ -> true
        | _ -> false);
      for _ = 1 to 8 do
        Level.run_thinkers strobe_level
      done;
      check "triggered strobe switches to minimum neighboring light"
        (strobe_level.sectors.(1).Level.lightlevel = 32);
      let sector_flash_level = Level.load_by_name wad "E1M1" in
      sector_flash_level.setup.light_thinkers <- [];
      sector_flash_level.sectors.(0).lightlevel <- 48;
      sector_flash_level.sectors.(1).lightlevel <- 192;
      sector_flash_level.sectors.(1).special <- 1;
      Level.spawn_sector_specials sector_flash_level;
      check "sector special 1 spawns flashing light thinker"
        (sector_flash_level.sectors.(1).Level.special = 0
        &&
        match sector_flash_level.setup.light_thinkers with
        | light :: _ ->
            light.Level.light_kind = Level.LightFlashKind
            && light.light_minlight = 48
            && light.light_maxlight = 192
        | _ -> false);
      (match sector_flash_level.setup.light_thinkers with
      | light :: _ -> light.Level.light_count <- 1
      | _ -> ());
      Level.run_thinkers sector_flash_level;
      check "flashing light thinker toggles to minimum light"
        (sector_flash_level.sectors.(1).Level.lightlevel = 48);
      let sector_strobe_level = Level.load_by_name wad "E1M1" in
      sector_strobe_level.setup.light_thinkers <- [];
      sector_strobe_level.sectors.(0).lightlevel <- 40;
      sector_strobe_level.sectors.(1).lightlevel <- 200;
      sector_strobe_level.sectors.(1).special <- 13;
      Level.spawn_sector_specials sector_strobe_level;
      check "sector special 13 spawns synced fast strobe"
        (match sector_strobe_level.setup.light_thinkers with
        | light :: _ ->
            light.Level.light_kind = Level.StrobeKind
            && light.light_darktime = 15
            && light.light_count = 1
        | _ -> false);
      Level.run_thinkers sector_strobe_level;
      check "synced fast strobe immediately switches to minimum light"
        (sector_strobe_level.sectors.(1).Level.lightlevel = 40);
      let damage_strobe_level = Level.load_by_name wad "E1M1" in
      damage_strobe_level.setup.light_thinkers <- [];
      damage_strobe_level.sectors.(0).lightlevel <- 32;
      damage_strobe_level.sectors.(1).lightlevel <- 192;
      damage_strobe_level.sectors.(1).special <- 4;
      Level.spawn_sector_specials damage_strobe_level;
      check "sector special 4 keeps damaging strobe special"
        (damage_strobe_level.sectors.(1).Level.special = 4
        &&
        match damage_strobe_level.setup.light_thinkers with
        | light :: _ ->
            light.Level.light_kind = Level.StrobeKind
            && light.light_darktime = 15
            && light.light_minlight = 32
            && light.light_maxlight = 192
        | _ -> false);
      (match damage_strobe_level.setup.light_thinkers with
      | light :: _ -> light.Level.light_count <- 1
      | _ -> ());
      Level.run_thinkers damage_strobe_level;
      check "sector special 4 fast strobe switches to minimum light"
        (damage_strobe_level.sectors.(1).Level.lightlevel = 32
        && damage_strobe_level.sectors.(1).Level.special = 4);
      let glow_level = Level.load_by_name wad "E1M1" in
      glow_level.setup.light_thinkers <- [];
      glow_level.sectors.(0).lightlevel <- 64;
      glow_level.sectors.(1).lightlevel <- 160;
      glow_level.sectors.(1).special <- 8;
      Level.spawn_sector_specials glow_level;
      check "sector special 8 spawns glowing light thinker"
        (match glow_level.setup.light_thinkers with
        | light :: _ ->
            light.Level.light_kind = Level.GlowKind
            && light.light_minlight = 64
            && light.light_direction = -1
        | _ -> false);
      Level.run_thinkers glow_level;
      check "glowing light thinker fades down by glow speed"
        (glow_level.sectors.(1).Level.lightlevel = 152);
      let fire_level = Level.load_by_name wad "E1M1" in
      fire_level.setup.light_thinkers <- [];
      fire_level.sectors.(0).lightlevel <- 80;
      fire_level.sectors.(1).lightlevel <- 176;
      fire_level.sectors.(1).special <- 17;
      Level.spawn_sector_specials fire_level;
      check "sector special 17 spawns fire flicker thinker"
        (fire_level.sectors.(1).Level.special = 0
        &&
        match fire_level.setup.light_thinkers with
        | light :: _ ->
            light.Level.light_kind = Level.FireFlickerKind
            && light.light_minlight = 96
            && light.light_count = 4
        | _ -> false);
      let shoot_line_level = Level.load_by_name wad "E1M1" in
      shoot_line_level.lines.(1) <-
        { shoot_line_level.lines.(1) with Level.special = 46; tag = 12 };
      shoot_line_level.setup.mobjs.(0).x <- 160 * Fixed.fracunit;
      shoot_line_level.setup.mobjs.(1).flags <-
        shoot_line_level.setup.mobjs.(1).flags land lnot Level.mf_shootable;
      Level.line_attack shoot_line_level shoot_line_level.setup.mobjs.(0) Level.ang180
        Level.missile_range 0 5;
      check "P_ShootSpecialLine lets players shoot impact door special"
        (match shoot_line_level.setup.special_events with
        | Level.DoorOpen { tag = 12; source = Some 0 } :: _ -> true
        | _ -> false);
      check "P_ShootSpecialLine preserves repeatable impact door special"
        (shoot_line_level.lines.(1).Level.special = 46);
      let shoot_floor_level = Level.load_by_name wad "E1M1" in
      shoot_floor_level.sectors.(1).tag <- 13;
      shoot_floor_level.lines.(1) <-
        { shoot_floor_level.lines.(1) with Level.special = 24; tag = 13 };
      shoot_floor_level.setup.mobjs.(0).x <- 160 * Fixed.fracunit;
      shoot_floor_level.setup.mobjs.(1).flags <-
        shoot_floor_level.setup.mobjs.(1).flags land lnot Level.mf_shootable;
      Level.line_attack shoot_floor_level shoot_floor_level.setup.mobjs.(0)
        Level.ang180 Level.missile_range 0 5;
      check "P_ShootSpecialLine lets players shoot impact floor raise"
        (List.length shoot_floor_level.setup.floor_thinkers = 1
        && shoot_floor_level.lines.(1).Level.special = 0
        &&
        match shoot_floor_level.setup.special_events with
        | Level.FloorRaise { tag = 13; source = Some 0 } :: _ -> true
        | _ -> false);
      let shoot_plat_level = Level.load_by_name wad "E1M1" in
      shoot_plat_level.sectors.(0).floorheight <- 64 * Fixed.fracunit;
      shoot_plat_level.sectors.(1).tag <- 15;
      shoot_plat_level.lines.(1) <-
        { shoot_plat_level.lines.(1) with Level.special = 47; tag = 15 };
      shoot_plat_level.setup.mobjs.(0).x <- 160 * Fixed.fracunit;
      shoot_plat_level.setup.mobjs.(1).flags <-
        shoot_plat_level.setup.mobjs.(1).flags land lnot Level.mf_shootable;
      Level.line_attack shoot_plat_level shoot_plat_level.setup.mobjs.(0)
        Level.ang180 Level.missile_range 0 5;
      check "P_ShootSpecialLine lets players shoot impact platform raise"
        (List.length shoot_plat_level.setup.plat_thinkers = 1
        &&
        match shoot_plat_level.setup.special_events with
        | Level.PlatRaiseToNearestAndChange { tag = 15; source = Some 0 } :: _
          ->
            true
        | _ -> false);
      let monster_shoot_blocked_level = Level.load_by_name wad "E1M1" in
      monster_shoot_blocked_level.lines.(1) <-
        { monster_shoot_blocked_level.lines.(1) with Level.special = 24; tag = 13 };
      monster_shoot_blocked_level.setup.mobjs.(0).flags <-
        monster_shoot_blocked_level.setup.mobjs.(0).flags land lnot Level.mf_shootable;
      monster_shoot_blocked_level.setup.mobjs.(1).x <- 64 * Fixed.fracunit;
      monster_shoot_blocked_level.setup.mobjs.(1).y <- 64 * Fixed.fracunit;
      monster_shoot_blocked_level.setup.mobjs.(1).angle <- Level.ang180;
      monster_shoot_blocked_level.setup.mobjs.(1).x <- 160 * Fixed.fracunit;
      Level.line_attack monster_shoot_blocked_level
        monster_shoot_blocked_level.setup.mobjs.(1) Level.ang180 Level.missile_range 0 5;
      check "P_ShootSpecialLine rejects monster impact except special 46"
        (monster_shoot_blocked_level.setup.special_events = []);
      let monster_shoot_allowed_level = Level.load_by_name wad "E1M1" in
      monster_shoot_allowed_level.lines.(1) <-
        { monster_shoot_allowed_level.lines.(1) with Level.special = 46; tag = 14 };
      monster_shoot_allowed_level.setup.mobjs.(0).flags <-
        monster_shoot_allowed_level.setup.mobjs.(0).flags land lnot Level.mf_shootable;
      monster_shoot_allowed_level.setup.mobjs.(1).x <- 64 * Fixed.fracunit;
      monster_shoot_allowed_level.setup.mobjs.(1).y <- 64 * Fixed.fracunit;
      monster_shoot_allowed_level.setup.mobjs.(1).angle <- Level.ang180;
      monster_shoot_allowed_level.setup.mobjs.(1).x <- 160 * Fixed.fracunit;
      Level.line_attack monster_shoot_allowed_level
        monster_shoot_allowed_level.setup.mobjs.(1) Level.ang180 Level.missile_range 0 5;
      check "P_ShootSpecialLine allows monster impact door special"
        (match monster_shoot_allowed_level.setup.special_events with
        | Level.DoorOpen { tag = 14; source = Some 1 } :: _ -> true
        | _ -> false);
      let puff_line_level = Level.load_by_name wad "E1M1" in
      puff_line_level.setup.mobjs.(1).flags <-
        puff_line_level.setup.mobjs.(1).flags land lnot Level.mf_shootable;
      puff_line_level.lines.(1) <-
        {
          puff_line_level.lines.(1) with
          Level.flags =
            puff_line_level.lines.(1).Level.flags
            land lnot Doomport.Map_data.ml_twosided;
          backsector = None;
        };
      puff_line_level.setup.mobjs.(0).x <- 160 * Fixed.fracunit;
      let puff_line_start = Array.length puff_line_level.setup.mobjs in
      Level.line_attack puff_line_level puff_line_level.setup.mobjs.(0)
        Level.ang180 Level.missile_range 0 5;
      let wall_puff = puff_line_level.setup.mobjs.(puff_line_start) in
      check "P_LineAttack spawns puff on wall impact"
        (wall_puff.info.name = "MT_PUFF"
        && wall_puff.momz = Fixed.fracunit
        && wall_puff.tics >= 1);
      let sky_puff_level = Level.load_by_name wad "E1M1" in
      sky_puff_level.setup.mobjs.(1).flags <-
        sky_puff_level.setup.mobjs.(1).flags land lnot Level.mf_shootable;
      sky_puff_level.sectors.(0) <-
        {
          sky_puff_level.sectors.(0) with
          Level.ceilingpic = "F_SKY1";
          ceilingheight = 0;
        };
      sky_puff_level.lines.(1) <-
        {
          sky_puff_level.lines.(1) with
          Level.flags =
            sky_puff_level.lines.(1).Level.flags
            land lnot Doomport.Map_data.ml_twosided;
          backsector = None;
        };
      sky_puff_level.setup.mobjs.(0).x <- 160 * Fixed.fracunit;
      let sky_puff_start = Array.length sky_puff_level.setup.mobjs in
      Level.line_attack sky_puff_level sky_puff_level.setup.mobjs.(0)
        Level.ang180 Level.missile_range 0 5;
      check "P_LineAttack suppresses puff above sky ceiling"
        (Array.length sky_puff_level.setup.mobjs = sky_puff_start);
      let sky_hack_level = Level.load_by_name wad "E1M1" in
      sky_hack_level.setup.mobjs.(1).flags <-
        sky_hack_level.setup.mobjs.(1).flags land lnot Level.mf_shootable;
      sky_hack_level.sectors.(0) <-
        { sky_hack_level.sectors.(0) with Level.ceilingpic = "F_SKY1" };
      sky_hack_level.sectors.(1) <-
        {
          sky_hack_level.sectors.(1) with
          Level.ceilingpic = "F_SKY1";
          floorheight = 96 * Fixed.fracunit;
        };
      sky_hack_level.lines.(1) <-
        {
          sky_hack_level.lines.(1) with
          Level.flags =
            sky_hack_level.lines.(1).Level.flags
            lor Doomport.Map_data.ml_twosided;
          backsector = Some 1;
        };
      sky_hack_level.setup.mobjs.(0).x <- 160 * Fixed.fracunit;
      let sky_hack_start = Array.length sky_hack_level.setup.mobjs in
      Level.line_attack sky_hack_level sky_hack_level.setup.mobjs.(0)
        Level.ang180 Level.missile_range 0 5;
      check "P_LineAttack suppresses puff on two-sided sky hack wall"
        (Array.length sky_hack_level.setup.mobjs = sky_hack_start);
      let blood_hit_level = Level.load_by_name wad "E1M1" in
      blood_hit_level.setup.mobjs.(0).angle <- 0;
      let blood_slope, blood_target =
        Level.aim_line_attack blood_hit_level blood_hit_level.setup.mobjs.(0)
          0 Level.missile_range
      in
      let blood_start = Array.length blood_hit_level.setup.mobjs in
      Level.line_attack blood_hit_level blood_hit_level.setup.mobjs.(0) 0
        Level.missile_range blood_slope 11;
      let blood = blood_hit_level.setup.mobjs.(blood_start) in
      check "P_LineAttack spawns blood on shootable target impact"
        (blood_target = Some 1
        && blood.info.name = "MT_BLOOD"
        && blood.momz = 2 * Fixed.fracunit
        && blood.state_name = "S_BLOOD2"
        && blood.tics >= 1);
      let noblood_hit_level = Level.load_by_name wad "E1M1" in
      noblood_hit_level.setup.mobjs.(0).angle <- 0;
      let noblood_slope, noblood_target =
        Level.aim_line_attack noblood_hit_level noblood_hit_level.setup.mobjs.(0)
          0 Level.missile_range
      in
      let noblood_start = Array.length noblood_hit_level.setup.mobjs in
      (match noblood_target with
      | Some target_index ->
          noblood_hit_level.setup.mobjs.(target_index).flags <-
            noblood_hit_level.setup.mobjs.(target_index).flags lor Level.mf_noblood
      | None -> failwith "missing hitscan target");
      let noblood_health =
        match noblood_target with
        | Some target_index -> noblood_hit_level.setup.mobjs.(target_index).health
        | None -> failwith "missing hitscan target"
      in
      Level.line_attack noblood_hit_level noblood_hit_level.setup.mobjs.(0) 0
        Level.missile_range noblood_slope 11;
      let noblood_puff = noblood_hit_level.setup.mobjs.(noblood_start) in
      check "P_LineAttack spawns puff for MF_NOBLOOD target"
        (noblood_puff.info.name = "MT_PUFF"
        && noblood_puff.momz = Fixed.fracunit
        && noblood_puff.tics >= 1
        && (match noblood_target with
           | Some target_index ->
               noblood_hit_level.setup.mobjs.(target_index).health < noblood_health
           | None -> false)
        && not
             (Array.exists
                (fun (mobj : Level.mobj) -> mobj.info.name = "MT_BLOOD")
                (Array.sub noblood_hit_level.setup.mobjs noblood_start
                   (Array.length noblood_hit_level.setup.mobjs - noblood_start))));
      let ready_fire_level = Level.load_by_name wad "E1M1" in
      let ready_fire_player =
        match ready_fire_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      ready_fire_player.readyweapon <- Level.wp_pistol;
      ready_fire_player.pendingweapon <- Level.wp_nochange;
      ready_fire_player.attack_button <- true;
      Level.set_psprite ready_fire_level ready_fire_player Level.ps_weapon
        Level.weapon_readystate.(Level.wp_pistol);
      check "A_WeaponReady fires when attack is pressed"
        (ready_fire_player.attackdown
        && ready_fire_player.psprites.(Level.ps_weapon).Level.ps_state_name
           = "S_PISTOL1"
        && ready_fire_level.setup.mobjs.(0).Level.state_name = "S_PLAY_ATK1"
        && ready_fire_level.sectors.(ready_fire_level.setup.mobjs.(0).sector).Level.soundtarget
           = Some 0);
      check "P_FireWeapon alerts through open sound-connected sectors"
        (Array.fold_left
           (fun count (sector : Level.sector) ->
             if sector.soundtarget = Some 0 then count + 1 else count)
           0 ready_fire_level.sectors
        > 1);
      let ready_change_level = Level.load_by_name wad "E1M1" in
      let ready_change_player =
        match ready_change_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      ready_change_player.readyweapon <- Level.wp_pistol;
      ready_change_player.pendingweapon <- Level.wp_shotgun;
      ready_change_player.psprites.(Level.ps_weapon).sy <- Level.weapontop;
      Level.set_psprite ready_change_level ready_change_player Level.ps_weapon
        Level.weapon_readystate.(Level.wp_pistol);
      check "A_WeaponReady lowers weapon when pending changes"
        (ready_change_player.psprites.(Level.ps_weapon).Level.ps_state_name
         = "S_PISTOLDOWN");
      let no_auto_level = Level.load_by_name wad "E1M1" in
      let no_auto_player =
        match no_auto_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      no_auto_player.readyweapon <- Level.wp_missile;
      no_auto_player.pendingweapon <- Level.wp_nochange;
      no_auto_player.weaponowned.(Level.wp_missile) <- true;
      no_auto_player.ammo.(Level.am_misl) <- 1;
      no_auto_player.attack_button <- true;
      no_auto_player.attackdown <- true;
      Level.set_psprite no_auto_level no_auto_player Level.ps_weapon
        Level.weapon_readystate.(Level.wp_missile);
      check "A_WeaponReady blocks missile auto-fire while held"
        (no_auto_player.psprites.(Level.ps_weapon).Level.ps_state_name
         = "S_MISSILE"
        && no_auto_player.ammo.(Level.am_misl) = 1);
      let refire_level = Level.load_by_name wad "E1M1" in
      let refire_player =
        match refire_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      refire_player.readyweapon <- Level.wp_pistol;
      refire_player.pendingweapon <- Level.wp_nochange;
      refire_player.attack_button <- true;
      refire_player.refire <- 2;
      Level.set_psprite refire_level refire_player Level.ps_weapon 16;
      check "A_ReFire increments refire and fires while held"
        (refire_player.refire = 3
        && refire_player.psprites.(Level.ps_weapon).Level.ps_state_name
           = "S_PISTOL1");
      let refire_stop_level = Level.load_by_name wad "E1M1" in
      let refire_stop_player =
        match refire_stop_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      refire_stop_player.readyweapon <- Level.wp_shotgun;
      refire_stop_player.pendingweapon <- Level.wp_nochange;
      refire_stop_player.refire <- 4;
      Array.fill refire_stop_player.ammo 0 (Array.length refire_stop_player.ammo) 0;
      refire_stop_player.psprites.(Level.ps_weapon).sy <- Level.weapontop;
      Level.set_psprite refire_stop_level refire_stop_player Level.ps_weapon 29;
      check "A_ReFire resets refire and checks ammo when released"
        (refire_stop_player.refire = 0
        && refire_stop_player.pendingweapon = Level.wp_fist
        && refire_stop_player.psprites.(Level.ps_weapon).Level.ps_state_name
           = "S_SGUNDOWN");
      let close2_level = Level.load_by_name wad "E1M1" in
      let close2_player =
        match close2_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      close2_player.readyweapon <- Level.wp_supershotgun;
      close2_player.pendingweapon <- Level.wp_nochange;
      close2_player.attack_button <- true;
      close2_player.ammo.(Level.am_shell) <- 4;
      close2_player.refire <- 0;
      Level.set_psprite close2_level close2_player Level.ps_weapon 43;
      check "A_CloseShotgun2 plays close sound and immediately refires"
        (close2_player.refire = 1
        && close2_player.psprites.(Level.ps_weapon).Level.ps_state_name
           = "S_DSGUN1"
        && List.exists
             (fun event -> event.Level.sound_name = "sfx_dbcls")
             close2_level.setup.sound_events);
      let pistol_fire_level = Level.load_by_name wad "E1M1" in
      let pistol_player =
        match pistol_fire_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      let pistol_target = pistol_fire_level.setup.mobjs.(1) in
      pistol_fire_level.setup.mobjs.(0).angle <- 0;
      pistol_player.readyweapon <- Level.wp_pistol;
      pistol_player.ammo.(Level.am_clip) <- 10;
      let pistol_health = pistol_target.health in
      Level.set_psprite pistol_fire_level pistol_player Level.ps_weapon 14;
      check "A_FirePistol consumes ammo and damages target"
        (pistol_player.ammo.(Level.am_clip) = 9
        && pistol_target.health < pistol_health
        && pistol_fire_level.setup.mobjs.(0).Level.state_name = "S_PLAY_ATK2"
        && pistol_player.psprites.(Level.ps_flash).Level.ps_state_name
           = "S_PISTOLFLASH"
        && List.exists
             (fun event -> event.Level.sound_name = "sfx_pistol")
             pistol_fire_level.setup.sound_events);
      let pistol_aim_level = Level.load_by_name wad "E1M1" in
      let pistol_aim_player =
        match pistol_aim_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      let pistol_aim_base_angle = 7 lsl 26 in
      let pistol_aim_right_angle = pistol_aim_base_angle + (1 lsl 26) in
      pistol_aim_level.setup.mobjs.(0).angle <- pistol_aim_base_angle;
      pistol_aim_player.readyweapon <- Level.wp_pistol;
      pistol_aim_player.ammo.(Level.am_clip) <- 3;
      let old_aim_line_attack = !(Level.aim_line_attack_hook) in
      let old_line_attack = !(Level.line_attack_hook) in
      let captured_pistol_shot = ref None in
      let restore_attack_hooks () =
        Level.aim_line_attack_hook := old_aim_line_attack;
        Level.line_attack_hook := old_line_attack
      in
      (try
         Level.aim_line_attack_hook :=
           (fun _ _ angle _ ->
             if angle = pistol_aim_right_angle then
               (Fixed.fracunit / 6, Some 1)
             else (Fixed.fracunit / 3, None));
         Level.line_attack_hook :=
           (fun _ _ angle distance slope damage ->
             captured_pistol_shot := Some (angle, distance, slope, damage));
         Level.set_psprite pistol_aim_level pistol_aim_player Level.ps_weapon
           14;
         restore_attack_hooks ()
       with exn ->
         restore_attack_hooks ();
         raise exn);
      check "P_BulletSlope uses right-angle fallback target"
        (match !captured_pistol_shot with
        | Some (angle, distance, slope, damage) ->
            angle = pistol_aim_base_angle
            && distance = Level.missile_range
            && slope = Fixed.fracunit / 6
            && damage >= 5 && damage <= 15
        | None -> false);
      let pistol_left_aim_level = Level.load_by_name wad "E1M1" in
      let pistol_left_aim_player =
        match pistol_left_aim_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      let pistol_left_base_angle = 9 lsl 26 in
      let pistol_left_right_angle = pistol_left_base_angle + (1 lsl 26) in
      let pistol_left_angle = pistol_left_base_angle - (1 lsl 26) in
      pistol_left_aim_level.setup.mobjs.(0).angle <- pistol_left_base_angle;
      pistol_left_aim_player.readyweapon <- Level.wp_pistol;
      pistol_left_aim_player.ammo.(Level.am_clip) <- 3;
      let captured_left_pistol_shot = ref None in
      (try
         Level.aim_line_attack_hook :=
           (fun _ _ angle _ ->
             if angle = pistol_left_angle then
               (Fixed.fracunit / 7, Some 1)
             else if angle = pistol_left_right_angle then
               (Fixed.fracunit / 5, None)
             else (Fixed.fracunit / 4, None));
         Level.line_attack_hook :=
           (fun _ _ angle distance slope damage ->
             captured_left_pistol_shot :=
               Some (angle, distance, slope, damage));
         Level.set_psprite pistol_left_aim_level pistol_left_aim_player
           Level.ps_weapon 14;
         restore_attack_hooks ()
       with exn ->
         restore_attack_hooks ();
         raise exn);
      check "P_BulletSlope uses left-angle fallback after right miss"
        (match !captured_left_pistol_shot with
        | Some (angle, distance, slope, damage) ->
            angle = pistol_left_base_angle
            && distance = Level.missile_range
            && slope = Fixed.fracunit / 7
            && damage >= 5 && damage <= 15
        | None -> false);
      let shotgun_fire_level = Level.load_by_name wad "E1M1" in
      let shotgun_player =
        match shotgun_fire_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      let shotgun_target = shotgun_fire_level.setup.mobjs.(1) in
      shotgun_fire_level.setup.mobjs.(0).angle <- 0;
      shotgun_player.readyweapon <- Level.wp_shotgun;
      shotgun_player.ammo.(Level.am_shell) <- 4;
      let shotgun_health = shotgun_target.health in
      Level.set_psprite shotgun_fire_level shotgun_player Level.ps_weapon 22;
      check "A_FireShotgun consumes shell and fires pellets"
        (shotgun_player.ammo.(Level.am_shell) = 3
        && shotgun_target.health < shotgun_health
        && shotgun_fire_level.setup.mobjs.(0).Level.state_name = "S_PLAY_ATK2"
        && shotgun_player.psprites.(Level.ps_flash).Level.ps_state_name
           = "S_SGUNFLASH1"
        && List.exists
             (fun event -> event.Level.sound_name = "sfx_shotgn")
             shotgun_fire_level.setup.sound_events);
      let ssg_fire_level = Level.load_by_name wad "E1M1" in
      let ssg_player =
        match ssg_fire_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      let ssg_target = ssg_fire_level.setup.mobjs.(1) in
      ssg_fire_level.setup.mobjs.(0).angle <- 0;
      ssg_player.readyweapon <- Level.wp_supershotgun;
      ssg_player.ammo.(Level.am_shell) <- 4;
      let ssg_health = ssg_target.health in
      Level.set_psprite ssg_fire_level ssg_player Level.ps_weapon 36;
      check "A_FireShotgun2 consumes two shells and fires spread"
        (ssg_player.ammo.(Level.am_shell) = 2
        && ssg_target.health < ssg_health
        && ssg_fire_level.setup.mobjs.(0).Level.state_name = "S_PLAY_ATK2"
        && ssg_player.psprites.(Level.ps_flash).Level.ps_state_name
           = "S_DSGUNFLASH1"
        && List.exists
             (fun event -> event.Level.sound_name = "sfx_dshtgn")
             ssg_fire_level.setup.sound_events);
      let ssg_reload_level = Level.load_by_name wad "E1M1" in
      let ssg_reload_player =
        match ssg_reload_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      Level.set_psprite ssg_reload_level ssg_reload_player Level.ps_weapon 39;
      Level.set_psprite ssg_reload_level ssg_reload_player Level.ps_weapon 41;
      Level.set_psprite ssg_reload_level ssg_reload_player Level.ps_weapon 43;
      check "super shotgun reload actions emit open/load/close sounds"
        (List.exists
           (fun event -> event.Level.sound_name = "sfx_dbopn")
           ssg_reload_level.setup.sound_events
        && List.exists
             (fun event -> event.Level.sound_name = "sfx_dbload")
             ssg_reload_level.setup.sound_events
        && List.exists
             (fun event -> event.Level.sound_name = "sfx_dbcls")
             ssg_reload_level.setup.sound_events);
      let cgun_level = Level.load_by_name wad "E1M1" in
      let cgun_player =
        match cgun_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      let cgun_target = cgun_level.setup.mobjs.(1) in
      cgun_level.setup.mobjs.(0).angle <- 0;
      cgun_player.readyweapon <- Level.wp_chaingun;
      cgun_player.ammo.(Level.am_clip) <- 5;
      let cgun_health = cgun_target.health in
      Level.set_psprite cgun_level cgun_player Level.ps_weapon 52;
      check "A_FireCGun first frame consumes clip and uses first flash"
        (cgun_player.ammo.(Level.am_clip) = 4
        && cgun_target.health < cgun_health
        && cgun_level.setup.mobjs.(0).Level.state_name = "S_PLAY_ATK2"
        && cgun_player.psprites.(Level.ps_flash).Level.ps_state_name
           = "S_CHAINFLASH1"
        && List.exists
             (fun event -> event.Level.sound_name = "sfx_pistol")
             cgun_level.setup.sound_events);
      let cgun_alt_level = Level.load_by_name wad "E1M1" in
      let cgun_alt_player =
        match cgun_alt_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      cgun_alt_level.setup.mobjs.(0).angle <- 0;
      cgun_alt_player.readyweapon <- Level.wp_chaingun;
      cgun_alt_player.ammo.(Level.am_clip) <- 5;
      Level.set_psprite cgun_alt_level cgun_alt_player Level.ps_weapon 53;
      check "A_FireCGun second frame uses second flash"
        (cgun_alt_player.ammo.(Level.am_clip) = 4
        && cgun_alt_player.psprites.(Level.ps_flash).Level.ps_state_name
           = "S_CHAINFLASH2");
      let cgun_empty_level = Level.load_by_name wad "E1M1" in
      let cgun_empty_player =
        match cgun_empty_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      cgun_empty_player.readyweapon <- Level.wp_chaingun;
      cgun_empty_player.ammo.(Level.am_clip) <- 0;
      Level.set_psprite cgun_empty_level cgun_empty_player Level.ps_weapon 52;
      check "A_FireCGun with no ammo only starts sound"
        (cgun_empty_player.ammo.(Level.am_clip) = 0
        && cgun_empty_player.psprites.(Level.ps_flash).Level.ps_state = 0
        && cgun_empty_level.setup.mobjs.(0).Level.state_name = "S_PLAY"
        && List.exists
             (fun event -> event.Level.sound_name = "sfx_pistol")
             cgun_empty_level.setup.sound_events);
      let rocket_level = Level.load_by_name wad "E1M1" in
      let rocket_player =
        match rocket_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      rocket_level.setup.mobjs.(0).angle <- 0;
      rocket_player.readyweapon <- Level.wp_missile;
      rocket_player.ammo.(Level.am_misl) <- 3;
      Level.set_psprite rocket_level rocket_player Level.ps_weapon 61;
      let rocket =
        match
          Array.find_opt
            (fun (mobj : Level.mobj) ->
              mobj.Level.info.Mobj_info.name = "MT_ROCKET")
            rocket_level.setup.mobjs
        with
        | Some rocket -> rocket
        | None -> failwith "missing player rocket"
      in
      check "A_FireMissile consumes rocket ammo and spawns player rocket"
        (rocket_player.ammo.(Level.am_misl) = 2
        && rocket.target = Some 0
        && List.exists
             (fun event -> event.Level.sound_name = "sfx_rlaunc")
             rocket_level.setup.sound_events);
      let player_missile_fallback_level = Level.load_by_name wad "E1M1" in
      let player_missile_fallback_player =
        match player_missile_fallback_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      let player_missile_fallback_mobj =
        player_missile_fallback_level.setup.mobjs.(0)
      in
      let player_missile_base_angle = 3 lsl 26 in
      let player_missile_right_angle =
        player_missile_base_angle + (1 lsl 26)
      in
      player_missile_fallback_mobj.angle <- player_missile_base_angle;
      player_missile_fallback_player.readyweapon <- Level.wp_missile;
      player_missile_fallback_player.ammo.(Level.am_misl) <- 2;
      let player_missile_fallback_before =
        Array.length player_missile_fallback_level.setup.mobjs
      in
      let old_aim_line_attack = !(Level.aim_line_attack_hook) in
      let old_check_missile_spawn = !(Level.check_missile_spawn_hook) in
      let restore_aim_line_attack () =
        Level.aim_line_attack_hook := old_aim_line_attack;
        Level.check_missile_spawn_hook := old_check_missile_spawn
      in
      (try
         Level.aim_line_attack_hook :=
           (fun _ _ angle _ ->
             if angle = player_missile_right_angle then
               (Fixed.fracunit / 8, Some 1)
             else (Fixed.fracunit / 4, None));
         Level.check_missile_spawn_hook := (fun _ _ -> ());
         Level.set_psprite player_missile_fallback_level
           player_missile_fallback_player Level.ps_weapon 61;
         restore_aim_line_attack ()
       with exn ->
         restore_aim_line_attack ();
         raise exn);
      let player_fallback_rocket =
        player_missile_fallback_level.setup.mobjs.(player_missile_fallback_before)
      in
      check
        (Printf.sprintf
           "P_SpawnPlayerMissile uses right-angle fallback target angle=%d want=%d \
            momz=%d want_momz=%d"
           player_fallback_rocket.angle player_missile_right_angle
           player_fallback_rocket.momz
           (Fixed.mul player_fallback_rocket.info.speed (Fixed.fracunit / 8)))
        (player_fallback_rocket.angle = player_missile_right_angle
        && player_fallback_rocket.momz
           = Fixed.mul player_fallback_rocket.info.speed (Fixed.fracunit / 8)
        && player_fallback_rocket.target = Some 0);
      let player_missile_no_target_level = Level.load_by_name wad "E1M1" in
      let player_missile_no_target_player =
        match player_missile_no_target_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      let player_missile_no_target_mobj =
        player_missile_no_target_level.setup.mobjs.(0)
      in
      let player_missile_no_target_angle = 5 lsl 26 in
      player_missile_no_target_mobj.angle <- player_missile_no_target_angle;
      player_missile_no_target_player.readyweapon <- Level.wp_missile;
      player_missile_no_target_player.ammo.(Level.am_misl) <- 2;
      let player_missile_no_target_before =
        Array.length player_missile_no_target_level.setup.mobjs
      in
      (try
         Level.aim_line_attack_hook :=
           (fun _ _ _ _ -> (Fixed.fracunit / 3, None));
         Level.check_missile_spawn_hook := (fun _ _ -> ());
         Level.set_psprite player_missile_no_target_level
           player_missile_no_target_player Level.ps_weapon 61;
         restore_aim_line_attack ()
       with exn ->
         restore_aim_line_attack ();
         raise exn);
      let player_no_target_rocket =
        player_missile_no_target_level.setup.mobjs.(player_missile_no_target_before)
      in
      check "P_SpawnPlayerMissile resets to center angle without target"
        (player_no_target_rocket.angle = player_missile_no_target_angle
        && player_no_target_rocket.momz = 0
        && player_no_target_rocket.target = Some 0);
      let plasma_level = Level.load_by_name wad "E1M1" in
      let plasma_player =
        match plasma_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      plasma_level.setup.mobjs.(0).angle <- 0;
      plasma_player.readyweapon <- Level.wp_plasma;
      plasma_player.ammo.(Level.am_cell) <- 8;
      Level.set_psprite plasma_level plasma_player Level.ps_weapon 77;
      let plasma =
        match
          Array.find_opt
            (fun (mobj : Level.mobj) ->
              mobj.Level.info.Mobj_info.name = "MT_PLASMA")
            plasma_level.setup.mobjs
        with
        | Some plasma -> plasma
        | None -> failwith "missing player plasma"
      in
      check "A_FirePlasma consumes cell, randomizes flash, and spawns plasma"
        (plasma_player.ammo.(Level.am_cell) = 7
        && plasma.target = Some 0
        &&
        let state = plasma_player.psprites.(Level.ps_flash).Level.ps_state_name in
        state = "S_PLASMAFLASH1" || state = "S_PLASMAFLASH2");
      let bfg_level = Level.load_by_name wad "E1M1" in
      let bfg_player =
        match bfg_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      bfg_level.setup.mobjs.(0).angle <- 0;
      bfg_player.readyweapon <- Level.wp_bfg;
      bfg_player.ammo.(Level.am_cell) <- 80;
      Level.set_psprite bfg_level bfg_player Level.ps_weapon 86;
      let bfg =
        match
          Array.find_opt
            (fun (mobj : Level.mobj) -> mobj.Level.info.Mobj_info.name = "MT_BFG")
            bfg_level.setup.mobjs
        with
        | Some bfg -> bfg
        | None -> failwith "missing player bfg shot"
      in
      check "A_FireBFG consumes forty cells and spawns BFG shot"
        (bfg_player.ammo.(Level.am_cell) = 40 && bfg.target = Some 0);
      let gunflash_level = Level.load_by_name wad "E1M1" in
      let gunflash_player =
        match gunflash_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      gunflash_player.readyweapon <- Level.wp_missile;
      Level.set_psprite gunflash_level gunflash_player Level.ps_weapon 60;
      check "A_GunFlash enters player attack frame and weapon flash"
        (gunflash_level.setup.mobjs.(0).Level.state_name = "S_PLAY_ATK2"
        && gunflash_player.psprites.(Level.ps_flash).Level.ps_state_name
           = "S_MISSILEFLASH1");
      let light_level = Level.load_by_name wad "E1M1" in
      let light_player =
        match light_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      Level.set_psprite light_level light_player Level.ps_flash 17;
      check "A_Light1 raises player extralight" (light_player.extralight = 1);
      Level.set_psprite light_level light_player Level.ps_flash 31;
      check "A_Light2 raises player extralight" (light_player.extralight = 2);
      Level.set_psprite light_level light_player Level.ps_flash 1;
      check "A_Light0 clears player extralight" (light_player.extralight = 0);
      let bfg_sound_level = Level.load_by_name wad "E1M1" in
      let bfg_sound_player =
        match bfg_sound_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      Level.set_psprite bfg_sound_level bfg_sound_player Level.ps_weapon 84;
      check "A_BFGsound emits BFG charge sound"
        (List.exists
           (fun event -> event.Level.sound_name = "sfx_bfg")
           bfg_sound_level.setup.sound_events);
      let bfg_spray_level = Level.load_by_name wad "E1M1" in
      bfg_spray_level.setup.mobjs.(0).angle <- 0;
      let bfg_spray_shot =
        let player_mobj = bfg_spray_level.setup.mobjs.(0) in
        Level.spawn_runtime_mobj bfg_spray_level ~angle:0 ~target:(Some 0)
          (Level.require_mobj_info "MT_BFG")
          player_mobj.x player_mobj.y
          (player_mobj.z + (32 * Fixed.fracunit))
      in
      let bfg_spray_target = bfg_spray_level.setup.mobjs.(1) in
      let bfg_spray_health = bfg_spray_target.health in
      ignore (Level.set_mobj_state bfg_spray_level bfg_spray_shot 119);
      check "A_BFGSpray damages visible targets and spawns extra BFG puffs"
        (bfg_spray_target.health < bfg_spray_health
        && Array.exists
             (fun (mobj : Level.mobj) ->
               mobj.Level.info.Mobj_info.name = "MT_EXTRABFG")
             bfg_spray_level.setup.mobjs);
      let punch_level = Level.load_by_name wad "E1M1" in
      let punch_player =
        match punch_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      punch_level.setup.mobjs.(0).angle <- 0;
      punch_player.readyweapon <- Level.wp_fist;
      punch_player.powers.(Level.pw_strength) <- 1;
      let punch_target = punch_level.setup.mobjs.(1) in
      let punch_health = punch_target.health in
      Level.set_psprite punch_level punch_player Level.ps_weapon 6;
      check "A_Punch damages melee target and plays punch hit sound"
        (punch_target.health < punch_health
        && List.exists
             (fun event -> event.Level.sound_name = "sfx_punch")
             punch_level.setup.sound_events);
      let saw_level = Level.load_by_name wad "E1M1" in
      let saw_player =
        match saw_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      saw_level.setup.mobjs.(0).angle <- 0;
      saw_player.readyweapon <- Level.wp_chainsaw;
      let saw_target = saw_level.setup.mobjs.(1) in
      let saw_health = saw_target.health in
      Level.set_psprite saw_level saw_player Level.ps_weapon 71;
      check "A_Saw damages melee target and sets JUSTATTACKED"
        (saw_target.health < saw_health
        && saw_level.setup.mobjs.(0).Level.flags land Level.mf_justattacked <> 0
        && List.exists
             (fun event -> event.Level.sound_name = "sfx_sawhit")
             saw_level.setup.sound_events);
      let saw_wrap_level = Level.load_by_name wad "E1M1" in
      let saw_wrap_player =
        match saw_wrap_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      let saw_wrap_mobj = saw_wrap_level.setup.mobjs.(0) in
      let saw_wrap_target = saw_wrap_level.setup.mobjs.(1) in
      saw_wrap_player.readyweapon <- Level.wp_chainsaw;
      saw_wrap_mobj.angle <- Level.ang90 / 10;
      Level.move_thing saw_wrap_level saw_wrap_target.index
        (saw_wrap_mobj.x + (1024 * Fixed.fracunit))
        (saw_wrap_mobj.y - (256 * Fixed.fracunit));
      let saw_wrap_exact =
        Doomport.Tables.point_to_angle2 saw_wrap_mobj.x saw_wrap_mobj.y
          saw_wrap_target.x saw_wrap_target.y
      in
      let saw_wrap_expected =
        (saw_wrap_exact + (Level.ang90 / 21)) land 0xffffffff
      in
      let old_aim_line_attack = !(Level.aim_line_attack_hook) in
      let old_line_attack = !(Level.line_attack_hook) in
      let restore_saw_hooks () =
        Level.aim_line_attack_hook := old_aim_line_attack;
        Level.line_attack_hook := old_line_attack
      in
      (try
         Level.aim_line_attack_hook :=
           (fun _ _ _ _ -> (0, Some saw_wrap_target.index));
         Level.line_attack_hook := (fun _ _ _ _ _ _ -> ());
         Level.set_psprite saw_wrap_level saw_wrap_player Level.ps_weapon 71;
         restore_saw_hooks ()
       with exn ->
         restore_saw_hooks ();
         raise exn);
      check "A_Saw turn nudge uses Doom unsigned angle wrap"
        (saw_wrap_mobj.angle = saw_wrap_expected
        && saw_wrap_mobj.flags land Level.mf_justattacked <> 0
        && List.exists
             (fun event -> event.Level.sound_name = "sfx_sawhit")
             saw_wrap_level.setup.sound_events);
      let saw_miss_level = Level.load_by_name wad "E1M1" in
      let saw_miss_player =
        match saw_miss_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      saw_miss_level.setup.mobjs.(0).angle <- Level.ang180;
      saw_miss_player.readyweapon <- Level.wp_chainsaw;
      Level.set_psprite saw_miss_level saw_miss_player Level.ps_weapon 71;
      check "A_Saw miss plays full saw sound without JUSTATTACKED"
        (saw_miss_level.setup.mobjs.(0).Level.flags land Level.mf_justattacked = 0
        && List.exists
             (fun event -> event.Level.sound_name = "sfx_sawful")
             saw_miss_level.setup.sound_events);
      let missile_level = Level.load_by_name wad "E1M1" in
      Level.move_thing missile_level 1 (200 * Fixed.fracunit) (64 * Fixed.fracunit);
      Level.move_thing missile_level 2 (220 * Fixed.fracunit) (64 * Fixed.fracunit);
      Level.move_thing missile_level 3 (240 * Fixed.fracunit) (64 * Fixed.fracunit);
      missile_level.setup.mobjs.(4).flags <-
        missile_level.setup.mobjs.(4).flags lor Level.mf_missile;
      missile_level.setup.mobjs.(0).health <- 1;
      let health_before =
        Array.map (fun (mobj : Level.mobj) -> mobj.health) missile_level.setup.mobjs
      in
      let missile_hit =
        Level.check_position missile_level 4 (64 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "check position records missile damage"
        (not missile_hit.ok
        && missile_level.setup.mobjs.(0).health < health_before.(0)
        && missile_level.setup.mobjs.(0).flags land Level.mf_shootable = 0
        && missile_level.setup.mobjs.(0).flags land Level.mf_corpse <> 0
        && List.exists
             (function
               | Level.MissileDamaged { damage; _ } -> damage > 0
               | _ -> false)
             missile_hit.thing_interactions);
      let same_species_missile_level = Level.load_by_name wad "E1M1" in
      Level.move_thing same_species_missile_level 0 (512 * Fixed.fracunit)
        (512 * Fixed.fracunit);
      let troop_info =
        match Mobj_info.by_doomednum 3001 with
        | Some info -> info
        | None -> failwith "missing imp info"
      in
      let troopshot_info = Level.require_mobj_info "MT_TROOPSHOT" in
      let missile_source =
        Level.spawn_runtime_mobj same_species_missile_level troop_info
          (140 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      let missile_target =
        Level.spawn_runtime_mobj same_species_missile_level troop_info
          (64 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      let same_species_missile =
        Level.spawn_runtime_mobj same_species_missile_level
          ~target:(Some missile_source.index)
          troopshot_info (64 * Fixed.fracunit) (64 * Fixed.fracunit)
          (32 * Fixed.fracunit)
      in
      let same_species_health = missile_target.health in
      let same_species_hit =
        Level.check_position same_species_missile_level same_species_missile.index
          missile_target.x missile_target.y
      in
      check "source-species missile is blocked"
        (not same_species_hit.ok);
      check "source-species missile does no damage"
        (missile_target.health = same_species_health);
      check "source-species missile records blocked target"
        (List.mem (Level.MissileBlocked missile_target.index)
           same_species_hit.thing_interactions);
      let kill_level = Level.load_by_name wad "E1M1" in
      let killer =
        match kill_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      kill_level.setup.mobjs.(4).flags <-
        kill_level.setup.mobjs.(4).flags lor Level.mf_missile;
      kill_level.setup.mobjs.(1).health <- 1;
      let kill_hit =
        Level.check_position kill_level 4 (96 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "missile death increments kill count and drops item"
        (not kill_hit.ok
        && killer.killcount = 1
        && Array.length kill_level.setup.mobjs = 10
        && kill_level.setup.thinkers = [| 0; 1; 2; 3; 4; 5; 6; 7; 8; 9 |]
        && kill_level.setup.mobjs.(1).state_name = "S_POSS_DIE1"
        && kill_level.setup.mobjs.(1).sprite = "SPR_POSS"
        && kill_level.setup.mobjs.(1).frame = 7
        && kill_level.setup.mobjs.(1).tics >= 1
        && kill_level.setup.mobjs.(1).flags land Level.mf_solid <> 0
        && kill_level.setup.mobjs.(9).Level.info.Mobj_info.name = "MT_CLIP"
        && kill_level.setup.mobjs.(9).state_name = "S_CLIP"
        && kill_level.setup.mobjs.(9).sprite = "SPR_CLIP"
        && kill_level.setup.mobjs.(9).frame = 0
        && kill_level.setup.mobjs.(9).flags land Level.mf_dropped <> 0
        && List.mem 9 kill_level.sectors.(0).thinglist
        && List.mem 9 kill_level.setup.blocklinks.(0));
      let monster_kill_level = Level.load_by_name wad "E1M1" in
      let monster_kill_player =
        match monster_kill_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      monster_kill_level.setup.mobjs.(1).health <- 1;
      ignore (Level.damage_mobj ~source_index:2 monster_kill_level 1 1000);
      check "non-player monster kill counts for player zero outside netgame"
        (monster_kill_player.killcount = 1);
      let net_monster_kill_level =
        Level.load_by_name
          ~spawn_options:{ Level.default_spawn_options with netgame = true }
          wad "E1M1"
      in
      let net_monster_kill_player =
        match net_monster_kill_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      net_monster_kill_level.setup.mobjs.(1).health <- 1;
      ignore
        (Level.damage_mobj ~source_index:2 net_monster_kill_level 1 1000);
      check "non-player monster kill does not count for player zero in netgame"
        (net_monster_kill_player.killcount = 0);
      let first_death_tics = kill_level.setup.mobjs.(1).tics in
      for _ = 1 to first_death_tics do
        Level.run_thinkers kill_level
      done;
      check "mobj thinker advances death state"
        (kill_level.setup.mobjs.(1).state_name = "S_POSS_DIE2"
        && kill_level.setup.mobjs.(1).frame = 8
        && kill_level.setup.mobjs.(1).tics = 5
        &&
        match kill_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginMobj 1; sound_name; _ } :: _ ->
            List.mem sound_name [ "sfx_podth1"; "sfx_podth2"; "sfx_podth3" ]
        | _ -> false);
      for _ = 1 to 5 do
        Level.run_thinkers kill_level
      done;
      check "A_Fall action clears monster solidity"
        (kill_level.setup.mobjs.(1).state_name = "S_POSS_DIE3"
        && kill_level.setup.mobjs.(1).frame = 9
        && kill_level.setup.mobjs.(1).flags land Level.mf_solid = 0);
      let null_level = Level.load_by_name wad "E1M1" in
      let removed_by_null =
        Level.set_mobj_state null_level null_level.setup.mobjs.(4) 1
      in
      Level.run_thinkers null_level;
      check "zero tic state chains remove mobj"
        ((not removed_by_null)
        && null_level.setup.mobjs.(4).removed
        && null_level.setup.mobjs.(4).sprite = "SPR_TROO"
        && null_level.setup.mobjs.(4).frame = 0
        && not (List.mem 4 null_level.sectors.(0).thinglist)
        && not (List.mem 4 null_level.setup.blocklinks.(0))
        && null_level.setup.thinkers = [| 0; 1; 2; 3; 5; 6; 7; 8 |]);
      let xy_level = Level.load_by_name wad "E1M1" in
      let xy_mobj = xy_level.setup.mobjs.(0) in
      xy_mobj.flags <- xy_mobj.flags lor Level.mf_noclip;
      xy_mobj.momx <- 8 * Fixed.fracunit;
      let old_x = xy_mobj.x in
      Level.run_thinkers xy_level;
      check "mobj thinker applies xy movement and friction"
        (xy_mobj.x = old_x + (8 * Fixed.fracunit)
        && xy_mobj.momx = Fixed.mul (8 * Fixed.fracunit) Level.friction);
      let z_level = Level.load_by_name wad "E1M1" in
      let z_mobj = z_level.setup.mobjs.(0) in
      z_mobj.z <- z_mobj.floorz + (10 * Fixed.fracunit);
      z_mobj.momz <- 0;
      Level.run_thinkers z_level;
      check "mobj thinker applies airborne gravity"
        (z_mobj.z = z_mobj.floorz + (10 * Fixed.fracunit)
        && z_mobj.momz = -2 * Level.gravity);
      let float_level = Level.load_by_name wad "E1M1" in
      let float_info =
        match Mobj_info.by_doomednum 3005 with
        | Some info -> info
        | None -> failwith "missing cacodemon info"
      in
      let floater =
        Level.spawn_runtime_mobj float_level float_info (96 * Fixed.fracunit)
          (64 * Fixed.fracunit) (24 * Fixed.fracunit)
      in
      let float_target = float_level.setup.mobjs.(0) in
      float_target.z <- 72 * Fixed.fracunit;
      floater.target <- Some float_target.index;
      floater.momz <- Fixed.fracunit;
      Level.run_thinkers float_level;
      check "floating monster tracks target height during z movement"
        (floater.z = 29 * Fixed.fracunit && floater.momz = Fixed.fracunit);
      floater.flags <- floater.flags lor Level.mf_infloat;
      floater.z <- 24 * Fixed.fracunit;
      Level.run_thinkers float_level;
      check "MF_INFLOAT suppresses automatic target-height tracking"
        (floater.z = 25 * Fixed.fracunit);
      let float_clear_level = Level.load_by_name wad "E1M1" in
      let float_clear =
        Level.spawn_runtime_mobj float_clear_level float_info (96 * Fixed.fracunit)
          (64 * Fixed.fracunit) (24 * Fixed.fracunit)
      in
      float_clear.target <- Some 0;
      float_clear.flags <- float_clear.flags lor Level.mf_infloat lor Level.mf_noclip;
      float_clear.momx <- Fixed.fracunit;
      let float_move_x = float_clear.x in
      Level.run_thinkers float_clear_level;
      check
        (Printf.sprintf
           "successful floating monster move clears MF_INFLOAT (flags=%x x=%d \
            before=%d momx=%d)"
           float_clear.flags float_clear.x float_move_x float_clear.momx)
        (float_clear.flags land Level.mf_infloat = 0
        && float_clear.flags land Level.mf_noclip <> 0
        && float_clear.x <> float_move_x);
      let missile_floor_level = Level.load_by_name wad "E1M1" in
      let missile_floor = missile_floor_level.setup.mobjs.(1) in
      missile_floor.flags <- missile_floor.flags lor Level.mf_missile;
      missile_floor.z <- missile_floor.floorz + Fixed.fracunit;
      missile_floor.momz <- -2 * Fixed.fracunit;
      Level.run_thinkers missile_floor_level;
      check "missile z impact explodes and clears missile flag"
        (missile_floor.state_name = "S_POSS_DIE1"
        && missile_floor.flags land Level.mf_missile = 0
        && missile_floor.momx = 0 && missile_floor.momy = 0
        && missile_floor.momz = 0);
      let rocket_explode_level = Level.load_by_name wad "E1M1" in
      let rocket =
        Level.spawn_runtime_mobj rocket_explode_level
          (Level.require_mobj_info "MT_ROCKET")
          (64 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      rocket_explode_level.setup.sound_events <- [];
      Level.explode_missile rocket_explode_level rocket;
      check "P_ExplodeMissile records missile death sound"
        (rocket.state_name = "S_EXPLODE1"
        && rocket.flags land Level.mf_missile = 0
        && List.exists
             (fun (event : Level.sound_event) ->
               event.sound_origin = Level.SoundOriginMobj rocket.index
               && event.sound_name = "sfx_barexp")
             rocket_explode_level.setup.sound_events);
      let missile_sky_level = Level.load_by_name wad "E1M1" in
      let missile_sky = missile_sky_level.setup.mobjs.(1) in
      Level.move_thing missile_sky_level 1 (96 * Fixed.fracunit) (64 * Fixed.fracunit);
      missile_sky_level.sectors.(1) <-
        { missile_sky_level.sectors.(1) with Level.ceilingpic = "F_SKY1" };
      missile_sky.flags <- missile_sky.flags lor Level.mf_missile;
      missile_sky.z <- 64 * Fixed.fracunit;
      missile_sky.momx <- 40 * Fixed.fracunit;
      ignore (Level.xy_movement missile_sky_level 1);
      check "missile hitting sky hack wall is removed without exploding"
        (missile_sky.removed
        && missile_sky.flags land Level.mf_missile <> 0
        && missile_sky.state_name = "S_POSS_STND");
      let nightmare_respawn_level =
        Level.load_by_name
          ~spawn_options:{ Level.default_spawn_options with skill = Nightmare }
          wad "E1M1"
      in
      let nightmare_corpse = nightmare_respawn_level.setup.mobjs.(1) in
      Level.move_thing nightmare_respawn_level 0 (16 * Fixed.fracunit)
        (96 * Fixed.fracunit);
      ignore (Level.damage_mobj ~source_index:0 nightmare_respawn_level 1 10000);
      nightmare_corpse.tics <- -1;
      nightmare_corpse.movecount <- 12 * 35;
      for _ = 1 to 12000 do
        if not nightmare_corpse.removed then Level.run_thinkers nightmare_respawn_level
      done;
      let respawned =
        nightmare_respawn_level.setup.mobjs.(
          Array.length nightmare_respawn_level.setup.mobjs - 1)
      in
      check "nightmare corpse respawns with teleport fogs and reaction time"
        (nightmare_corpse.removed
        && respawned.info.name = nightmare_corpse.info.name
        && respawned.x = nightmare_corpse.spawnpoint.Map_data.x * Fixed.fracunit
        && respawned.y = nightmare_corpse.spawnpoint.y * Fixed.fracunit
        && respawned.reactiontime = 18
        && List.length
             (List.filter
                (fun (event : Level.sound_event) -> event.sound_name = "sfx_telept")
                nightmare_respawn_level.setup.sound_events)
           >= 2);
      let xdeath_level = Level.load_by_name wad "E1M1" in
      xdeath_level.setup.mobjs.(1).health <- 1;
      let xdeath_hit = Level.damage_mobj ~source_index:0 xdeath_level 1 10000 in
      check "extreme death uses xdeath state"
        (xdeath_hit
        && xdeath_level.setup.mobjs.(1).state_name = "S_POSS_XDIE1");
      let first_xdeath_tics = xdeath_level.setup.mobjs.(1).tics in
      for _ = 1 to first_xdeath_tics do
        Level.run_thinkers xdeath_level
      done;
      check "A_XScream records slop sound"
        (xdeath_level.setup.mobjs.(1).state_name = "S_POSS_XDIE2"
        &&
        match xdeath_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginMobj 1; sound_name = "sfx_slop"; _ }
          :: _ ->
            true
        | _ -> false);
      let pain_level = Level.load_by_name wad "E1M1" in
      Level.move_thing pain_level 4 (220 * Fixed.fracunit) (96 * Fixed.fracunit);
      pain_level.setup.mobjs.(0).flags <-
        pain_level.setup.mobjs.(0).flags lor Level.mf_missile;
      let pain_hit =
        Level.check_position pain_level 0 (96 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "surviving damage can enter pain state"
        (not pain_hit.ok
        && pain_level.setup.mobjs.(1).health > 0
        && pain_level.setup.mobjs.(1).flags land Level.mf_justhit <> 0
        && pain_level.setup.mobjs.(1).state_name = "S_POSS_PAIN"
        && pain_level.setup.mobjs.(1).sprite = "SPR_POSS"
        && pain_level.setup.mobjs.(1).frame = 6);
      for _ = 1 to 3 do
        Level.run_thinkers pain_level
      done;
      check "A_Pain records pain sound"
        (pain_level.setup.mobjs.(1).state_name = "S_POSS_PAIN2"
        &&
        match pain_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginMobj 1; sound_name = "sfx_popain"; _ }
          :: _ ->
            true
        | _ -> false);
      let player_scream_level = Level.load_by_name wad "E1M1" in
      ignore
        (Level.set_mobj_state player_scream_level
           player_scream_level.setup.mobjs.(0) 159);
      check "A_PlayerScream records normal player death sound"
        (match player_scream_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginMobj 0; sound_name = "sfx_pldeth"; _ }
          :: _ ->
            true
        | _ -> false);
      let commercial_scream_level =
        Level.load_by_name
          ~spawn_options:{ Level.default_spawn_options with commercial = true }
          wad "E1M1"
      in
      commercial_scream_level.setup.mobjs.(0).health <- -51;
      ignore
        (Level.set_mobj_state commercial_scream_level
           commercial_scream_level.setup.mobjs.(0) 159);
      check "A_PlayerScream records commercial high death sound"
        (match commercial_scream_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginMobj 0; sound_name = "sfx_pdiehi"; _ }
          :: _ ->
            true
        | _ -> false);
      let footstep_level = Level.load_by_name wad "E1M1" in
      let footstep_actor = footstep_level.setup.mobjs.(1) in
      footstep_actor.target <- Some 0;
      footstep_actor.movedir <- Level.di_east;
      footstep_actor.movecount <- 6;
      footstep_actor.reactiontime <- 3;
      footstep_actor.momx <- 0;
      footstep_actor.momy <- 0;
      ignore (Level.set_mobj_state footstep_level footstep_actor 676);
      ignore (Level.set_mobj_state footstep_level footstep_actor 682);
      ignore (Level.set_mobj_state footstep_level footstep_actor 635);
      check "boss footstep actions record sound events and chase"
        (List.exists
           (fun (event : Level.sound_event) ->
             event.sound_origin = Level.SoundOriginMobj 1
             && event.sound_name = "sfx_hoof")
           footstep_level.setup.sound_events
        && List.exists
             (fun (event : Level.sound_event) ->
               event.sound_origin = Level.SoundOriginMobj 1
               && event.sound_name = "sfx_metal")
             footstep_level.setup.sound_events
        && List.exists
             (fun (event : Level.sound_event) ->
               event.sound_origin = Level.SoundOriginMobj 1
               && event.sound_name = "sfx_bspwlk")
             footstep_level.setup.sound_events
        && footstep_actor.reactiontime = 0);
      let look_level = Level.load_by_name wad "E1M1" in
      look_level.setup.mobjs.(1).target <- None;
      look_level.setup.mobjs.(1).threshold <- 12;
      look_level.setup.mobjs.(1).lastlook <- 0;
      look_level.setup.mobjs.(1).angle <-
        Doomport.Tables.point_to_angle2 look_level.setup.mobjs.(1).x
          look_level.setup.mobjs.(1).y look_level.setup.mobjs.(0).x
          look_level.setup.mobjs.(0).y;
      ignore (Level.set_mobj_state look_level look_level.setup.mobjs.(1) 174);
      check "A_Look wakes visible monster and records sight sound"
        (look_level.setup.mobjs.(1).state_name = "S_POSS_RUN1"
        && look_level.setup.mobjs.(1).target = Some 0
        && look_level.setup.mobjs.(1).threshold = 0
        &&
        match look_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginMobj 1; sound_name; _ } :: _ ->
            List.mem sound_name [ "sfx_posit1"; "sfx_posit2"; "sfx_posit3" ]
        | _ -> false);
      let behind_level = Level.load_by_name wad "E1M1" in
      Level.move_thing behind_level 0 (64 * Fixed.fracunit) (64 * Fixed.fracunit);
      Level.move_thing behind_level 1 (256 * Fixed.fracunit) (64 * Fixed.fracunit);
      behind_level.setup.mobjs.(1).angle <- 0;
      behind_level.setup.mobjs.(1).lastlook <- 0;
      ignore
        (Level.set_mobj_state behind_level behind_level.setup.mobjs.(1) 174);
      check "A_Look ignores far players behind actor"
        (behind_level.setup.mobjs.(1).state_name = "S_POSS_STND"
        && behind_level.setup.mobjs.(1).target = None);
      let close_behind_level = Level.load_by_name wad "E1M1" in
      Level.move_thing close_behind_level 0 (64 * Fixed.fracunit) (64 * Fixed.fracunit);
      Level.move_thing close_behind_level 1 (96 * Fixed.fracunit) (64 * Fixed.fracunit);
      close_behind_level.setup.mobjs.(1).angle <- 0;
      close_behind_level.setup.mobjs.(1).lastlook <- 0;
      ignore
        (Level.set_mobj_state close_behind_level
           close_behind_level.setup.mobjs.(1) 174);
      check "A_Look wakes for close players behind actor"
        (close_behind_level.setup.mobjs.(1).state_name = "S_POSS_RUN1"
        && close_behind_level.setup.mobjs.(1).target = Some 0);
      let lastlook_level = Level.load_by_name wad "E1M1" in
      let base_player =
        match lastlook_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      lastlook_level.setup.players.(0) <- Some { base_player with health = 0 };
      lastlook_level.setup.players.(1) <- Some { base_player with health = 100 };
      lastlook_level.setup.mobjs.(1).lastlook <- 0;
      ignore
        (Level.set_mobj_state lastlook_level lastlook_level.setup.mobjs.(1) 174);
      check "A_Look leaves lastlook on successful target slot"
        (lastlook_level.setup.mobjs.(1).state_name = "S_POSS_RUN1"
        && lastlook_level.setup.mobjs.(1).target = Some 0
        && lastlook_level.setup.mobjs.(1).lastlook = 1);
      let two_player_scan_level = Level.load_by_name wad "E1M1" in
      let base_player =
        match two_player_scan_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      two_player_scan_level.setup.players.(0) <- Some { base_player with health = 0 };
      two_player_scan_level.setup.players.(1) <- Some { base_player with health = 0 };
      two_player_scan_level.setup.players.(2) <- Some { base_player with health = 100 };
      two_player_scan_level.setup.mobjs.(1).lastlook <- 0;
      ignore
        (Level.set_mobj_state two_player_scan_level
           two_player_scan_level.setup.mobjs.(1) 174);
      check "P_LookForPlayers checks only two active player slots per call"
        (two_player_scan_level.setup.mobjs.(1).state_name = "S_POSS_STND"
        && two_player_scan_level.setup.mobjs.(1).target = None
        && two_player_scan_level.setup.mobjs.(1).lastlook = 2);
      let reject_level = Level.load_by_name wad "E1M1" in
      check "P_CheckSight allows same-sector sight before REJECT veto"
        (Level.check_sight reject_level reject_level.setup.mobjs.(1)
           reject_level.setup.mobjs.(0));
      Bytes.set reject_level.rejectmatrix 0 (Char.chr 1);
      check "P_CheckSight rejects through REJECT table before BSP traversal"
        (not
           (Level.check_sight reject_level reject_level.setup.mobjs.(1)
              reject_level.setup.mobjs.(0)));
      ignore (Level.set_mobj_state reject_level reject_level.setup.mobjs.(1) 174);
      check "A_Look stays idle when REJECT table blocks sight"
        (reject_level.setup.mobjs.(1).state_name = "S_POSS_STND"
        && reject_level.setup.mobjs.(1).target = None
        && reject_level.setup.sound_events = []);
      let closed_opening_level = Level.load_by_name wad "E1M1" in
      closed_opening_level.vertexes.(1) <-
        { Level.x = 80 * Fixed.fracunit; y = 0 };
      closed_opening_level.vertexes.(2) <-
        { Level.x = 80 * Fixed.fracunit; y = 128 * Fixed.fracunit };
      closed_opening_level.sectors.(1) <-
        {
          closed_opening_level.sectors.(1) with
          Level.floorheight = 128 * Fixed.fracunit;
          ceilingheight = 128 * Fixed.fracunit;
        };
      closed_opening_level.lines.(1) <-
        {
          closed_opening_level.lines.(1) with
          Level.v1 = 1;
          v2 = 2;
          dx = 0;
          dy = 128 * Fixed.fracunit;
          flags = Doomport.Map_data.ml_twosided;
          frontsector = Some 0;
          backsector = Some 1;
          bbox =
            [|
              80 * Fixed.fracunit;
              80 * Fixed.fracunit;
              0;
              128 * Fixed.fracunit;
            |];
          slopetype = Level.ST_VERTICAL;
        };
      closed_opening_level.segs.(0) <-
        {
          closed_opening_level.segs.(0) with
          Level.linedef = 1;
          frontsector = 0;
          backsector = Some 1;
        };
      closed_opening_level.setup.mobjs.(1).x <- 96 * Fixed.fracunit;
      closed_opening_level.setup.mobjs.(1).y <- 64 * Fixed.fracunit;
      check "P_CheckSight rejects closed two-sided opening"
        (not
           (Level.check_sight closed_opening_level
              closed_opening_level.setup.mobjs.(1)
              closed_opening_level.setup.mobjs.(0)));
      let open_slope_level = Level.load_by_name wad "E1M1" in
      open_slope_level.vertexes.(1) <- { Level.x = 80 * Fixed.fracunit; y = 0 };
      open_slope_level.vertexes.(2) <-
        { Level.x = 80 * Fixed.fracunit; y = 128 * Fixed.fracunit };
      open_slope_level.sectors.(1) <-
        {
          open_slope_level.sectors.(1) with
          Level.floorheight = 0;
          ceilingheight = 64 * Fixed.fracunit;
        };
      open_slope_level.lines.(1) <-
        {
          open_slope_level.lines.(1) with
          Level.v1 = 1;
          v2 = 2;
          dx = 0;
          dy = 128 * Fixed.fracunit;
          flags = Doomport.Map_data.ml_twosided;
          frontsector = Some 0;
          backsector = Some 1;
          bbox =
            [|
              80 * Fixed.fracunit;
              80 * Fixed.fracunit;
              0;
              128 * Fixed.fracunit;
            |];
          slopetype = Level.ST_VERTICAL;
        };
      open_slope_level.segs.(0) <-
        {
          open_slope_level.segs.(0) with
          Level.linedef = 1;
          frontsector = 0;
          backsector = Some 1;
        };
      Level.move_thing open_slope_level 0 0 (64 * Fixed.fracunit);
      Level.move_thing open_slope_level 1 (96 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      check "P_CheckSight keeps sight through open slope window"
        (Level.check_sight open_slope_level open_slope_level.setup.mobjs.(1)
           open_slope_level.setup.mobjs.(0));
      let closed_slope_level = Level.load_by_name wad "E1M1" in
      closed_slope_level.vertexes.(1) <-
        { Level.x = 80 * Fixed.fracunit; y = 0 };
      closed_slope_level.vertexes.(2) <-
        { Level.x = 80 * Fixed.fracunit; y = 128 * Fixed.fracunit };
      closed_slope_level.sectors.(1) <-
        {
          closed_slope_level.sectors.(1) with
          Level.floorheight = 0;
          ceilingheight = 24 * Fixed.fracunit;
        };
      closed_slope_level.lines.(1) <-
        {
          closed_slope_level.lines.(1) with
          Level.v1 = 1;
          v2 = 2;
          dx = 0;
          dy = 128 * Fixed.fracunit;
          flags = Doomport.Map_data.ml_twosided;
          frontsector = Some 0;
          backsector = Some 1;
          bbox =
            [|
              80 * Fixed.fracunit;
              80 * Fixed.fracunit;
              0;
              128 * Fixed.fracunit;
            |];
          slopetype = Level.ST_VERTICAL;
        };
      closed_slope_level.segs.(0) <-
        {
          closed_slope_level.segs.(0) with
          Level.linedef = 1;
          frontsector = 0;
          backsector = Some 1;
        };
      Level.move_thing closed_slope_level 0 0 (64 * Fixed.fracunit);
      Level.move_thing closed_slope_level 1 (96 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      check "P_CheckSight rejects when ceiling slope closes sight window"
        (not
           (Level.check_sight closed_slope_level
              closed_slope_level.setup.mobjs.(1)
              closed_slope_level.setup.mobjs.(0)));
      let sight_blocked_level = Level.load_by_name wad "E1M1" in
      sight_blocked_level.vertexes.(1) <- { Level.x = 80 * Fixed.fracunit; y = 0 };
      sight_blocked_level.vertexes.(2) <-
        { Level.x = 80 * Fixed.fracunit; y = 128 * Fixed.fracunit };
      sight_blocked_level.lines.(1) <-
        {
          sight_blocked_level.lines.(1) with
          Level.v1 = 1;
          v2 = 2;
          dx = 0;
          dy = 128 * Fixed.fracunit;
          flags = 0;
          frontsector = Some 0;
          backsector = None;
          bbox =
            [|
              80 * Fixed.fracunit;
              80 * Fixed.fracunit;
              0;
              128 * Fixed.fracunit;
            |];
          slopetype = Level.ST_VERTICAL;
        };
      sight_blocked_level.segs.(0) <-
        { sight_blocked_level.segs.(0) with Level.linedef = 1 };
      sight_blocked_level.setup.mobjs.(1).x <- 96 * Fixed.fracunit;
      sight_blocked_level.setup.mobjs.(1).y <- 64 * Fixed.fracunit;
      check "P_CheckSight rejects one-sided blocking line"
        (not
           (Level.check_sight sight_blocked_level sight_blocked_level.setup.mobjs.(1)
              sight_blocked_level.setup.mobjs.(0)));
      ignore
        (Level.set_mobj_state sight_blocked_level
           sight_blocked_level.setup.mobjs.(1) 174);
      check "A_Look stays idle when sight is blocked"
        (sight_blocked_level.setup.mobjs.(1).state_name = "S_POSS_STND"
        && sight_blocked_level.setup.mobjs.(1).target = None
        && sight_blocked_level.setup.sound_events = []);
      let soundtarget_level = Level.load_by_name wad "E1M1" in
      soundtarget_level.sectors.(0).soundtarget <- Some 0;
      ignore
        (Level.set_mobj_state soundtarget_level
           soundtarget_level.setup.mobjs.(1) 174);
      check "A_Look accepts sector soundtarget"
        (soundtarget_level.setup.mobjs.(1).state_name = "S_POSS_RUN1"
        && soundtarget_level.setup.mobjs.(1).target = Some 0);
      let noise_level = Level.load_by_name wad "E1M1" in
      Level.noise_alert noise_level ~target_index:0 ~emitter_index:0;
      check "noise alert floods adjacent open sectors"
        (noise_level.sectors.(0).soundtarget = Some 0
        && noise_level.sectors.(1).soundtarget = Some 0);
      noise_level.setup.mobjs.(1).sector <- 1;
      noise_level.setup.mobjs.(1).target <- None;
      ignore (Level.set_mobj_state noise_level noise_level.setup.mobjs.(1) 174);
      check "A_Look wakes from propagated noise target"
        (noise_level.setup.mobjs.(1).state_name = "S_POSS_RUN1"
        && noise_level.setup.mobjs.(1).target = Some 0);
      with_temp_file "doomport-soundblock.wad" soundblock_wad_bytes (fun path ->
          let soundblock_wad = Wad.init_file path in
          let soundblock_level = Level.load_by_name soundblock_wad "E1M1" in
          Level.noise_alert soundblock_level ~target_index:0 ~emitter_index:0;
          check "noise alert stops after second sound block"
            (soundblock_level.sectors.(0).soundtarget = Some 0
            && soundblock_level.sectors.(1).soundtarget = Some 0
            && soundblock_level.sectors.(2).soundtarget = None));
      let dead_player_look_level = Level.load_by_name wad "E1M1" in
      let dead_player =
        match dead_player_look_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      dead_player.health <- 0;
      dead_player_look_level.setup.mobjs.(0).flags <-
        dead_player_look_level.setup.mobjs.(0).flags land lnot Level.mf_shootable;
      dead_player_look_level.sectors.(dead_player_look_level.setup.mobjs.(1).sector)
        .soundtarget <-
        Some 0;
      ignore
        (Level.set_mobj_state dead_player_look_level
           dead_player_look_level.setup.mobjs.(1) 174);
      check "A_Look ignores non-shootable soundtarget player"
        (dead_player_look_level.setup.mobjs.(1).state_name = "S_POSS_STND"
        && dead_player_look_level.setup.mobjs.(1).target = None
        && dead_player_look_level.setup.sound_events = []);
      let chase_level = Level.load_by_name wad "E1M1" in
      for i = 2 to Array.length chase_level.setup.mobjs - 1 do
        Level.move_thing chase_level i ((256 + (i * 16)) * Fixed.fracunit)
          (256 * Fixed.fracunit)
      done;
      Level.move_thing chase_level 0 (96 * Fixed.fracunit) (96 * Fixed.fracunit);
      Level.move_thing chase_level 1 (32 * Fixed.fracunit) (32 * Fixed.fracunit);
      let chaser = chase_level.setup.mobjs.(1) in
      chaser.target <- Some 0;
      chaser.reactiontime <- 2;
      chaser.threshold <- 3;
      chaser.movecount <- 1;
      chaser.movedir <- Level.di_east;
      ignore (Level.set_mobj_state chase_level chaser 176);
      check "A_Chase counts down and sets movement intent"
        (chaser.state_name = "S_POSS_RUN1"
        && chaser.reactiontime = 1
        && chaser.threshold = 2
        && chaser.movedir = Level.di_east
        && chaser.movecount = 0
        && chaser.momx <> 0);
      let old_chase_x = chaser.x in
      chaser.flags <- chaser.flags lor Level.mf_noclip;
      Level.run_thinkers chase_level;
      check "A_Chase momentum advances through mobj thinker" (chaser.x <> old_chase_x);
      let chase_select_level = Level.load_by_name wad "E1M1" in
      for i = 2 to Array.length chase_select_level.setup.mobjs - 1 do
        Level.move_thing chase_select_level i ((256 + (i * 16)) * Fixed.fracunit)
          (256 * Fixed.fracunit)
      done;
      Level.move_thing chase_select_level 0 (96 * Fixed.fracunit)
        (96 * Fixed.fracunit);
      Level.move_thing chase_select_level 1 (32 * Fixed.fracunit)
        (32 * Fixed.fracunit);
      let chase_select_actor = chase_select_level.setup.mobjs.(1) in
      chase_select_actor.target <- Some 0;
      chase_select_actor.movecount <- 0;
      chase_select_actor.movedir <- Level.di_nodir;
      ignore (Level.set_mobj_state chase_select_level chase_select_actor 176);
      check "A_Chase selects new direction without moving on expired movecount"
        (chase_select_actor.movedir <> Level.di_nodir
        && chase_select_actor.momx = 0
        && chase_select_actor.momy = 0);
      let chase_turn_level = Level.load_by_name wad "E1M1" in
      for i = 2 to Array.length chase_turn_level.setup.mobjs - 1 do
        Level.move_thing chase_turn_level i ((256 + (i * 16)) * Fixed.fracunit)
          (256 * Fixed.fracunit)
      done;
      Level.move_thing chase_turn_level 0 (96 * Fixed.fracunit)
        (96 * Fixed.fracunit);
      Level.move_thing chase_turn_level 1 (32 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      let turning_chaser = chase_turn_level.setup.mobjs.(1) in
      turning_chaser.target <- Some 0;
      turning_chaser.angle <- 0;
      turning_chaser.movedir <- Level.di_north;
      turning_chaser.movecount <- 10;
      ignore (Level.set_mobj_state chase_turn_level turning_chaser 176);
      check
        (Printf.sprintf
           "A_Chase turns toward movement direction by 45 degrees (actor=%s \
            state=%s angle=%d movedir=%d)"
           turning_chaser.info.name turning_chaser.state_name turning_chaser.angle
           turning_chaser.movedir)
        (turning_chaser.angle = Level.ang90 / 2
        && turning_chaser.movedir = Level.di_north);
      let just_attacked_level = Level.load_by_name wad "E1M1" in
      for i = 2 to Array.length just_attacked_level.setup.mobjs - 1 do
        Level.move_thing just_attacked_level i
          ((288 + (i * 16)) * Fixed.fracunit) (288 * Fixed.fracunit)
      done;
      Level.move_thing just_attacked_level 0 (64 * Fixed.fracunit)
        (96 * Fixed.fracunit);
      Level.move_thing just_attacked_level 1 (32 * Fixed.fracunit)
        (32 * Fixed.fracunit);
      let just_attacked_actor = just_attacked_level.setup.mobjs.(1) in
      just_attacked_actor.target <- Some 0;
      just_attacked_actor.flags <-
        just_attacked_actor.flags lor Level.mf_justattacked;
      just_attacked_actor.movedir <- Level.di_nodir;
      ignore (Level.set_mobj_state just_attacked_level just_attacked_actor 176);
      check "A_Chase JUSTATTACKED picks new chase direction on non-nightmare"
        (just_attacked_actor.flags land Level.mf_justattacked = 0
        && just_attacked_actor.movedir <> Level.di_nodir
        && just_attacked_actor.state_name = "S_POSS_RUN1");
      let nightmare_just_level =
        Level.load_by_name
          ~spawn_options:{ Level.default_spawn_options with skill = Nightmare }
          wad "E1M1"
      in
      Level.move_thing nightmare_just_level 0 (64 * Fixed.fracunit)
        (96 * Fixed.fracunit);
      Level.move_thing nightmare_just_level 1 (32 * Fixed.fracunit)
        (32 * Fixed.fracunit);
      let nightmare_just_actor = nightmare_just_level.setup.mobjs.(1) in
      nightmare_just_actor.target <- Some 0;
      nightmare_just_actor.flags <-
        nightmare_just_actor.flags lor Level.mf_justattacked;
      nightmare_just_actor.movedir <- Level.di_nodir;
      ignore (Level.set_mobj_state nightmare_just_level nightmare_just_actor 176);
      check "A_Chase JUSTATTACKED skips new direction on nightmare"
        (nightmare_just_actor.flags land Level.mf_justattacked = 0
        && nightmare_just_actor.movedir = Level.di_nodir);
      let nightmare_missile_level =
        Level.load_by_name
          ~spawn_options:{ Level.default_spawn_options with skill = Nightmare }
          wad "E1M1"
      in
      for i = 2 to Array.length nightmare_missile_level.setup.mobjs - 1 do
        Level.move_thing nightmare_missile_level i
          ((320 + (i * 16)) * Fixed.fracunit) (320 * Fixed.fracunit)
      done;
      Level.move_thing nightmare_missile_level 0 (96 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      Level.move_thing nightmare_missile_level 1 (32 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      let nightmare_missile_actor = nightmare_missile_level.setup.mobjs.(1) in
      nightmare_missile_actor.target <- Some 0;
      nightmare_missile_actor.movecount <- 8;
      nightmare_missile_actor.reactiontime <- 0;
      nightmare_missile_actor.flags <-
        nightmare_missile_actor.flags lor Level.mf_justhit;
      ignore (Level.set_mobj_state nightmare_missile_level nightmare_missile_actor 176);
      check "A_Chase nightmare missile check ignores movecount gate"
        (nightmare_missile_actor.state_name <> "S_POSS_RUN1"
        && nightmare_missile_actor.flags land Level.mf_justhit = 0
        && nightmare_missile_actor.flags land Level.mf_justattacked <> 0);
      let normal_missile_gate_level = Level.load_by_name wad "E1M1" in
      for i = 2 to Array.length normal_missile_gate_level.setup.mobjs - 1 do
        Level.move_thing normal_missile_gate_level i
          ((320 + (i * 16)) * Fixed.fracunit) (320 * Fixed.fracunit)
      done;
      Level.move_thing normal_missile_gate_level 0 (96 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      Level.move_thing normal_missile_gate_level 1 (32 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      let normal_missile_gate_actor = normal_missile_gate_level.setup.mobjs.(1) in
      normal_missile_gate_actor.target <- Some 0;
      normal_missile_gate_actor.movecount <- 8;
      normal_missile_gate_actor.reactiontime <- 0;
      normal_missile_gate_actor.flags <-
        normal_missile_gate_actor.flags lor Level.mf_justhit;
      ignore
        (Level.set_mobj_state normal_missile_gate_level normal_missile_gate_actor
           176);
      check "A_Chase non-nightmare movecount gates missile check"
        (normal_missile_gate_actor.state_name = "S_POSS_RUN1"
        && normal_missile_gate_actor.flags land Level.mf_justhit <> 0
        && normal_missile_gate_actor.flags land Level.mf_justattacked = 0);
      let net_retarget_level =
        Level.load_by_name
          ~spawn_options:{ Level.default_spawn_options with netgame = true }
          wad "E1M1"
      in
      let second_player_mobj =
        Level.spawn_runtime_mobj net_retarget_level
          (Level.require_mobj_info "MT_PLAYER")
          ~spawnpoint:
            { Map_data.x = 140; y = 96; angle = 0; type_ = 2; options = 7 }
          (140 * Fixed.fracunit) (96 * Fixed.fracunit) 0
      in
      let base_player =
        match net_retarget_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      net_retarget_level.setup.players.(1) <-
        Some { base_player with Level.mobj_index = second_player_mobj.index };
      let net_actor = net_retarget_level.setup.mobjs.(1) in
      Level.move_thing net_retarget_level 0 (96 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      Level.move_thing net_retarget_level 1 (140 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      net_actor.sector <- 1;
      second_player_mobj.sector <- 1;
      net_actor.target <- Some 0;
      net_actor.lastlook <- 1;
      net_actor.threshold <- 0;
      net_actor.movecount <- 1;
      let reject_index =
        (net_actor.sector * Array.length net_retarget_level.sectors)
        + net_retarget_level.setup.mobjs.(0).sector
      in
      Bytes.set net_retarget_level.rejectmatrix (reject_index lsr 3)
        (Char.chr (1 lsl (reject_index land 7)));
      ignore (Level.set_mobj_state net_retarget_level net_actor 176);
      check
        (Printf.sprintf
           "A_Chase netgame retargets when current target is unseen target=%s \
            movecount=%d mom=(%d,%d) sectors actor=%d p0=%d p1=%d sight0=%b \
            sight1=%b"
           (match net_actor.target with
           | Some target -> string_of_int target
           | None -> "none")
           net_actor.movecount net_actor.momx net_actor.momy net_actor.sector
           net_retarget_level.setup.mobjs.(0).sector second_player_mobj.sector
           (Level.check_sight net_retarget_level net_actor
              net_retarget_level.setup.mobjs.(0))
           (Level.check_sight net_retarget_level net_actor second_player_mobj))
        (net_actor.target = Some second_player_mobj.index
        && net_actor.movecount = 1
        && net_actor.momx = 0
        && net_actor.momy = 0);
      let chase_turnaround_level = Level.load_by_name wad "E1M1" in
      for i = 2 to Array.length chase_turnaround_level.setup.mobjs - 1 do
        Level.move_thing chase_turnaround_level i
          ((288 + (i * 16)) * Fixed.fracunit) (288 * Fixed.fracunit)
      done;
      Level.move_thing chase_turnaround_level 0 (16 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      Level.move_thing chase_turnaround_level 1 (96 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      let turnaround_actor = chase_turnaround_level.setup.mobjs.(1) in
      turnaround_actor.target <- Some 0;
      turnaround_actor.movedir <- Level.di_east;
      Level.new_chase_dir chase_turnaround_level turnaround_actor
        chase_turnaround_level.setup.mobjs.(0);
      check "P_NewChaseDir avoids immediate turnaround before old direction"
        (turnaround_actor.movedir = Level.di_east);
      let chase_fallback_level = Level.load_by_name wad "E1M1" in
      for i = 2 to Array.length chase_fallback_level.setup.mobjs - 1 do
        Level.move_thing chase_fallback_level i
          ((320 + (i * 16)) * Fixed.fracunit) (320 * Fixed.fracunit)
      done;
      Level.move_thing chase_fallback_level 0 (16 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      Level.move_thing chase_fallback_level 1 (96 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      let fallback_actor = chase_fallback_level.setup.mobjs.(1) in
      fallback_actor.target <- Some 0;
      fallback_actor.movedir <- Level.di_east;
      let original_check_position = !(Level.check_position_hook) in
      Fun.protect
        ~finally:(fun () -> Level.check_position_hook := original_check_position)
        (fun () ->
          Level.check_position_hook :=
            (fun level mobj_index x y ->
              let result = original_check_position level mobj_index x y in
              if mobj_index = fallback_actor.index then
                let turnaround_x =
                  fallback_actor.x
                  + Fixed.mul fallback_actor.info.speed
                      Level.xspeed.(Level.di_west)
                in
                let turnaround_y =
                  fallback_actor.y
                  + Fixed.mul fallback_actor.info.speed
                      Level.yspeed.(Level.di_west)
                in
                if x = turnaround_x && y = turnaround_y then result
                else { result with Level.ok = false }
              else result);
          Level.new_chase_dir chase_fallback_level fallback_actor
            chase_fallback_level.setup.mobjs.(0));
      check "P_NewChaseDir falls back to turnaround when all else is blocked"
        (fallback_actor.movedir = Level.di_west);
      let chase_door_level = Level.load_by_name wad "E1M1" in
      Level.move_thing chase_door_level 0 (16 * Fixed.fracunit) (96 * Fixed.fracunit);
      Level.move_thing chase_door_level 1 (96 * Fixed.fracunit) (64 * Fixed.fracunit);
      chase_door_level.sectors.(1).ceilingheight <-
        chase_door_level.sectors.(1).floorheight;
      chase_door_level.lines.(1) <-
        { chase_door_level.lines.(1) with Level.special = 1; tag = 0 };
      let chase_door_actor = chase_door_level.setup.mobjs.(1) in
      chase_door_actor.momx <- 40 * Fixed.fracunit;
      ignore (Level.xy_movement chase_door_level 1);
      check "blocked monster movement opens manual door special"
        (chase_door_actor.movedir = Level.di_nodir
        && List.length chase_door_level.setup.door_thinkers = 1
        &&
        match chase_door_level.setup.special_events with
        | Level.DoorOpen { source = Some source; _ } :: _ ->
            source = chase_door_actor.index
        | _ -> false);
      let chase_nondoor_level = Level.load_by_name wad "E1M1" in
      Level.move_thing chase_nondoor_level 0 (16 * Fixed.fracunit) (96 * Fixed.fracunit);
      Level.move_thing chase_nondoor_level 1 (96 * Fixed.fracunit) (64 * Fixed.fracunit);
      chase_nondoor_level.sectors.(1).ceilingheight <-
        chase_nondoor_level.sectors.(1).floorheight;
      chase_nondoor_level.lines.(1) <-
        { chase_nondoor_level.lines.(1) with Level.special = 30; tag = 16 };
      chase_nondoor_level.setup.mobjs.(1).momx <- 40 * Fixed.fracunit;
      ignore (Level.xy_movement chase_nondoor_level 1);
      check "blocked monster movement ignores non-manual-door special"
        (chase_nondoor_level.setup.special_events = []
        && chase_nondoor_level.setup.floor_thinkers = []);
      let missile_range_level = Level.load_by_name wad "E1M1" in
      let missile_range_actor = missile_range_level.setup.mobjs.(1) in
      missile_range_actor.target <- Some 0;
      missile_range_actor.reactiontime <- 8;
      missile_range_actor.flags <- missile_range_actor.flags lor Level.mf_justhit;
      check "P_CheckMissileRange just-hit retaliates despite reaction time"
        (Level.check_missile_range missile_range_level missile_range_actor
        && missile_range_actor.flags land Level.mf_justhit = 0);
      let missile_react_level = Level.load_by_name wad "E1M1" in
      let missile_react_actor = missile_react_level.setup.mobjs.(1) in
      missile_react_actor.target <- Some 0;
      missile_react_actor.reactiontime <- 8;
      check "P_CheckMissileRange reaction time suppresses attack"
        (not (Level.check_missile_range missile_react_level missile_react_actor));
      let missile_sight_level = Level.load_by_name wad "E1M1" in
      missile_sight_level.vertexes.(1) <- { Level.x = 80 * Fixed.fracunit; y = 0 };
      missile_sight_level.vertexes.(2) <-
        { Level.x = 80 * Fixed.fracunit; y = 128 * Fixed.fracunit };
      missile_sight_level.lines.(1) <-
        {
          missile_sight_level.lines.(1) with
          Level.v1 = 1;
          v2 = 2;
          dx = 0;
          dy = 128 * Fixed.fracunit;
          flags = 0;
          frontsector = Some 0;
          backsector = None;
          bbox =
            [|
              80 * Fixed.fracunit;
              80 * Fixed.fracunit;
              0;
              128 * Fixed.fracunit;
            |];
          slopetype = Level.ST_VERTICAL;
        };
      missile_sight_level.segs.(0) <-
        { missile_sight_level.segs.(0) with Level.linedef = 1 };
      let missile_sight_actor = missile_sight_level.setup.mobjs.(1) in
      missile_sight_actor.x <- 96 * Fixed.fracunit;
      missile_sight_actor.y <- 64 * Fixed.fracunit;
      missile_sight_actor.target <- Some 0;
      missile_sight_actor.flags <- missile_sight_actor.flags lor Level.mf_justhit;
      check "P_CheckMissileRange sight gate precedes just-hit"
        (not (Level.check_missile_range missile_sight_level missile_sight_actor));
      let head_close_level = Level.load_by_name wad "E1M1" in
      let head_info =
        match Mobj_info.by_doomednum 3005 with
        | Some info -> info
        | None -> failwith "missing MT_HEAD info"
      in
      let head =
        Level.spawn_runtime_mobj head_close_level head_info
          (96 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      Level.move_thing head_close_level 0 (64 * Fixed.fracunit) (64 * Fixed.fracunit);
      head.target <- Some 0;
      head.reactiontime <- 0;
      check "P_CheckMissileRange allows negative distance for no-melee monsters"
        (Level.check_missile_range head_close_level head);
      let undead_close_level = Level.load_by_name wad "E1M1" in
      let undead_info =
        match Mobj_info.by_doomednum 66 with
        | Some info -> info
        | None -> failwith "missing MT_UNDEAD info"
      in
      let undead =
        Level.spawn_runtime_mobj undead_close_level undead_info
          (96 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      Level.move_thing undead_close_level 0 (64 * Fixed.fracunit) (64 * Fixed.fracunit);
      undead.target <- Some 0;
      undead.reactiontime <- 0;
      check "P_CheckMissileRange suppresses close revenant missiles"
        (not (Level.check_missile_range undead_close_level undead));
      let vile_chase_level = Level.load_by_name wad "E1M1" in
      let vile_info =
        match Mobj_info.by_doomednum 64 with
        | Some info -> info
        | None -> failwith "missing MT_VILE info"
      in
      let vile_range_level = Level.load_by_name wad "E1M1" in
      let vile_far =
        Level.spawn_runtime_mobj vile_range_level vile_info
          (1280 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      Level.move_thing vile_range_level 0 (64 * Fixed.fracunit) (64 * Fixed.fracunit);
      vile_far.target <- Some 0;
      vile_far.reactiontime <- 0;
      check "P_CheckMissileRange suppresses distant Arch-Vile attacks"
        (not (Level.check_missile_range vile_range_level vile_far));
      let cyborg_range_level = Level.load_by_name wad "E1M1" in
      let cyborg =
        Level.spawn_runtime_mobj cyborg_range_level
          (Level.require_mobj_info "MT_CYBORG")
          (832 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      Level.move_thing cyborg_range_level 0 (64 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      cyborg.target <- Some 0;
      cyborg.reactiontime <- 0;
      set_next_prandom cyborg_range_level.setup.rng 188;
      check "P_CheckMissileRange caps cyberdemon random threshold at 160"
        (Level.check_missile_range cyborg_range_level cyborg);
      let spider_range_level = Level.load_by_name wad "E1M1" in
      let spider =
        Level.spawn_runtime_mobj spider_range_level
          (Level.require_mobj_info "MT_SPIDER")
          (448 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      Level.move_thing spider_range_level 0 (64 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      spider.target <- Some 0;
      spider.reactiontime <- 0;
      set_next_prandom spider_range_level.setup.rng 109;
      check "P_CheckMissileRange halves spider random threshold"
        (Level.check_missile_range spider_range_level spider);
      let skull_range_level = Level.load_by_name wad "E1M1" in
      let skull =
        Level.spawn_runtime_mobj skull_range_level
          (Level.require_mobj_info "MT_SKULL")
          (448 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      Level.move_thing skull_range_level 0 (64 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      skull.target <- Some 0;
      skull.reactiontime <- 0;
      set_next_prandom skull_range_level.setup.rng 109;
      check "P_CheckMissileRange halves lost soul random threshold"
        (Level.check_missile_range skull_range_level skull);
      let possessed_info =
        match Mobj_info.by_doomednum 3004 with
        | Some info -> info
        | None -> failwith "missing MT_POSSESSED info"
      in
      for i = 0 to Array.length vile_chase_level.setup.mobjs - 1 do
        Level.move_thing vile_chase_level i ((256 + (i * 16)) * Fixed.fracunit)
          (256 * Fixed.fracunit)
      done;
      let vile =
        Level.spawn_runtime_mobj vile_chase_level vile_info
          (64 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      let corpse =
        Level.spawn_runtime_mobj vile_chase_level possessed_info
          (108 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      ignore (Level.damage_mobj ~source_index:0 vile_chase_level corpse.index 10000);
      corpse.tics <- -1;
      vile.target <- Some 0;
      vile.movedir <- Level.di_east;
      ignore (Level.set_mobj_state vile_chase_level vile 243);
      check "A_VileChase raises a fitting nearby corpse"
        (vile.state_name = "S_VILE_HEAL1"
        && corpse.state = possessed_info.raisestate
        && corpse.flags = possessed_info.flags
        && corpse.health = possessed_info.spawnhealth
        && corpse.target = None
        && corpse.height = possessed_info.height
        &&
        match vile_chase_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginMobj corpse_index; sound_name = "sfx_slop"; _ }
          :: _ ->
            corpse_index = corpse.index
        | _ -> false);
      let vile_radius_level = Level.load_by_name wad "E1M1" in
      for i = 0 to Array.length vile_radius_level.setup.mobjs - 1 do
        Level.move_thing vile_radius_level i ((256 + (i * 16)) * Fixed.fracunit)
          (320 * Fixed.fracunit)
      done;
      let skull_info = Level.require_mobj_info "MT_SKULL" in
      let narrow_actor =
        Level.spawn_runtime_mobj vile_radius_level skull_info
          (64 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      let edge_corpse =
        Level.spawn_runtime_mobj vile_radius_level possessed_info
          (110 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      ignore
        (Level.damage_mobj ~source_index:0 vile_radius_level edge_corpse.index
           10000);
      edge_corpse.tics <- -1;
      narrow_actor.target <- Some 0;
      narrow_actor.movedir <- Level.di_east;
      ignore (Level.set_mobj_state vile_radius_level narrow_actor 243);
      check "A_VileChase uses fixed MT_VILE radius for corpse touch"
        (narrow_actor.state_name = "S_VILE_HEAL1"
        && edge_corpse.state = possessed_info.raisestate);
      let vile_fallback_level = Level.load_by_name wad "E1M1" in
      let fallback_vile =
        Level.spawn_runtime_mobj vile_fallback_level vile_info
          (160 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      fallback_vile.target <- Some 0;
      fallback_vile.movedir <- Level.di_nodir;
      fallback_vile.movecount <- 0;
      ignore (Level.set_mobj_state vile_fallback_level fallback_vile 243);
      check "A_VileChase falls back to chase when no corpse is available"
        (fallback_vile.state_name = "S_VILE_RUN1"
        && not
             (List.exists
                (fun (event : Level.sound_event) -> event.sound_name = "sfx_slop")
                vile_fallback_level.setup.sound_events));
      let lost_target_level = Level.load_by_name wad "E1M1" in
      let lost_chaser = lost_target_level.setup.mobjs.(1) in
      lost_chaser.target <- Some 0;
      lost_chaser.threshold <- 4;
      lost_target_level.setup.mobjs.(0).health <- 0;
      lost_target_level.setup.mobjs.(0).flags <-
        lost_target_level.setup.mobjs.(0).flags land lnot Level.mf_shootable;
      ignore (Level.set_mobj_state lost_target_level lost_chaser 176);
      check "A_Chase clears dead target and returns to spawn"
        (lost_chaser.threshold = 0
        && lost_chaser.state_name = "S_POSS_STND"
        && lost_chaser.target = Some 0);
      let face_level = Level.load_by_name wad "E1M1" in
      let facer = face_level.setup.mobjs.(1) in
      facer.target <- Some 0;
      facer.flags <- facer.flags lor Level.mf_ambush;
      facer.angle <- 0;
      ignore (Level.set_mobj_state face_level facer 184);
      check "A_FaceTarget clears ambush and faces target"
        (facer.state_name = "S_POSS_ATK1"
        && facer.flags land Level.mf_ambush = 0
        && facer.angle
           = Doomport.Tables.point_to_angle2 facer.x facer.y
               face_level.setup.mobjs.(0).x face_level.setup.mobjs.(0).y);
      let no_target_face_level = Level.load_by_name wad "E1M1" in
      let no_target_facer = no_target_face_level.setup.mobjs.(1) in
      no_target_facer.target <- None;
      no_target_facer.flags <- no_target_facer.flags lor Level.mf_ambush;
      no_target_facer.angle <- 12345;
      ignore (Level.set_mobj_state no_target_face_level no_target_facer 184);
      check "A_FaceTarget without target leaves actor unchanged"
        (no_target_facer.flags land Level.mf_ambush <> 0
        && no_target_facer.angle = 12345);
      let shadow_face_level = Level.load_by_name wad "E1M1" in
      let shadow_facer = shadow_face_level.setup.mobjs.(1) in
      let shadow_target = shadow_face_level.setup.mobjs.(0) in
      shadow_facer.target <- Some 0;
      shadow_target.flags <- shadow_target.flags lor Level.mf_shadow;
      ignore (Level.set_mobj_state shadow_face_level shadow_facer 184);
      check "A_FaceTarget jitters shadow target angle"
        (shadow_facer.angle
        <> Doomport.Tables.point_to_angle2 shadow_facer.x shadow_facer.y
             shadow_target.x shadow_target.y);
      let refire_level = Level.load_by_name wad "E1M1" in
      let refire_actor = refire_level.setup.mobjs.(1) in
      let refire_target = refire_level.setup.mobjs.(0) in
      refire_actor.target <- Some 0;
      refire_actor.angle <- 0;
      ignore (Level.set_mobj_state refire_level refire_actor 419);
      check "A_CPosRefire faces and keeps a live visible target"
        (refire_actor.state_name = "S_CPOS_ATK4"
        && refire_actor.angle
           = Doomport.Tables.point_to_angle2 refire_actor.x refire_actor.y
               refire_target.x refire_target.y);
      let dead_refire_level = Level.load_by_name wad "E1M1" in
      let dead_refire_actor = dead_refire_level.setup.mobjs.(1) in
      let dead_refire_target = dead_refire_level.setup.mobjs.(0) in
      dead_refire_actor.target <- Some 0;
      dead_refire_target.health <- 0;
      dead_refire_target.flags <-
        dead_refire_target.flags land lnot Level.mf_shootable;
      for _ = 1 to 20 do
        if dead_refire_actor.state_name <> "S_POSS_STND" then
          ignore (Level.set_mobj_state dead_refire_level dead_refire_actor 419)
      done;
      check "A_CPosRefire seestate action drops dead target to spawnstate"
        (dead_refire_actor.state_name = "S_POSS_STND");
      let spid_refire_level = Level.load_by_name wad "E1M1" in
      let spid_refire_actor = spid_refire_level.setup.mobjs.(1) in
      let spid_refire_target = spid_refire_level.setup.mobjs.(0) in
      spid_refire_actor.target <- Some 0;
      spid_refire_target.health <- 0;
      spid_refire_target.flags <-
        spid_refire_target.flags land lnot Level.mf_shootable;
      for _ = 1 to 20 do
        if spid_refire_actor.state_name <> "S_POSS_STND" then
          ignore (Level.set_mobj_state spid_refire_level spid_refire_actor 618)
      done;
      check "A_SpidRefire seestate action drops dead target to spawnstate"
        (spid_refire_actor.state_name = "S_POSS_STND");
      let pos_attack_level = Level.load_by_name wad "E1M1" in
      let pos_attack_actor = pos_attack_level.setup.mobjs.(1) in
      let pos_attack_target = pos_attack_level.setup.mobjs.(0) in
      Level.move_thing pos_attack_level 1 (112 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      pos_attack_actor.target <- Some 0;
      let pos_attack_health = pos_attack_target.health in
      ignore (Level.set_mobj_state pos_attack_level pos_attack_actor 185);
      check "A_PosAttack fires pistol hitscan damage"
        (pos_attack_target.health < pos_attack_health
        && pos_attack_actor.angle
           = Doomport.Tables.point_to_angle2 pos_attack_actor.x pos_attack_actor.y
               pos_attack_target.x pos_attack_target.y
        &&
        match pos_attack_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginMobj 1; sound_name = "sfx_pistol"; _ }
          :: _ ->
            true
        | _ -> false);
      let spos_attack_level = Level.load_by_name wad "E1M1" in
      let spos_attack_actor = spos_attack_level.setup.mobjs.(1) in
      let spos_attack_target = spos_attack_level.setup.mobjs.(0) in
      Level.move_thing spos_attack_level 1 (112 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      spos_attack_actor.target <- Some 0;
      let spos_attack_health = spos_attack_target.health in
      ignore (Level.set_mobj_state spos_attack_level spos_attack_actor 218);
      check "A_SPosAttack fires shotgun hitscan damage"
        (spos_attack_target.health < spos_attack_health
        &&
        match spos_attack_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginMobj 1; sound_name = "sfx_shotgn"; _ }
          :: _ ->
            true
        | _ -> false);
      let cpos_attack_level = Level.load_by_name wad "E1M1" in
      let cpos_attack_actor = cpos_attack_level.setup.mobjs.(1) in
      let cpos_attack_target = cpos_attack_level.setup.mobjs.(0) in
      Level.move_thing cpos_attack_level 1 (112 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      cpos_attack_actor.target <- Some 0;
      let cpos_attack_health = cpos_attack_target.health in
      ignore (Level.set_mobj_state cpos_attack_level cpos_attack_actor 417);
      check "A_CPosAttack fires chaingun hitscan damage"
        (cpos_attack_target.health < cpos_attack_health
        &&
        match cpos_attack_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginMobj 1; sound_name = "sfx_shotgn"; _ }
          :: _ ->
            true
        | _ -> false);
      let skel_whoosh_level = Level.load_by_name wad "E1M1" in
      let skel_whoosh_actor = skel_whoosh_level.setup.mobjs.(1) in
      skel_whoosh_actor.target <- Some 0;
      ignore (Level.set_mobj_state skel_whoosh_level skel_whoosh_actor 336);
      check "A_SkelWhoosh faces target and records swing sound"
        (skel_whoosh_actor.angle
           = Doomport.Tables.point_to_angle2 skel_whoosh_actor.x
               skel_whoosh_actor.y skel_whoosh_level.setup.mobjs.(0).x
               skel_whoosh_level.setup.mobjs.(0).y
        &&
        match skel_whoosh_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginMobj 1; sound_name = "sfx_skeswg"; _ }
          :: _ ->
            true
        | _ -> false);
      let skel_fist_level = Level.load_by_name wad "E1M1" in
      let skel_fist_actor = skel_fist_level.setup.mobjs.(1) in
      let skel_fist_target = skel_fist_level.setup.mobjs.(0) in
      Level.move_thing skel_fist_level 1 (80 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      skel_fist_actor.target <- Some 0;
      let skel_fist_health = skel_fist_target.health in
      ignore (Level.set_mobj_state skel_fist_level skel_fist_actor 338);
      check "A_SkelFist damages in melee and records punch sound"
        (skel_fist_target.health < skel_fist_health
        &&
        match skel_fist_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginMobj 1; sound_name = "sfx_skepch"; _ }
          :: _ ->
            true
        | _ -> false);
      let skel_missile_level = Level.load_by_name wad "E1M1" in
      let skel_missile_actor = skel_missile_level.setup.mobjs.(1) in
      let skel_start_z = skel_missile_actor.z in
      skel_missile_actor.target <- Some 0;
      Level.move_thing skel_missile_level 1 (240 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      ignore (Level.set_mobj_state skel_missile_level skel_missile_actor 341);
      check "A_SkelMissile spawns tracer missile with homing target"
        (Array.length skel_missile_level.setup.mobjs = 10
        && skel_missile_actor.z = skel_start_z
        && skel_missile_level.setup.mobjs.(9).Level.info.Mobj_info.name = "MT_TRACER"
        && skel_missile_level.setup.mobjs.(9).target = Some 1
        && skel_missile_level.setup.mobjs.(9).tracer = Some 0);
      let tracer_gate_level = Level.load_by_name wad "E1M1" in
      let tracer_gate_actor = tracer_gate_level.setup.mobjs.(1) in
      tracer_gate_actor.tracer <- Some 0;
      tracer_gate_actor.angle <- 0;
      tracer_gate_actor.momz <- 0;
      tracer_gate_level.setup.gametic <- 1;
      ignore (Level.set_mobj_state tracer_gate_level tracer_gate_actor 316);
      check "A_Tracer skips homing on non-fourth gametic"
        (tracer_gate_actor.angle = 0 && tracer_gate_actor.momz = 0);
      let tracer_level = Level.load_by_name wad "E1M1" in
      let tracer_actor = tracer_level.setup.mobjs.(1) in
      let tracer_target = tracer_level.setup.mobjs.(0) in
      Level.move_thing tracer_level 1 (64 * Fixed.fracunit) (192 * Fixed.fracunit);
      let tracer_start_count = Array.length tracer_level.setup.mobjs in
      let tracer_start_x = tracer_actor.x in
      let tracer_start_y = tracer_actor.y in
      let tracer_start_z = tracer_actor.z in
      tracer_actor.tracer <- Some 0;
      tracer_actor.angle <- 0;
      tracer_actor.momx <- 0;
      tracer_actor.momy <- 0;
      tracer_actor.momz <- 0;
      tracer_level.setup.gametic <- 0;
      ignore (Level.set_mobj_state tracer_level tracer_actor 316);
      check "A_Tracer turns and adjusts momentum toward tracer target"
        (tracer_actor.angle <> 0
        && (tracer_actor.momx <> 0 || tracer_actor.momy <> 0)
        && tracer_actor.momz
           =
           if tracer_target.z + (40 * Fixed.fracunit) < tracer_actor.z then
             -(Fixed.fracunit / 8)
           else Fixed.fracunit / 8);
      let tracer_puff = tracer_level.setup.mobjs.(tracer_start_count) in
      let tracer_smoke = tracer_level.setup.mobjs.(tracer_start_count + 1) in
      check "A_Tracer spawns puff and smoke trail effects"
        (Array.length tracer_level.setup.mobjs = tracer_start_count + 2
        && tracer_puff.info.name = "MT_PUFF"
        && tracer_puff.x = tracer_start_x
        && tracer_puff.y = tracer_start_y
        && tracer_puff.momz = Fixed.fracunit
        && tracer_puff.tics >= 1
        && tracer_smoke.info.name = "MT_SMOKE"
        && tracer_smoke.x = tracer_start_x
        && tracer_smoke.y = tracer_start_y
        && tracer_smoke.z = tracer_start_z
        && tracer_smoke.momz = Fixed.fracunit
        && tracer_smoke.tics >= 1);
      let fat_raise_level = Level.load_by_name wad "E1M1" in
      let fat_raise_actor = fat_raise_level.setup.mobjs.(1) in
      fat_raise_actor.target <- Some 0;
      ignore (Level.set_mobj_state fat_raise_level fat_raise_actor 376);
      check "A_FatRaise faces target and records mancubus attack sound"
        (fat_raise_actor.angle
           = Doomport.Tables.point_to_angle2 fat_raise_actor.x fat_raise_actor.y
               fat_raise_level.setup.mobjs.(0).x fat_raise_level.setup.mobjs.(0).y
        &&
        match fat_raise_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginMobj 1; sound_name = "sfx_manatk"; _ }
          :: _ ->
            true
        | _ -> false);
      let fat1_level = Level.load_by_name wad "E1M1" in
      let fat1_actor = fat1_level.setup.mobjs.(1) in
      Level.move_thing fat1_level 1 (240 * Fixed.fracunit) (64 * Fixed.fracunit);
      fat1_actor.target <- Some 0;
      let fat1_base =
        Doomport.Tables.point_to_angle2 fat1_actor.x fat1_actor.y
          fat1_level.setup.mobjs.(0).x fat1_level.setup.mobjs.(0).y
      in
      ignore (Level.set_mobj_state fat1_level fat1_actor 377);
      check "A_FatAttack1 spawns paired spread missiles"
        (Array.length fat1_level.setup.mobjs = 11
        && fat1_actor.angle = fat1_base + Level.fat_spread
        && fat1_level.setup.mobjs.(9).Level.info.Mobj_info.name = "MT_FATSHOT"
        && fat1_level.setup.mobjs.(10).Level.info.Mobj_info.name = "MT_FATSHOT"
        && fat1_level.setup.mobjs.(10).angle
           = fat1_base + Level.fat_spread);
      let fat2_level = Level.load_by_name wad "E1M1" in
      let fat2_actor = fat2_level.setup.mobjs.(1) in
      Level.move_thing fat2_level 1 (240 * Fixed.fracunit) (64 * Fixed.fracunit);
      fat2_actor.target <- Some 0;
      let fat2_base =
        Doomport.Tables.point_to_angle2 fat2_actor.x fat2_actor.y
          fat2_level.setup.mobjs.(0).x fat2_level.setup.mobjs.(0).y
      in
      ignore (Level.set_mobj_state fat2_level fat2_actor 380);
      check "A_FatAttack2 spawns opposite spread missiles"
        (Array.length fat2_level.setup.mobjs = 11
        && fat2_actor.angle = fat2_base - Level.fat_spread
        && fat2_level.setup.mobjs.(9).Level.info.Mobj_info.name = "MT_FATSHOT"
        && fat2_level.setup.mobjs.(10).angle
           = fat2_base - (Level.fat_spread * 2));
      let fat3_level = Level.load_by_name wad "E1M1" in
      let fat3_actor = fat3_level.setup.mobjs.(1) in
      Level.move_thing fat3_level 1 (240 * Fixed.fracunit) (64 * Fixed.fracunit);
      fat3_actor.target <- Some 0;
      let fat3_base =
        Doomport.Tables.point_to_angle2 fat3_actor.x fat3_actor.y
          fat3_level.setup.mobjs.(0).x fat3_level.setup.mobjs.(0).y
      in
      ignore (Level.set_mobj_state fat3_level fat3_actor 383);
      check "A_FatAttack3 spawns centered split spread missiles"
        (Array.length fat3_level.setup.mobjs = 11
        && fat3_level.setup.mobjs.(9).angle = fat3_base - (Level.fat_spread / 2)
        && fat3_level.setup.mobjs.(10).angle = fat3_base + (Level.fat_spread / 2));
      let skull_level = Level.load_by_name wad "E1M1" in
      let skull_actor = skull_level.setup.mobjs.(1) in
      let skull_target = skull_level.setup.mobjs.(0) in
      skull_actor.target <- Some 0;
      ignore (Level.set_mobj_state skull_level skull_actor 590);
      check "A_SkullAttack enters skullfly charge with Doom momentum"
        (skull_actor.flags land Level.mf_skullfly <> 0
        && skull_actor.angle
           = Doomport.Tables.point_to_angle2 skull_actor.x skull_actor.y
               skull_target.x skull_target.y
        && skull_actor.momx
           = Fixed.mul Level.skull_speed
               (Doomport.Tables.fine_cosine skull_actor.angle)
        && skull_actor.momy
           = Fixed.mul Level.skull_speed
               (Doomport.Tables.fine_sine skull_actor.angle));
      let pain_attack_level = Level.load_by_name wad "E1M1" in
      let pain_attack_actor = pain_attack_level.setup.mobjs.(1) in
      Level.move_thing pain_attack_level 1 (240 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      pain_attack_actor.target <- Some 0;
      ignore (Level.set_mobj_state pain_attack_level pain_attack_actor 711);
      check "A_PainAttack spawns and launches a lost soul"
        (Array.length pain_attack_level.setup.mobjs = 10
        && pain_attack_level.setup.mobjs.(9).Level.info.Mobj_info.name = "MT_SKULL"
        && pain_attack_level.setup.mobjs.(9).target = Some 0
        && pain_attack_level.setup.mobjs.(9).flags land Level.mf_skullfly <> 0
        && (pain_attack_level.setup.mobjs.(9).momx <> 0
           || pain_attack_level.setup.mobjs.(9).momy <> 0));
      let pain_block_level = Level.load_by_name wad "E1M1" in
      let pain_block_actor = pain_block_level.setup.mobjs.(1) in
      Level.move_thing pain_block_level 1 (240 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      pain_block_actor.target <- Some 0;
      let old_try_move = !(Level.try_move_hook) in
      let restore_try_move () = Level.try_move_hook := old_try_move in
      (try
         Level.try_move_hook := (fun _ _ _ _ -> (false, []));
         ignore (Level.set_mobj_state pain_block_level pain_block_actor 711);
         restore_try_move ()
       with exn ->
         restore_try_move ();
         raise exn);
      let blocked_skull = pain_block_level.setup.mobjs.(9) in
      check "blocked A_PainShootSkull kills spawned lost soul"
        (Array.length pain_block_level.setup.mobjs = 10
        && blocked_skull.Level.info.Mobj_info.name = "MT_SKULL"
        && blocked_skull.health <= 0
        && blocked_skull.flags land Level.mf_shootable = 0
        && blocked_skull.flags land Level.mf_corpse <> 0
        && blocked_skull.state_name = "S_SKULL_DIE1");
      let pain_die_level = Level.load_by_name wad "E1M1" in
      let pain_die_actor = pain_die_level.setup.mobjs.(1) in
      Level.move_thing pain_die_level 1 (192 * Fixed.fracunit)
        (192 * Fixed.fracunit);
      pain_die_actor.target <- Some 0;
      pain_die_actor.flags <- pain_die_actor.flags lor Level.mf_solid;
      ignore (Level.set_mobj_state pain_die_level pain_die_actor 718);
      check "A_PainDie clears solidity and emits three lost souls"
        (pain_die_actor.flags land Level.mf_solid = 0
        && Array.length pain_die_level.setup.mobjs = 12
        && Array.for_all
             (fun (mobj : Level.mobj) -> mobj.Level.info.Mobj_info.name = "MT_SKULL")
             (Array.sub pain_die_level.setup.mobjs 9 3));
      let pain_cap_level = Level.load_by_name wad "E1M1" in
      let pain_cap_actor = pain_cap_level.setup.mobjs.(1) in
      Level.move_thing pain_cap_level 1 (240 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      pain_cap_actor.target <- Some 0;
      for _ = 1 to 21 do
        ignore (Level.set_mobj_state pain_cap_level pain_cap_actor 711)
      done;
      let capped_skulls =
        Array.fold_left
          (fun count (mobj : Level.mobj) ->
            if mobj.Level.info.Mobj_info.name = "MT_SKULL" then count + 1
            else count)
          0 pain_cap_level.setup.mobjs
      in
      let capped_count = Array.length pain_cap_level.setup.mobjs in
      ignore (Level.set_mobj_state pain_cap_level pain_cap_actor 711);
      check "A_PainShootSkull stops when more than twenty skulls exist"
        (capped_skulls > 20 && Array.length pain_cap_level.setup.mobjs = capped_count);
      let explode_level = Level.load_by_name wad "E1M1" in
      let explode_spot = explode_level.setup.mobjs.(1) in
      let explode_target = explode_level.setup.mobjs.(0) in
      Level.move_thing explode_level 1 (160 * Fixed.fracunit) (64 * Fixed.fracunit);
      explode_spot.target <- Some 1;
      let explode_health = explode_target.health in
      ignore (Level.set_mobj_state explode_level explode_spot 127);
      check "A_Explode applies radius falloff damage with source attribution"
        (explode_target.health < explode_health
        &&
        match explode_level.setup.players.(0) with
        | Some player -> player.attacker = Some 1
        | None -> false);
      let far_explode_level = Level.load_by_name wad "E1M1" in
      let far_explode_spot = far_explode_level.setup.mobjs.(1) in
      let far_explode_target = far_explode_level.setup.mobjs.(0) in
      Level.move_thing far_explode_level 1 (240 * Fixed.fracunit) (64 * Fixed.fracunit);
      Level.move_thing far_explode_level 0 (16 * Fixed.fracunit) (64 * Fixed.fracunit);
      far_explode_spot.target <- Some 1;
      let far_explode_health = far_explode_target.health in
      ignore (Level.set_mobj_state far_explode_level far_explode_spot 127);
      check "A_Explode leaves out-of-range targets undamaged"
        (far_explode_target.health = far_explode_health);
      let radius_edge_level = Level.load_by_name wad "E1M1" in
      let radius_edge_spot = radius_edge_level.setup.mobjs.(1) in
      let radius_edge_target = radius_edge_level.setup.mobjs.(0) in
      Level.move_thing radius_edge_level 1 (160 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      Level.move_thing radius_edge_level 0 (32 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      radius_edge_spot.target <- Some 1;
      let radius_edge_health = radius_edge_target.health in
      ignore (Level.set_mobj_state radius_edge_level radius_edge_spot 127);
      check "P_RadiusAttack subtracts target radius before falloff"
        (radius_edge_target.health < radius_edge_health);
      let radius_sight_level = Level.load_by_name wad "E1M1" in
      let radius_sight_spot = radius_sight_level.setup.mobjs.(1) in
      let radius_sight_target = radius_sight_level.setup.mobjs.(0) in
      Level.move_thing radius_sight_level 1 (160 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      Level.move_thing radius_sight_level 0 (96 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      radius_sight_level.vertexes.(1) <-
        { Level.x = 128 * Fixed.fracunit; y = 0 };
      radius_sight_level.vertexes.(2) <-
        { Level.x = 128 * Fixed.fracunit; y = 128 * Fixed.fracunit };
      radius_sight_level.lines.(1) <-
        {
          radius_sight_level.lines.(1) with
          Level.v1 = 1;
          v2 = 2;
          dx = 0;
          dy = 128 * Fixed.fracunit;
          flags = 0;
          frontsector = Some 0;
          backsector = None;
          bbox =
            [|
              128 * Fixed.fracunit;
              128 * Fixed.fracunit;
              0;
              128 * Fixed.fracunit;
            |];
          slopetype = Level.ST_VERTICAL;
        };
      radius_sight_level.segs.(0) <-
        { radius_sight_level.segs.(0) with Level.linedef = 1 };
      radius_sight_spot.target <- Some 1;
      let radius_sight_health = radius_sight_target.health in
      ignore (Level.set_mobj_state radius_sight_level radius_sight_spot 127);
      check "P_RadiusAttack requires sight to explosion spot"
        (radius_sight_target.health = radius_sight_health);
      let boss_explode_level = Level.load_by_name wad "E1M1" in
      let boss_spot = boss_explode_level.setup.mobjs.(1) in
      Level.move_thing boss_explode_level 1 (160 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      let cyber =
        Level.spawn_runtime_mobj boss_explode_level
          (Level.require_mobj_info "MT_CYBORG")
          (96 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      let spider =
        Level.spawn_runtime_mobj boss_explode_level
          (Level.require_mobj_info "MT_SPIDER")
          (192 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      let cyber_health = cyber.health in
      let spider_health = spider.health in
      ignore (Level.set_mobj_state boss_explode_level boss_spot 127);
      check "P_RadiusAttack leaves cyber/spider bosses immune"
        (cyber.health = cyber_health && spider.health = spider_health);
      let radius_source_fallback_level = Level.load_by_name wad "E1M1" in
      let radius_source_spot = radius_source_fallback_level.setup.mobjs.(1) in
      Level.move_thing radius_source_fallback_level 1 (160 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      radius_source_spot.target <- None;
      let radius_source_target =
        Level.spawn_runtime_mobj radius_source_fallback_level
          (Level.require_mobj_info "MT_BRUISER")
          (96 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      let radius_source_health = radius_source_target.health in
      ignore (Level.set_mobj_state radius_source_fallback_level radius_source_spot 127);
      check "P_RadiusAttack falls back to bombspot as damage source"
        (radius_source_target.health < radius_source_health
        && radius_source_target.health > 0
        && radius_source_target.target = Some radius_source_spot.index
        && radius_source_target.threshold > 0);
      let vile_start_level = Level.load_by_name wad "E1M1" in
      let vile_start_actor = vile_start_level.setup.mobjs.(1) in
      ignore (Level.set_mobj_state vile_start_level vile_start_actor 255);
      check "A_VileStart records vile attack sound"
        (match vile_start_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginMobj 1; sound_name = "sfx_vilatk"; _ }
          :: _ ->
            true
        | _ -> false);
      let vile_target_level = Level.load_by_name wad "E1M1" in
      let vile_actor = vile_target_level.setup.mobjs.(1) in
      let vile_target = vile_target_level.setup.mobjs.(0) in
      vile_target.angle <- 0;
      vile_actor.target <- Some 0;
      ignore (Level.set_mobj_state vile_target_level vile_actor 257);
      let vile_fire = vile_target_level.setup.mobjs.(9) in
      check "A_VileTarget spawns and positions fire tracer"
        (Array.length vile_target_level.setup.mobjs = 10
        && vile_actor.tracer = Some 9
        && vile_fire.Level.info.Mobj_info.name = "MT_FIRE"
        && vile_fire.target = Some 1
        && vile_fire.tracer = Some 0
        && vile_fire.x
           = vile_target.x
             + Fixed.mul (24 * Fixed.fracunit)
                 (Doomport.Tables.fine_cosine vile_target.angle)
        && vile_fire.y
           = vile_target.y
             + Fixed.mul (24 * Fixed.fracunit)
                 (Doomport.Tables.fine_sine vile_target.angle));
      vile_target.x <- vile_target.x + (16 * Fixed.fracunit);
      ignore (Level.set_mobj_state vile_target_level vile_fire 281);
      check "A_StartFire records sound and tracks target"
        (vile_fire.x
           =
           vile_target.x
           + Fixed.mul (24 * Fixed.fracunit)
               (Doomport.Tables.fine_cosine vile_target.angle)
        &&
        match vile_target_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginMobj 9; sound_name = "sfx_flamst"; _ }
          :: _ ->
            true
        | _ -> false);
      vile_target.x <- vile_target.x + (16 * Fixed.fracunit);
      ignore (Level.set_mobj_state vile_target_level vile_fire 285);
      check "A_FireCrackle records loop sound and tracks target"
        (vile_fire.x
           =
           vile_target.x
           + Fixed.mul (24 * Fixed.fracunit)
               (Doomport.Tables.fine_cosine vile_target.angle)
        &&
        match vile_target_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginMobj 9; sound_name = "sfx_flame"; _ }
          :: _ ->
            true
        | _ -> false);
      let blind_fire_level = Level.load_by_name wad "E1M1" in
      let blind_vile = blind_fire_level.setup.mobjs.(1) in
      let blind_target = blind_fire_level.setup.mobjs.(0) in
      blind_target.angle <- 0;
      blind_vile.target <- Some 0;
      ignore (Level.set_mobj_state blind_fire_level blind_vile 257);
      let blind_fire = blind_fire_level.setup.mobjs.(9) in
      let blind_x = blind_fire.x in
      let blind_y = blind_fire.y in
      let blind_z = blind_fire.z in
      blind_target.x <- blind_target.x + (16 * Fixed.fracunit);
      Bytes.set blind_fire_level.rejectmatrix 0 (Char.chr 1);
      ignore (Level.set_mobj_state blind_fire_level blind_fire 285);
      check "A_FireCrackle leaves fire fixed when vile loses sight"
        (blind_fire.x = blind_x && blind_fire.y = blind_y && blind_fire.z = blind_z
        &&
        match blind_fire_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginMobj source; sound_name = "sfx_flame"; _ }
          :: _ ->
            source = blind_fire.index
        | _ -> false);
      let vile_attack_level = Level.load_by_name wad "E1M1" in
      let vile_attacker = vile_attack_level.setup.mobjs.(1) in
      let vile_victim = vile_attack_level.setup.mobjs.(0) in
      vile_attacker.target <- Some 0;
      ignore (Level.set_mobj_state vile_attack_level vile_attacker 257);
      let vile_attack_fire = vile_attack_level.setup.mobjs.(9) in
      let vile_health = vile_victim.health in
      ignore (Level.set_mobj_state vile_attack_level vile_attacker 264);
      check "A_VileAttack damages target, launches it, and blasts from fire"
        (vile_victim.health < vile_health
        && vile_victim.momz = (1000 * Fixed.fracunit) / vile_victim.info.mass
        && vile_attack_fire.x
           = vile_victim.x
             - Fixed.mul (24 * Fixed.fracunit)
                 (Doomport.Tables.fine_cosine vile_attacker.angle)
        &&
        match vile_attack_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginMobj 1; sound_name = "sfx_barexp"; _ }
          :: _ ->
            true
        | _ -> false);
      let keen_info =
        match Mobj_info.by_doomednum 72 with
        | Some info -> info
        | None -> failwith "missing MT_KEEN info"
      in
      let keen_gate_level = Level.load_by_name wad "E1M1" in
      keen_gate_level.sectors.(1).tag <- 666;
      let keen_a =
        Level.spawn_runtime_mobj keen_gate_level keen_info
          (64 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      let keen_b =
        Level.spawn_runtime_mobj keen_gate_level keen_info
          (96 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      keen_a.flags <- keen_a.flags lor Level.mf_solid;
      ignore (Level.set_mobj_state keen_gate_level keen_a 774);
      check "A_KeenDie waits while another Keen is alive"
        (keen_a.flags land Level.mf_solid = 0
        && keen_b.health > 0
        && keen_gate_level.setup.special_events = []);
      keen_b.health <- 0;
      ignore (Level.set_mobj_state keen_gate_level keen_a 774);
      check "A_KeenDie opens tag 666 door when all Keens are dead"
        (match
           (keen_gate_level.setup.door_thinkers, keen_gate_level.setup.special_events)
         with
        | [ door ], Level.DoorOpen { tag = 666; source = Some source } :: _ ->
            source = keen_a.index && door.Level.door_kind = Level.DoorOpenStay
        | _ -> false);
      let boss_info doomednum =
        match Mobj_info.by_doomednum doomednum with
        | Some info -> info
        | None -> failwith (Printf.sprintf "missing boss info %d" doomednum)
      in
      let boss_level name commercial =
        let level = Level.load_by_name wad "E1M1" in
        {
          level with
          Level.name;
          setup = { level.setup with commercial; special_events = [] };
        }
      in
      let map07_fatso_level = boss_level "MAP07" true in
      map07_fatso_level.sectors.(0).floorheight <- -64 * Fixed.fracunit;
      map07_fatso_level.sectors.(1).tag <- 666;
      let fatso =
        Level.spawn_runtime_mobj map07_fatso_level (boss_info 67)
          (64 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      ignore (Level.set_mobj_state map07_fatso_level fatso 397);
      check "A_BossDeath lowers MAP07 mancubus floor"
        (match
           (map07_fatso_level.setup.floor_thinkers, map07_fatso_level.setup.special_events)
         with
        | [ floor ], Level.FloorLowerToLowest { tag = 666; source = Some source } :: _ ->
            source = fatso.index
            && floor.Level.floor_kind = Level.FloorLowerToLowestKind
        | _ -> false);
      let map07_gate_level = boss_level "MAP07" true in
      let fatso_a =
        Level.spawn_runtime_mobj map07_gate_level (boss_info 67)
          (64 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      let fatso_b =
        Level.spawn_runtime_mobj map07_gate_level (boss_info 67)
          (96 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      ignore (Level.set_mobj_state map07_gate_level fatso_a 397);
      check "A_BossDeath waits while another same boss is alive"
        (fatso_b.health > 0 && map07_gate_level.setup.special_events = []);
      let map07_baby_level = boss_level "MAP07" true in
      map07_baby_level.sectors.(1).tag <- 667;
      map07_baby_level.sides.(1) <-
        { map07_baby_level.sides.(1) with Level.bottomtexture = "LOWTEX" };
      Hashtbl.replace map07_baby_level.texture_heights "LOWTEX"
        (16 * Fixed.fracunit);
      let baby =
        Level.spawn_runtime_mobj map07_baby_level (boss_info 68)
          (64 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      ignore (Level.set_mobj_state map07_baby_level baby 659);
      check "A_BossDeath raises MAP07 arachnotron floor to texture"
        (match
           (map07_baby_level.setup.floor_thinkers, map07_baby_level.setup.special_events)
         with
        | [ floor ], Level.FloorRaiseToTexture { tag = 667; source = Some source } :: _ ->
            source = baby.index
            && floor.Level.floor_kind = Level.FloorRaiseToTextureKind
        | _ -> false);
      let e2m8_level = boss_level "E2M8" false in
      let cyborg =
        Level.spawn_runtime_mobj e2m8_level (boss_info 16)
          (64 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      ignore (Level.set_mobj_state e2m8_level cyborg 700);
      check "A_BossDeath records exit level for E2M8 cyberdemon"
        (match e2m8_level.setup.special_events with
        | Level.ExitLevel { source = Some source } :: _ -> source = cyborg.index
        | _ -> false);
      let e4m6_level = boss_level "E4M6" false in
      e4m6_level.sectors.(1).tag <- 666;
      let e4_cyborg =
        Level.spawn_runtime_mobj e4m6_level (boss_info 16)
          (64 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      ignore (Level.set_mobj_state e4m6_level e4_cyborg 700);
      check "A_BossDeath opens E4M6 blaze door"
        (match (e4m6_level.setup.door_thinkers, e4m6_level.setup.special_events) with
        | [ door ], Level.DoorBlazeOpen { tag = 666; source = Some source } :: _ ->
            source = e4_cyborg.index
            && door.Level.door_kind = Level.DoorBlazeOpenStay
            && door.door_speed = 8 * Fixed.fracunit
        | _ -> false);
      let brain_info =
        match Mobj_info.by_doomednum 88 with
        | Some info -> info
        | None -> failwith "missing boss brain"
      in
      let brain_target_info =
        match Mobj_info.by_doomednum 87 with
        | Some info -> info
        | None -> failwith "missing boss target"
      in
      let brain_awake_level = Level.load_by_name wad "E1M1" in
      let brain_awake_actor =
        Level.spawn_runtime_mobj brain_awake_level brain_info
          (96 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      let brain_target_a =
        Level.spawn_runtime_mobj brain_awake_level brain_target_info
          (160 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      let brain_target_b =
        Level.spawn_runtime_mobj brain_awake_level brain_target_info
          (224 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      ignore (Level.set_mobj_state brain_awake_level brain_awake_actor 785);
      check "A_BrainAwake collects boss targets and starts sight sound"
        (brain_awake_level.setup.brain_targets
         = [| brain_target_a.Level.index; brain_target_b.Level.index |]
        && brain_awake_level.setup.brain_target_on = 0
        &&
        match brain_awake_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginGlobal; sound_name = "sfx_bossit"; _ }
          :: _ ->
            true
        | _ -> false);
      let brain_pain_level = Level.load_by_name wad "E1M1" in
      let brain_pain =
        Level.spawn_runtime_mobj brain_pain_level brain_info
          (96 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      ignore (Level.set_mobj_state brain_pain_level brain_pain 779);
      check "A_BrainPain starts global pain sound"
        (match brain_pain_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginGlobal; sound_name = "sfx_bospn"; _ }
          :: _ ->
            true
        | _ -> false);
      let brain_die_level = Level.load_by_name wad "E1M1" in
      let brain_die =
        Level.spawn_runtime_mobj brain_die_level brain_info
          (96 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      ignore (Level.set_mobj_state brain_die_level brain_die 783);
      check "A_BrainDie records level exit"
        (match brain_die_level.setup.special_events with
        | Level.ExitLevel { source = Some source } :: _ -> source = brain_die.Level.index
        | _ -> false);
      let brain_scream_level = Level.load_by_name wad "E1M1" in
      let brain_scream =
        Level.spawn_runtime_mobj brain_scream_level brain_info
          (256 * Fixed.fracunit) (384 * Fixed.fracunit) 0
      in
      let before_scream = Array.length brain_scream_level.setup.mobjs in
      ignore (Level.set_mobj_state brain_scream_level brain_scream 780);
      let after_scream = Array.length brain_scream_level.setup.mobjs in
      check "A_BrainScream spawns explosion row and boss death sound"
        (after_scream = before_scream + 65
        && brain_scream_level.setup.mobjs.(before_scream).Level.state_name
           = "S_BRAINEXPLODE1"
        && Array.exists
             (fun (mobj : Level.mobj) ->
               mobj.index >= before_scream
               && mobj.index < after_scream
               && mobj.momz <> 0)
             brain_scream_level.setup.mobjs
        &&
        match brain_scream_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginGlobal; sound_name = "sfx_bosdth"; _ }
          :: _ ->
            true
        | _ -> false);
      let brain_explode_level = Level.load_by_name wad "E1M1" in
      let brain_explode =
        Level.spawn_runtime_mobj brain_explode_level brain_info
          (96 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      let before_explode = Array.length brain_explode_level.setup.mobjs in
      ignore (Level.set_mobj_state brain_explode_level brain_explode 801);
      check "A_BrainExplode spawns one brain explosion"
        (Array.length brain_explode_level.setup.mobjs = before_explode + 1
        && brain_explode_level.setup.mobjs.(before_explode).Level.state_name
           = "S_BRAINEXPLODE1"
        && brain_explode_level.setup.mobjs.(before_explode).momz <> 0);
      let brain_spit_level = Level.load_by_name wad "E1M1" in
      let spit_brain =
        Level.spawn_runtime_mobj brain_spit_level brain_info
          (80 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      let spit_target =
        Level.spawn_runtime_mobj brain_spit_level brain_target_info
          (240 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      brain_spit_level.setup.brain_targets <- [| spit_target.Level.index |];
      let before_spit = Array.length brain_spit_level.setup.mobjs in
      ignore (Level.set_mobj_state brain_spit_level spit_brain 786);
      check "A_BrainSpit spawns cube toward current target"
        (Array.length brain_spit_level.setup.mobjs = before_spit + 1
        && brain_spit_level.setup.mobjs.(before_spit).Level.info.Mobj_info.name
           = "MT_SPAWNSHOT"
        && brain_spit_level.setup.mobjs.(before_spit).Level.target
           = Some spit_target.Level.index
        && brain_spit_level.setup.brain_target_on = 0
        && List.exists
             (fun event ->
               event.Level.sound_origin = Level.SoundOriginGlobal
               && event.sound_name = "sfx_bospit")
             brain_spit_level.setup.sound_events
        && List.exists
             (fun event ->
               event.Level.sound_origin = Level.SoundOriginMobj before_spit
               && event.sound_name = "sfx_bospit")
             brain_spit_level.setup.sound_events);
      let easy_spit_level =
        Level.load_by_name
          ~spawn_options:{ Level.default_spawn_options with skill = Baby }
          wad "E1M1"
      in
      let easy_brain =
        Level.spawn_runtime_mobj easy_spit_level brain_info
          (80 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      let easy_target =
        Level.spawn_runtime_mobj easy_spit_level brain_target_info
          (240 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      easy_spit_level.setup.brain_targets <- [| easy_target.Level.index |];
      let before_easy_first = Array.length easy_spit_level.setup.mobjs in
      ignore (Level.set_mobj_state easy_spit_level easy_brain 786);
      let before_easy_second = Array.length easy_spit_level.setup.mobjs in
      ignore (Level.set_mobj_state easy_spit_level easy_brain 786);
      check "A_BrainSpit skips every other cube on easy skills"
        (before_easy_second = before_easy_first + 1
        && Array.length easy_spit_level.setup.mobjs = before_easy_second);
      let spawn_delay_level = boss_level "MAP30" true in
      let delay_target =
        Level.spawn_runtime_mobj spawn_delay_level brain_target_info
          (240 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      let delay_cube =
        Level.spawn_runtime_mobj spawn_delay_level
          (Mobj_info.table.(28))
          (80 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      delay_cube.target <- Some delay_target.Level.index;
      delay_cube.reactiontime <- 2;
      let before_delay = Array.length spawn_delay_level.setup.mobjs in
      ignore (Level.set_mobj_state spawn_delay_level delay_cube 787);
      check "A_SpawnSound keeps cube flying while reaction time remains"
        (Array.length spawn_delay_level.setup.mobjs = before_delay
        && delay_cube.reactiontime = 1
        && not delay_cube.removed
        &&
        match spawn_delay_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginMobj source; sound_name = "sfx_boscub"; _ }
          :: _ ->
            source = delay_cube.Level.index
        | _ -> false);
      let spawn_arrival_level = boss_level "MAP30" true in
      let arrival_target =
        Level.spawn_runtime_mobj spawn_arrival_level brain_target_info
          (64 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      let arrival_victim =
        Level.spawn_runtime_mobj spawn_arrival_level
          (match Mobj_info.by_doomednum 3001 with
          | Some info -> info
          | None -> failwith "missing imp")
          (64 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      let arrival_cube =
        Level.spawn_runtime_mobj spawn_arrival_level
          (Mobj_info.table.(28))
          (80 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      arrival_cube.target <- Some arrival_target.Level.index;
      arrival_cube.reactiontime <- 1;
      let before_arrival = Array.length spawn_arrival_level.setup.mobjs in
      ignore (Level.set_mobj_state spawn_arrival_level arrival_cube 787);
      let fog = spawn_arrival_level.setup.mobjs.(before_arrival) in
      let spawned = spawn_arrival_level.setup.mobjs.(before_arrival + 1) in
      check "A_SpawnFly spawns fog and monster, telefrags, and removes cube"
        (Array.length spawn_arrival_level.setup.mobjs >= before_arrival + 2
        && fog.Level.info.Mobj_info.name = "MT_SPAWNFIRE"
        && spawned.Level.x = arrival_target.x
        && spawned.y = arrival_target.y
        && spawned.info.Mobj_info.flags land Mobj_info.mf_countkill <> 0
        && arrival_victim.health <= 0
        && arrival_cube.removed
        && List.exists
             (fun event ->
               event.Level.sound_origin = Level.SoundOriginMobj fog.Level.index
               && event.sound_name = "sfx_telept")
             spawn_arrival_level.setup.sound_events);
      let melee_level = Level.load_by_name wad "E1M1" in
      let melee_actor = melee_level.setup.mobjs.(1) in
      let melee_target = melee_level.setup.mobjs.(0) in
      Level.move_thing melee_level 1 (80 * Fixed.fracunit) (64 * Fixed.fracunit);
      melee_actor.target <- Some 0;
      let melee_health = melee_target.health in
      ignore (Level.set_mobj_state melee_level melee_actor 454);
      check "A_TroopAttack melee damages and records claw sound"
        (melee_target.health < melee_health
        && melee_actor.angle
           = Doomport.Tables.point_to_angle2 melee_actor.x melee_actor.y
               melee_target.x melee_target.y
        &&
        match melee_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginMobj 1; sound_name = "sfx_claw"; _ }
          :: _ ->
            true
        | _ -> false);
      let melee_miss_level = Level.load_by_name wad "E1M1" in
      let melee_miss_actor = melee_miss_level.setup.mobjs.(1) in
      let melee_miss_target = melee_miss_level.setup.mobjs.(0) in
      Level.move_thing melee_miss_level 1 (240 * Fixed.fracunit) (64 * Fixed.fracunit);
      melee_miss_actor.target <- Some 0;
      let miss_health = melee_miss_target.health in
      ignore (Level.set_mobj_state melee_miss_level melee_miss_actor 454);
      check "A_TroopAttack melee misses out of range"
        (melee_miss_target.health = miss_health
        && Array.length melee_miss_level.setup.mobjs = 10
        && melee_miss_level.setup.mobjs.(9).Level.info.Mobj_info.name
           = "MT_TROOPSHOT"
        && melee_miss_level.setup.mobjs.(9).target = Some 1
        && melee_miss_level.setup.mobjs.(9).flags land Level.mf_missile <> 0
        && melee_miss_level.setup.mobjs.(9).state_name = "S_TBALL1"
        && (melee_miss_level.setup.mobjs.(9).momx <> 0
           || melee_miss_level.setup.mobjs.(9).momy <> 0)
        && Array.exists (( = ) 9) melee_miss_level.setup.thinkers
        &&
        match melee_miss_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginMobj 9; sound_name = "sfx_firsht"; _ }
          :: _ ->
            true
        | _ -> false);
      let sarg_level = Level.load_by_name wad "E1M1" in
      let sarg_actor = sarg_level.setup.mobjs.(1) in
      let sarg_target = sarg_level.setup.mobjs.(0) in
      Level.move_thing sarg_level 1 (80 * Fixed.fracunit) (64 * Fixed.fracunit);
      sarg_actor.target <- Some 0;
      let sarg_health = sarg_target.health in
      ignore (Level.set_mobj_state sarg_level sarg_actor 487);
      check "A_SargAttack melee damages without claw sound"
        (sarg_target.health < sarg_health
        && sarg_actor.angle
           = Doomport.Tables.point_to_angle2 sarg_actor.x sarg_actor.y
               sarg_target.x sarg_target.y
        && sarg_level.setup.sound_events = []);
      let head_melee_level = Level.load_by_name wad "E1M1" in
      let head_melee_actor = head_melee_level.setup.mobjs.(1) in
      let head_melee_target = head_melee_level.setup.mobjs.(0) in
      Level.move_thing head_melee_level 1 (80 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      head_melee_actor.target <- Some 0;
      head_melee_actor.angle <- 0;
      let head_melee_health = head_melee_target.health in
      ignore (Level.set_mobj_state head_melee_level head_melee_actor 506);
      check "A_HeadAttack melee faces and damages target"
        (head_melee_target.health < head_melee_health
        && head_melee_actor.angle
           = Doomport.Tables.point_to_angle2 head_melee_actor.x head_melee_actor.y
               head_melee_target.x head_melee_target.y);
      let headshot_level = Level.load_by_name wad "E1M1" in
      let head_actor = headshot_level.setup.mobjs.(1) in
      Level.move_thing headshot_level 1 (240 * Fixed.fracunit) (64 * Fixed.fracunit);
      head_actor.target <- Some 0;
      ignore (Level.set_mobj_state headshot_level head_actor 506);
      check "A_HeadAttack ranged branch spawns head shot"
        (Array.length headshot_level.setup.mobjs = 10
        && headshot_level.setup.mobjs.(9).Level.info.Mobj_info.name = "MT_HEADSHOT");
      let bruiser_melee_level = Level.load_by_name wad "E1M1" in
      let bruiser_melee_actor = bruiser_melee_level.setup.mobjs.(1) in
      let bruiser_melee_target = bruiser_melee_level.setup.mobjs.(0) in
      Level.move_thing bruiser_melee_level 1 (80 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      bruiser_melee_actor.target <- Some 0;
      bruiser_melee_actor.angle <- 0;
      let bruiser_melee_health = bruiser_melee_target.health in
      ignore (Level.set_mobj_state bruiser_melee_level bruiser_melee_actor 539);
      check "A_BruisAttack melee does not face target"
        (bruiser_melee_target.health < bruiser_melee_health
        && bruiser_melee_actor.angle = 0
        &&
        match bruiser_melee_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginMobj 1; sound_name = "sfx_claw"; _ }
          :: _ ->
            true
        | _ -> false);
      let bruiser_shot_level = Level.load_by_name wad "E1M1" in
      let bruiser_actor = bruiser_shot_level.setup.mobjs.(1) in
      Level.move_thing bruiser_shot_level 1 (240 * Fixed.fracunit) (64 * Fixed.fracunit);
      bruiser_actor.target <- Some 0;
      ignore (Level.set_mobj_state bruiser_shot_level bruiser_actor 539);
      check "A_BruisAttack ranged branch spawns bruiser shot"
        (Array.length bruiser_shot_level.setup.mobjs = 10
        && bruiser_shot_level.setup.mobjs.(9).Level.info.Mobj_info.name
           = "MT_BRUISERSHOT");
      let cyber_level = Level.load_by_name wad "E1M1" in
      let cyber_actor = cyber_level.setup.mobjs.(1) in
      Level.move_thing cyber_level 1 (240 * Fixed.fracunit) (64 * Fixed.fracunit);
      cyber_actor.target <- Some 0;
      cyber_actor.angle <- 0;
      let cyber_before = Array.length cyber_level.setup.mobjs in
      ignore (Level.set_mobj_state cyber_level cyber_actor 685);
      let cyber_rocket = cyber_level.setup.mobjs.(cyber_before) in
      check "A_CyberAttack faces target and spawns source-shaped rocket"
        (Array.length cyber_level.setup.mobjs = cyber_before + 1
        && cyber_actor.angle
           = Doomport.Tables.point_to_angle2 cyber_actor.x cyber_actor.y
               cyber_level.setup.mobjs.(0).x cyber_level.setup.mobjs.(0).y
        && cyber_rocket.Level.info.Mobj_info.name = "MT_ROCKET"
        && cyber_rocket.target = Some cyber_actor.index
        && cyber_rocket.flags land Level.mf_missile <> 0
        && (cyber_rocket.momx <> 0 || cyber_rocket.momy <> 0)
        && cyber_rocket.x <> cyber_actor.x
        && cyber_rocket.y <> cyber_actor.y
        &&
        match cyber_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginMobj source; sound_name = "sfx_rlaunc"; _ }
          :: _ ->
            source = cyber_rocket.index
        | _ -> false);
      let cyber_block_level = Level.load_by_name wad "E1M1" in
      let cyber_block_actor = cyber_block_level.setup.mobjs.(1) in
      Level.move_thing cyber_block_level 1 (240 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      cyber_block_actor.target <- Some 0;
      let cyber_block_before = Array.length cyber_block_level.setup.mobjs in
      let old_check_missile_spawn = !(Level.check_missile_spawn_hook) in
      let restore_check_missile_spawn () =
        Level.check_missile_spawn_hook := old_check_missile_spawn
      in
      (try
         Level.check_missile_spawn_hook :=
           (fun level missile -> Level.explode_missile level missile);
         ignore (Level.set_mobj_state cyber_block_level cyber_block_actor 685);
         restore_check_missile_spawn ()
       with exn ->
         restore_check_missile_spawn ();
         raise exn);
      let blocked_rocket = cyber_block_level.setup.mobjs.(cyber_block_before) in
      check "blocked A_CyberAttack rocket explodes during missile spawn check"
        (Array.length cyber_block_level.setup.mobjs = cyber_block_before + 1
        && blocked_rocket.Level.info.Mobj_info.name = "MT_ROCKET"
        && blocked_rocket.flags land Level.mf_missile = 0
        && blocked_rocket.state_name = "S_EXPLODE1"
        && blocked_rocket.momx = 0
        && blocked_rocket.momy = 0
        && blocked_rocket.momz = 0
        &&
        match cyber_block_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginMobj source; sound_name = "sfx_barexp"; _ }
          :: _ ->
            source = blocked_rocket.index
        | _ -> false);
      let arach_level = Level.load_by_name wad "E1M1" in
      let arach_actor =
        Level.spawn_runtime_mobj arach_level
          (Level.require_mobj_info "MT_BABY")
          (240 * Fixed.fracunit) (64 * Fixed.fracunit) 0
      in
      arach_actor.target <- Some 0;
      arach_actor.angle <- 0;
      let arach_before = Array.length arach_level.setup.mobjs in
      ignore (Level.set_mobj_state arach_level arach_actor 648);
      let arach_missile = arach_level.setup.mobjs.(arach_before) in
      check "A_BspiAttack faces target and spawns arachnotron plasma"
        (Array.length arach_level.setup.mobjs = arach_before + 1
        && arach_actor.angle
           = Doomport.Tables.point_to_angle2 arach_actor.x arach_actor.y
               arach_level.setup.mobjs.(0).x arach_level.setup.mobjs.(0).y
        && arach_missile.Level.info.Mobj_info.name = "MT_ARACHPLAZ"
        && arach_missile.target = Some arach_actor.index
        && arach_missile.flags land Level.mf_missile <> 0
        && (arach_missile.momx <> 0 || arach_missile.momy <> 0)
        &&
        match arach_level.setup.sound_events with
        | { Level.sound_origin = Level.SoundOriginMobj source; sound_name = "sfx_plasma"; _ }
          :: _ ->
            source = arach_missile.index
        | _ -> false);
      let missile_step_level = Level.load_by_name wad "E1M1" in
      let missile_step_actor = missile_step_level.setup.mobjs.(1) in
      Level.move_thing missile_step_level 1 (240 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      missile_step_actor.target <- Some 0;
      ignore (Level.set_mobj_state missile_step_level missile_step_actor 454);
      let stepped_missile = missile_step_level.setup.mobjs.(9) in
      check "P_CheckMissileSpawn half-steps new missiles"
        (stepped_missile.Level.info.Mobj_info.name = "MT_TROOPSHOT"
        && stepped_missile.x = missile_step_actor.x + (stepped_missile.momx asr 1)
        && stepped_missile.y = missile_step_actor.y + (stepped_missile.momy asr 1)
        && stepped_missile.z
           = missile_step_actor.z + (32 * Fixed.fracunit)
             + (stepped_missile.momz asr 1));
      let blocked_missile_level = Level.load_by_name wad "E1M1" in
      let blocked_actor = blocked_missile_level.setup.mobjs.(1) in
      blocked_actor.target <- Some 0;
      Level.move_thing blocked_missile_level 1 (136 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      blocked_missile_level.lines.(0) <-
        {
          blocked_missile_level.lines.(0) with
          Level.v1 = 1;
          v2 = 2;
          dx = 0;
          dy = 128 * Fixed.fracunit;
          flags = 0;
          frontsector = Some 0;
          backsector = None;
          bbox =
            [|
              128 * Fixed.fracunit;
              0;
              128 * Fixed.fracunit;
              128 * Fixed.fracunit;
            |];
          slopetype = Level.ST_VERTICAL;
        };
      ignore (Level.set_mobj_state blocked_missile_level blocked_actor 454);
      let blocked_missile = blocked_missile_level.setup.mobjs.(9) in
      check "P_CheckMissileSpawn explodes immediately when blocked"
        (Array.length blocked_missile_level.setup.mobjs = 10
        && blocked_missile.Level.info.Mobj_info.name = "MT_TROOPSHOT"
        && blocked_missile.state_name = "S_TBALLX1"
        && blocked_missile.flags land Level.mf_missile = 0
        && blocked_missile.momx = 0
        && blocked_missile.momy = 0
        && blocked_missile.momz = 0);
      let wake_level = Level.load_by_name wad "E1M1" in
      for i = 2 to Array.length wake_level.setup.mobjs - 1 do
        Level.move_thing wake_level i ((256 + (i * 16)) * Fixed.fracunit)
          (288 * Fixed.fracunit)
      done;
      Level.move_thing wake_level 0 (96 * Fixed.fracunit) (96 * Fixed.fracunit);
      Level.move_thing wake_level 1 (32 * Fixed.fracunit) (32 * Fixed.fracunit);
      let wake_target = wake_level.setup.mobjs.(1) in
      wake_target.flags <- wake_target.flags lor Level.mf_skullfly;
      wake_target.momx <- Fixed.fracunit;
      wake_target.momy <- Fixed.fracunit;
      wake_target.momz <- Fixed.fracunit;
      let woke = Level.damage_mobj ~source_index:0 wake_level 1 1 in
      check "surviving damage does not kill target" (not woke);
      check "surviving damage subtracts health"
        (wake_target.health = wake_target.info.spawnhealth - 1);
      check "surviving damage clears reaction time"
        (wake_target.reactiontime = 0);
      check "surviving damage targets source" (wake_target.target = Some 0);
      check "surviving damage sets wake threshold"
        (wake_target.threshold = Level.base_threshold - 1);
      check "surviving skull damage clears vertical momentum"
        (wake_target.momz = 0);
      let intent_level = Level.load_by_name wad "E1M1" in
      let intent_target = intent_level.setup.mobjs.(1) in
      intent_target.flags <- intent_target.flags lor Level.mf_skullfly;
      intent_target.threshold <- 12;
      intent_target.target <- Some 2;
      ignore (Level.damage_mobj ~source_index:0 intent_level 1 1);
      check "damage preserves existing threshold target"
        (intent_target.reactiontime = 0
        && intent_target.threshold = 12
        && intent_target.target = Some 2
        && intent_target.state_name = "S_POSS_STND");
      let source_level = Level.load_by_name wad "E1M1" in
      let source_target = source_level.setup.mobjs.(1) in
      ignore
        (Level.damage_mobj ~inflictor_index:4 ~source_index:0 source_level 1 1);
      check "damage source overrides inflictor for wake target"
        (source_target.target = Some 0
        && source_target.threshold = Level.base_threshold - 1);
      let vile_source_level = Level.load_by_name wad "E1M1" in
      let vile_info =
        match Mobj_info.by_doomednum 64 with
        | Some info -> info
        | None -> failwith "missing MT_VILE info"
      in
      let vile_source =
        Level.spawn_runtime_mobj vile_source_level vile_info
          (96 * Fixed.fracunit) (96 * Fixed.fracunit) 0
      in
      let vile_source_target = vile_source_level.setup.mobjs.(1) in
      vile_source_target.target <- None;
      vile_source_target.threshold <- 0;
      ignore
        (Level.damage_mobj ~source_index:vile_source.index vile_source_level 1 1);
      check "damage from Arch-Vile does not steal wake target"
        (vile_source_target.target = None
        && vile_source_target.threshold = 0
        && vile_source_target.reactiontime = 0);
      let damaged_vile_level = Level.load_by_name wad "E1M1" in
      let damaged_vile =
        Level.spawn_runtime_mobj damaged_vile_level vile_info
          (96 * Fixed.fracunit) (96 * Fixed.fracunit) 0
      in
      damaged_vile.target <- Some 2;
      damaged_vile.threshold <- 12;
      ignore
        (Level.damage_mobj ~source_index:0 damaged_vile_level damaged_vile.index 1);
      check "damaged Arch-Vile retargets even with existing threshold"
        (damaged_vile.target = Some 0
        && damaged_vile.threshold = Level.base_threshold - 1);
      let inflictor_level = Level.load_by_name wad "E1M1" in
      let inflictor_target = inflictor_level.setup.mobjs.(1) in
      ignore (Level.damage_mobj ~inflictor_index:4 inflictor_level 1 1);
      check "damage inflictor without source does not wake target"
        (inflictor_target.target = None && inflictor_target.threshold = 0);
      let player_inflictor_level = Level.load_by_name wad "E1M1" in
      let player_inflictor =
        match player_inflictor_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      ignore (Level.damage_mobj ~inflictor_index:4 player_inflictor_level 0 1);
      check "player inflictor-only damage has no attacker source"
        (player_inflictor.attacker = None);
      let thrust_level = Level.load_by_name wad "E1M1" in
      let thrust_target = thrust_level.setup.mobjs.(1) in
      ignore
        (Level.damage_mobj ~inflictor_index:4 ~source_index:0 thrust_level 1 10);
      check "damage inflictor applies thrust"
        (thrust_target.momx <> 0 || thrust_target.momy <> 0);
      let fall_forward_level = Level.load_by_name wad "E1M1" in
      let fall_forward_target = fall_forward_level.setup.mobjs.(1) in
      Level.move_thing fall_forward_level 0 (64 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      Level.move_thing fall_forward_level 1 (128 * Fixed.fracunit)
        (64 * Fixed.fracunit);
      fall_forward_target.z <- 80 * Fixed.fracunit;
      fall_forward_target.health <- 5;
      Doomport.Random.clear fall_forward_level.setup.rng;
      ignore (Doomport.Random.p_random fall_forward_level.setup.rng);
      ignore
        (Level.damage_mobj ~inflictor_index:0 ~source_index:0
           fall_forward_level 1 10);
      check "low killing damage can reverse thrust for high targets"
        (fall_forward_target.momx < 0);
      let noclip_thrust_level = Level.load_by_name wad "E1M1" in
      let noclip_target = noclip_thrust_level.setup.mobjs.(1) in
      noclip_target.flags <- noclip_target.flags lor Level.mf_noclip;
      noclip_target.threshold <- 8;
      noclip_target.target <- Some 2;
      ignore
        (Level.damage_mobj ~inflictor_index:4 ~source_index:0
           noclip_thrust_level 1 10);
      check "noclip target suppresses damage thrust"
        (noclip_target.momx = 0 && noclip_target.momy = 0);
      let chainsaw_thrust_level = Level.load_by_name wad "E1M1" in
      let chainsaw_player =
        match chainsaw_thrust_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      chainsaw_player.readyweapon <- Level.wp_chainsaw;
      let chainsaw_target = chainsaw_thrust_level.setup.mobjs.(1) in
      chainsaw_target.threshold <- 8;
      chainsaw_target.target <- Some 2;
      ignore
        (Level.damage_mobj ~inflictor_index:4 ~source_index:0
           chainsaw_thrust_level 1 10);
      check "chainsaw source suppresses damage thrust"
        (chainsaw_target.momx = 0 && chainsaw_target.momy = 0);
      let player_damage_level = Level.load_by_name wad "E1M1" in
      let damaged_player =
        match player_damage_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      damaged_player.armortype <- 1;
      damaged_player.armorpoints <- 30;
      let player_hit =
        Level.damage_mobj ~source_index:1 player_damage_level 0 30
      in
      check "player damage applies armor and mirrors health"
        ((not player_hit)
        && damaged_player.health = 80
        && player_damage_level.setup.mobjs.(0).health = 80
        && damaged_player.armorpoints = 20
        && damaged_player.armortype = 1
        && damaged_player.damagecount = 20
        && damaged_player.attacker = Some 1);
      check "player damage records Doom tactile feedback"
        (match player_damage_level.setup.tactile_events with
        | [
         {
           Level.tactile_player = 0;
           tactile_strength = 40;
           tactile_time = 10;
           tactile_count = 80;
         };
        ] ->
            true
        | _ -> false);
      let armor_deplete_level = Level.load_by_name wad "E1M1" in
      let armor_deplete_player =
        match armor_deplete_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      armor_deplete_player.armortype <- 1;
      armor_deplete_player.armorpoints <- 5;
      let armor_deplete_hit =
        Level.damage_mobj ~source_index:1 armor_deplete_level 0 30
      in
      check "player damage clears armor type when armor is depleted"
        ((not armor_deplete_hit)
        && armor_deplete_player.health = 75
        && armor_deplete_level.setup.mobjs.(0).health = 75
        && armor_deplete_player.armorpoints = 0
        && armor_deplete_player.armortype = 0
        && armor_deplete_player.damagecount = 25);
      let baby_damage_level =
        Level.load_by_name
          ~spawn_options:{ Level.default_spawn_options with skill = Baby }
          wad "E1M1"
      in
      let baby_damage_player =
        match baby_damage_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      let baby_hit =
        Level.damage_mobj ~source_index:1 baby_damage_level 0 30
      in
      check "baby skill halves player damage"
        ((not baby_hit)
        && baby_damage_player.health = 85
        && baby_damage_level.setup.mobjs.(0).health = 85
        && baby_damage_player.damagecount = 15);
      let invul_level = Level.load_by_name wad "E1M1" in
      let invul_player =
        match invul_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      invul_player.powers.(Level.pw_invulnerability) <- 10;
      let invul_hit = Level.damage_mobj ~source_index:1 invul_level 0 30 in
      check "player invulnerability ignores sub-1000 damage"
        ((not invul_hit)
        && invul_player.health = 100
        && invul_level.setup.mobjs.(0).health = 100
        && invul_player.damagecount = 0
        && invul_level.setup.tactile_events = []);
      let god_level = Level.load_by_name wad "E1M1" in
      let god_player =
        match god_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      god_player.godmode <- true;
      let god_hit = Level.damage_mobj ~source_index:1 god_level 0 30 in
      check "player god mode ignores sub-1000 damage"
        ((not god_hit)
        && god_player.health = 100
        && god_level.setup.mobjs.(0).health = 100
        && god_player.damagecount = 0
        && god_level.setup.tactile_events = []);
      with_temp_file "doomport-finale.wad" finale_wad_bytes (fun finale_path ->
          let finale_wad = Wad.init_file finale_path in
          let finale_level = Level.load_by_name finale_wad "E1M1" in
          let finale_player =
            match finale_level.setup.players.(0) with
            | Some player -> player
            | None -> failwith "missing player state"
          in
          let finale_hit =
            Level.damage_mobj ~source_index:1 finale_level 0 1000
          in
          check "sector 11 player damage cannot kill"
            ((not finale_hit)
            && (not finale_player.dead)
            && finale_player.health = 1
            && finale_level.setup.mobjs.(0).health = 1
            && finale_player.damagecount = 99));
      let player_death_level = Level.load_by_name wad "E1M1" in
      let dead_player =
        match player_death_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      dead_player.readyweapon <- Level.wp_shotgun;
      let player_killed =
        Level.damage_mobj ~source_index:1 player_death_level 0 1000
      in
      check "player lethal damage sets death state"
        (player_killed && dead_player.dead
        && dead_player.health = 0
        && dead_player.damagecount = 100
        && (match player_death_level.setup.tactile_events with
           | [ { Level.tactile_count = 240; _ } ] -> true
           | _ -> false)
        && dead_player.droppedweapon = Some Level.wp_shotgun
        && dead_player.psprites.(Level.ps_weapon).ps_state_name = "S_SGUNDOWN"
        && dead_player.psprites.(Level.ps_weapon).sy = Level.weaponbottom
        && dead_player.frags.(0) = 0
        && player_death_level.setup.mobjs.(0).flags land Level.mf_solid = 0
        && player_death_level.setup.mobjs.(0).state_name = "S_PLAY_DIE1");
      let self_frag_level = Level.load_by_name wad "E1M1" in
      let self_frag_player =
        match self_frag_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      ignore (Level.damage_mobj ~source_index:0 self_frag_level 0 1000);
      check "player source death records frag"
        (self_frag_player.frags.(0) = 1
        && self_frag_player.droppedweapon = Some Level.wp_pistol);
      let env_frag_level = Level.load_by_name wad "E1M1" in
      let env_frag_player =
        match env_frag_level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "missing player state"
      in
      ignore (Level.damage_mobj env_frag_level 0 1000);
      check "environment player death counts against self"
        (env_frag_player.frags.(0) = 1);
      let skull_level = Level.load_by_name wad "E1M1" in
      Level.move_thing skull_level 1 (200 * Fixed.fracunit) (64 * Fixed.fracunit);
      Level.move_thing skull_level 2 (220 * Fixed.fracunit) (64 * Fixed.fracunit);
      Level.move_thing skull_level 3 (240 * Fixed.fracunit) (64 * Fixed.fracunit);
      skull_level.setup.mobjs.(0).flags <-
        skull_level.setup.mobjs.(0).flags lor Level.mf_skullfly;
      skull_level.setup.mobjs.(0).momx <- Fixed.fracunit;
      skull_level.setup.mobjs.(0).momy <- Fixed.fracunit;
      skull_level.setup.mobjs.(0).momz <- Fixed.fracunit;
      skull_level.setup.mobjs.(4).flags <-
        skull_level.setup.mobjs.(4).flags lor Level.mf_skullfly;
      skull_level.setup.mobjs.(4).momx <- Fixed.fracunit;
      skull_level.setup.mobjs.(4).momy <- Fixed.fracunit;
      skull_level.setup.mobjs.(4).momz <- Fixed.fracunit;
      let skull_hit =
        Level.check_position skull_level 4 (64 * Fixed.fracunit)
          (64 * Fixed.fracunit)
      in
      check "check position records skull slam"
        (not skull_hit.ok
        && skull_level.setup.mobjs.(4).flags land Level.mf_skullfly = 0
        && skull_level.setup.mobjs.(4).momx = 0
        && skull_level.setup.mobjs.(4).momy = 0
        && skull_level.setup.mobjs.(4).momz = 0
        && skull_level.setup.mobjs.(0).flags land Level.mf_skullfly <> 0
        && (skull_level.setup.mobjs.(0).momx <> 0
           || skull_level.setup.mobjs.(0).momy <> 0)
        && skull_level.setup.mobjs.(0).momz = 0
        && List.exists
             (function
               | Level.SkullDamaged { damage; _ } -> damage > 0
               | _ -> false)
             skull_hit.thing_interactions);
      check "non-commercial filters Doom II monsters"
        (not
           (Array.exists
              (fun spawned -> spawned.Level.thing.Map_data.type_ = 68)
              level.setup.spawned_things));
      check "level blockmap parsed"
        (level.blockmap.width = 1 && level.blockmap.height = 1);
      let commercial =
        Level.load_by_name
          ~spawn_options:{ Level.default_spawn_options with commercial = true }
          wad "E1M1"
      in
      check "commercial allows Doom II monster"
        (commercial.setup.total_kills = 2);
      let baby =
        Level.load_by_name
          ~spawn_options:
            { Level.default_spawn_options with commercial = true; skill = Baby }
          wad "E1M1"
      in
      check "baby skill keeps reaction time"
        (baby.setup.mobjs.(1).reactiontime = baby.setup.mobjs.(1).info.reactiontime);
      let nightmare =
        Level.load_by_name
          ~spawn_options:
            {
              Level.default_spawn_options with
              commercial = true;
              skill = Nightmare;
            }
          wad "E1M1"
      in
      check "nightmare clears reaction time"
        (nightmare.setup.mobjs.(1).reactiontime = 0);
      let deathmatch =
        Level.load_by_name
          ~spawn_options:
            {
              Level.default_spawn_options with
              commercial = true;
              deathmatch = true;
              nomonsters = true;
            }
          wad "E1M1"
      in
      check "deathmatch does not spawn player starts"
        (not
           (Array.exists
              (fun spawned -> spawned.Level.class_ = Level.Player_start)
              deathmatch.setup.spawned_things));
      check "deathmatch spawns player at deathmatch start"
        (Array.exists
           (fun spawned -> spawned.Level.class_ = Level.Deathmatch_start)
           deathmatch.setup.spawned_things
        &&
        match deathmatch.setup.players.(0) with
        | Some player ->
            let mobj = deathmatch.setup.mobjs.(player.Level.mobj_index) in
            Array.for_all (( = ) true) player.cards
            && mobj.spawnpoint.Map_data.type_ = 1
            && Array.exists
                 (fun start ->
                   mobj.x = start.Map_data.x * Fixed.fracunit
                   && mobj.y = start.y * Fixed.fracunit)
                 deathmatch.setup.deathmatchstarts
        | None -> false);
      let underpopulated_deathmatch_wad_bytes =
        build_wad
          [
            ("E1M1", "");
            ("THINGS", thing 64 64 90 1 7 ^ thing 32 32 0 11 7);
            ("LINEDEFS", linedefs);
            ("SIDEDEFS", sidedefs);
            ("VERTEXES", vertexes);
            ("SEGS", segs);
            ("SSECTORS", ssectors);
            ("NODES", nodes);
            ("SECTORS", sectors);
            ("REJECT", reject);
            ("BLOCKMAP", blockmap);
          ]
      in
      with_temp_file "doomport-short-deathmatch.wad"
        underpopulated_deathmatch_wad_bytes (fun path ->
          let short_deathmatch_wad = Wad.init_file path in
          expect_error "G_DeathMatchSpawnPlayer requires four deathmatch spots"
            (fun () ->
              ignore
                (Level.load_by_name
                   ~spawn_options:
                     {
                       Level.default_spawn_options with
                       commercial = true;
                       deathmatch = true;
                     }
                   short_deathmatch_wad "E1M1")));
      check "nomonsters suppresses kill count" (deathmatch.setup.total_kills = 0);
      check "deathmatch filters not-deathmatch keys"
        (not
           (Array.exists
              (fun spawned -> spawned.Level.thing.Map_data.type_ = 5)
              deathmatch.setup.spawned_things));
      check "deathmatch true defaults to Doom deathmatch mode one"
        (deathmatch.setup.deathmatch_mode = 1);
      let altdeath =
        Level.load_by_name
          ~spawn_options:
            {
              Level.default_spawn_options with
              commercial = true;
              deathmatch = true;
              deathmatch_mode = 2;
            }
          wad "E1M1"
      in
      check "explicit altdeath preserves deathmatch mode two"
        (altdeath.setup.deathmatch_mode = 2);
      let timed_deathmatch =
        Level.load_by_name
          ~spawn_options:
            {
              Level.default_spawn_options with
              commercial = true;
              deathmatch = true;
              timer_minutes = Some 3;
            }
          wad "E1M1"
      in
      check "deathmatch timer option initializes level countdown"
        (timed_deathmatch.setup.level_time_count = Some (3 * 60 * 35));
      let avg_deathmatch =
        Level.load_by_name
          ~spawn_options:
            {
              Level.default_spawn_options with
              commercial = true;
              deathmatch = true;
              avg_timer = true;
            }
          wad "E1M1"
      in
      check "deathmatch avg option initializes twenty minute countdown"
        (avg_deathmatch.setup.level_time_count = Some (20 * 60 * 35));
      let nondeathmatch_timer =
        Level.load_by_name
          ~spawn_options:
            { Level.default_spawn_options with timer_minutes = Some 3 }
          wad "E1M1"
      in
      check "timer option is ignored outside deathmatch"
        (nondeathmatch_timer.setup.level_time_count = None))

let test_mobj_info () =
  let open Doomport in
  check "mobjinfo entry count" (Array.length Mobj_info.table = 137);
  let expect doomednum name flag =
    match Mobj_info.by_doomednum doomednum with
    | None -> failwith ("missing doomednum " ^ string_of_int doomednum)
    | Some info ->
        check ("mobj name " ^ name) (info.name = name);
        check ("mobj flag " ^ name) (info.flags land flag <> 0)
  in
  expect 3004 "MT_POSSESSED" Mobj_info.mf_countkill;
  expect 2014 "MT_MISC2" Mobj_info.mf_countitem;
  expect 5 "MT_MISC4" Mobj_info.mf_notdmatch;
  expect 72 "MT_KEEN" Mobj_info.mf_spawnceiling;
  (match Mobj_info.by_doomednum 2014 with
  | Some info ->
      check "mobj spawnstate symbol" (info.spawnstate_name = "S_BON1");
      check "mobj spawnstate sprite" (info.spawnstate_sprite = "SPR_BON1")
  | None -> failwith "missing health bonus");
  check "state nextstate symbol"
    ((Mobj_info.state 189).nextstate_name = "S_POSS_DIE2"
    && (Mobj_info.state 189).nextstate = 190);
  check "sound lookup preserves Doom enum"
    (Mobj_info.sound_name (Mobj_info.require_sound "sfx_slop") = "sfx_slop");
  (match Mobj_info.by_doomednum 5 with
  | Some info ->
      check "key spawnstate symbol" (info.spawnstate_name = "S_BKEY");
      check "key spawnstate sprite" (info.spawnstate_sprite = "SPR_BKEY")
  | None -> failwith "missing blue key");
  check "unknown doomednum" (Mobj_info.by_doomednum 9999 = None)

let test_render_math () =
  let open Doomport in
  let texh = 128.0 in
  let row = 8.0 in
  let viewz = 41.0 in
  let front_floor = 0.0 in
  let front_ceiling = 128.0 in
  let back_floor = 24.0 in
  let back_ceiling = 96.0 in
  let texmid flags part =
    Render_math.wall_texturemid ~flags ~front_floor ~front_ceiling ~back_floor
      ~back_ceiling ~texture_height:texh ~rowoffset:row ~viewz part
  in
  check "single mid pegs to ceiling by default"
    (texmid 0 Render_math.Single_mid = 95.0);
  check "single mid dontpegbottom pegs to floor plus texture height"
    (texmid Map_data.ml_dontpegbottom Render_math.Single_mid = 95.0);
  check "top texture default pegs bottom to back ceiling plus texture height"
    (texmid 0 Render_math.Top = 191.0);
  check "top texture dontpegtop pegs to front ceiling"
    (texmid Map_data.ml_dontpegtop Render_math.Top = 95.0);
  check "bottom texture default pegs to back floor"
    (texmid 0 Render_math.Bottom = -9.0);
  check "bottom texture dontpegbottom pegs to front ceiling"
    (texmid Map_data.ml_dontpegbottom Render_math.Bottom = 95.0);
  check "masked mid default pegs to lower ceiling"
    (texmid 0 Render_math.Masked_mid = 63.0);
  check "masked mid dontpegbottom pegs to higher floor plus texture height"
    (texmid Map_data.ml_dontpegbottom Render_math.Masked_mid = 119.0);
  (match
     Render_math.doom_clip_seg_angles ~viewangle:0
       ~angle1:(Doomport.Tables.ang90 / 2)
       ~angle2:(-Doomport.Tables.ang90 / 2)
   with
  | None -> check "R_AddLine accepts a seg spanning the view" false
  | Some clipped ->
      check "R_AddLine keeps in-frustum seg angles"
        (clipped.left_angle = Doomport.Tables.ang90 / 2
        && clipped.right_angle = -Doomport.Tables.ang90 / 2));
  check "R_AddLine rejects back-facing segs"
    (Render_math.doom_clip_seg_angles ~viewangle:0
       ~angle1:(-Doomport.Tables.ang90 / 2)
       ~angle2:(Doomport.Tables.ang90 / 2)
    = None);
  (match
     Render_math.doom_clip_seg_angles ~viewangle:0
       ~angle1:(Doomport.Tables.ang90 * 3 / 4)
       ~angle2:(-Doomport.Tables.ang90 / 4)
   with
  | None -> check "R_AddLine clips partially off-frustum segs" false
  | Some clipped ->
      check "R_AddLine clamps left edge to clipangle"
        (clipped.left_angle = Render_math.clipangle
        && clipped.right_angle = -Doomport.Tables.ang90 / 4));
  check "R_AddLine same-column reject helper"
    (Render_math.doom_screen_x_for_relative_angle ~width:640 0
     = Render_math.doom_screen_x_for_relative_angle ~width:640 1);
  check "R_PointToDist returns axis distance"
     (abs
       (Render_math.doom_point_to_dist ~viewx:0 ~viewy:0 (Fixed.of_int 128) 0
       - Fixed.of_int 128)
     <= Fixed.fracunit / 128);
  check "R_PointToDist handles diagonal distance"
    (abs
       (Render_math.doom_point_to_dist ~viewx:0 ~viewy:0
          (Fixed.of_int 128) (Fixed.of_int 128)
       - int_of_float (sqrt 2.0 *. float_of_int (Fixed.of_int 128)))
     <= Fixed.fracunit / 8);
  check "R_StoreWallRange derives rw_distance from normal angle and rw_angle1"
    (abs
       (Render_math.doom_wall_distance ~viewx:0 ~viewy:0 ~rw_normalangle:0
          ~rw_angle1:0 (Fixed.of_int 128) 0
       - Fixed.of_int 128)
     <= Fixed.fracunit / 128);
  check "R_StoreWallRange derives negative rw_offset for front-side angle"
    (abs
       (Render_math.doom_wall_offset ~textureoffset:(Fixed.of_int 8)
          ~line_offset:(Fixed.of_int 4) ~rw_normalangle:Doomport.Tables.ang90
          ~rw_angle1:0 (Fixed.of_int 128)
       - Fixed.of_int (-116))
     <= Fixed.fracunit / 128);
  check "R_StoreWallRange derives positive rw_offset for back-side angle"
    (abs
       (Render_math.doom_wall_offset ~textureoffset:(Fixed.of_int 8)
          ~line_offset:(Fixed.of_int 4) ~rw_normalangle:0
          ~rw_angle1:Doomport.Tables.ang90 (Fixed.of_int 128)
       - Fixed.of_int 140)
     <= Fixed.fracunit / 128);
  check "finetangent wraps like Doom table indexing"
    (Render_math.fine_tangent 0
     = Render_math.fine_tangent (Doomport.Tables.fineangles / 2));
  check "finetangent matches upstream table start"
    (Render_math.fine_tangent 0 = -170910304);
  check "finetangent matches upstream table center"
    (Render_math.fine_tangent (Doomport.Tables.fineangles / 4) = 25);
  check "R_StoreWallRange texturecolumn uses rw_offset tangent distance"
    (Render_math.doom_texture_column ~rw_centerangle:Doomport.Tables.ang90
       ~xtoviewangle:0 ~rw_offset:(Fixed.of_int 64)
       ~rw_distance:(Fixed.of_int 128)
     = 63);
  let texture_mapping = Render_math.init_texture_mapping ~viewwidth:640 in
  check "R_InitTextureMapping maps front angle to center column"
    (texture_mapping.viewangletox.(Doomport.Tables.fineangles / 4) = 320);
  check "R_InitTextureMapping maps center column to zero view angle"
    (texture_mapping.xtoviewangle.(320) = 0);
  check "R_InitTextureMapping computes symmetric edge clip angles"
    (texture_mapping.clipangle = texture_mapping.xtoviewangle.(0)
    && texture_mapping.xtoviewangle.(0) = -texture_mapping.xtoviewangle.(640));
  let projection = Fixed.of_int 160 in
  check "R_ScaleFromGlobalAngle uses rw distance and normal angle"
    (Render_math.doom_wall_scale ~projection
       ~rw_distance:(Fixed.of_int 128) ~viewangle:0 ~visangle:0
       ~rw_normalangle:0
     = Fixed.of_int 160 / 128);
  check "R_ScaleFromGlobalAngle clamps tiny scales"
    (Render_math.doom_wall_scale ~projection
       ~rw_distance:(Fixed.of_int 65535) ~viewangle:0 ~visangle:0
       ~rw_normalangle:0
     = 256);
  check "R_ScaleFromGlobalAngle clamps huge scales"
    (Render_math.doom_wall_scale ~projection ~rw_distance:1 ~viewangle:0
       ~visangle:0 ~rw_normalangle:0
     = 64 * Fixed.fracunit);
  let span =
    Render_math.doom_wall_scale_span ~mapping:texture_mapping ~projection
      ~rw_distance:(Fixed.of_int 128) ~viewangle:0
      ~rw_normalangle:Doomport.Tables.ang90
      ~start:320 ~stop:321
  in
  check "R_StoreWallRange calculates scale span"
    (span.scale1 >= 256 && span.scale2 >= 256 && span.scalestep = span.scale2 - span.scale1);
  let edge =
    Render_math.doom_wall_edge_steps ~centeryfrac:(Fixed.of_int 100)
      ~worldtop:(Fixed.of_int 64) ~worldbottom:(Fixed.of_int (-40))
      ~scale:span.scale1 ~scalestep:span.scalestep
  in
  check "R_StoreWallRange calculates top/bottom edge stepping"
    (edge.topfrac = ((Fixed.of_int 100) asr 4) - Fixed.mul (Fixed.of_int 4) span.scale1
    && edge.bottomfrac
       = ((Fixed.of_int 100) asr 4) - Fixed.mul ((Fixed.of_int (-40)) asr 4) span.scale1
    && edge.topstep = -Fixed.mul span.scalestep (Fixed.of_int 4)
    && edge.bottomstep = -Fixed.mul span.scalestep (Fixed.of_int (-3)));
  let mid =
    Render_math.doom_wall_mid_steps ~centeryfrac:(Fixed.of_int 100)
      ~worldtop:(Fixed.of_int 64) ~worldbottom:0
      ~worldhigh:(Fixed.of_int 32) ~worldlow:(Fixed.of_int 16)
      ~scale:(Fixed.of_int 2) ~scalestep:(Fixed.fracunit / 2)
  in
  check "R_RenderSegLoop calculates upper texture pixhigh stepping"
    (mid.pixhigh
     = Some
         ( ((Fixed.of_int 100) asr 4) - Fixed.mul (Fixed.of_int 2) (Fixed.of_int 2),
           -Fixed.mul (Fixed.fracunit / 2) (Fixed.of_int 2) ));
  check "R_RenderSegLoop calculates lower texture pixlow stepping"
    (mid.pixlow
     = Some
         ( ((Fixed.of_int 100) asr 4) - Fixed.mul (Fixed.of_int 1) (Fixed.of_int 2),
           -Fixed.mul (Fixed.fracunit / 2) (Fixed.of_int 1) ));
  let rows = Render_math.doom_wall_screen_rows ~topfrac:4097 ~bottomfrac:8191 in
  check "R_RenderSegLoop converts top/bottom fractions to screen rows"
    (rows.yl = 2 && rows.yh = 1);
  check "R_DrawColumn samples texturemid at screen center"
    (Render_math.doom_wall_texture_y ~texturemid:87 ~centery:100
       ~scale:Fixed.fracunit 100
    = 87);
  check "R_DrawColumn advances texture rows by inverse wall scale"
    (Render_math.doom_wall_texture_y ~texturemid:87 ~centery:100
       ~scale:Fixed.fracunit 108
    = 94);
  check "R_DrawColumn uses slower texture step for larger wall scale"
    (Render_math.doom_wall_texture_y ~texturemid:87 ~centery:100
       ~scale:(Fixed.fracunit * 2) 108
    = 90);
  (match
     Render_math.doom_plane_sample ~viewx:(Fixed.of_int 100)
       ~viewy:(Fixed.of_int 200) ~viewangle:0 ~mapping:texture_mapping
       ~projection:(Fixed.of_int 320) ~centery:168
       ~planeheight:(Fixed.of_int 41) ~x:320 ~y:200
   with
  | None -> check "R_MapPlane samples center floor row" false
  | Some sample ->
      check "R_MapPlane center column advances along view cosine"
        (sample.xfrac > Fixed.of_int 100
       && abs (sample.yfrac - Fixed.of_int (-200)) <= Fixed.fracunit
       && sample.distance > 0);
      check "R_MapPlane computes cached span steps from base scales"
        (abs sample.xstep <= Fixed.fracunit
       && sample.ystep > 0));
  (match
     Render_math.doom_plane_sample ~viewx:(Fixed.of_int 100)
       ~viewy:(Fixed.of_int 200) ~viewangle:0 ~mapping:texture_mapping
       ~projection:(Fixed.of_int 320) ~centery:168
       ~planeheight:(Fixed.of_int 41) ~x:400 ~y:200
   with
  | None -> check "R_MapPlane samples angled floor column" false
  | Some sample ->
      check "R_MapPlane angled column updates y fraction with fixed convention"
        (sample.xfrac > Fixed.of_int 100
       && abs (sample.yfrac - Fixed.of_int (-200)) > Fixed.fracunit
       && sample.distance > 0));
  let clipped_rows =
    Render_math.doom_wall_column_clip ~topfrac:4097 ~bottomfrac:32768
      ~ceilingclip:4 ~floorclip:12 ~markceiling:true ~markfloor:true
  in
  check "R_RenderSegLoop clips wall rows against ceiling/floor clips"
    (clipped_rows.rows.yl = 5 && clipped_rows.rows.yh = 8);
  check "R_RenderSegLoop derives clipped ceiling plane span"
    (clipped_rows.ceiling_span = None);
  check "R_RenderSegLoop derives clipped floor plane span"
    (clipped_rows.floor_span = Some { Render_math.yl = 9; yh = 11 });
  let open_rows =
    Render_math.doom_wall_column_clip ~topfrac:12288 ~bottomfrac:8192
      ~ceilingclip:(-1) ~floorclip:20 ~markceiling:true ~markfloor:true
  in
  check "R_RenderSegLoop derives ceiling and floor spans from wall rows"
    (open_rows.rows.yl = 3 && open_rows.rows.yh = 2
    && open_rows.ceiling_span = Some { Render_math.yl = 0; yh = 2 }
    && open_rows.floor_span = Some { Render_math.yl = 3; yh = 19 });
  check "R_RenderSegLoop converts upper texture pixhigh to mid row"
    (Render_math.doom_upper_texture_mid 8191 = 1);
  check "R_RenderSegLoop converts lower texture pixlow to rounded mid row"
    (Render_math.doom_lower_texture_mid 8191 = 2);
  (match
     Render_math.doom_masked_column_rows ~sprtopscreen:(Fixed.of_int 80)
       ~spryscale:(Fixed.fracunit * 2) ~topdelta:3 ~length:7
       ~ceilingclip:(-1) ~floorclip:200
   with
  | None -> check "R_DrawMaskedColumn projects unclipped post rows" false
  | Some rows ->
      check "R_DrawMaskedColumn rounds top up and bottom down"
        (rows.yl = 86 && rows.yh = 99));
  (match
     Render_math.doom_masked_column_rows ~sprtopscreen:(Fixed.of_int 80)
       ~spryscale:(Fixed.fracunit * 2) ~topdelta:3 ~length:7 ~ceilingclip:90
       ~floorclip:96
   with
  | None -> check "R_DrawMaskedColumn applies post clips" false
  | Some rows ->
      check "R_DrawMaskedColumn clamps against ceiling/floor clips"
        (rows.yl = 91 && rows.yh = 95));
  check "R_DrawMaskedColumn skips fully clipped posts"
    (Render_math.doom_masked_column_rows ~sprtopscreen:(Fixed.of_int 80)
       ~spryscale:(Fixed.fracunit * 2) ~topdelta:3 ~length:7 ~ceilingclip:96
       ~floorclip:96
    = None);
  (match
     Render_math.doom_project_sprite ~viewx:0 ~viewy:0
       ~viewcos:Fixed.fracunit ~viewsin:0 ~projection:(Fixed.of_int 160)
       ~centerxfrac:(Fixed.of_int 160) ~viewwidth:320
       ~thingx:(Fixed.of_int 128) ~thingy:0 ~thingz:0
       ~viewz:(Fixed.of_int 41) ~spriteoffset:(Fixed.of_int 16)
       ~spritewidth:(Fixed.of_int 32) ~spritetopoffset:(Fixed.of_int 56)
       ~flip:false
   with
  | None -> check "R_ProjectSprite projects centered sprite" false
  | Some sprite ->
      check "R_ProjectSprite calculates view-space tx/tz"
        (sprite.tx = 0 && sprite.tz = Fixed.of_int 128);
      check "R_ProjectSprite calculates scale and screen edges"
        (sprite.xscale = Fixed.fracunit * 5 / 4
        && sprite.x1 = 140 && sprite.x2 = 179
        && sprite.clipped_x1 = 140 && sprite.clipped_x2 = 179);
      check "R_ProjectSprite calculates texture mid and sampling step"
        (sprite.texturemid = Fixed.of_int 15
        && sprite.startfrac = 0
        && sprite.xiscale = Fixed.div Fixed.fracunit sprite.xscale));
  check "R_ProjectSprite rejects things behind the MINZ plane"
    (Render_math.doom_project_sprite ~viewx:0 ~viewy:0 ~viewcos:Fixed.fracunit
       ~viewsin:0 ~projection:(Fixed.of_int 160)
       ~centerxfrac:(Fixed.of_int 160) ~viewwidth:320 ~thingx:Fixed.fracunit
       ~thingy:0 ~thingz:0 ~viewz:0 ~spriteoffset:0
       ~spritewidth:(Fixed.of_int 32) ~spritetopoffset:0 ~flip:false
    = None);
  check "R_ProjectSprite rejects sprites too far off side"
    (Render_math.doom_project_sprite ~viewx:0 ~viewy:0 ~viewcos:Fixed.fracunit
       ~viewsin:0 ~projection:(Fixed.of_int 160)
       ~centerxfrac:(Fixed.of_int 160) ~viewwidth:320
       ~thingx:(Fixed.of_int 128) ~thingy:(Fixed.of_int 600) ~thingz:0
       ~viewz:0 ~spriteoffset:0 ~spritewidth:(Fixed.of_int 32)
       ~spritetopoffset:0 ~flip:false
    = None);
  (match
     Render_math.doom_project_sprite ~viewx:0 ~viewy:0
       ~viewcos:Fixed.fracunit ~viewsin:0 ~projection:(Fixed.of_int 160)
       ~centerxfrac:(Fixed.of_int 160) ~viewwidth:320
       ~thingx:(Fixed.of_int 128) ~thingy:0 ~thingz:0 ~viewz:0
       ~spriteoffset:(Fixed.of_int 16) ~spritewidth:(Fixed.of_int 32)
       ~spritetopoffset:0 ~flip:true
   with
  | None -> check "R_ProjectSprite projects flipped sprite" false
  | Some sprite ->
      check "R_ProjectSprite flips horizontal sampling"
        (sprite.startfrac = Fixed.of_int 32 - 1
        && sprite.xiscale = -Fixed.div Fixed.fracunit sprite.xscale));
  let closed_mid =
    Render_math.doom_wall_mid_steps ~centeryfrac:(Fixed.of_int 100)
      ~worldtop:(Fixed.of_int 64) ~worldbottom:0
      ~worldhigh:(Fixed.of_int 80) ~worldlow:(Fixed.of_int (-16))
      ~scale:(Fixed.of_int 2) ~scalestep:(Fixed.fracunit / 2)
  in
  check "R_RenderSegLoop skips pixhigh/pixlow when wall openings do not expose them"
    (closed_mid.pixhigh = None && closed_mid.pixlow = None)

let () =
  test_random ();
  test_fixed ();
  test_input ();
  test_spawn_options_for_map_name ();
  test_wad ();
  test_texture_info ();
  test_gfx ();
  test_sound ();
  test_single_lump ();
  test_tables ();
  test_map_data ();
  test_level_loading ();
  test_render_math ();
  test_mobj_info ()
