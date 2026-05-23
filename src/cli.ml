let usage () =
  Printf.eprintf
    "usage: doom-ocaml --list-wad <file.wad> | --texture-info <file.wad> \
     <texture> | --flat-info <file.wad> <flat> | --colormap-info <file.wad> | \
     --sound-info <file.wad> <sfx-or-lump> | --sound-buffer-info <file.wad> \
     <sfx-or-lump> | --audio-smoke <file.wad> <sfx-or-lump> | \
     --event-audio-smoke <file.wad> <map> | \
     --music-info <file.wad> <music-or-lump> | \
     --music-export-midi <file.wad> <music-or-lump> <output.mid> | \
     --sprite-info <file.wad> <sprite> <frame> [rotation] | --level-info \
     [--deathmatch | --altdeath] \
     [--timer <minutes> | --avg] <file.wad> <map> | --tick-level \
     [--deathmatch | --altdeath] [--timer <minutes> | --avg] <file.wad> <map> <tics> | \
     --gui-level <file.wad> <map> | --gui-smoke <file.wad> <map> <frames> | \
     --random <count>\n%!";
  exit 2

let list_wad path =
  let wad = Doomport.Wad.init_file path in
  Printf.printf "lumps: %d\n" (Doomport.Wad.num_lumps wad);
  Array.iteri
    (fun i (lump : Doomport.Wad.lump) ->
      Printf.printf "%5d %-8s %8d %8d %s\n" i lump.name lump.position lump.size
        lump.source)
    wad.lumps

let random count =
  let rng = Doomport.Random.create () in
  for i = 1 to count do
    if i > 1 then print_char ' ';
    print_int (Doomport.Random.m_random rng)
  done;
  print_newline ()

let texture_info path name =
  let wad = Doomport.Wad.init_file path in
  let palette = Doomport.Gfx.load_palette wad in
  let textures = Doomport.Gfx.load_textures wad palette in
  match Doomport.Gfx.texture_for_name textures name with
  | None -> Printf.printf "%s: missing\n" (String.uppercase_ascii name)
  | Some texture ->
      let opaque = ref 0 in
      for i = 0 to (Bytes.length texture.rgba / 4) - 1 do
        if Char.code (Bytes.get texture.rgba ((i * 4) + 3)) <> 0 then
          incr opaque
      done;
      Printf.printf "%s: width=%d height=%d patches=%d opaque=%d\n"
        texture.name texture.width texture.height
        (Array.length texture.patches)
        !opaque

let flat_info path name =
  let wad = Doomport.Wad.init_file path in
  let palette = Doomport.Gfx.load_palette wad in
  match Doomport.Gfx.load_flat wad palette name with
  | None -> Printf.printf "%s: missing\n" (String.uppercase_ascii name)
  | Some flat ->
      let opaque = ref 0 in
      for i = 0 to (Bytes.length flat.rgba / 4) - 1 do
        if Char.code (Bytes.get flat.rgba ((i * 4) + 3)) <> 0 then incr opaque
      done;
      Printf.printf "%s: width=64 height=64 opaque=%d\n" flat.name !opaque

let colormap_info path =
  let wad = Doomport.Wad.init_file path in
  let colormaps = Doomport.Gfx.load_colormaps wad in
  Printf.printf "COLORMAP: maps=%d entries=%d\n" (Array.length colormaps)
    (Array.length colormaps * 256)

let sprite_info path sprite frame rotation =
  let wad = Doomport.Wad.init_file path in
  let palette = Doomport.Gfx.load_palette wad in
  match Doomport.Gfx.load_sprite_patch ?rotation wad palette sprite frame with
  | None ->
      Printf.printf "%s:%d:%s missing candidates=%s\n" sprite frame
        (match rotation with None -> "any" | Some rotation -> string_of_int rotation)
        (String.concat ","
           (Doomport.Gfx.patch_lump_name_candidates ?rotation sprite frame))
  | Some patch ->
      let opaque = ref 0 in
      for i = 0 to (Bytes.length patch.rgba / 4) - 1 do
        if Char.code (Bytes.get patch.rgba ((i * 4) + 3)) <> 0 then incr opaque
      done;
      Printf.printf
        "%s:%d:%s width=%d height=%d left=%d top=%d flipped=%b opaque=%d\n"
        sprite frame
        (match rotation with None -> "any" | Some rotation -> string_of_int rotation)
        patch.width patch.height patch.leftoffset patch.topoffset patch.flipped
        !opaque

let sound_info path name =
  let wad = Doomport.Wad.init_file path in
  let lump_name =
    if
      String.length name >= 2
      && String.uppercase_ascii (String.sub name 0 2) = "DS"
    then String.uppercase_ascii name
    else Doomport.Sound.lump_name_for_sfx name
  in
  let sample = Doomport.Sound.load_lump wad lump_name in
  let min_sample = ref 255 in
  let max_sample = ref 0 in
  for i = 0 to sample.sample_count - 1 do
    let v = Char.code (Bytes.get sample.data i) in
    min_sample := min !min_sample v;
    max_sample := max !max_sample v
  done;
  Printf.printf
    "%s: format=%d rate=%d samples=%d min=%d max=%d duration_ms=%d\n"
    sample.name sample.format sample.sample_rate sample.sample_count !min_sample
    !max_sample
    (sample.sample_count * 1000 / sample.sample_rate)

let load_sound_by_cli_name wad name =
  let lump_name =
    if
      String.length name >= 2
      && String.uppercase_ascii (String.sub name 0 2) = "DS"
    then String.uppercase_ascii name
    else Doomport.Sound.lump_name_for_sfx name
  in
  Doomport.Sound.load_lump wad lump_name

let sound_buffer_info path name =
  let wad = Doomport.Wad.init_file path in
  let sample = load_sound_by_cli_name wad name in
  let pcm = Doomport.Sound.to_s16_stereo sample in
  let stats = Doomport.Sound.pcm_stats pcm in
  Printf.printf
    "%s: pcm_rate=%d frames=%d bytes=%d min=%d max=%d checksum=%d\n"
    sample.name sample.sample_rate stats.frames (Bytes.length pcm)
    stats.min_value stats.max_value stats.checksum

let music_info path name =
  let wad = Doomport.Wad.init_file path in
  let music = Doomport.Sound.load_music wad name in
  let stats = Doomport.Sound.scan_music_score music in
  let midi = Doomport.Sound.music_to_midi music in
  let first_instrument =
    if Array.length music.instruments = 0 then "none"
    else string_of_int music.instruments.(0)
  in
  Printf.printf
    "%s: mus_length=%d score_start=%d score=%d channels=%d secondary=%d \
     instruments=%d first_instrument=%s events=%d note_on=%d note_off=%d \
     controllers=%d pitch=%d system=%d end=%d delay=%d max_channel=%d midi_bytes=%d\n"
    music.name
    (Doomport.Wad.lump_length wad (Doomport.Wad.get_num_for_name wad music.name))
    music.score_start music.score_length music.primary_channels
    music.secondary_channels music.instrument_count first_instrument stats.events
    stats.note_on stats.note_off stats.controllers stats.pitch_wheels
    stats.system_events stats.end_events stats.total_delay stats.max_channel
    (String.length midi)

let music_export_midi path name output =
  let wad = Doomport.Wad.init_file path in
  let music = Doomport.Sound.load_music wad name in
  let midi = Doomport.Sound.music_to_midi music in
  let oc = open_out_bin output in
  Fun.protect
    ~finally:(fun () -> close_out oc)
    (fun () -> output_string oc midi);
  Printf.printf "%s: wrote MIDI %s bytes=%d\n" music.name output
    (String.length midi)

let audio_smoke path name =
  let wad = Doomport.Wad.init_file path in
  let sample = load_sound_by_cli_name wad name in
  let pcm = Doomport.Sound.to_s16_stereo sample in
  let audio = Doomport_sdl.Sdl.init_audio sample.sample_rate in
  Fun.protect
    ~finally:(fun () -> Doomport_sdl.Sdl.close_audio audio)
    (fun () ->
      Doomport_sdl.Sdl.queue_audio audio pcm;
      let stats = Doomport.Sound.pcm_stats pcm in
      Printf.printf "%s: queued_audio_frames=%d bytes=%d checksum=%d\n"
        sample.name stats.frames (Bytes.length pcm) stats.checksum)

type sound_runtime = {
  wad : Doomport.Wad.t;
  audio : Doomport_sdl.Sdl.audio;
  cache : (string, bytes option) Hashtbl.t;
  mixer : Doomport.Sound.mixer;
  rng : Doomport.Random.state;
  mutable seen_events : int;
  mutable queued_events : int;
  mutable queued_frames : int;
  mutable audio_checksum : int;
  mutable replaced_events : int;
}

let create_sound_runtime wad =
  {
    wad;
    audio = Doomport_sdl.Sdl.init_audio 11025;
    cache = Hashtbl.create 64;
    mixer = Doomport.Sound.create_mixer ();
    rng = Doomport.Random.create ();
    seen_events = 0;
    queued_events = 0;
    queued_frames = 0;
    audio_checksum = 0;
    replaced_events = 0;
  }

let close_sound_runtime runtime = Doomport_sdl.Sdl.close_audio runtime.audio

let cached_event_pcm runtime sound_name volume separation pitch =
  let key =
    Printf.sprintf "%s:%d:%d:%d" (String.lowercase_ascii sound_name) volume
      separation pitch
  in
  match Hashtbl.find_opt runtime.cache key with
  | Some pcm -> pcm
  | None ->
      let sound_key = String.lowercase_ascii sound_name in
      let pcm =
        if sound_key = "sfx_none" || sound_key = "0" then None
        else
          try
            let sample = Doomport.Sound.load_sfx runtime.wad sound_key in
            Some (Doomport.Sound.to_s16_stereo ~volume ~separation ~pitch sample)
          with Doomport.Doom_error.Doom_error _ -> None
      in
      Hashtbl.replace runtime.cache key pcm;
      pcm

let rec take count list =
  if count <= 0 then []
  else
    match list with
    | [] -> []
    | head :: tail -> head :: take (count - 1) tail

let sound_origin_key = function
  | Doomport.Level.SoundOriginMobj index -> Some index
  | Doomport.Level.SoundOriginGlobal -> Some min_int

let coalesce_sound_events events =
  let replaced = ref 0 in
  let kept_rev =
    List.fold_left
      (fun kept event ->
        match sound_origin_key event.Doomport.Level.sound_origin with
        | None -> event :: kept
        | Some key ->
            let without, removed =
              List.fold_left
                (fun (acc, removed) kept_event ->
                  if sound_origin_key kept_event.Doomport.Level.sound_origin = Some key then
                    (acc, removed + 1)
                  else (kept_event :: acc, removed))
                ([], 0) kept
            in
            replaced := !replaced + removed;
            event :: List.rev without)
      [] events
  in
  (List.rev kept_rev, !replaced)

let queue_new_sound_events runtime (level : Doomport.Level.t) =
  let total = List.length level.setup.sound_events in
  let new_count = max 0 (total - runtime.seen_events) in
  let new_events, replaced =
    take new_count level.setup.sound_events |> List.rev |> coalesce_sound_events
  in
  runtime.replaced_events <- runtime.replaced_events + replaced;
  let listener =
    match level.setup.players.(0) with
    | Some player when player.mobj_index >= 0
                       && player.mobj_index < Array.length level.setup.mobjs ->
        Some level.setup.mobjs.(player.mobj_index)
    | _ -> None
  in
  let sound_params (event : Doomport.Level.sound_event) =
    match (listener, event.sound_origin) with
    | ( Some listener,
        Doomport.Level.SoundOriginMobj source_index )
      when source_index >= 0 && source_index < Array.length level.setup.mobjs ->
        let source = level.setup.mobjs.(source_index) in
        if source.index = listener.index then
          Some { Doomport.Sound.volume = 127; separation = 128; pitch = 128 }
        else
          Doomport.Sound.adjust_params ~listener_x:listener.x ~listener_y:listener.y
            ~listener_angle:listener.angle ~source_x:source.x ~source_y:source.y ()
    | _ -> Some { Doomport.Sound.volume = 127; separation = 128; pitch = 128 }
  in
  List.iter
    (fun (event : Doomport.Level.sound_event) ->
      match sound_params event with
      | None -> ()
      | Some params -> (
      let pitch =
        Doomport.Sound.perturbed_pitch
          (Doomport.Random.m_random runtime.rng)
          event.sound_name
      in
      match cached_event_pcm runtime event.sound_name params.volume params.separation pitch with
      | None -> ()
      | Some pcm ->
          let origin =
            match sound_origin_key event.sound_origin with
            | Some key when key <> min_int -> Some key
            | _ -> None
          in
          let priority = Doomport.Sound.priority_for_name event.sound_name in
          if Doomport.Sound.start_channel ?origin ~priority runtime.mixer pcm then
            runtime.queued_events <- runtime.queued_events + 1))
    new_events;
  runtime.seen_events <- total

let submit_mixed_audio runtime frames =
  let pcm = Doomport.Sound.mix runtime.mixer frames in
  let stats = Doomport.Sound.pcm_stats pcm in
  if stats.min_value <> 0 || stats.max_value <> 0 then (
    Doomport_sdl.Sdl.queue_audio runtime.audio pcm;
    runtime.queued_frames <- runtime.queued_frames + stats.frames;
    runtime.audio_checksum <-
      ((runtime.audio_checksum * 16777619) lxor stats.checksum) land 0x3fffffff)

let event_audio_smoke path map_name =
  let wad = Doomport.Wad.init_file path in
  let spawn_options = Doomport.Level.spawn_options_for_map_name map_name in
  let level = Doomport.Level.load_by_name ~spawn_options wad map_name in
  let runtime = create_sound_runtime wad in
  Fun.protect
    ~finally:(fun () -> close_sound_runtime runtime)
    (fun () ->
      let player =
        match level.setup.players.(0) with
        | Some player -> player
        | None -> failwith "event audio smoke requires player 1"
      in
      player.readyweapon <- Doomport.Level.wp_pistol;
      player.ammo.(Doomport.Level.am_clip) <- 10;
      Doomport.Level.set_psprite level player Doomport.Level.ps_weapon 14;
      Doomport.Level.set_psprite level player Doomport.Level.ps_weapon 14;
      queue_new_sound_events runtime level;
      submit_mixed_audio runtime 512;
      Printf.printf
        "%s: event_audio_queued=%d replaced=%d active=%d frames=%d checksum=%d sounds=%d\n"
        level.name runtime.queued_events runtime.replaced_events
        (Doomport.Sound.active_channels runtime.mixer)
        runtime.queued_frames runtime.audio_checksum
        (List.length level.setup.sound_events))

let rec parse_level_info_options (options : Doomport.Level.spawn_options) args =
  match args with
  | "--deathmatch" :: rest ->
      parse_level_info_options
        { options with Doomport.Level.deathmatch = true; deathmatch_mode = 1 }
        rest
  | "--altdeath" :: rest ->
      parse_level_info_options
        { options with Doomport.Level.deathmatch = true; deathmatch_mode = 2 }
        rest
  | "--timer" :: minutes :: rest ->
      parse_level_info_options
        {
          options with
          Doomport.Level.timer_minutes = Some (int_of_string minutes);
          avg_timer = false;
        }
        rest
  | "--avg" :: rest ->
      parse_level_info_options
        { options with Doomport.Level.avg_timer = true; timer_minutes = None }
        rest
  | [ path; map_name ] ->
      (Doomport.Level.spawn_options_for_map_name ~base:options map_name, path, map_name)
  | _ -> usage ()

let level_info options path map_name =
  let wad = Doomport.Wad.init_file path in
  let level = Doomport.Level.load_by_name ~spawn_options:options wad map_name in
  let timer =
    match level.setup.level_time_count with
    | None -> "none"
    | Some tics -> string_of_int tics
  in
  Printf.printf
    "%s: vertexes=%d sectors=%d sides=%d lines=%d subsectors=%d nodes=%d \
     segs=%d things=%d spawned=%d kills=%d items=%d secrets=%d playerstarts=%d \
     deathmatchstarts=%d deathmatch_mode=%d blockmap=%dx%d reject=%d timer=%s\n"
    level.name
    (Array.length level.vertexes)
    (Array.length level.sectors)
    (Array.length level.sides)
    (Array.length level.lines)
    (Array.length level.subsectors)
    (Array.length level.nodes)
    (Array.length level.segs)
    (Array.length level.things)
    (Array.length level.setup.spawned_things)
    level.setup.total_kills level.setup.total_items level.setup.total_secret
    (Array.fold_left
       (fun count start -> if Option.is_some start then count + 1 else count)
       0 level.setup.playerstarts)
    (Array.length level.setup.deathmatchstarts)
    level.setup.deathmatch_mode
    level.blockmap.width level.blockmap.height
    (Bytes.length level.rejectmatrix)
    timer

let tick_level options path map_name tics =
  if tics < 0 then usage ();
  let wad = Doomport.Wad.init_file path in
  let level = Doomport.Level.load_by_name ~spawn_options:options wad map_name in
  for _ = 1 to tics do
    Doomport.Level.run_thinkers level
  done;
  let live_mobjs =
    Array.fold_left
      (fun count (mobj : Doomport.Level.mobj) ->
        if mobj.removed then count else count + 1)
      0 level.setup.mobjs
  in
  let timer =
    match level.setup.level_time_count with
    | None -> "none"
    | Some tics -> string_of_int tics
  in
  Printf.printf
    "%s: gametic=%d mobjs=%d live=%d thinkers=%d sounds=%d specials=%d \
     doors=%d floors=%d ceilings=%d plats=%d lights=%d timer=%s\n"
    level.name level.setup.gametic
    (Array.length level.setup.mobjs)
    live_mobjs
    (Array.length level.setup.thinkers)
    (List.length level.setup.sound_events)
    (List.length level.setup.special_events)
    (List.length level.setup.door_thinkers)
    (List.length level.setup.floor_thinkers)
    (List.length level.setup.ceiling_thinkers)
    (List.length level.setup.plat_thinkers)
    (List.length level.setup.light_thinkers)
    timer

type render_assets = {
  palette : Doomport.Gfx.rgb array;
  colormaps : int array array;
  patches : (string, Doomport.Gfx.rgba_patch option) Hashtbl.t;
  textures : (string, Doomport.Gfx.texture) Hashtbl.t;
  flats : (string, Doomport.Gfx.flat option) Hashtbl.t;
}

let create_render_assets wad =
  let palette = Doomport.Gfx.load_palette wad in
  {
    palette;
    colormaps = Doomport.Gfx.load_colormaps wad;
    patches = Hashtbl.create 128;
    textures = Doomport.Gfx.load_textures wad palette;
    flats = Hashtbl.create 128;
  }

let cached_flat assets wad name =
  let key = String.uppercase_ascii name in
  match Hashtbl.find_opt assets.flats key with
  | Some flat -> flat
  | None ->
      let flat = Doomport.Gfx.load_flat wad assets.palette key in
      Hashtbl.replace assets.flats key flat;
      flat

let cached_sprite_patch ?rotation assets wad sprite frame =
  let key =
    Printf.sprintf "%s:%d:%s" sprite (frame land 0x7fff)
      (match rotation with None -> "any" | Some rotation -> string_of_int rotation)
  in
  match Hashtbl.find_opt assets.patches key with
  | Some patch -> patch
  | None ->
      let patch =
        Doomport.Gfx.load_sprite_patch ?rotation wad assets.palette sprite frame
      in
      Hashtbl.replace assets.patches key patch;
      patch

let cached_patch assets wad name =
  let key = String.uppercase_ascii name in
  match Hashtbl.find_opt assets.patches key with
  | Some patch -> patch
  | None ->
      let patch =
        match Doomport.Wad.check_num_for_name wad key with
        | None -> None
        | Some _ -> Some (Doomport.Gfx.load_patch wad assets.palette key)
      in
      Hashtbl.replace assets.patches key patch;
      patch

let angle_to_radians angle =
  Int64.(
    to_float (logand (of_int angle) 0xffffffffL)
    *. 2.0 *. Float.pi /. 4294967296.0)

let angle_diff_unsigned a b =
  Int64.(
    to_int
      (logand (sub (logand (of_int a) 0xffffffffL) (logand (of_int b) 0xffffffffL))
         0xffffffffL))

let sprite_rotation view_angle thing_angle =
  let open Doomport.Level in
  let shifted =
    angle_diff_unsigned view_angle thing_angle + ((ang45 / 2) * 9)
  in
  ((shifted lsr 29) land 7) + 1

let shade_for_light lightlevel =
  max 32 (min 255 (lightlevel + 32))

let shade_component value shade = value * shade / 255

let color_for_index ?depth ?(fixed_colormap = 0) ?(extralight = 0) assets
    lightlevel index =
  let map = Doomport.Gfx.render_colormap ?depth ~fixed_colormap ~extralight lightlevel in
  let color =
    Doomport.Gfx.palette_color ~colormaps:assets.colormaps assets.palette
      map index
  in
  (color.r, color.g, color.b)

let render_automap window level x0 y0 width height =
  let margin = 8 in
  let min_x = ref max_int in
  let min_y = ref max_int in
  let max_x = ref min_int in
  let max_y = ref min_int in
  Array.iter
    (fun (vertex : Doomport.Level.vertex) ->
      min_x := min !min_x vertex.x;
      min_y := min !min_y vertex.y;
      max_x := max !max_x vertex.x;
      max_y := max !max_y vertex.y)
    level.Doomport.Level.vertexes;
  let span_x = max 1 (!max_x - !min_x) in
  let span_y = max 1 (!max_y - !min_y) in
  let scale_x =
    float_of_int (width - (2 * margin))
    /. float_of_int (span_x / Doomport.Fixed.fracunit)
  in
  let scale_y =
    float_of_int (height - (2 * margin))
    /. float_of_int (span_y / Doomport.Fixed.fracunit)
  in
  let scale = min scale_x scale_y in
  let screen_x x =
    x0
    + margin
    + int_of_float
        (float_of_int ((x - !min_x) / Doomport.Fixed.fracunit) *. scale)
  in
  let screen_y y =
    y0
    + height
    - margin
    - int_of_float
        (float_of_int ((y - !min_y) / Doomport.Fixed.fracunit) *. scale)
  in
  Doomport_sdl.Sdl.fill_rect window x0 y0 width height 5 7 9;
  Array.iter
    (fun (line : Doomport.Level.line) ->
      let v1 = level.vertexes.(line.v1) in
      let v2 = level.vertexes.(line.v2) in
      let r, g, b =
        if line.backsector = None then (230, 235, 232)
        else if line.special <> 0 then (244, 190, 80)
        else (78, 115, 138)
      in
      Doomport_sdl.Sdl.draw_line window (screen_x v1.x) (screen_y v1.y)
        (screen_x v2.x) (screen_y v2.y) r g b)
    level.lines;
  (match level.setup.players.(0) with
  | None -> ()
  | Some player ->
      let mobj = level.setup.mobjs.(player.mobj_index) in
      let x = screen_x mobj.x in
      let y = screen_y mobj.y in
      Doomport_sdl.Sdl.fill_rect window (x - 4) (y - 4) 8 8 80 220 120;
      let facing_x =
        x
        + int_of_float
            (cos (angle_to_radians mobj.angle) *. 18.0)
      in
      let facing_y =
        y
        - int_of_float
            (sin (angle_to_radians mobj.angle) *. 18.0)
      in
      Doomport_sdl.Sdl.draw_line window x y facing_x facing_y 80 220 120)

let render_first_person window wad assets (level : Doomport.Level.t) width height =
  Doomport_sdl.Sdl.clear window 13 16 20;
  (match level.setup.players.(0) with
  | None -> render_automap window level 16 16 220 160
  | Some player ->
      let mobj = level.setup.mobjs.(player.mobj_index) in
      let frac = float_of_int Doomport.Fixed.fracunit in
      let px = float_of_int mobj.x /. frac in
      let py = float_of_int mobj.y /. frac in
      let angle = angle_to_radians mobj.angle in
      let cos_a = cos angle in
      let sin_a = sin angle in
      let near = 4.0 in
      let focal = (float_of_int width /. 2.0) /. tan (Float.pi /. 4.0) in
      let viewz = float_of_int player.viewz /. frac in
      let fixed_colormap = player.fixedcolormap in
      let extralight = player.extralight in
      let wall_depth = Array.make width infinity in
      let draw_flat_plane flat y0 plane_h scroll_x scroll_y lightlevel =
        if plane_h > 0 then (
          let rgba = Bytes.make (width * plane_h * 4) '\000' in
          for y = 0 to plane_h - 1 do
            let scale = 1 + (y * 3 / max 1 plane_h) in
            for x = 0 to width - 1 do
              let src_x = (x / scale + scroll_x) land 63 in
              let src_y = (y / scale + scroll_y) land 63 in
              let index = Char.code (Bytes.get flat.Doomport.Gfx.indexes ((src_y * 64) + src_x)) in
              let dst = ((y * width) + x) * 4 in
              let r, g, b =
                color_for_index ~fixed_colormap ~extralight assets lightlevel index
              in
              Bytes.set rgba dst (Char.chr r);
              Bytes.set rgba (dst + 1) (Char.chr g);
              Bytes.set rgba (dst + 2) (Char.chr b);
              Bytes.set rgba (dst + 3) (Char.chr 255)
            done
          done;
          Doomport_sdl.Sdl.draw_rgba window rgba width plane_h 0 y0 width plane_h)
      in
      let draw_sky_plane (texture : Doomport.Gfx.texture) =
        let plane_h = height / 2 in
        let rgba = Bytes.make (width * plane_h * 4) '\000' in
        let angle_scroll =
          Int64.(
            to_int
              (shift_right_logical
                 (logand (of_int mobj.angle) 0xffffffffL)
                 22))
        in
        for y = 0 to plane_h - 1 do
          let tex_y = min (texture.height - 1) (y * texture.height / plane_h) in
          for x = 0 to width - 1 do
            let tex_x =
              (x * texture.width / max 1 width + angle_scroll) mod texture.width
            in
            let src = ((tex_y * texture.width) + tex_x) * 4 in
            let dst = ((y * width) + x) * 4 in
            Bytes.blit texture.rgba src rgba dst 4
          done
        done;
        Doomport_sdl.Sdl.draw_rgba window rgba width plane_h 0 0 width plane_h
      in
      let draw_floor_ceiling () =
        let sector = level.sectors.(mobj.sector) in
        let scroll_x =
          ((mobj.x / Doomport.Fixed.fracunit) + (mobj.angle lsr 24)) land 63
        in
        let scroll_y = (mobj.y / Doomport.Fixed.fracunit) land 63 in
        if String.uppercase_ascii sector.ceilingpic = "F_SKY1" then
          match Doomport.Gfx.texture_for_name assets.textures "SKY1" with
          | Some texture -> draw_sky_plane texture
          | None ->
              Doomport_sdl.Sdl.fill_rect window 0 0 width (height / 2) 26 32 43
        else
          match cached_flat assets wad sector.ceilingpic with
          | Some flat -> draw_flat_plane flat 0 (height / 2) scroll_x scroll_y sector.lightlevel
          | None ->
              Doomport_sdl.Sdl.fill_rect window 0 0 width (height / 2) 26 32 43;
        (match cached_flat assets wad sector.floorpic with
        | Some flat ->
            draw_flat_plane flat (height / 2) (height - (height / 2)) scroll_x
              scroll_y sector.lightlevel
        | None ->
            Doomport_sdl.Sdl.fill_rect window 0 (height / 2) width (height / 2) 22
              20 17)
      in
      draw_floor_ceiling ();
      let project_point (vertex : Doomport.Level.vertex) =
        let dx = (float_of_int vertex.x /. frac) -. px in
        let dy = (float_of_int vertex.y /. frac) -. py in
        ((dx *. cos_a) +. (dy *. sin_a), (-.dx *. sin_a) +. (dy *. cos_a))
      in
      let screen_x forward right =
        (width / 2) + int_of_float (right /. forward *. focal)
      in
      let screen_y forward z =
        (height / 2) - int_of_float (((z -. viewz) /. forward) *. focal)
      in
      let texture_pixel (texture : Doomport.Gfx.texture) lightlevel depth x y =
        let x = ((x mod texture.Doomport.Gfx.width) + texture.width) mod texture.width in
        let y = ((y mod texture.height) + texture.height) mod texture.height in
        match texture.indexes.((y * texture.width) + x) with
        | None -> None
        | Some index ->
            Some
              (color_for_index ~depth ~fixed_colormap ~extralight assets
                 lightlevel index)
      in
      let wall_side (line : Doomport.Level.line) =
        let sidedef, _ = line.Doomport.Level.sidenum in
        if sidedef < 0 || sidedef >= Array.length level.sides then None
        else Some level.sides.(sidedef)
      in
      let visible_texture name =
        let name = String.uppercase_ascii name in
        if name = "" || name = "-" then None
        else Doomport.Gfx.texture_for_name assets.textures name
      in
      let update_wall_depth sx1 sx2 f1 f2 =
        let left = max 0 (min sx1 sx2) in
        let right = min (width - 1) (max sx1 sx2) in
        for screen_x = left to right do
          let t =
            if sx2 = sx1 then 0.0
            else float_of_int (screen_x - sx1) /. float_of_int (sx2 - sx1)
          in
          let depth = f1 +. (t *. (f2 -. f1)) in
          if depth > 0.0 && depth < wall_depth.(screen_x) then
            wall_depth.(screen_x) <- depth
        done
      in
      let draw_textured_wall (texture : Doomport.Gfx.texture) lightlevel
          textureoffset texturemid line_span sx1 sx2 f1 f2 yceil1 yceil2 yfloor1
          yfloor2 =
        let left = max 0 (min sx1 sx2) in
        let right = min (width - 1) (max sx1 sx2) in
        if right > left then
          let wall_w = right - left + 1 in
          let top = max 0 (min yceil1 yceil2) in
          let bottom = min (height - 1) (max yfloor1 yfloor2) in
          if bottom > top then
            let wall_h = bottom - top + 1 in
            let rgba = Bytes.make (wall_w * wall_h * 4) '\000' in
            for x = 0 to wall_w - 1 do
              let screen_x = left + x in
              let t =
                if sx2 = sx1 then 0.0
                else float_of_int (screen_x - sx1) /. float_of_int (sx2 - sx1)
              in
              let depth = f1 +. (t *. (f2 -. f1)) in
              let ytop =
                int_of_float
                  (float_of_int yceil1
                  +. (t *. float_of_int (yceil2 - yceil1)))
              in
              let ybottom =
                int_of_float
                  (float_of_int yfloor1
                  +. (t *. float_of_int (yfloor2 - yfloor1)))
              in
              let tex_x = textureoffset + int_of_float (t *. float_of_int line_span) in
              for y = max top ytop to min bottom ybottom do
                let tex_y =
                  int_of_float
                    (texturemid
                    +. ((float_of_int y -. (float_of_int height /. 2.0))
                       *. depth /. focal))
                in
                match texture_pixel texture lightlevel depth tex_x tex_y with
                | None -> ()
                | Some (r, g, b) ->
                    if depth <= wall_depth.(screen_x) +. 0.01 then (
                      let off = (((y - top) * wall_w) + x) * 4 in
                      Bytes.set rgba off (Char.chr r);
                      Bytes.set rgba (off + 1) (Char.chr g);
                      Bytes.set rgba (off + 2) (Char.chr b);
                      Bytes.set rgba (off + 3) (Char.chr 255))
              done
            done;
            Doomport_sdl.Sdl.draw_rgba window rgba wall_w wall_h left top wall_w wall_h
      in
      let mask_sprite_patch (patch : Doomport.Gfx.rgba_patch) draw_x draw_w
          forward lightlevel =
        let rgba = Bytes.make (Bytes.length patch.Doomport.Gfx.rgba) '\000' in
        for src_y = 0 to patch.height - 1 do
          for src_x = 0 to patch.width - 1 do
            let screen_x =
              draw_x + (src_x * max 1 draw_w / max 1 patch.width)
            in
            if
              screen_x >= 0 && screen_x < width
              && forward < wall_depth.(screen_x) -. 0.01
            then (
              let off = ((src_y * patch.width) + src_x) * 4 in
              match patch.indexes.((src_y * patch.width) + src_x) with
              | None -> ()
              | Some index ->
                  let r, g, b =
                    color_for_index ~depth:forward ~fixed_colormap ~extralight
                      assets lightlevel index
                  in
                  Bytes.set rgba off (Char.chr r);
                  Bytes.set rgba (off + 1) (Char.chr g);
                  Bytes.set rgba (off + 2) (Char.chr b);
                  Bytes.set rgba (off + 3) (Bytes.get patch.rgba (off + 3)))
          done
        done;
        { patch with Doomport.Gfx.rgba = rgba }
      in
      let draw_hud () =
        if player.damagecount > 0 then
          Doomport_sdl.Sdl.fill_rect window 0 0 width height 70 10 10;
        if player.bonuscount > 0 then
          Doomport_sdl.Sdl.fill_rect window 0 0 width height 18 45 72;
        let draw_patch patch x y dst_w dst_h =
          let dst_x =
            x - ((patch.Doomport.Gfx.leftoffset * width) / 320)
          in
          let status_h = max 1 (height * 32 / 200) in
          let dst_y =
            y - ((patch.topoffset * status_h) / 32)
          in
          Doomport_sdl.Sdl.draw_rgba window patch.rgba patch.width patch.height
            dst_x dst_y dst_w dst_h
        in
        let status_h = max 1 (height * 32 / 200) in
        let status_y = height - status_h in
        let status_x x = x * width / 320 in
        let status_y_abs y = status_y + ((y - 168) * status_h / 32) in
        let draw_status_patch name x y =
          match cached_patch assets wad name with
          | None -> ()
          | Some patch ->
              draw_patch patch (status_x x) (status_y_abs y)
                (max 1 (patch.width * width / 320))
                (max 1 (patch.height * status_h / 32))
        in
        let bar x y value max_value r g b =
          let value = max 0 (min value max_value) in
          let filled = 120 * value / max 1 max_value in
          Doomport_sdl.Sdl.fill_rect window x y 124 14 8 9 10;
          Doomport_sdl.Sdl.fill_rect window (x + 2) (y + 2) filled 10 r g b
        in
        let max_digits digits =
          let rec loop acc n = if n = 0 then acc - 1 else loop (acc * 10) (n - 1) in
          loop 1 digits
        in
        let draw_tall_number x y digits value =
          let value = max 0 (min value (max_digits digits)) in
          match cached_patch assets wad "STTNUM0" with
          | None -> ()
          | Some zero_patch ->
              let digit_w = zero_patch.Doomport.Gfx.width in
              let rec loop x remaining value =
                if remaining > 0 && value > 0 then (
                  let digit = value mod 10 in
                  draw_status_patch
                    (Printf.sprintf "STTNUM%d" digit)
                    (x - digit_w) y;
                  loop (x - digit_w) (remaining - 1) (value / 10))
              in
              if value = 0 then draw_status_patch "STTNUM0" (x - digit_w) y
              else loop x digits value
        in
        let draw_short_number x y digits value =
          let value = max 0 (min value (max_digits digits)) in
          match cached_patch assets wad "STYSNUM0" with
          | None -> ()
          | Some zero_patch ->
              let digit_w = zero_patch.Doomport.Gfx.width in
              let rec loop x remaining value =
                if remaining > 0 && value > 0 then (
                  let digit = value mod 10 in
                  draw_status_patch
                    (Printf.sprintf "STYSNUM%d" digit)
                    (x - digit_w) y;
                  loop (x - digit_w) (remaining - 1) (value / 10))
              in
              if value = 0 then draw_status_patch "STYSNUM0" (x - digit_w) y
              else loop x digits value
        in
        let draw_status_bar () =
          match cached_patch assets wad "STBAR" with
          | None ->
              bar 24 (height - 34) player.health 100 176 42 36;
              bar 164 (height - 34) player.armorpoints 100 62 116 190;
              bar 304 (height - 34) player.ammo.(0) player.maxammo.(0) 218 180 72
          | Some stbar ->
              draw_patch stbar 0 status_y width status_h;
              let ready_ammo =
                let ammo = Doomport.Level.weapon_ammo.(player.readyweapon) in
                if ammo >= Array.length player.ammo then 1994 else player.ammo.(ammo)
              in
              if ready_ammo <> 1994 then draw_tall_number 44 171 3 ready_ammo;
              draw_tall_number 90 171 3 player.health;
              draw_status_patch "STTPRCNT" 90 171;
              draw_tall_number 221 171 3 player.armorpoints;
              draw_status_patch "STTPRCNT" 221 171;
              let pain = max 0 (min 4 ((100 - max 0 player.health) / 20)) in
              let face =
                if player.health <= 0 then "STFDEAD0"
                else Printf.sprintf "STFST%d0" pain
              in
              draw_status_patch face 143 168;
              if player.cards.(0) then draw_status_patch "STKEYS0" 239 171;
              if player.cards.(3) then draw_status_patch "STKEYS3" 239 171;
              if player.cards.(1) then draw_status_patch "STKEYS1" 239 181;
              if player.cards.(4) then draw_status_patch "STKEYS4" 239 181;
              if player.cards.(2) then draw_status_patch "STKEYS2" 239 191;
              if player.cards.(5) then draw_status_patch "STKEYS5" 239 191;
              Array.iteri
                (fun i owned ->
                  if i < 6 then
                    let label = i + 2 in
                    draw_status_patch
                      (Printf.sprintf
                         (if owned then "STYSNUM%d" else "STGNUM%d")
                         label)
                      (111 + ((i mod 3) * 12))
                      (172 + ((i / 3) * 10)))
                (Array.sub player.weaponowned 1 6);
              draw_short_number 288 173 3 player.ammo.(0);
              draw_short_number 288 179 3 player.ammo.(1);
              draw_short_number 288 185 3 player.ammo.(3);
              draw_short_number 288 191 3 player.ammo.(2);
              draw_short_number 314 173 3 player.maxammo.(0);
              draw_short_number 314 179 3 player.maxammo.(1);
              draw_short_number 314 185 3 player.maxammo.(3);
              draw_short_number 314 191 3 player.maxammo.(2)
        in
        let weapon_psprite = player.psprites.(Doomport.Level.ps_weapon) in
        let flash_psprite = player.psprites.(Doomport.Level.ps_flash) in
        let weapon_w, weapon_h =
          match player.readyweapon with
          | weapon when weapon = Doomport.Level.wp_fist -> (88, 72)
          | weapon when weapon = Doomport.Level.wp_chainsaw -> (170, 54)
          | weapon when weapon = Doomport.Level.wp_pistol -> (96, 96)
          | weapon when weapon = Doomport.Level.wp_shotgun -> (220, 68)
          | weapon when weapon = Doomport.Level.wp_supershotgun -> (250, 78)
          | weapon when weapon = Doomport.Level.wp_chaingun -> (185, 84)
          | weapon when weapon = Doomport.Level.wp_missile -> (190, 92)
          | weapon when weapon = Doomport.Level.wp_plasma -> (160, 90)
          | weapon when weapon = Doomport.Level.wp_bfg -> (230, 110)
          | _ -> (120, 80)
        in
        let weapon_raise =
          (weapon_psprite.sy - Doomport.Level.weapontop) / Doomport.Fixed.fracunit
        in
        let weapon_y = height - 36 - weapon_h + max 0 weapon_raise in
        let weapon_x = (width - weapon_w) / 2 in
        (match
           cached_sprite_patch assets wad weapon_psprite.ps_sprite
             weapon_psprite.ps_frame
         with
        | Some patch ->
            let scaled_w = patch.width * 3 in
            let scaled_h = patch.height * 3 in
            Doomport_sdl.Sdl.draw_rgba window patch.rgba patch.width patch.height
              ((width / 2) - (patch.leftoffset * 3))
              (height - ((patch.height - patch.topoffset) * 3) - 20)
              scaled_w scaled_h
        | None ->
            Doomport_sdl.Sdl.fill_rect window weapon_x weapon_y weapon_w weapon_h 70
              76 76;
            Doomport_sdl.Sdl.fill_rect window
              (weapon_x + (weapon_w / 3))
              (weapon_y + 8) (weapon_w / 3) (weapon_h - 8) 112 118 118);
        if flash_psprite.ps_state <> 0 then
          match
            cached_sprite_patch assets wad flash_psprite.ps_sprite
              flash_psprite.ps_frame
          with
          | Some patch ->
              let scaled_w = patch.width * 3 in
              let scaled_h = patch.height * 3 in
              Doomport_sdl.Sdl.draw_rgba window patch.rgba patch.width patch.height
                ((width / 2) - (patch.leftoffset * 3))
                (height - ((patch.height - patch.topoffset) * 3) - 20)
                scaled_w scaled_h
          | None ->
              Doomport_sdl.Sdl.fill_rect window
                (weapon_x + (weapon_w / 2) - 24)
                (weapon_y - 24) 48 48 236 190 82;
        draw_status_bar ()
      in
      let draw_things () =
        let things = ref [] in
        Array.iter
          (fun (thing : Doomport.Level.mobj) ->
            if
              (not thing.removed)
              && thing.index <> mobj.index
              && thing.flags land 8 = 0
            then
              let dx = (float_of_int thing.x /. frac) -. px in
              let dy = (float_of_int thing.y /. frac) -. py in
              let forward = (dx *. cos_a) +. (dy *. sin_a) in
              if forward > near then
                let right = (-.dx *. sin_a) +. (dy *. cos_a) in
                let sx = screen_x forward right in
                if sx > -width && sx < width * 2 then
                  things := (forward, sx, thing) :: !things)
          level.setup.mobjs;
        let sorted =
          List.sort
            (fun (a, _, _) (b, _, _) -> Float.compare b a)
            !things
        in
        List.iter
          (fun (forward, sx, (thing : Doomport.Level.mobj)) ->
            let thing_z = float_of_int thing.z /. frac in
            let thing_top = float_of_int (thing.z + thing.height) /. frac in
            let thing_light = level.sectors.(thing.sector).lightlevel in
            let y1 = screen_y forward thing_top in
            let y2 = screen_y forward thing_z in
            let h = max 4 (abs (y2 - y1)) in
            let w =
              max 4
                (int_of_float
                   ((float_of_int thing.radius /. frac) *. 2.0 /. forward
                  *. focal))
            in
            let rotation = sprite_rotation mobj.angle thing.angle in
            match
              cached_sprite_patch ~rotation assets wad thing.sprite thing.frame
            with
            | Some patch ->
                let draw_w =
                  max 4
                    (int_of_float
                       (float_of_int patch.width *. float_of_int h
                      /. float_of_int (max 1 patch.height)))
                in
                let draw_x = sx - (draw_w / 2) - patch.leftoffset in
                let patch =
                  mask_sprite_patch patch draw_x draw_w forward thing_light
                in
                Doomport_sdl.Sdl.draw_rgba window patch.rgba patch.width patch.height
                  draw_x y1 draw_w h
            | None ->
                let r, g, b =
                  if thing.flags land Doomport.Level.mf_corpse <> 0 then
                    (92, 82, 76)
                  else if thing.flags land Doomport.Mobj_info.mf_countkill <> 0
                  then (190, 54, 46)
                  else if thing.flags land Doomport.Mobj_info.mf_countitem <> 0
                  then (74, 182, 112)
                  else if thing.flags land Doomport.Level.mf_missile <> 0 then
                    (244, 150, 46)
                  else if thing.flags land Doomport.Level.mf_pickup <> 0 then
                    (82, 164, 222)
                  else (186, 178, 154)
                in
                if sx >= 0 && sx < width && forward < wall_depth.(sx) then
                  let shade = shade_for_light thing_light in
                  Doomport_sdl.Sdl.fill_rect window (sx - (w / 2)) y1 w h
                    (shade_component r shade) (shade_component g shade)
                    (shade_component b shade))
          sorted
      in
      let clip f1 r1 f2 r2 =
        if f1 >= near then (f1, r1)
        else
          let t = (near -. f1) /. (f2 -. f1) in
          (near, r1 +. (t *. (r2 -. r1)))
      in
      Array.iter
        (fun (line : Doomport.Level.line) ->
          let v1 = level.vertexes.(line.v1) in
          let v2 = level.vertexes.(line.v2) in
          let f1, r1 = project_point v1 in
          let f2, r2 = project_point v2 in
          if f1 > near || f2 > near then
            let old_f1 = f1 in
            let old_r1 = r1 in
            let old_f2 = f2 in
            let old_r2 = r2 in
            let f1, r1 = clip old_f1 old_r1 old_f2 old_r2 in
            let f2, r2 = clip old_f2 old_r2 old_f1 old_r1 in
            let sx1 = screen_x f1 r1 in
            let sx2 = screen_x f2 r2 in
            if (sx1 >= -width && sx1 <= width * 2)
               || (sx2 >= -width && sx2 <= width * 2)
            then
              let sector_index =
                match line.frontsector with
                | Some index -> index
                | None -> mobj.sector
              in
              let sector = level.sectors.(sector_index) in
              let floorz = float_of_int sector.floorheight /. frac in
              let ceilingz = float_of_int sector.ceilingheight /. frac in
              let yceil1 = screen_y f1 ceilingz in
              let yceil2 = screen_y f2 ceilingz in
              let yfloor1 = screen_y f1 floorz in
              let yfloor2 = screen_y f2 floorz in
              (match wall_side line with
              | None -> ()
              | Some side ->
                  let textureoffset =
                    side.textureoffset / Doomport.Fixed.fracunit
                  in
                  let rowoffset = side.rowoffset / Doomport.Fixed.fracunit in
                  let rowoffsetf = float_of_int rowoffset in
                  let line_span =
                    let dx =
                      float_of_int line.dx /. float_of_int Doomport.Fixed.fracunit
                    in
                    let dy =
                      float_of_int line.dy /. float_of_int Doomport.Fixed.fracunit
                    in
                    max 1 (int_of_float (sqrt ((dx *. dx) +. (dy *. dy))))
                  in
                  let draw texture texturemid ztop zbottom =
                    draw_textured_wall texture sector.lightlevel textureoffset
                      texturemid line_span sx1 sx2 f1 f2
                      (screen_y f1 ztop) (screen_y f2 ztop)
                      (screen_y f1 zbottom) (screen_y f2 zbottom)
                  in
                  (match line.backsector with
                  | None -> (
                      match visible_texture side.midtexture with
                      | None -> ()
                      | Some texture ->
                          let texturemid =
                            Doomport.Render_math.wall_texturemid ~flags:line.flags
                              ~front_floor:floorz ~front_ceiling:ceilingz
                              ~texture_height:(float_of_int texture.height)
                              ~rowoffset:rowoffsetf ~viewz
                              Doomport.Render_math.Single_mid
                          in
                          draw texture texturemid ceilingz floorz)
                  | Some back_index ->
                      let back = level.sectors.(back_index) in
                      let back_ceilingz =
                        float_of_int back.ceilingheight /. frac
                      in
                      let back_floorz = float_of_int back.floorheight /. frac in
                      if back.ceilingheight < sector.ceilingheight then (
                        match visible_texture side.toptexture with
                        | None -> ()
                        | Some texture ->
                            let texturemid =
                              Doomport.Render_math.wall_texturemid ~flags:line.flags
                                ~front_floor:floorz ~front_ceiling:ceilingz
                                ~back_floor:back_floorz ~back_ceiling:back_ceilingz
                                ~texture_height:(float_of_int texture.height)
                                ~rowoffset:rowoffsetf ~viewz
                                Doomport.Render_math.Top
                            in
                            draw texture texturemid ceilingz back_ceilingz);
                      if back.floorheight > sector.floorheight then (
                        match visible_texture side.bottomtexture with
                        | None -> ()
                        | Some texture ->
                            let texturemid =
                              Doomport.Render_math.wall_texturemid ~flags:line.flags
                                ~front_floor:floorz ~front_ceiling:ceilingz
                                ~back_floor:back_floorz ~back_ceiling:back_ceilingz
                                ~texture_height:(float_of_int texture.height)
                                ~rowoffset:rowoffsetf ~viewz
                                Doomport.Render_math.Bottom
                            in
                            draw texture texturemid back_floorz floorz);
                      (match visible_texture side.midtexture with
                      | None -> ()
                      | Some texture ->
                          let opening_top = min ceilingz back_ceilingz in
                          let opening_bottom = max floorz back_floorz in
                          let texturemid =
                            Doomport.Render_math.wall_texturemid ~flags:line.flags
                              ~front_floor:floorz ~front_ceiling:ceilingz
                              ~back_floor:back_floorz ~back_ceiling:back_ceilingz
                              ~texture_height:(float_of_int texture.height)
                              ~rowoffset:rowoffsetf ~viewz
                              Doomport.Render_math.Masked_mid
                          in
                          draw texture texturemid opening_top opening_bottom)));
              if line.backsector = None then update_wall_depth sx1 sx2 f1 f2;
              let r, g, b =
                if line.backsector = None then (220, 224, 220)
                else if line.special <> 0 then (242, 184, 79)
                else (78, 120, 150)
              in
              Doomport_sdl.Sdl.draw_line window sx1 yceil1 sx2 yceil2 r g b;
              Doomport_sdl.Sdl.draw_line window sx1 yfloor1 sx2 yfloor2 r g b;
              Doomport_sdl.Sdl.draw_line window sx1 yceil1 sx1 yfloor1 r g b;
              Doomport_sdl.Sdl.draw_line window sx2 yceil2 sx2 yfloor2 r g b)
        level.lines;
      draw_things ();
      draw_hud ();
      render_automap window level 16 16 220 160);
  Doomport_sdl.Sdl.present window

let update_player_command (level : Doomport.Level.t) =
  match level.setup.players.(0) with
  | None -> ()
  | Some player ->
      let mask = Doomport_sdl.Sdl.key_mask () in
      let mouse_dx = Doomport_sdl.Sdl.mouse_delta_x () in
      let command = Doomport.Input.command_from_mask ~mouse_dx mask in
      player.cmd_forwardmove <- command.forwardmove;
      player.cmd_sidemove <- command.sidemove;
      player.cmd_angleturn <- command.angleturn;
      player.cmd_buttons <- command.buttons

let frame_stats pixels =
  let checksum = ref 0 in
  let nonzero = ref 0 in
  for i = 0 to (Bytes.length pixels / 4) - 1 do
    let off = i * 4 in
    let r = Char.code (Bytes.get pixels off) in
    let g = Char.code (Bytes.get pixels (off + 1)) in
    let b = Char.code (Bytes.get pixels (off + 2)) in
    if r <> 0 || g <> 0 || b <> 0 then incr nonzero;
    checksum :=
      ((!checksum * 16777619) lxor r lxor (g lsl 8) lxor (b lsl 16))
      land 0x3fffffff
  done;
  (!checksum, !nonzero)

let gui_loop ?frames path map_name =
  let wad = Doomport.Wad.init_file path in
  let assets = create_render_assets wad in
  let spawn_options = Doomport.Level.spawn_options_for_map_name map_name in
  let level = Doomport.Level.load_by_name ~spawn_options wad map_name in
  let width = 960 in
  let height = 720 in
  let window =
    Doomport_sdl.Sdl.init (Printf.sprintf "doom-ocaml %s" level.name) width height
  in
  if Option.is_none frames then Doomport_sdl.Sdl.set_relative_mouse true;
  let sound_runtime =
    if Option.is_some frames then None else Some (create_sound_runtime wad)
  in
  Fun.protect
    ~finally:(fun () ->
      if Option.is_none frames then Doomport_sdl.Sdl.set_relative_mouse false;
      Option.iter close_sound_runtime sound_runtime;
      Doomport_sdl.Sdl.destroy window)
    (fun () ->
      let final_frame = ref None in
      let rec loop frame =
        update_player_command level;
        render_first_person window wad assets level width height;
        if Option.is_some frames then
          final_frame := Some (Doomport_sdl.Sdl.read_pixels window width height);
        Doomport.Level.run_thinkers level;
        Option.iter
          (fun sound_runtime ->
            queue_new_sound_events sound_runtime level;
            submit_mixed_audio sound_runtime 512)
          sound_runtime;
        let event = Doomport_sdl.Sdl.poll_event () in
        let done_by_event =
          event = Doomport_sdl.Sdl.event_quit || event = Doomport_sdl.Sdl.event_escape
        in
        let done_by_frame =
          match frames with None -> false | Some max_frames -> frame >= max_frames
        in
        if not (done_by_event || done_by_frame) then (
          Doomport_sdl.Sdl.delay 16;
          loop (frame + 1))
      in
      loop 1;
      match frames with
      | None ->
          Printf.printf "%s: gui_frames=0 gametic=%d lines=%d mobjs=%d\n"
            level.name level.setup.gametic (Array.length level.lines)
            (Array.length level.setup.mobjs)
      | Some frames ->
          let checksum, nonzero =
            match !final_frame with
            | None -> (0, 0)
            | Some pixels -> frame_stats pixels
          in
          if nonzero = 0 then failwith "GUI smoke rendered a blank frame";
          Printf.printf
            "%s: gui_frames=%d gametic=%d lines=%d mobjs=%d pixels=%d \
             checksum=%d\n"
            level.name frames level.setup.gametic (Array.length level.lines)
            (Array.length level.setup.mobjs) nonzero checksum)

let () =
  match Array.to_list Sys.argv with
  | [ _; "--list-wad"; path ] -> list_wad path
  | [ _; "--texture-info"; path; name ] -> texture_info path name
  | [ _; "--flat-info"; path; name ] -> flat_info path name
  | [ _; "--colormap-info"; path ] -> colormap_info path
  | [ _; "--sound-info"; path; name ] -> sound_info path name
  | [ _; "--sound-buffer-info"; path; name ] -> sound_buffer_info path name
  | [ _; "--audio-smoke"; path; name ] -> audio_smoke path name
  | [ _; "--event-audio-smoke"; path; map_name ] -> event_audio_smoke path map_name
  | [ _; "--music-info"; path; name ] -> music_info path name
  | [ _; "--music-export-midi"; path; name; output ] ->
      music_export_midi path name output
  | [ _; "--sprite-info"; path; sprite; frame ] ->
      sprite_info path sprite (int_of_string frame) None
  | [ _; "--sprite-info"; path; sprite; frame; rotation ] ->
      sprite_info path sprite (int_of_string frame) (Some (int_of_string rotation))
  | _ :: "--level-info" :: args ->
      let options, path, map_name =
        parse_level_info_options Doomport.Level.default_spawn_options args
      in
      level_info options path map_name
  | _ :: "--tick-level" :: args -> (
      match List.rev args with
      | tics :: rest_rev ->
          let options, path, map_name =
            parse_level_info_options Doomport.Level.default_spawn_options
              (List.rev rest_rev)
          in
          tick_level options path map_name (int_of_string tics)
      | [] -> usage ())
  | [ _; "--gui-level"; path; map_name ] -> gui_loop path map_name
  | [ _; "--gui-smoke"; path; map_name; frames ] ->
      gui_loop ~frames:(int_of_string frames) path map_name
  | [ _; "--random"; count ] -> random (int_of_string count)
  | _ -> usage ()
