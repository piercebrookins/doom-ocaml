let usage () =
  Printf.eprintf
    "usage: doom-ocaml-info --level-info [--deathmatch | --altdeath] \
     [--timer <minutes> | --avg] <file.wad> <map> | --tick-level \
     [--deathmatch | --altdeath] [--timer <minutes> | --avg] <file.wad> <map> \
     <tics> | --music-info <file.wad> <music-or-lump> | --music-export-midi \
     <file.wad> <music-or-lump> <output.mid>\n%!";
  exit 2

let rec parse_level_options (options : Doomport.Level.spawn_options) args =
  match args with
  | "--deathmatch" :: rest ->
      parse_level_options
        { options with Doomport.Level.deathmatch = true; deathmatch_mode = 1 }
        rest
  | "--altdeath" :: rest ->
      parse_level_options
        { options with Doomport.Level.deathmatch = true; deathmatch_mode = 2 }
        rest
  | "--timer" :: minutes :: rest ->
      parse_level_options
        {
          options with
          Doomport.Level.timer_minutes = Some (int_of_string minutes);
          avg_timer = false;
        }
        rest
  | "--avg" :: rest ->
      parse_level_options
        { options with Doomport.Level.avg_timer = true; timer_minutes = None }
        rest
  | [ path; map_name ] ->
      (Doomport.Level.spawn_options_for_map_name ~base:options map_name, path, map_name)
  | _ -> usage ()

let timer_string level =
  match level.Doomport.Level.setup.level_time_count with
  | None -> "none"
  | Some tics -> string_of_int tics

let player_start_count level =
  Array.fold_left
    (fun count start -> if Option.is_some start then count + 1 else count)
    0 level.Doomport.Level.setup.playerstarts

let print_level_summary level =
  Printf.printf
    "%s: vertexes=%d sectors=%d sides=%d lines=%d subsectors=%d nodes=%d \
     segs=%d things=%d spawned=%d kills=%d items=%d secrets=%d playerstarts=%d \
     deathmatchstarts=%d deathmatch_mode=%d blockmap=%dx%d reject=%d timer=%s\n"
    level.Doomport.Level.name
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
    (player_start_count level)
    (Array.length level.setup.deathmatchstarts)
    level.setup.deathmatch_mode level.blockmap.width level.blockmap.height
    (Bytes.length level.rejectmatrix)
    (timer_string level)

let level_info options path map_name =
  let wad = Doomport.Wad.init_file path in
  let level = Doomport.Level.load_by_name ~spawn_options:options wad map_name in
  print_level_summary level

let tick_level options path map_name tics =
  if tics < 0 then usage ();
  let wad = Doomport.Wad.init_file path in
  let level = Doomport.Level.load_by_name ~spawn_options:options wad map_name in
  for _ = 1 to tics do
    Doomport.Level.run_thinkers level
  done;
  Printf.printf
    "%s: tics=%d gametic=%d mobjs=%d thinkers=%d sounds=%d specials=%d timer=%s\n"
    level.name tics level.setup.gametic
    (Array.length level.setup.mobjs)
    (Array.length level.setup.thinkers)
    (List.length level.setup.sound_events)
    (List.length level.setup.special_events)
    (timer_string level)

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

let () =
  match Array.to_list Sys.argv with
  | _ :: "--level-info" :: args ->
      let options, path, map_name =
        parse_level_options Doomport.Level.default_spawn_options args
      in
      level_info options path map_name
  | _ :: "--tick-level" :: args -> (
      match List.rev args with
      | tics :: rest_rev ->
          let options, path, map_name =
            parse_level_options Doomport.Level.default_spawn_options
              (List.rev rest_rev)
          in
          tick_level options path map_name (int_of_string tics)
      | [] -> usage ())
  | [ _; "--music-info"; path; name ] -> music_info path name
  | [ _; "--music-export-midi"; path; name; output ] ->
      music_export_midi path name output
  | _ -> usage ()
