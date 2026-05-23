type sample = {
  name : string;
  format : int;
  sample_rate : int;
  sample_count : int;
  data : bytes;
}

type music = {
  name : string;
  score_length : int;
  score_start : int;
  primary_channels : int;
  secondary_channels : int;
  instrument_count : int;
  instruments : int array;
  score : bytes;
}

type music_stats = {
  events : int;
  note_on : int;
  note_off : int;
  pitch_wheels : int;
  system_events : int;
  controllers : int;
  end_events : int;
  total_delay : int;
  max_channel : int;
}

type midi_event = {
  delta : int;
  status : int;
  data1 : int;
  data2 : int option;
}

type pcm_stats = {
  frames : int;
  min_value : int;
  max_value : int;
  checksum : int;
}

type params = { volume : int; separation : int; pitch : int }

type channel = {
  mutable origin : int option;
  mutable priority : int;
  mutable pcm : bytes;
  mutable position : int;
}

type mixer = { channels : channel option array }

let close_dist = 160 * Fixed.fracunit
let clipping_dist = 1200 * Fixed.fracunit
let stereo_swing = 96
let attenuator = (clipping_dist - close_dist) / Fixed.fracunit

let lump_name_for_sfx name =
  let name = String.uppercase_ascii name in
  let base =
    if String.length name >= 4 && String.sub name 0 4 = "SFX_" then
      String.sub name 4 (String.length name - 4)
    else name
  in
  let lump = "DS" ^ base in
  if String.length lump > 8 then String.sub lump 0 8 else lump

let parse_sample name bytes =
  if Bytes.length bytes < 8 then
    Doom_error.error "%s sound lump is shorter than its header" name;
  let format = Byte_read.int16_le bytes 0 in
  let sample_rate = Byte_read.int16_le bytes 2 in
  let sample_count = Byte_read.int32_le_to_int bytes 4 in
  if format <> 3 then Doom_error.error "%s has unsupported sound format %d" name format;
  if sample_rate <= 0 then Doom_error.error "%s has non-positive sample rate" name;
  if sample_count < 0 then Doom_error.error "%s has negative sample count" name;
  if Bytes.length bytes < 8 + sample_count then
    Doom_error.error "%s sound lump is shorter than declared sample count" name;
  {
    name = String.uppercase_ascii name;
    format;
    sample_rate;
    sample_count;
    data = Bytes.sub bytes 8 sample_count;
  }

let load_lump wad lump_name =
  Wad.cache_lump_name wad lump_name |> parse_sample lump_name

let load_sfx wad sfx_name =
  let lump_name = lump_name_for_sfx sfx_name in
  load_lump wad lump_name

let music_lump_name name =
  let name = String.uppercase_ascii name in
  if String.length name >= 2 && String.sub name 0 2 = "D_" then name
  else "D_" ^ name

let parse_music name bytes =
  if Bytes.length bytes < 16 then
    Doom_error.error "%s music lump is shorter than its MUS header" name;
  if Bytes.sub_string bytes 0 4 <> "MUS\026" then
    Doom_error.error "%s is not a MUS lump" name;
  let score_length = Byte_read.int16_le bytes 4 in
  let score_start = Byte_read.int16_le bytes 6 in
  let primary_channels = Byte_read.int16_le bytes 8 in
  let secondary_channels = Byte_read.int16_le bytes 10 in
  let instrument_count = Byte_read.int16_le bytes 12 in
  if score_length < 0 || score_start < 0 || instrument_count < 0 then
    Doom_error.error "%s has a negative MUS header field" name;
  let instruments_start = 16 in
  let instruments_bytes = instrument_count * 2 in
  if instruments_start + instruments_bytes > Bytes.length bytes then
    Doom_error.error "%s has a truncated MUS instrument table" name;
  if score_start + score_length > Bytes.length bytes then
    Doom_error.error "%s has truncated MUS score data" name;
  let instruments =
    Array.init instrument_count (fun i ->
        Byte_read.int16_le bytes (instruments_start + (i * 2)))
  in
  {
    name = String.uppercase_ascii name;
    score_length;
    score_start;
    primary_channels;
    secondary_channels;
    instrument_count;
    instruments;
    score = Bytes.sub bytes score_start score_length;
  }

let load_music_lump wad lump_name =
  Wad.cache_lump_name wad lump_name |> parse_music lump_name

let load_music wad name =
  load_music_lump wad (music_lump_name name)

let music_score_byte music pos =
  if pos >= Bytes.length music.score then
    Doom_error.error "%s has truncated MUS event stream" music.name;
  Char.code (Bytes.get music.score pos)

let read_music_delay music pos =
  let rec loop pos shift acc =
    if shift > Sys.int_size - 8 then
      Doom_error.error "%s has an overflowing MUS delay" music.name;
    let byte = music_score_byte music pos in
    let acc = acc lor ((byte land 0x7f) lsl shift) in
    let pos = pos + 1 in
    if byte land 0x80 = 0 then (acc, pos) else loop pos (shift + 7) acc
  in
  loop pos 0 0

let scan_music_score music =
  let rec loop pos stats =
    if pos >= Bytes.length music.score then stats
    else
      let event = music_score_byte music pos in
      let pos = pos + 1 in
      let channel = event land 0x0f in
      let event_type = (event lsr 4) land 0x07 in
      let last = event land 0x80 <> 0 in
      let stats =
        {
          stats with
          events = stats.events + 1;
          max_channel = max stats.max_channel channel;
        }
      in
      let pos, stats, ended =
        match event_type with
        | 0 ->
            ( pos + 1,
              { stats with note_off = stats.note_off + 1 },
              false )
        | 1 ->
            let note = music_score_byte music pos in
            let pos = pos + 1 in
            let pos = if note land 0x80 = 0 then pos else pos + 1 in
            if pos > Bytes.length music.score then
              Doom_error.error "%s has truncated MUS play-note event" music.name;
            (pos, { stats with note_on = stats.note_on + 1 }, false)
        | 2 ->
            ( pos + 1,
              { stats with pitch_wheels = stats.pitch_wheels + 1 },
              false )
        | 3 ->
            ( pos + 1,
              { stats with system_events = stats.system_events + 1 },
              false )
        | 4 ->
            ( pos + 2,
              { stats with controllers = stats.controllers + 1 },
              false )
        | 5 | 7 ->
            Doom_error.error "%s has invalid MUS event type %d" music.name
              event_type
        | 6 ->
            (pos, { stats with end_events = stats.end_events + 1 }, true)
        | _ -> assert false
      in
      if pos > Bytes.length music.score then
        Doom_error.error "%s has truncated MUS event stream" music.name;
      if ended then stats
      else
        let stats, pos =
          if not last then (stats, pos)
          else
            let delay, pos = read_music_delay music pos in
            ({ stats with total_delay = stats.total_delay + delay }, pos)
        in
        loop pos stats
  in
  loop 0
    {
      events = 0;
      note_on = 0;
      note_off = 0;
      pitch_wheels = 0;
      system_events = 0;
      controllers = 0;
      end_events = 0;
      total_delay = 0;
      max_channel = -1;
    }

let midi_channel_of_mus channel = if channel = 15 then 9 else if channel >= 9 then channel + 1 else channel

let mus_controller_to_midi = function
  | 0 -> None
  | 1 -> Some 0
  | 2 -> Some 1
  | 3 -> Some 7
  | 4 -> Some 10
  | 5 -> Some 11
  | 6 -> Some 91
  | 7 -> Some 93
  | 8 -> Some 64
  | 9 -> Some 67
  | n -> Doom_error.error "unsupported MUS controller %d" n

let mus_system_controller = function
  | 10 -> 120
  | 11 -> 123
  | 12 -> 126
  | 13 -> 127
  | 14 -> 121
  | n -> Doom_error.error "unsupported MUS system event %d" n

let midi_events_of_music music =
  let velocities = Array.make 16 64 in
  let rec loop pos pending_delta acc =
    if pos >= Bytes.length music.score then List.rev acc
    else
      let event = music_score_byte music pos in
      let pos = pos + 1 in
      let channel = event land 0x0f in
      let midi_channel = midi_channel_of_mus channel in
      let event_type = (event lsr 4) land 0x07 in
      let last = event land 0x80 <> 0 in
      let pos, emitted, ended =
        match event_type with
        | 0 ->
            let note = music_score_byte music pos land 0x7f in
            ( pos + 1,
              [ { delta = pending_delta; status = 0x80 lor midi_channel; data1 = note; data2 = Some 0 } ],
              false )
        | 1 ->
            let note_byte = music_score_byte music pos in
            let pos = pos + 1 in
            let note = note_byte land 0x7f in
            let pos =
              if note_byte land 0x80 <> 0 then (
                velocities.(channel) <- music_score_byte music pos land 0x7f;
                pos + 1)
              else pos
            in
            ( pos,
              [
                {
                  delta = pending_delta;
                  status = 0x90 lor midi_channel;
                  data1 = note;
                  data2 = Some velocities.(channel);
                };
              ],
              false )
        | 2 ->
            let value = music_score_byte music pos land 0x7f in
            let wheel = value lsl 6 in
            ( pos + 1,
              [
                {
                  delta = pending_delta;
                  status = 0xe0 lor midi_channel;
                  data1 = wheel land 0x7f;
                  data2 = Some ((wheel lsr 7) land 0x7f);
                };
              ],
              false )
        | 3 ->
            let controller = mus_system_controller (music_score_byte music pos) in
            ( pos + 1,
              [
                {
                  delta = pending_delta;
                  status = 0xb0 lor midi_channel;
                  data1 = controller;
                  data2 = Some 0;
                };
              ],
              false )
        | 4 -> (
            let controller = music_score_byte music pos in
            let value = music_score_byte music (pos + 1) land 0x7f in
            match mus_controller_to_midi controller with
            | None ->
                ( pos + 2,
                  [
                    {
                      delta = pending_delta;
                      status = 0xc0 lor midi_channel;
                      data1 = value;
                      data2 = None;
                    };
                  ],
                  false )
            | Some midi_controller ->
                ( pos + 2,
                  [
                    {
                      delta = pending_delta;
                      status = 0xb0 lor midi_channel;
                      data1 = midi_controller;
                      data2 = Some value;
                    };
                  ],
                  false ))
        | 5 | 7 ->
            Doom_error.error "%s has invalid MUS event type %d" music.name event_type
        | 6 -> (pos, [], true)
        | _ -> assert false
      in
      if pos > Bytes.length music.score then
        Doom_error.error "%s has truncated MUS event stream" music.name;
      let acc = List.rev_append emitted acc in
      if ended then List.rev acc
      else
        let pending_delta, pos =
          if not last then (0, pos)
          else read_music_delay music pos
        in
        loop pos pending_delta acc
  in
  loop 0 0 []

let add_u16_be buf value =
  Buffer.add_char buf (Char.chr ((value lsr 8) land 0xff));
  Buffer.add_char buf (Char.chr (value land 0xff))

let add_u32_be buf value =
  Buffer.add_char buf (Char.chr ((value lsr 24) land 0xff));
  Buffer.add_char buf (Char.chr ((value lsr 16) land 0xff));
  Buffer.add_char buf (Char.chr ((value lsr 8) land 0xff));
  Buffer.add_char buf (Char.chr (value land 0xff))

let add_var_len buf value =
  if value < 0 then Doom_error.error "negative MIDI delta %d" value;
  let rec gather value acc =
    let acc = (value land 0x7f) :: acc in
    let value = value lsr 7 in
    if value = 0 then acc else gather value acc
  in
  match gather value [] with
  | [] -> Buffer.add_char buf '\000'
  | bytes ->
      let rec write = function
        | [] -> ()
        | [ last ] -> Buffer.add_char buf (Char.chr last)
        | b :: rest ->
            Buffer.add_char buf (Char.chr (b lor 0x80));
            write rest
      in
      write bytes

let music_to_midi music =
  let events = midi_events_of_music music in
  let track = Buffer.create 256 in
  List.iter
    (fun event ->
      add_var_len track event.delta;
      Buffer.add_char track (Char.chr event.status);
      Buffer.add_char track (Char.chr event.data1);
      Option.iter (fun data2 -> Buffer.add_char track (Char.chr data2)) event.data2)
    events;
  add_var_len track 0;
  Buffer.add_string track "\xff\047\000";
  let track_data = Buffer.contents track in
  let file = Buffer.create (Bytes.length music.score + 64) in
  Buffer.add_string file "MThd";
  add_u32_be file 6;
  add_u16_be file 0;
  add_u16_be file 1;
  add_u16_be file 140;
  Buffer.add_string file "MTrk";
  add_u32_be file (String.length track_data);
  Buffer.add_string file track_data;
  Buffer.contents file

let sfx_priorities =
  [
    ("sfx_none", 0);
    ("sfx_pistol", 64);
    ("sfx_shotgn", 64);
    ("sfx_sgcock", 64);
    ("sfx_dshtgn", 64);
    ("sfx_dbopn", 64);
    ("sfx_dbcls", 64);
    ("sfx_dbload", 64);
    ("sfx_plasma", 64);
    ("sfx_bfg", 64);
    ("sfx_sawup", 64);
    ("sfx_sawidl", 118);
    ("sfx_sawful", 64);
    ("sfx_sawhit", 64);
    ("sfx_rlaunc", 64);
    ("sfx_rxplod", 70);
    ("sfx_firsht", 70);
    ("sfx_firxpl", 70);
    ("sfx_pstart", 100);
    ("sfx_pstop", 100);
    ("sfx_doropn", 100);
    ("sfx_dorcls", 100);
    ("sfx_stnmov", 119);
    ("sfx_swtchn", 78);
    ("sfx_swtchx", 78);
    ("sfx_plpain", 96);
    ("sfx_dmpain", 96);
    ("sfx_popain", 96);
    ("sfx_vipain", 96);
    ("sfx_mnpain", 96);
    ("sfx_pepain", 96);
    ("sfx_slop", 78);
    ("sfx_itemup", 78);
    ("sfx_wpnup", 78);
    ("sfx_oof", 96);
    ("sfx_telept", 32);
    ("sfx_posit1", 98);
    ("sfx_posit2", 98);
    ("sfx_posit3", 98);
    ("sfx_bgsit1", 98);
    ("sfx_bgsit2", 98);
    ("sfx_sgtsit", 98);
    ("sfx_cacsit", 98);
    ("sfx_brssit", 94);
    ("sfx_cybsit", 92);
    ("sfx_spisit", 90);
    ("sfx_bspsit", 90);
    ("sfx_kntsit", 90);
    ("sfx_vilsit", 90);
    ("sfx_mansit", 90);
    ("sfx_pesit", 90);
    ("sfx_sklatk", 70);
    ("sfx_sgtatk", 70);
    ("sfx_skepch", 70);
    ("sfx_vilatk", 70);
    ("sfx_claw", 70);
    ("sfx_skeswg", 70);
    ("sfx_pldeth", 32);
    ("sfx_pdiehi", 32);
    ("sfx_podth1", 70);
    ("sfx_podth2", 70);
    ("sfx_podth3", 70);
    ("sfx_bgdth1", 70);
    ("sfx_bgdth2", 70);
    ("sfx_sgtdth", 70);
    ("sfx_cacdth", 70);
    ("sfx_skldth", 70);
    ("sfx_brsdth", 32);
    ("sfx_cybdth", 32);
    ("sfx_spidth", 32);
    ("sfx_bspdth", 32);
    ("sfx_vildth", 32);
    ("sfx_kntdth", 32);
    ("sfx_pedth", 32);
    ("sfx_skedth", 32);
    ("sfx_posact", 120);
    ("sfx_bgact", 120);
    ("sfx_dmact", 120);
    ("sfx_bspact", 100);
    ("sfx_bspwlk", 100);
    ("sfx_vilact", 100);
    ("sfx_noway", 78);
    ("sfx_barexp", 60);
    ("sfx_punch", 64);
    ("sfx_hoof", 70);
    ("sfx_metal", 70);
    ("sfx_chgun", 64);
    ("sfx_tink", 60);
    ("sfx_bdopn", 100);
    ("sfx_bdcls", 100);
    ("sfx_itmbk", 100);
    ("sfx_flame", 32);
    ("sfx_flamst", 32);
    ("sfx_getpow", 60);
    ("sfx_bospit", 70);
    ("sfx_boscub", 70);
    ("sfx_bossit", 70);
    ("sfx_bospn", 70);
    ("sfx_bosdth", 70);
    ("sfx_manatk", 70);
    ("sfx_mandth", 70);
    ("sfx_sssit", 70);
    ("sfx_ssdth", 70);
    ("sfx_keenpn", 70);
    ("sfx_keendt", 70);
    ("sfx_skeact", 70);
    ("sfx_skesit", 70);
    ("sfx_skeatk", 70);
    ("sfx_radio", 60);
  ]

let priority_for_name name =
  let name = String.lowercase_ascii name in
  match List.assoc_opt name sfx_priorities with
  | Some priority -> priority
  | None -> 64

let clamp lo hi value = max lo (min hi value)

let normalize_angle radians =
  let two_pi = 2.0 *. Float.pi in
  let radians = mod_float radians two_pi in
  if radians < 0.0 then radians +. two_pi else radians

let angle_to_radians angle =
  Int64.(
    to_float (logand (of_int angle) 0xffffffffL)
    *. 2.0 *. Float.pi /. 4294967296.0)

let point_to_angle x1 y1 x2 y2 =
  atan2 (float_of_int (y2 - y1)) (float_of_int (x2 - x1))
  |> normalize_angle

let approx_distance dx dy =
  let adx = abs dx in
  let ady = abs dy in
  adx + ady - (min adx ady / 2)

let adjust_params ?(max_volume = 127) ?(map8 = false) ~listener_x ~listener_y
    ~listener_angle ~source_x ~source_y () =
  let distance = approx_distance (listener_x - source_x) (listener_y - source_y) in
  if (not map8) && distance > clipping_dist then None
  else
    let distance = if map8 then min distance clipping_dist else distance in
    let source_angle = point_to_angle listener_x listener_y source_x source_y in
    let relative = normalize_angle (source_angle -. angle_to_radians listener_angle) in
    let separation =
      128 - int_of_float (float_of_int stereo_swing *. sin relative)
      |> clamp 0 255
    in
    let volume =
      if distance < close_dist then max_volume
      else if map8 then
        15
        + (((max_volume - 15) * ((clipping_dist - distance) / Fixed.fracunit))
          / attenuator)
      else
        max_volume * ((clipping_dist - distance) / Fixed.fracunit) / attenuator
    in
    let volume = clamp 0 max_volume volume in
    if volume <= 0 then None
    else Some { volume; separation; pitch = 128 }

let set_int16_le bytes off value =
  let value = value land 0xffff in
  Bytes.set bytes off (Char.chr (value land 0xff));
  Bytes.set bytes (off + 1) (Char.chr ((value lsr 8) land 0xff))

let sample_to_s16 value volume =
  let centered = value - 128 in
  clamp (-32768) 32767 (centered * volume * 2)

let stereo_volume volume separation =
  let volume = clamp 0 127 volume in
  let separation = clamp 0 255 separation in
  let left = volume * (255 - separation) / 128 in
  let right = volume * separation / 128 in
  (clamp 0 127 left, clamp 0 127 right)

let perturbed_pitch random_byte sound_name =
  let sound_name = String.lowercase_ascii sound_name in
  let clamp_pitch = clamp 0 255 in
  if
    List.mem sound_name
      [ "sfx_sawup"; "sfx_sawidl"; "sfx_sawful"; "sfx_sawhit" ]
  then
    clamp_pitch (128 + 8 - (random_byte land 15))
  else if sound_name = "sfx_itemup" || sound_name = "sfx_tink" then 128
  else clamp_pitch (128 + 16 - (random_byte land 31))

let to_s16_stereo ?(volume = 127) ?(separation = 128) ?(pitch = 128) sample =
  let left_volume, right_volume = stereo_volume volume separation in
  let pitch = clamp 1 255 pitch in
  let frames = max 1 (sample.sample_count * 128 / pitch) in
  let pcm = Bytes.make (frames * 4) '\000' in
  for i = 0 to frames - 1 do
    let source = min (sample.sample_count - 1) (i * pitch / 128) in
    let raw = Char.code (Bytes.get sample.data source) in
    let left = sample_to_s16 raw left_volume in
    let right = sample_to_s16 raw right_volume in
    let off = i * 4 in
    set_int16_le pcm off left;
    set_int16_le pcm (off + 2) right
  done;
  pcm

let int16_le bytes off =
  let b0 = Char.code (Bytes.get bytes off) in
  let b1 = Char.code (Bytes.get bytes (off + 1)) in
  let value = b0 lor (b1 lsl 8) in
  if value land 0x8000 = 0 then value else value - 0x10000

let pcm_stats pcm =
  let min_value = ref 32767 in
  let max_value = ref (-32768) in
  let checksum = ref 0 in
  for i = 0 to (Bytes.length pcm / 2) - 1 do
    let sample = int16_le pcm (i * 2) in
    min_value := min !min_value sample;
    max_value := max !max_value sample;
    checksum :=
      ((!checksum * 16777619) lxor (sample land 0xffff)) land 0x3fffffff
  done;
  {
    frames = Bytes.length pcm / 4;
    min_value = !min_value;
    max_value = !max_value;
    checksum = !checksum;
  }

let create_mixer ?(channels = 8) () =
  { channels = Array.make channels None }

let active_channels mixer =
  Array.fold_left
    (fun count -> function None -> count | Some _ -> count + 1)
    0 mixer.channels

let stop_origin mixer origin =
  let stopped = ref false in
  Array.iteri
    (fun i -> function
      | Some channel when channel.origin = origin ->
          mixer.channels.(i) <- None;
          stopped := true
      | _ -> ())
    mixer.channels;
  !stopped

let start_channel ?origin ?(priority = 64) mixer pcm =
  Option.iter (fun origin -> ignore (stop_origin mixer (Some origin))) origin;
  let slot = ref None in
  for i = 0 to Array.length mixer.channels - 1 do
    if Option.is_none !slot && Option.is_none mixer.channels.(i) then
      slot := Some i
  done;
  if Option.is_none !slot then
    for i = 0 to Array.length mixer.channels - 1 do
      match mixer.channels.(i) with
      | Some channel when Option.is_none !slot && channel.priority >= priority ->
          slot := Some i
      | _ -> ()
    done;
  match !slot with
  | None -> false
  | Some i ->
      mixer.channels.(i) <- Some { origin; priority; pcm; position = 0 };
      true

let mix mixer frames =
  let out = Bytes.make (frames * 4) '\000' in
  for frame = 0 to frames - 1 do
    let left = ref 0 in
    let right = ref 0 in
    Array.iteri
      (fun i -> function
        | None -> ()
        | Some channel ->
            if channel.position >= Bytes.length channel.pcm / 4 then
              mixer.channels.(i) <- None
            else (
              let off = channel.position * 4 in
              left := !left + int16_le channel.pcm off;
              right := !right + int16_le channel.pcm (off + 2);
              channel.position <- channel.position + 1;
              if channel.position >= Bytes.length channel.pcm / 4 then
                mixer.channels.(i) <- None))
      mixer.channels;
    let off = frame * 4 in
    set_int16_le out off (clamp (-32768) 32767 !left);
    set_int16_le out (off + 2) (clamp (-32768) 32767 !right)
  done;
  out
