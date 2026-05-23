type slope_type = ST_HORIZONTAL | ST_VERTICAL | ST_POSITIVE | ST_NEGATIVE

type vertex = { x : int; y : int }

type sector = {
  mutable floorheight : int;
  mutable ceilingheight : int;
  mutable floorpic : string;
  ceilingpic : string;
  mutable lightlevel : int;
  mutable special : int;
  mutable tag : int;
  mutable line_indices : int array;
  mutable blockbox : int array;
  mutable soundorg : vertex;
  mutable soundtarget : int option;
  mutable thinglist : int list;
}

type side = {
  mutable textureoffset : int;
  mutable rowoffset : int;
  mutable toptexture : string;
  mutable bottomtexture : string;
  mutable midtexture : string;
  sector : int;
}

type line = {
  v1 : int;
  v2 : int;
  dx : int;
  dy : int;
  flags : int;
  mutable special : int;
  tag : int;
  sidenum : int * int;
  bbox : int array;
  slopetype : slope_type;
  frontsector : int option;
  backsector : int option;
}

type subsector = {
  mutable sector : int option;
  numlines : int;
  firstline : int;
}

type seg = {
  v1 : int;
  v2 : int;
  offset : int;
  angle : int;
  sidedef : int;
  linedef : int;
  frontsector : int;
  backsector : int option;
}

type node = {
  x : int;
  y : int;
  dx : int;
  dy : int;
  bbox : int array array;
  children : int * int;
}

type blockmap = {
  origin : vertex;
  width : int;
  height : int;
  offsets : int array;
  raw : int array;
}

type line_opening = {
  opentop : int;
  openbottom : int;
  openrange : int;
  lowfloor : int;
}

type intercept =
  | LineIntercept of { frac : int; line_index : int }
  | ThingIntercept of { frac : int; mobj_index : int }

type thing_interaction =
  | PickedUp of int
  | MissileDamaged of { target : int; damage : int }
  | MissileBlocked of int
  | SkullDamaged of { target : int; damage : int }

type position_check = {
  ok : bool;
  floorz : int;
  ceilingz : int;
  dropoffz : int;
  ceilingline : int option;
  special_lines : int list;
  thing_interactions : thing_interaction list;
}

type skill = Baby | Easy | Medium | Hard | Nightmare

type spawn_options = {
  commercial : bool;
  shareware : bool;
  deathmatch : bool;
  deathmatch_mode : int;
  netgame : bool;
  nomonsters : bool;
  skill : skill;
  timer_minutes : int option;
  avg_timer : bool;
}

type spawn_class = Player_start | Deathmatch_start | Mobj

type spawned_thing = {
  thing : Map_data.thing;
  class_ : spawn_class;
  angle : int;
  flags : int;
  z_on_ceiling : bool;
}

type sound_origin = SoundOriginMobj of int | SoundOriginGlobal

type sound_event = {
  sound_origin : sound_origin;
  sound : int;
  sound_name : string;
}

type special_event =
  | DoorOpen of { tag : int; source : int option }
  | DoorBlazeOpen of { tag : int; source : int option }
  | DoorClose of { tag : int; source : int option }
  | DoorBlazeClose of { tag : int; source : int option }
  | DoorCloseThenOpen of { tag : int; source : int option }
  | FloorLowerToLowest of { tag : int; source : int option }
  | FloorLower of { tag : int; source : int option }
  | FloorTurboLower of { tag : int; source : int option }
  | FloorLowerAndChange of { tag : int; source : int option }
  | FloorRaise of { tag : int; source : int option }
  | FloorRaiseCrush of { tag : int; source : int option }
  | FloorRaiseToNearest of { tag : int; source : int option }
  | FloorRaiseTurbo of { tag : int; source : int option }
  | FloorRaiseBy24 of { tag : int; source : int option }
  | FloorRaiseBy24AndChange of { tag : int; source : int option }
  | FloorRaiseBy512 of { tag : int; source : int option }
  | FloorRaiseToTexture of { tag : int; source : int option }
  | StairsBuild of { tag : int; step : int; source : int option }
  | DonutChange of { tag : int; source : int option }
  | CeilingLowerToFloor of { tag : int; source : int option }
  | CeilingRaiseToHighest of { tag : int; source : int option }
  | CeilingLowerAndCrush of { tag : int; source : int option }
  | CeilingCrushAndRaise of { tag : int; source : int option }
  | CeilingFastCrushAndRaise of { tag : int; source : int option }
  | CeilingSilentCrushAndRaise of { tag : int; source : int option }
  | CeilingCrushStop of { tag : int; source : int option }
  | PlatDownWaitUpStay of { tag : int; source : int option }
  | PlatBlazeDownWaitUpStay of { tag : int; source : int option }
  | PlatPerpetualRaise of { tag : int; source : int option }
  | PlatStop of { tag : int; source : int option }
  | PlatRaiseAndChange of { tag : int; amount : int; source : int option }
  | PlatRaiseToNearestAndChange of { tag : int; source : int option }
  | LightTurnOn of { tag : int; bright : int; source : int option }
  | LightTurnOff of { tag : int; source : int option }
  | LightStartStrobing of { tag : int; source : int option }
  | Teleport of { tag : int; source : int option }
  | ExitLevel of { source : int option }
  | SecretExitLevel of { source : int option }
  | LineSpecialActivated of {
      line_index : int;
      special : int;
      tag : int;
      side : int;
      source : int option;
    }

type door_kind =
  | DoorOpenStay
  | DoorRaiseThenClose
  | DoorCloseStay
  | DoorCloseThenOpenKind
  | DoorRaiseIn5MinsKind
  | DoorBlazeOpenStay
  | DoorBlazeRaiseThenClose
  | DoorBlazeCloseStay

type door_thinker = {
  door_sector : int;
  mutable door_kind : door_kind;
  mutable door_topheight : int;
  mutable door_speed : int;
  mutable door_direction : int;
  mutable door_olddirection : int;
  mutable door_topwait : int;
  mutable door_topcountdown : int;
}

type floor_kind =
  | FloorLowerKind
  | FloorLowerAndChangeKind
  | FloorLowerToLowestKind
  | FloorTurboLowerKind
  | FloorRaiseKind
  | FloorRaiseCrushKind
  | FloorRaiseToNearestKind
  | FloorRaiseTurboKind
  | FloorRaiseBy24Kind
  | FloorRaiseBy24AndChangeKind
  | FloorRaiseBy512Kind
  | FloorRaiseToTextureKind
  | FloorBuildStairKind
  | FloorDonutRaiseKind

type floor_thinker = {
  floor_sector : int;
  floor_kind : floor_kind;
  mutable floor_destheight : int;
  mutable floor_speed : int;
  mutable floor_direction : int;
  floor_crush : bool;
  floor_change : (string * int) option;
}

type ceiling_kind =
  | CeilingLowerToFloorKind
  | CeilingRaiseToHighestKind
  | CeilingLowerAndCrushKind
  | CeilingCrushAndRaiseKind
  | CeilingFastCrushAndRaiseKind
  | CeilingSilentCrushAndRaiseKind

type ceiling_thinker = {
  ceiling_sector : int;
  ceiling_kind : ceiling_kind;
  ceiling_bottomheight : int;
  ceiling_topheight : int;
  mutable ceiling_speed : int;
  mutable ceiling_direction : int;
  mutable ceiling_olddirection : int;
  ceiling_crush : bool;
}

type plat_kind =
  | PlatPerpetualRaiseKind
  | PlatDownWaitUpStayKind
  | PlatRaiseAndChangeKind
  | PlatRaiseToNearestAndChangeKind
  | PlatBlazeDownWaitUpStayKind

type plat_status = PlatUp | PlatDown | PlatWaiting | PlatInStasis

type plat_thinker = {
  plat_sector : int;
  plat_kind : plat_kind;
  mutable plat_speed : int;
  mutable plat_low : int;
  mutable plat_high : int;
  plat_wait : int;
  mutable plat_count : int;
  mutable plat_status : plat_status;
  mutable plat_oldstatus : plat_status;
  plat_crush : bool;
}

type light_kind = LightFlashKind | StrobeKind | FireFlickerKind | GlowKind

type light_thinker = {
  light_sector : int;
  light_kind : light_kind;
  light_darktime : int;
  light_brighttime : int;
  light_maxlight : int;
  light_minlight : int;
  mutable light_direction : int;
  mutable light_count : int;
}

type item_respawn_entry = {
  item_spawnpoint : Map_data.thing;
  item_respawn_time : int;
}

type button_where = ButtonTop | ButtonMiddle | ButtonBottom

type button_thinker = {
  button_line : int;
  button_where : button_where;
  button_texture : string;
  mutable button_timer : int;
}

type tactile_event = {
  tactile_player : int;
  tactile_strength : int;
  tactile_time : int;
  tactile_count : int;
}

type setup_state = {
  skill : skill;
  commercial : bool;
  shareware : bool;
  deathmatch : bool;
  deathmatch_mode : int;
  netgame : bool;
  playerstarts : Map_data.thing option array;
  deathmatchstarts : Map_data.thing array;
  spawned_things : spawned_thing array;
  mutable mobjs : mobj array;
  players : player_state option array;
  mutable thinkers : int array;
  blocklinks : int list array;
  mutable sound_events : sound_event list;
  mutable special_events : special_event list;
  mutable tactile_events : tactile_event list;
  mutable door_thinkers : door_thinker list;
  mutable floor_thinkers : floor_thinker list;
  mutable ceiling_thinkers : ceiling_thinker list;
  mutable plat_thinkers : plat_thinker list;
  mutable light_thinkers : light_thinker list;
  mutable button_thinkers : button_thinker list;
  mutable line_specials : int array;
  mutable brain_targets : int array;
  mutable brain_target_on : int;
  mutable brain_easy : bool;
  mutable gametic : int;
  mutable level_time_count : int option;
  item_respawn_queue : item_respawn_entry option array;
  mutable item_respawn_head : int;
  mutable item_respawn_tail : int;
  body_queue : int option array;
  mutable body_queue_slot : int;
  rng : Random.state;
  total_kills : int;
  total_items : int;
  total_secret : int;
}

and mobj = {
  index : int;
  info : Mobj_info.t;
  spawnpoint : Map_data.thing;
  mutable x : int;
  mutable y : int;
  mutable z : int;
  mutable momx : int;
  mutable momy : int;
  mutable momz : int;
  mutable floorz : int;
  mutable ceilingz : int;
  mutable angle : int;
  mutable flags : int;
  mutable health : int;
  mutable state : int;
  mutable state_name : string;
  mutable sprite : string;
  mutable frame : int;
  mutable tics : int;
  radius : int;
  mutable height : int;
  mutable reactiontime : int;
  mutable threshold : int;
  mutable target : int option;
  mutable tracer : int option;
  mutable movedir : int;
  mutable movecount : int;
  mutable lastlook : int;
  mutable subsector : int;
  mutable sector : int;
  mutable blockx : int option;
  mutable blocky : int option;
  mutable removed : bool;
}

and player_state = {
  mutable mobj_index : int;
  mutable health : int;
  mutable armorpoints : int;
  mutable armortype : int;
  cards : bool array;
  powers : int array;
  weaponowned : bool array;
  ammo : int array;
  maxammo : int array;
  mutable backpack : bool;
  mutable itemcount : int;
  mutable killcount : int;
  mutable secretcount : int;
  frags : int array;
  mutable bonuscount : int;
  mutable damagecount : int;
  mutable message : string option;
  mutable extralight : int;
  mutable fixedcolormap : int;
  mutable viewz : int;
  mutable viewheight : int;
  mutable deltaviewheight : int;
  mutable bob : int;
  mutable attacker : int option;
  mutable dead : bool;
  mutable reborn : bool;
  mutable godmode : bool;
  mutable noclip : bool;
  mutable nomomentum : bool;
  mutable droppedweapon : int option;
  mutable pendingweapon : int;
  mutable readyweapon : int;
  mutable cmd_forwardmove : int;
  mutable cmd_sidemove : int;
  mutable cmd_angleturn : int;
  mutable cmd_buttons : int;
  mutable attack_button : bool;
  mutable attackdown : bool;
  mutable usedown : bool;
  mutable refire : int;
  psprites : psprite array;
}

and psprite = {
  mutable ps_state : int;
  mutable ps_state_name : string;
  mutable ps_sprite : string;
  mutable ps_frame : int;
  mutable ps_tics : int;
  mutable sx : int;
  mutable sy : int;
}

type t = {
  name : string;
  vertexes : vertex array;
  sectors : sector array;
  sides : side array;
  lines : line array;
  subsectors : subsector array;
  nodes : node array;
  segs : seg array;
  blockmap : blockmap;
  rejectmatrix : bytes;
  things : Map_data.thing array;
  texture_heights : (string, int) Hashtbl.t;
  setup : setup_state;
}

let boxtop = 0
let boxbottom = 1
let boxleft = 2
let boxright = 3
let mapblockshift = 23
let mapblocksize = 128 * Fixed.fracunit
let mapbtofrac = mapblockshift - Fixed.fracbits
let maxradius = 32 * Fixed.fracunit
let maxplayers = 4
let max_deathmatch_starts = 10
let bonusadd = 6
let maxhealth = 100
let numcards = 6
let numpowers = 6
let numweapons = 9
let numammo = 4
let am_clip = 0
let am_shell = 1
let am_cell = 2
let am_misl = 3
let wp_fist = 0
let wp_pistol = 1
let wp_shotgun = 2
let wp_chaingun = 3
let wp_missile = 4
let wp_plasma = 5
let wp_bfg = 6
let wp_chainsaw = 7
let wp_supershotgun = 8
let wp_nochange = 9
let am_noammo = 4
let bfgcells = 40
let ps_weapon = 0
let ps_flash = 1
let numpsprites = 2
let lowerspeed = 6 * Fixed.fracunit
let raisespeed = 6 * Fixed.fracunit
let weaponbottom = 128 * Fixed.fracunit
let weapontop = 32 * Fixed.fracunit
let viewheight = 41 * Fixed.fracunit
let maxbob = 0x100000
let inversecolormap = 32
let bt_attack = 1
let bt_use = 2
let bt_change = 4
let bt_weaponmask = 8 + 16 + 32
let bt_weaponshift = 3
let bt_special = 128
let pw_invulnerability = 0
let pw_strength = 1
let pw_invisibility = 2
let pw_ironfeet = 3
let pw_allmap = 4
let pw_infrared = 5
let invulntics = 30 * 35
let invistics = 60 * 35
let infratics = 120 * 35
let irontics = 60 * 35
let initial_ammo = [| 50; 0; 0; 0 |]
let maxammo = [| 200; 50; 300; 50 |]
let clipammo = [| 10; 4; 20; 1 |]
let weapon_ammo =
  [|
    am_noammo;
    am_clip;
    am_shell;
    am_clip;
    am_misl;
    am_cell;
    am_cell;
    am_noammo;
    am_shell;
  |]
let weapon_upstate = [| 4; 12; 20; 51; 59; 76; 83; 70; 34 |]
let weapon_downstate = [| 3; 11; 19; 50; 58; 75; 82; 69; 33 |]
let weapon_readystate = [| 2; 10; 18; 49; 57; 74; 81; 67; 32 |]
let weapon_atkstate = [| 5; 13; 21; 52; 60; 77; 84; 71; 35 |]
let weapon_flashstate = [| 0; 17; 30; 55; 63; 79; 88; 0; 47 |]
let mtf_ambush = 8
let ang45 = 0x20000000
let ang90 = 0x40000000
let ang180 = 0x80000000
let ang270 = 0xc0000000
let angle_max = 0x100000000
let onfloorz = min_int
let onceilingz = max_int
let gravity = Fixed.fracunit
let maxmove = 30 * Fixed.fracunit
let stopspeed = 0x1000
let friction = 0xe800
let floatspeed = 4 * Fixed.fracunit
let base_threshold = 100
let melee_range = 64 * Fixed.fracunit
let missile_range = 32 * 64 * Fixed.fracunit
let bfg_spray_range = 16 * 64 * Fixed.fracunit
let use_range = 64 * Fixed.fracunit
let vdoor_speed = 2 * Fixed.fracunit
let vdoor_wait = 150
let floor_speed = Fixed.fracunit
let placeholder_texture_height = 64 * Fixed.fracunit
let trace_angle = 0x0c000000
let fat_spread = ang90 / 8
let skull_speed = 20 * Fixed.fracunit
let mf_solid = 2
let mf_shootable = 4
let mf_ambush = 0x20
let mf_nogravity = 0x200
let mf_dropoff = 0x400
let mf_pickup = 0x800
let mf_noclip = 0x1000
let mf_float = 0x4000
let mf_teleport = 0x8000
let mf_missile = 0x10000
let mf_dropped = 0x20000
let mf_corpse = 0x100000
let mf_infloat = 0x200000
let mf_noblood = 0x80000
let mf_justhit = 0x40
let mf_justattacked = 0x80
let mf_shadow = 0x40000
let mf_skullfly = 0x1000000
let di_east = 0
let di_northeast = 1
let di_north = 2
let di_northwest = 3
let di_west = 4
let di_southwest = 5
let di_south = 6
let di_southeast = 7
let di_nodir = 8
let xspeed =
  [|
    Fixed.fracunit;
    47000;
    0;
    -47000;
    -Fixed.fracunit;
    -47000;
    0;
    47000;
  |]

let yspeed =
  [|
    0;
    47000;
    Fixed.fracunit;
    47000;
    0;
    -47000;
    -Fixed.fracunit;
    -47000;
  |]

let opposite = [| di_west; di_southwest; di_south; di_southeast; di_east; di_northeast; di_north; di_northwest; di_nodir |]
let diags = [| di_northwest; di_northeast; di_southwest; di_southeast |]
let item_queue_size = 128
let body_queue_size = 32
let item_respawn_tics = 30 * 35

let fixed n = n lsl Fixed.fracbits

type divline = { x : int; y : int; dx : int; dy : int }

let default_spawn_options =
  {
    commercial = false;
    shareware = false;
    deathmatch = false;
    deathmatch_mode = 0;
    netgame = false;
    nomonsters = false;
    skill = Medium;
    timer_minutes = None;
    avg_timer = false;
  }

let require_index label array index =
  if index < 0 || index >= Array.length array then
    Doom_error.error "%s index %d out of range 0..%d" label index
      (Array.length array - 1)

let side_sector (sides : side array) sidenum =
  require_index "sidedef" sides sidenum;
  sides.(sidenum).sector

let load_vertexes bytes =
  Map_data.parse_vertices bytes
  |> Array.map (fun (v : Map_data.vertex) : vertex ->
         { x = fixed v.x; y = fixed v.y })

let load_sectors bytes =
  Map_data.parse_sectors bytes
  |> Array.map (fun (s : Map_data.sector) : sector ->
         {
           floorheight = fixed s.floorheight;
           ceilingheight = fixed s.ceilingheight;
           floorpic = s.floorpic;
           ceilingpic = s.ceilingpic;
           lightlevel = s.lightlevel;
           special = s.special;
           tag = s.tag;
           line_indices = [||];
           blockbox = Array.make 4 0;
           soundorg = { x = 0; y = 0 };
           soundtarget = None;
           thinglist = [];
         })

let load_sides sectors bytes =
  Map_data.parse_sidedefs bytes
  |> Array.map (fun (s : Map_data.sidedef) : side ->
         require_index "sector" sectors s.sector;
         {
           textureoffset = fixed s.textureoffset;
           rowoffset = fixed s.rowoffset;
           toptexture = s.toptexture;
           bottomtexture = s.bottomtexture;
           midtexture = s.midtexture;
           sector = s.sector;
         })

let slope_type dx dy =
  if dx = 0 then ST_VERTICAL
  else if dy = 0 then ST_HORIZONTAL
  else if Fixed.div dy dx > 0 then ST_POSITIVE
  else ST_NEGATIVE

let approx_distance dx dy =
  let dx = abs dx in
  let dy = abs dy in
  if dx < dy then dx + dy - (dx asr 1) else dx + dy - (dy asr 1)

let point_on_line_side (vertexes : vertex array) x y (line : line) =
  let v1 = vertexes.(line.v1) in
  if line.dx = 0 then if x <= v1.x then line.dy > 0 else line.dy < 0
  else if line.dy = 0 then if y <= v1.y then line.dx < 0 else line.dx > 0
  else
    let dx = x - v1.x in
    let dy = y - v1.y in
    let left = Fixed.mul (line.dy asr Fixed.fracbits) dx in
    let right = Fixed.mul dy (line.dx asr Fixed.fracbits) in
    right >= left

let box_on_line_side (vertexes : vertex array) box (line : line) =
  let v1 = vertexes.(line.v1) in
  let side_bool point_x point_y = point_on_line_side vertexes point_x point_y line in
  let p1, p2 =
    match line.slopetype with
    | ST_HORIZONTAL ->
        let p1 = box.(boxtop) > v1.y in
        let p2 = box.(boxbottom) > v1.y in
        if line.dx < 0 then ((not p1), (not p2)) else (p1, p2)
    | ST_VERTICAL ->
        let p1 = box.(boxright) < v1.x in
        let p2 = box.(boxleft) < v1.x in
        if line.dy < 0 then ((not p1), (not p2)) else (p1, p2)
    | ST_POSITIVE ->
        ( side_bool box.(boxleft) box.(boxtop),
          side_bool box.(boxright) box.(boxbottom) )
    | ST_NEGATIVE ->
        ( side_bool box.(boxright) box.(boxtop),
          side_bool box.(boxleft) box.(boxbottom) )
  in
  if p1 = p2 then if p1 then 1 else 0 else -1

let make_divline (vertexes : vertex array) (line : line) =
  let v1 = vertexes.(line.v1) in
  { x = v1.x; y = v1.y; dx = line.dx; dy = line.dy }

let point_on_divline_side x y line =
  if line.dx = 0 then if x <= line.x then line.dy > 0 else line.dy < 0
  else if line.dy = 0 then if y <= line.y then line.dx < 0 else line.dx > 0
  else
    let dx = x - line.x in
    let dy = y - line.y in
    if (line.dy lxor line.dx lxor dx lxor dy) land Int32.to_int Int32.min_int <> 0
    then (line.dy lxor dx) land Int32.to_int Int32.min_int <> 0
    else
      let left = Fixed.mul (line.dy asr 8) (dx asr 8) in
      let right = Fixed.mul (dy asr 8) (line.dx asr 8) in
      right >= left

let divline_side x y line =
  if line.dx = 0 then
    if x = line.x then 2 else if x <= line.x then if line.dy > 0 then 1 else 0
    else if line.dy < 0 then 1
    else 0
  else if line.dy = 0 then
    if y = line.y then 2 else if y <= line.y then if line.dx < 0 then 1 else 0
    else if line.dx > 0 then 1
    else 0
  else
    let dx = x - line.x in
    let dy = y - line.y in
    let left = (line.dy asr Fixed.fracbits) * (dx asr Fixed.fracbits) in
    let right = (dy asr Fixed.fracbits) * (line.dx asr Fixed.fracbits) in
    if right < left then 0 else if left = right then 2 else 1

let intercept_vector v2 v1 =
  let den =
    Fixed.mul (v1.dy asr 8) v2.dx - Fixed.mul (v1.dx asr 8) v2.dy
  in
  if den = 0 then 0
  else
    let num =
      Fixed.mul ((v1.x - v2.x) asr 8) v1.dy
      + Fixed.mul ((v2.y - v1.y) asr 8) v1.dx
    in
    Fixed.div num den

let intercept_frac = function
  | LineIntercept { frac; _ } -> frac
  | ThingIntercept { frac; _ } -> frac

let add_line_intercept ~earlyout level trace line_index (line : line) =
  let large_trace =
    trace.dx > (Fixed.fracunit * 16)
    || trace.dy > (Fixed.fracunit * 16)
    || trace.dx < (-Fixed.fracunit * 16)
    || trace.dy < (-Fixed.fracunit * 16)
  in
  let s1, s2 =
    if large_trace then
      ( point_on_divline_side level.vertexes.(line.v1).x level.vertexes.(line.v1).y
          trace,
        point_on_divline_side level.vertexes.(line.v2).x level.vertexes.(line.v2).y
          trace )
    else
      ( point_on_line_side level.vertexes trace.x trace.y line,
        point_on_line_side level.vertexes (trace.x + trace.dx) (trace.y + trace.dy)
          line )
  in
  if s1 = s2 then `Continue None
  else
    let dl = make_divline level.vertexes line in
    let frac = intercept_vector trace dl in
    if frac < 0 then `Continue None
    else if earlyout && frac < Fixed.fracunit && line.backsector = None then `Stop
    else `Continue (Some (LineIntercept { frac; line_index }))

let add_thing_intercept trace mobj_index (mobj : mobj) =
  let tracepositive = (trace.dx lxor trace.dy) > 0 in
  let x1, y1, x2, y2 =
    if tracepositive then
      (mobj.x - mobj.radius, mobj.y + mobj.radius, mobj.x + mobj.radius, mobj.y - mobj.radius)
    else
      (mobj.x - mobj.radius, mobj.y - mobj.radius, mobj.x + mobj.radius, mobj.y + mobj.radius)
  in
  let s1 = point_on_divline_side x1 y1 trace in
  let s2 = point_on_divline_side x2 y2 trace in
  if s1 = s2 then None
  else
    let dl = { x = x1; y = y1; dx = x2 - x1; dy = y2 - y1 } in
    let frac = intercept_vector trace dl in
    if frac < 0 then None else Some (ThingIntercept { frac; mobj_index })

let traverse_intercepts intercepts maxfrac func =
  intercepts
  |> List.sort (fun a b -> compare (intercept_frac a) (intercept_frac b))
  |> List.for_all (fun intercept ->
         if intercept_frac intercept > maxfrac then true else func intercept)

let line_opening sectors (line : line) =
  match (line.frontsector, line.backsector) with
  | Some front, Some back when snd line.sidenum <> -1 ->
      let front = sectors.(front) in
      let back = sectors.(back) in
      let opentop = min front.ceilingheight back.ceilingheight in
      let openbottom, lowfloor =
        if front.floorheight > back.floorheight then
          (front.floorheight, back.floorheight)
        else
          (back.floorheight, front.floorheight)
      in
      { opentop; openbottom; openrange = opentop - openbottom; lowfloor }
  | _ -> { opentop = 0; openbottom = 0; openrange = 0; lowfloor = 0 }

let line_bbox (v1 : vertex) (v2 : vertex) =
  [|
    max v1.y v2.y;
    min v1.y v2.y;
    min v1.x v2.x;
    max v1.x v2.x;
  |]

let load_lines (vertexes : vertex array) (sides : side array) bytes =
  Map_data.parse_linedefs bytes
  |> Array.map (fun (l : Map_data.linedef) : line ->
         require_index "vertex" vertexes l.v1;
         require_index "vertex" vertexes l.v2;
         let v1 = vertexes.(l.v1) in
         let v2 = vertexes.(l.v2) in
         let dx = v2.x - v1.x in
         let dy = v2.y - v1.y in
         let side0, side1 = l.sidenum in
         let frontsector =
           if side0 <> -1 then Some (side_sector sides side0) else None
         in
         let backsector =
           if side1 <> -1 then Some (side_sector sides side1) else None
         in
         {
           v1 = l.v1;
           v2 = l.v2;
           dx;
           dy;
           flags = l.flags;
           special = l.special;
           tag = l.tag;
           sidenum = l.sidenum;
           bbox = line_bbox v1 v2;
           slopetype = slope_type dx dy;
           frontsector;
           backsector;
         })

let load_subsectors bytes =
  Map_data.parse_subsectors bytes
  |> Array.map (fun (s : Map_data.subsector) : subsector ->
         { sector = None; numlines = s.numsegs; firstline = s.firstseg })

let load_nodes bytes =
  Map_data.parse_nodes bytes
  |> Array.map (fun (n : Map_data.node) : node ->
         {
           x = fixed n.x;
           y = fixed n.y;
           dx = fixed n.dx;
           dy = fixed n.dy;
           bbox = Array.map (Array.map fixed) n.bbox;
           children = n.children;
         })

let load_segs (vertexes : vertex array) (sides : side array) (lines : line array)
    bytes =
  Map_data.parse_segs bytes
  |> Array.map (fun (s : Map_data.seg) : seg ->
         require_index "seg vertex" vertexes s.v1;
         require_index "seg vertex" vertexes s.v2;
         require_index "seg linedef" lines s.linedef;
         let line = lines.(s.linedef) in
         let side0, side1 = line.sidenum in
         let sidedef = if s.side = 0 then side0 else side1 in
         if sidedef = -1 then
           Doom_error.error "seg references missing side %d on linedef %d" s.side
             s.linedef;
         let frontsector = side_sector sides sidedef in
         let backsector =
           if line.flags land Map_data.ml_twosided <> 0 then
             let other = if s.side = 0 then side1 else side0 in
             if other = -1 then None else Some (side_sector sides other)
           else None
         in
         {
           v1 = s.v1;
           v2 = s.v2;
           offset = fixed s.offset;
           angle = s.angle lsl 16;
           sidedef;
           linedef = s.linedef;
           frontsector;
           backsector;
         })

let load_blockmap bytes =
  Map_data.require_record_size "BLOCKMAP" 2 bytes;
  let raw =
    Array.init (Bytes.length bytes / 2) (fun i ->
        Byte_read.int16_le bytes (i * 2))
  in
  if Array.length raw < 4 then
    Doom_error.error "BLOCKMAP lump has fewer than four header shorts";
  {
    origin = { x = fixed raw.(0); y = fixed raw.(1) };
    width = raw.(2);
    height = raw.(3);
    offsets = Array.sub raw 4 (Array.length raw - 4);
    raw;
  }

let point_on_side x y (node : node) =
  if node.dx = 0 then if x <= node.x then node.dy > 0 else node.dy < 0
  else if node.dy = 0 then if y <= node.y then node.dx < 0 else node.dx > 0
  else
    let dx = x - node.x in
    let dy = y - node.y in
    let sign_bit_set value =
      Int32.logand (Int32.of_int value) Int32.min_int <> 0l
    in
    if sign_bit_set (node.dy lxor node.dx lxor dx lxor dy) then
      sign_bit_set (node.dy lxor dx)
    else
      let left = Fixed.mul (node.dy asr Fixed.fracbits) dx in
      let right = Fixed.mul dy (node.dx asr Fixed.fracbits) in
      right >= left

let point_in_subsector nodes subsectors x y =
  if Array.length nodes = 0 then 0
  else
    let rec loop nodenum =
      if nodenum land Map_data.nf_subsector <> 0 then
        nodenum land lnot Map_data.nf_subsector
      else (
        require_index "node" nodes nodenum;
        let node = nodes.(nodenum) in
        let side = if point_on_side x y node then 1 else 0 in
        let child0, child1 = node.children in
        loop (if side = 0 then child0 else child1))
    in
    let subsector = loop (Array.length nodes - 1) in
    require_index "subsector" subsectors subsector;
    subsector

let doom2_only_monsters = [ 68; 64; 88; 89; 69; 67; 71; 65; 66; 84 ]

let skill_bit = function
  | Baby -> 1
  | Easy -> 1
  | Medium -> 2
  | Hard -> 4
  | Nightmare -> 4

let should_spawn_by_skill (options : spawn_options) thing =
  if (not options.netgame) && thing.Map_data.options land 16 <> 0 then false
  else thing.options land skill_bit options.skill <> 0

let spawn_mobj (options : spawn_options) sectors subsectors nodes blockmap rng
    index info thing flags =
  let x = fixed thing.Map_data.x in
  let y = fixed thing.y in
  let subsector = point_in_subsector nodes subsectors x y in
  let ss : subsector = subsectors.(subsector) in
  let sector =
    match ss.sector with
    | Some sector -> sector
    | None -> Doom_error.error "subsector %d has no sector" subsector
  in
  let floorz = sectors.(sector).floorheight in
  let ceilingz = sectors.(sector).ceilingheight in
  let z =
    if info.Mobj_info.flags land Mobj_info.mf_spawnceiling <> 0 then
      ceilingz - info.height
    else floorz
  in
  let blockx = (x - blockmap.origin.x) asr mapblockshift in
  let blocky = (y - blockmap.origin.y) asr mapblockshift in
  let spawnstate = Mobj_info.state info.spawnstate in
  {
    index;
    info;
    spawnpoint = thing;
    x;
    y;
    z;
    momx = 0;
    momy = 0;
    momz = 0;
    floorz;
    ceilingz;
    angle = ang45 * (thing.angle / 45);
    flags;
    health = info.spawnhealth;
    state = info.spawnstate;
    state_name = info.spawnstate_name;
    sprite = spawnstate.sprite;
    frame = spawnstate.frame;
    tics = spawnstate.tics;
    radius = info.radius;
    height = info.height;
    reactiontime = (if options.skill = Nightmare then 0 else info.reactiontime);
    threshold = 0;
    target = None;
    tracer = None;
    movedir = di_nodir;
    movecount = 0;
    lastlook = Random.p_random rng mod maxplayers;
    subsector;
    sector;
    blockx =
      (if blockx >= 0 && blockx < blockmap.width then Some blockx else None);
    blocky =
      (if blocky >= 0 && blocky < blockmap.height then Some blocky else None);
    removed = false;
  }

let link_mobjs sectors blockmap mobjs =
  Array.iter (fun sector -> sector.thinglist <- []) sectors;
  let blocklinks = Array.make (max 0 (blockmap.width * blockmap.height)) [] in
  Array.iter
    (fun mobj ->
      if (not mobj.removed) && mobj.flags land 8 = 0 then
        sectors.(mobj.sector).thinglist <- mobj.index :: sectors.(mobj.sector).thinglist;
      if (not mobj.removed) && mobj.flags land 16 = 0 then
        match (mobj.blockx, mobj.blocky) with
        | Some x, Some y ->
            let block = (y * blockmap.width) + x in
            if block >= 0 && block < Array.length blocklinks then
              blocklinks.(block) <- mobj.index :: blocklinks.(block)
        | _ -> ())
    mobjs;
  blocklinks

let block_index blockmap x y =
  let blockx = (x - blockmap.origin.x) asr mapblockshift in
  let blocky = (y - blockmap.origin.y) asr mapblockshift in
  if blockx >= 0 && blockx < blockmap.width && blocky >= 0 && blocky < blockmap.height
  then Some (blockx, blocky, (blocky * blockmap.width) + blockx)
  else None

let remove_once value values =
  let rec loop acc = function
    | [] -> List.rev acc
    | x :: xs when x = value -> List.rev_append acc xs
    | x :: xs -> loop (x :: acc) xs
  in
  loop [] values

let angle_uint32 value =
  Int64.to_int (Int64.logand (Int64.of_int value) 0xffffffffL)

let angle_sub_unsigned a b =
  Int64.(
    to_int
      (logand
         (sub (logand (of_int a) 0xffffffffL) (logand (of_int b) 0xffffffffL))
         0xffffffffL))

let append_array array value = Array.append array [| value |]

let mobj_info_by_name name =
  Array.find_opt (fun (info : Mobj_info.t) -> info.name = name) Mobj_info.table

let check_missile_spawn_hook : (t -> mobj -> unit) ref = ref (fun _ _ -> ())

let set_mobj_state_hook : (t -> mobj -> int -> bool) ref =
  ref (fun _ _ _ -> false)

let set_psprite_hook : (t -> player_state -> int -> int -> unit) ref =
  ref (fun _ _ _ _ -> ())

let noise_alert_hook : (t -> target_index:int -> emitter_index:int -> unit) ref =
  ref (fun _ ~target_index:_ ~emitter_index:_ -> ())

let aim_line_attack_hook : (t -> mobj -> int -> int -> int * int option) ref =
  ref (fun _ _ _ _ -> (0, None))

let line_attack_hook : (t -> mobj -> int -> int -> int -> int -> unit) ref =
  ref (fun _ _ _ _ _ _ -> ())

let damage_mobj_hook : (t -> int -> int -> bool) ref = ref (fun _ _ _ -> false)

let try_move_hook : (t -> int -> int -> int -> bool * int list) ref =
  ref (fun _ _ _ _ -> (false, []))

let teleport_move_hook : (t -> int -> int -> int -> bool * int list) ref =
  ref (fun _ _ _ _ -> (false, []))

let check_position_hook : (t -> int -> int -> int -> position_check) ref =
  ref (fun _ _ _ _ ->
      {
        ok = false;
        floorz = 0;
        ceilingz = 0;
        dropoffz = 0;
        ceilingline = None;
        special_lines = [];
        thing_interactions = [];
      })

let unset_thing_position level mobj_index =
  let mobj = level.setup.mobjs.(mobj_index) in
  if (not mobj.removed) && mobj.flags land 8 = 0 then
    level.sectors.(mobj.sector).thinglist <-
      remove_once mobj.index level.sectors.(mobj.sector).thinglist;
  if (not mobj.removed) && mobj.flags land 16 = 0 then
    match (mobj.blockx, mobj.blocky) with
    | Some x, Some y ->
        let block = (y * level.blockmap.width) + x in
        if block >= 0 && block < Array.length level.setup.blocklinks then
          level.setup.blocklinks.(block) <-
            remove_once mobj.index level.setup.blocklinks.(block)
    | _ -> ()

let set_thing_position level mobj_index =
  let mobj = level.setup.mobjs.(mobj_index) in
  if mobj.removed then ()
  else
  let subsector = point_in_subsector level.nodes level.subsectors mobj.x mobj.y in
  let ss : subsector = level.subsectors.(subsector) in
  let sector =
    match ss.sector with
    | Some sector -> sector
    | None -> Doom_error.error "subsector %d has no sector" subsector
  in
  mobj.subsector <- subsector;
  mobj.sector <- sector;
  (match block_index level.blockmap mobj.x mobj.y with
  | Some (blockx, blocky, block) ->
      mobj.blockx <- Some blockx;
      mobj.blocky <- Some blocky;
      if mobj.flags land 16 = 0 then
        level.setup.blocklinks.(block) <- mobj.index :: level.setup.blocklinks.(block)
  | None ->
      mobj.blockx <- None;
      mobj.blocky <- None);
  if mobj.flags land 8 = 0 then
    level.sectors.(sector).thinglist <- mobj.index :: level.sectors.(sector).thinglist

let move_thing level mobj_index x y =
  let mobj = level.setup.mobjs.(mobj_index) in
  unset_thing_position level mobj_index;
  mobj.x <- x;
  mobj.y <- y;
  set_thing_position level mobj_index

let block_lines_iterator level x y func =
  if x < 0 || y < 0 || x >= level.blockmap.width || y >= level.blockmap.height
  then true
  else
    let cell = (y * level.blockmap.width) + x in
    let rec loop seen offset =
      if offset < 0 || offset >= Array.length level.blockmap.raw then
        Doom_error.error "BLOCKMAP line list offset %d out of range" offset;
      let line_index = level.blockmap.raw.(offset) in
      if line_index = -1 then true
      else if List.mem line_index seen then loop seen (offset + 1)
      else (
        require_index "blockmap line" level.lines line_index;
        if func line_index level.lines.(line_index) then
          loop (line_index :: seen) (offset + 1)
        else false)
    in
    require_index "blockmap cell" level.blockmap.offsets cell;
    loop [] level.blockmap.offsets.(cell)

let block_things_iterator level x y func =
  if x < 0 || y < 0 || x >= level.blockmap.width || y >= level.blockmap.height
  then true
  else
    let block = (y * level.blockmap.width) + x in
    List.for_all
      (fun mobj_index ->
        require_index "blockmap thing" level.setup.mobjs mobj_index;
        let mobj = level.setup.mobjs.(mobj_index) in
        mobj.removed || func mobj_index mobj)
      level.setup.blocklinks.(block)

let pt_addlines = 1
let pt_addthings = 2
let pt_earlyout = 4

let path_traverse level x1 y1 x2 y2 flags trav =
  let earlyout = flags land pt_earlyout <> 0 in
  let x1 =
    if (x1 - level.blockmap.origin.x) land (mapblocksize - 1) = 0 then
      x1 + Fixed.fracunit
    else x1
  in
  let y1 =
    if (y1 - level.blockmap.origin.y) land (mapblocksize - 1) = 0 then
      y1 + Fixed.fracunit
    else y1
  in
  let trace = { x = x1; y = y1; dx = x2 - x1; dy = y2 - y1 } in
  let rel_x1 = x1 - level.blockmap.origin.x in
  let rel_y1 = y1 - level.blockmap.origin.y in
  let xt1 = rel_x1 asr mapblockshift in
  let yt1 = rel_y1 asr mapblockshift in
  let rel_x2 = x2 - level.blockmap.origin.x in
  let rel_y2 = y2 - level.blockmap.origin.y in
  let xt2 = rel_x2 asr mapblockshift in
  let yt2 = rel_y2 asr mapblockshift in
  let mapxstep, ystep, yintercept =
    if xt2 > xt1 then
      let partial =
        Fixed.fracunit - ((rel_x1 asr mapbtofrac) land (Fixed.fracunit - 1))
      in
      (1, Fixed.div (rel_y2 - rel_y1) (abs (rel_x2 - rel_x1)),
       (rel_y1 asr mapbtofrac) + Fixed.mul partial (Fixed.div (rel_y2 - rel_y1) (abs (rel_x2 - rel_x1))))
    else if xt2 < xt1 then
      let partial = (rel_x1 asr mapbtofrac) land (Fixed.fracunit - 1) in
      (-1, Fixed.div (rel_y2 - rel_y1) (abs (rel_x2 - rel_x1)),
       (rel_y1 asr mapbtofrac) + Fixed.mul partial (Fixed.div (rel_y2 - rel_y1) (abs (rel_x2 - rel_x1))))
    else (0, 256 * Fixed.fracunit, (rel_y1 asr mapbtofrac) + Fixed.mul Fixed.fracunit (256 * Fixed.fracunit))
  in
  let mapystep, xstep, xintercept =
    if yt2 > yt1 then
      let partial =
        Fixed.fracunit - ((rel_y1 asr mapbtofrac) land (Fixed.fracunit - 1))
      in
      (1, Fixed.div (rel_x2 - rel_x1) (abs (rel_y2 - rel_y1)),
       (rel_x1 asr mapbtofrac) + Fixed.mul partial (Fixed.div (rel_x2 - rel_x1) (abs (rel_y2 - rel_y1))))
    else if yt2 < yt1 then
      let partial = (rel_y1 asr mapbtofrac) land (Fixed.fracunit - 1) in
      (-1, Fixed.div (rel_x2 - rel_x1) (abs (rel_y2 - rel_y1)),
       (rel_x1 asr mapbtofrac) + Fixed.mul partial (Fixed.div (rel_x2 - rel_x1) (abs (rel_y2 - rel_y1))))
    else (0, 256 * Fixed.fracunit, (rel_x1 asr mapbtofrac) + Fixed.mul Fixed.fracunit (256 * Fixed.fracunit))
  in
  let intercepts = ref [] in
  let stopped = ref false in
  let add_block mapx mapy =
    (if flags land pt_addlines <> 0 then
      let ok =
        block_lines_iterator level mapx mapy (fun line_index line ->
            match add_line_intercept ~earlyout level trace line_index line with
            | `Stop -> false
            | `Continue None -> true
            | `Continue (Some intercept) ->
                intercepts := intercept :: !intercepts;
                true)
      in
      if not ok then stopped := true);
    if (not !stopped) && flags land pt_addthings <> 0 then
      let ok =
        block_things_iterator level mapx mapy (fun mobj_index mobj ->
            match add_thing_intercept trace mobj_index mobj with
            | None -> true
            | Some intercept ->
                intercepts := intercept :: !intercepts;
                true)
      in
      if not ok then stopped := true
  in
  let rec step count mapx mapy xintercept yintercept =
    if count >= 64 || !stopped then ()
    else (
      add_block mapx mapy;
      if (mapx = xt2 && mapy = yt2) || !stopped then ()
      else if (yintercept asr Fixed.fracbits) = mapy then
        step (count + 1) (mapx + mapxstep) mapy xintercept (yintercept + ystep)
      else if (xintercept asr Fixed.fracbits) = mapx then
        step (count + 1) mapx (mapy + mapystep) (xintercept + xstep) yintercept
      else step (count + 1) mapx mapy xintercept yintercept)
  in
  step 0 xt1 yt1 xintercept yintercept;
  if !stopped then false else traverse_intercepts !intercepts Fixed.fracunit trav

let is_player mobj = mobj.info.name = "MT_PLAYER"

let same_species a b =
  a.info.name = b.info.name
  || (a.info.name = "MT_KNIGHT" && b.info.name = "MT_BRUISER")
  || (a.info.name = "MT_BRUISER" && b.info.name = "MT_KNIGHT")

let roll_damage rng base_damage =
  ((Random.p_random rng mod 8) + 1) * base_damage

let enqueue_item_respawn level (mobj : mobj) =
  level.setup.item_respawn_queue.(level.setup.item_respawn_head) <-
    Some
      {
        item_spawnpoint = mobj.spawnpoint;
        item_respawn_time = level.setup.gametic;
      };
  level.setup.item_respawn_head <-
    (level.setup.item_respawn_head + 1) land (item_queue_size - 1);
  if level.setup.item_respawn_head = level.setup.item_respawn_tail then
    level.setup.item_respawn_tail <-
      (level.setup.item_respawn_tail + 1) land (item_queue_size - 1)

let remove_mobj level mobj_index =
  let mobj = level.setup.mobjs.(mobj_index) in
  if not mobj.removed then (
    if
      mobj.flags land Mobj_info.mf_special <> 0
      && mobj.flags land mf_dropped = 0
      && mobj.info.name <> "MT_INV"
      && mobj.info.name <> "MT_INS"
    then enqueue_item_respawn level mobj;
    unset_thing_position level mobj_index;
    mobj.removed <- true)

let player_for_mobj level mobj =
  if not (is_player mobj) then None
  else
    Array.find_opt
      (function
        | Some player -> player.mobj_index = mobj.index
        | None -> false)
      level.setup.players
    |> Option.join

let player_index_for_mobj level mobj =
  if not (is_player mobj) then None
  else
    let rec loop i =
      if i >= Array.length level.setup.players then None
      else
        match level.setup.players.(i) with
        | Some player when player.mobj_index = mobj.index -> Some i
        | _ -> loop (i + 1)
    in
    loop 0

let player_has_card_pair player card skull =
  player.cards.(card) || player.cards.(skull)

let lock_requirement_for_special = function
  | 26 | 32 | 99 | 133 -> Some (0, 3)
  | 27 | 34 | 136 | 137 -> Some (1, 4)
  | 28 | 33 | 134 | 135 -> Some (2, 5)
  | _ -> None

let line_special_clears_after_activation = function
  | 2 | 3 | 4 | 5 | 6 | 8 | 10 | 11 | 12 | 13 | 16 | 17 | 18 | 19 | 22 | 23
  | 24 | 25 | 29 | 30 | 35 | 36 | 37 | 38 | 39 | 40 | 41 | 44 | 47 | 49 | 50
  | 51 | 53 | 54 | 55 | 56 | 57 | 58 | 59 | 71 | 99 | 100 | 101 | 102 | 103
  | 104 | 108 | 109 | 110 | 111 | 112 | 113 | 119 | 121 | 122 | 125 | 127
  | 130 | 131 | 133 | 134 | 135 | 136 | 137 | 140 | 141 ->
      true
  | _ -> false

let button_time = 35 * 8

let switch_texture_pairs =
  [|
    ("SW1BRCOM", "SW2BRCOM");
    ("SW1BRN1", "SW2BRN1");
    ("SW1BRN2", "SW2BRN2");
    ("SW1BRNGN", "SW2BRNGN");
    ("SW1BROWN", "SW2BROWN");
    ("SW1COMM", "SW2COMM");
    ("SW1COMP", "SW2COMP");
    ("SW1DIRT", "SW2DIRT");
    ("SW1EXIT", "SW2EXIT");
    ("SW1GRAY", "SW2GRAY");
    ("SW1GRAY1", "SW2GRAY1");
    ("SW1METAL", "SW2METAL");
    ("SW1PIPE", "SW2PIPE");
    ("SW1SLAD", "SW2SLAD");
    ("SW1STARG", "SW2STARG");
    ("SW1STON1", "SW2STON1");
    ("SW1STON2", "SW2STON2");
    ("SW1STONE", "SW2STONE");
    ("SW1STRTN", "SW2STRTN");
    ("SW1BLUE", "SW2BLUE");
    ("SW1CMT", "SW2CMT");
    ("SW1GARG", "SW2GARG");
    ("SW1GSTON", "SW2GSTON");
    ("SW1HOT", "SW2HOT");
    ("SW1LION", "SW2LION");
    ("SW1SATYR", "SW2SATYR");
    ("SW1SKIN", "SW2SKIN");
    ("SW1VINE", "SW2VINE");
    ("SW1WOOD", "SW2WOOD");
    ("SW1PANEL", "SW2PANEL");
    ("SW1ROCK", "SW2ROCK");
    ("SW1MET2", "SW2MET2");
    ("SW1WDMET", "SW2WDMET");
    ("SW1BRIK", "SW2BRIK");
    ("SW1MOD1", "SW2MOD1");
    ("SW1ZIM", "SW2ZIM");
    ("SW1STON6", "SW2STON6");
    ("SW1TEK", "SW2TEK");
    ("SW1MARB", "SW2MARB");
    ("SW1SKULL", "SW2SKULL");
  |]

let switch_replacement texture =
  Array.find_map
    (fun (first, second) ->
      if texture = first then Some second
      else if texture = second then Some first
      else None)
    switch_texture_pairs

let apply_damage_thrust ?inflictor_index ?source_index level (target : mobj) damage =
  match inflictor_index with
  | None -> ()
  | Some inflictor_index ->
      let inflictor = level.setup.mobjs.(inflictor_index) in
      if target.flags land mf_noclip <> 0 then ()
      else
        let source_uses_chainsaw =
          match source_index with
          | Some source_index -> (
              let source = level.setup.mobjs.(source_index) in
              match player_for_mobj level source with
              | Some player -> player.readyweapon = wp_chainsaw
              | None -> false)
          | None -> false
        in
        if source_uses_chainsaw then ()
        else
          let thrust = damage * (Fixed.fracunit lsr 3) * 100 / target.info.mass in
          let angle =
            Tables.point_to_angle2 inflictor.x inflictor.y target.x target.y
          in
          let cosv, sinv =
            (Tables.fine_cosine angle, Tables.fine_sine angle)
          in
          let thrust, cosv, sinv =
            if
              damage < 40 && damage > target.health
              && target.z - inflictor.z > 64 * Fixed.fracunit
              && Random.p_random level.setup.rng land 1 <> 0
            then (thrust * 4, -cosv, -sinv)
            else (thrust, cosv, sinv)
          in
          target.momx <- target.momx + Fixed.mul thrust cosv;
          target.momy <- target.momy + Fixed.mul thrust sinv

let mirror_player_health level (mobj : mobj) (player : player_state) =
  mobj.health <- player.health;
  ignore level

let give_body level (mobj : mobj) (player : player_state) amount =
  if player.health >= maxhealth then false
  else (
    player.health <- min maxhealth (player.health + amount);
    mirror_player_health level mobj player;
    true)

let give_armor (player : player_state) armortype =
  let hits = armortype * 100 in
  if player.armorpoints >= hits then false
  else (
    player.armortype <- armortype;
    player.armorpoints <- hits;
    true)

let give_card (player : player_state) card =
  if not player.cards.(card) then (
    player.cards.(card) <- true;
    player.bonuscount <- bonusadd)

let give_ammo level (player : player_state) ammo num =
  if ammo = am_noammo then false
  else (
    if ammo < 0 || ammo >= numammo then
      Doom_error.error "P_GiveAmmo: bad type %d" ammo;
    if player.ammo.(ammo) = player.maxammo.(ammo) then false
    else
      let oldammo = player.ammo.(ammo) in
      let amount = if num = 0 then clipammo.(ammo) / 2 else num * clipammo.(ammo) in
      let amount =
        if level.setup.skill = Baby || level.setup.skill = Nightmare then amount * 2
        else amount
      in
      player.ammo.(ammo) <- min player.maxammo.(ammo) (player.ammo.(ammo) + amount);
      if oldammo = 0 then (
        match ammo with
        | a when a = am_clip ->
            if player.readyweapon = wp_fist then
              player.pendingweapon <-
                (if player.weaponowned.(wp_chaingun) then wp_chaingun else wp_pistol)
        | a when a = am_shell ->
            if
              (player.readyweapon = wp_fist || player.readyweapon = wp_pistol)
              && player.weaponowned.(wp_shotgun)
            then player.pendingweapon <- wp_shotgun
        | a when a = am_cell ->
            if
              (player.readyweapon = wp_fist || player.readyweapon = wp_pistol)
              && player.weaponowned.(wp_plasma)
            then player.pendingweapon <- wp_plasma
        | a when a = am_misl ->
            if player.readyweapon = wp_fist && player.weaponowned.(wp_missile) then
              player.pendingweapon <- wp_missile
        | _ -> ());
      true)

let give_power level (mobj : mobj) (player : player_state) power =
  match power with
  | p when p = pw_invulnerability ->
      player.powers.(power) <- invulntics;
      true
  | p when p = pw_invisibility ->
      player.powers.(power) <- invistics;
      mobj.flags <- mobj.flags lor mf_shadow;
      true
  | p when p = pw_infrared ->
      player.powers.(power) <- infratics;
      true
  | p when p = pw_ironfeet ->
      player.powers.(power) <- irontics;
      true
  | p when p = pw_strength ->
      ignore (give_body level mobj player 100);
      player.powers.(power) <- 1;
      true
  | _ ->
      if player.powers.(power) <> 0 then false
      else (
        player.powers.(power) <- 1;
        true)

let start_global_named_sound level sound_name =
  let sound = Mobj_info.require_sound sound_name in
  level.setup.sound_events <-
    { sound_origin = SoundOriginGlobal; sound; sound_name }
    :: level.setup.sound_events

let pickup_sound_name sprite =
  match sprite with
  | "SPR_SOUL" | "SPR_MEGA" | "SPR_PINV" | "SPR_PSTR" | "SPR_PINS"
  | "SPR_SUIT" | "SPR_PMAP" | "SPR_PVIS" ->
      "sfx_getpow"
  | "SPR_BFUG" | "SPR_MGUN" | "SPR_CSAW" | "SPR_LAUN" | "SPR_PLAS"
  | "SPR_SHOT" | "SPR_SGN2" ->
      "sfx_wpnup"
  | _ -> "sfx_itemup"

let start_pickup_sound level sprite =
  start_global_named_sound level (pickup_sound_name sprite)

let pickup_message sprite =
  match sprite with
  | "SPR_ARM1" -> Some "Picked up the armor."
  | "SPR_ARM2" -> Some "Picked up the MegaArmor!"
  | "SPR_BON1" -> Some "Picked up a health bonus."
  | "SPR_BON2" -> Some "Picked up an armor bonus."
  | "SPR_SOUL" -> Some "Supercharge!"
  | "SPR_MEGA" -> Some "MegaSphere!"
  | "SPR_BKEY" -> Some "Picked up a blue keycard."
  | "SPR_YKEY" -> Some "Picked up a yellow keycard."
  | "SPR_RKEY" -> Some "Picked up a red keycard."
  | "SPR_BSKU" -> Some "Picked up a blue skull key."
  | "SPR_YSKU" -> Some "Picked up a yellow skull key."
  | "SPR_RSKU" -> Some "Picked up a red skull key."
  | "SPR_STIM" -> Some "Picked up a stimpack."
  | "SPR_MEDI" -> Some "Picked up a medikit."
  | "SPR_PINV" -> Some "Invulnerability!"
  | "SPR_PSTR" -> Some "Berserk!"
  | "SPR_PINS" -> Some "Partial Invisibility"
  | "SPR_SUIT" -> Some "Radiation Shielding Suit"
  | "SPR_PMAP" -> Some "Computer Area Map"
  | "SPR_PVIS" -> Some "Light Amplification Visor"
  | "SPR_CLIP" -> Some "Picked up a clip."
  | "SPR_AMMO" -> Some "Picked up a box of bullets."
  | "SPR_ROCK" -> Some "Picked up a rocket."
  | "SPR_BROK" -> Some "Picked up a box of rockets."
  | "SPR_CELL" -> Some "Picked up an energy cell."
  | "SPR_CELP" -> Some "Picked up an energy cell pack."
  | "SPR_SHEL" -> Some "Picked up 4 shotgun shells."
  | "SPR_SBOX" -> Some "Picked up a box of shotgun shells."
  | "SPR_BPAK" -> Some "Picked up a backpack full of ammo!"
  | "SPR_BFUG" -> Some "You got the BFG9000!  Oh, yes."
  | "SPR_MGUN" -> Some "You got the chaingun!"
  | "SPR_CSAW" -> Some "A chainsaw!  Find some meat!"
  | "SPR_LAUN" -> Some "You got the rocket launcher!"
  | "SPR_PLAS" -> Some "You got the plasma gun!"
  | "SPR_SHOT" -> Some "You got the shotgun!"
  | "SPR_SGN2" -> Some "You got the super shotgun!"
  | _ -> None

let player_pickup_message (player : player_state) sprite =
  match sprite with
  | "SPR_MEDI" when player.health < 25 ->
      Some "Picked up a medikit that you REALLY need!"
  | _ -> pickup_message sprite

let is_key_pickup_sprite = function
  | "SPR_BKEY" | "SPR_YKEY" | "SPR_RKEY" | "SPR_BSKU" | "SPR_YSKU" | "SPR_RSKU"
    ->
      true
  | _ -> false

let give_weapon level player weapon ammo dropped =
  if level.setup.netgame && level.setup.deathmatch_mode <> 2 && not dropped then (
    if player.weaponowned.(weapon) then false
    else (
      player.bonuscount <- player.bonuscount + bonusadd;
      player.weaponowned.(weapon) <- true;
      Option.iter
        (fun ammo ->
          ignore
            (give_ammo level player ammo
               (if level.setup.deathmatch_mode <> 0 then 5 else 2)))
        ammo;
      player.pendingweapon <- weapon;
      start_global_named_sound level "sfx_wpnup";
      false))
  else
    let gaveammo =
      match ammo with
      | None -> false
      | Some ammo -> give_ammo level player ammo (if dropped then 1 else 2)
    in
    let gaveweapon = not player.weaponowned.(weapon) in
    if gaveweapon then (
      player.weaponowned.(weapon) <- true;
      player.pendingweapon <- weapon);
    gaveweapon || gaveammo

let check_player_ammo level (player : player_state) =
  let ammo = weapon_ammo.(player.readyweapon) in
  let count =
    if player.readyweapon = wp_bfg then bfgcells
    else if player.readyweapon = wp_supershotgun then 2
    else 1
  in
  if ammo = am_noammo || player.ammo.(ammo) >= count then true
  else (
    if
      player.weaponowned.(wp_plasma)
      && player.ammo.(am_cell) > 0
      && not level.setup.shareware
    then player.pendingweapon <- wp_plasma
    else if
      player.weaponowned.(wp_supershotgun)
      && player.ammo.(am_shell) > 2
      && level.setup.commercial
    then player.pendingweapon <- wp_supershotgun
    else if player.weaponowned.(wp_chaingun) && player.ammo.(am_clip) > 0 then
      player.pendingweapon <- wp_chaingun
    else if player.weaponowned.(wp_shotgun) && player.ammo.(am_shell) > 0 then
      player.pendingweapon <- wp_shotgun
    else if player.ammo.(am_clip) > 0 then player.pendingweapon <- wp_pistol
    else if player.weaponowned.(wp_chainsaw) then player.pendingweapon <- wp_chainsaw
    else if player.weaponowned.(wp_missile) && player.ammo.(am_misl) > 0 then
      player.pendingweapon <- wp_missile
    else if
      player.weaponowned.(wp_bfg)
      && player.ammo.(am_cell) > bfgcells
      && not level.setup.shareware
    then player.pendingweapon <- wp_bfg
    else player.pendingweapon <- wp_fist;
    !set_psprite_hook level player ps_weapon weapon_downstate.(player.readyweapon);
    false)

let give_backpack level player =
  if not player.backpack then (
    for i = 0 to numammo - 1 do
      player.maxammo.(i) <- player.maxammo.(i) * 2
    done;
    player.backpack <- true);
  for i = 0 to numammo - 1 do
    ignore (give_ammo level player i 1)
  done;
  true

let touch_special_thing level special_index toucher_index =
  let special = level.setup.mobjs.(special_index) in
  let toucher = level.setup.mobjs.(toucher_index) in
  let delta = special.z - toucher.z in
  if delta > toucher.height || delta < -8 * Fixed.fracunit || toucher.health <= 0
  then false
  else
    match player_for_mobj level toucher with
    | None -> false
    | Some player ->
        let picked =
          match special.info.Mobj_info.spawnstate_sprite with
          | "SPR_ARM1" -> give_armor player 1
          | "SPR_ARM2" -> give_armor player 2
          | "SPR_BON1" ->
              player.health <- min 200 (player.health + 1);
              mirror_player_health level toucher player;
              true
          | "SPR_BON2" ->
              player.armorpoints <- min 200 (player.armorpoints + 1);
              if player.armortype = 0 then player.armortype <- 1;
              true
          | "SPR_BKEY" ->
              if not player.cards.(0) then
                player.message <- pickup_message special.info.Mobj_info.spawnstate_sprite;
              give_card player 0;
              not level.setup.netgame
          | "SPR_YKEY" ->
              if not player.cards.(1) then
                player.message <- pickup_message special.info.Mobj_info.spawnstate_sprite;
              give_card player 1;
              not level.setup.netgame
          | "SPR_RKEY" ->
              if not player.cards.(2) then
                player.message <- pickup_message special.info.Mobj_info.spawnstate_sprite;
              give_card player 2;
              not level.setup.netgame
          | "SPR_BSKU" ->
              if not player.cards.(3) then
                player.message <- pickup_message special.info.Mobj_info.spawnstate_sprite;
              give_card player 3;
              not level.setup.netgame
          | "SPR_YSKU" ->
              if not player.cards.(4) then
                player.message <- pickup_message special.info.Mobj_info.spawnstate_sprite;
              give_card player 4;
              not level.setup.netgame
          | "SPR_RSKU" ->
              if not player.cards.(5) then
                player.message <- pickup_message special.info.Mobj_info.spawnstate_sprite;
              give_card player 5;
              not level.setup.netgame
          | "SPR_STIM" -> give_body level toucher player 10
          | "SPR_MEDI" -> give_body level toucher player 25
          | "SPR_SOUL" ->
              player.health <- min 200 (player.health + 100);
              mirror_player_health level toucher player;
              true
          | "SPR_MEGA" ->
              if not level.setup.commercial then false
              else (
                player.health <- 200;
                mirror_player_health level toucher player;
                ignore (give_armor player 2);
                true)
          | "SPR_PINV" -> give_power level toucher player pw_invulnerability
          | "SPR_PSTR" ->
              let picked = give_power level toucher player pw_strength in
              if picked && player.readyweapon <> wp_fist then
                player.pendingweapon <- wp_fist;
              picked
          | "SPR_PINS" -> give_power level toucher player pw_invisibility
          | "SPR_SUIT" -> give_power level toucher player pw_ironfeet
          | "SPR_PMAP" -> give_power level toucher player pw_allmap
          | "SPR_PVIS" -> give_power level toucher player pw_infrared
          | "SPR_CLIP" ->
              give_ammo level player am_clip
                (if special.flags land mf_dropped <> 0 then 0 else 1)
          | "SPR_AMMO" -> give_ammo level player am_clip 5
          | "SPR_ROCK" -> give_ammo level player am_misl 1
          | "SPR_BROK" -> give_ammo level player am_misl 5
          | "SPR_CELL" -> give_ammo level player am_cell 1
          | "SPR_CELP" -> give_ammo level player am_cell 5
          | "SPR_SHEL" -> give_ammo level player am_shell 1
          | "SPR_SBOX" -> give_ammo level player am_shell 5
          | "SPR_BPAK" -> give_backpack level player
          | "SPR_BFUG" -> give_weapon level player wp_bfg (Some am_cell) false
          | "SPR_MGUN" ->
              give_weapon level player wp_chaingun (Some am_clip)
                (special.flags land mf_dropped <> 0)
          | "SPR_CSAW" -> give_weapon level player wp_chainsaw None false
          | "SPR_LAUN" -> give_weapon level player wp_missile (Some am_misl) false
          | "SPR_PLAS" -> give_weapon level player wp_plasma (Some am_cell) false
          | "SPR_SHOT" ->
              give_weapon level player wp_shotgun (Some am_shell)
                (special.flags land mf_dropped <> 0)
          | "SPR_SGN2" ->
              give_weapon level player wp_supershotgun (Some am_shell)
                (special.flags land mf_dropped <> 0)
          | sprite ->
              Doom_error.error "P_SpecialThing: Unknown gettable thing %s" sprite
        in
        if picked then (
          if not (is_key_pickup_sprite special.info.Mobj_info.spawnstate_sprite)
          then
            player.message <-
              player_pickup_message player special.info.Mobj_info.spawnstate_sprite;
          if special.flags land Mobj_info.mf_countitem <> 0 then
            player.itemcount <- player.itemcount + 1;
          player.bonuscount <- player.bonuscount + bonusadd;
          start_pickup_sound level special.info.Mobj_info.spawnstate_sprite;
          remove_mobj level special_index);
        picked

let dropped_item_info target =
  match target.info.name with
  | "MT_WOLFSS" | "MT_POSSESSED" -> Mobj_info.by_doomednum 2007
  | "MT_SHOTGUY" -> Mobj_info.by_doomednum 2001
  | "MT_CHAINGUY" -> Mobj_info.by_doomednum 2002
  | _ -> None

let spawn_dropped_item level (target : mobj) info =
  let index = Array.length level.setup.mobjs in
  let thing =
    {
      Map_data.x = target.x asr Fixed.fracbits;
      y = target.y asr Fixed.fracbits;
      angle = 0;
      type_ = info.Mobj_info.doomednum;
      options = 7;
    }
  in
  let spawnstate = Mobj_info.state info.spawnstate in
  let dropped =
    {
      index;
      info;
      spawnpoint = thing;
      x = target.x;
      y = target.y;
      z = target.floorz;
      momx = 0;
      momy = 0;
      momz = 0;
      floorz = target.floorz;
      ceilingz = target.ceilingz;
      angle = 0;
      flags = info.flags lor mf_dropped;
      health = info.spawnhealth;
      state = info.spawnstate;
      state_name = info.spawnstate_name;
      sprite = spawnstate.sprite;
      frame = spawnstate.frame;
      tics = spawnstate.tics;
      radius = info.radius;
      height = info.height;
      reactiontime = info.reactiontime;
      threshold = 0;
      target = None;
      tracer = None;
      movedir = di_nodir;
      movecount = 0;
      lastlook = 0;
      subsector = target.subsector;
      sector = target.sector;
      blockx = target.blockx;
      blocky = target.blocky;
      removed = false;
    }
  in
  level.setup.mobjs <- append_array level.setup.mobjs dropped;
  level.setup.thinkers <- append_array level.setup.thinkers dropped.index;
  set_thing_position level dropped.index

let spawn_runtime_mobj level ?(angle = 0) ?(target = None) ?spawnpoint
    (info : Mobj_info.t) x y z =
  let subsector = point_in_subsector level.nodes level.subsectors x y in
  let sector =
    match level.subsectors.(subsector).sector with
    | Some sector -> sector
    | None -> Doom_error.error "subsector %d has no sector" subsector
  in
  let blockx = (x - level.blockmap.origin.x) asr mapblockshift in
  let blocky = (y - level.blockmap.origin.y) asr mapblockshift in
  let spawnstate = Mobj_info.state info.spawnstate in
  let mobj =
    {
      index = Array.length level.setup.mobjs;
      info;
      spawnpoint =
        (match spawnpoint with
        | Some spawnpoint -> spawnpoint
        | None ->
            {
              Map_data.x = x asr Fixed.fracbits;
              y = y asr Fixed.fracbits;
              angle = 0;
              type_ = info.doomednum;
              options = 0;
            });
      x;
      y;
      z;
      momx = 0;
      momy = 0;
      momz = 0;
      floorz = level.sectors.(sector).floorheight;
      ceilingz = level.sectors.(sector).ceilingheight;
      angle;
      flags = info.flags;
      health = info.spawnhealth;
      state = info.spawnstate;
      state_name = info.spawnstate_name;
      sprite = spawnstate.sprite;
      frame = spawnstate.frame;
      tics = spawnstate.tics;
      radius = info.radius;
      height = info.height;
      reactiontime = info.reactiontime;
      threshold = 0;
      target;
      tracer = None;
      movedir = di_nodir;
      movecount = 0;
      lastlook = 0;
      subsector;
      sector;
      blockx =
        (if blockx >= 0 && blockx < level.blockmap.width then Some blockx
         else None);
      blocky =
        (if blocky >= 0 && blocky < level.blockmap.height then Some blocky
         else None);
      removed = false;
    }
  in
  level.setup.mobjs <- append_array level.setup.mobjs mobj;
  level.setup.thinkers <- append_array level.setup.thinkers mobj.index;
  set_thing_position level mobj.index;
  mobj

let start_sound level origin sound =
  if sound <> 0 then
    level.setup.sound_events <-
      { sound_origin = origin; sound; sound_name = Mobj_info.sound_name sound }
      :: level.setup.sound_events

let sound_required name = Mobj_info.require_sound name

let start_named_sound level origin name =
  start_sound level origin (sound_required name)

let mobj_info_by_name name =
  Array.find_opt (fun (info : Mobj_info.t) -> info.name = name) Mobj_info.table

let respawn_specials level =
  if level.setup.deathmatch_mode <> 2 then ()
  else if level.setup.item_respawn_head = level.setup.item_respawn_tail then ()
  else
    match level.setup.item_respawn_queue.(level.setup.item_respawn_tail) with
    | None -> ()
    | Some entry ->
        if level.setup.gametic - entry.item_respawn_time < item_respawn_tics
        then ()
        else
          let thing = entry.item_spawnpoint in
          match Mobj_info.by_doomednum thing.type_ with
          | None -> ()
          | Some info ->
              let x = fixed thing.x in
              let y = fixed thing.y in
              let subsector = point_in_subsector level.nodes level.subsectors x y in
              let sector =
                match level.subsectors.(subsector).sector with
                | Some sector -> sector
                | None ->
                    Doom_error.error "subsector %d has no sector" subsector
              in
              let floorz = level.sectors.(sector).floorheight in
              let ceilingz = level.sectors.(sector).ceilingheight in
              (match mobj_info_by_name "MT_IFOG" with
              | None -> Doom_error.error "P_RespawnSpecials: MT_IFOG not found"
              | Some fog_info ->
                  let fog = spawn_runtime_mobj level fog_info x y floorz in
                  start_named_sound level (SoundOriginMobj fog.index) "sfx_itmbk");
              let z =
                if info.flags land Mobj_info.mf_spawnceiling <> 0 then
                  ceilingz - info.height
                else floorz
              in
              ignore
                (spawn_runtime_mobj level ~angle:(ang45 * (thing.angle / 45))
                   ~spawnpoint:thing info x y z);
              level.setup.item_respawn_queue.(level.setup.item_respawn_tail) <-
                None;
              level.setup.item_respawn_tail <-
                (level.setup.item_respawn_tail + 1) land (item_queue_size - 1)

let respawn_monster level mobj_index =
  let corpse = level.setup.mobjs.(mobj_index) in
  let spawn_x = fixed corpse.spawnpoint.Map_data.x in
  let spawn_y = fixed corpse.spawnpoint.y in
  if not (!check_position_hook level mobj_index spawn_x spawn_y).ok then ()
  else
    match mobj_info_by_name "MT_TFOG" with
    | None -> Doom_error.error "P_NightmareRespawn: MT_TFOG not found"
    | Some fog_info ->
        let old_fog =
          spawn_runtime_mobj level fog_info corpse.x corpse.y
            level.sectors.(corpse.sector).floorheight
        in
        start_named_sound level (SoundOriginMobj old_fog.index) "sfx_telept";
        let subsector = point_in_subsector level.nodes level.subsectors spawn_x spawn_y in
        let sector =
          match level.subsectors.(subsector).sector with
          | Some sector -> sector
          | None -> Doom_error.error "subsector %d has no sector" subsector
        in
        let new_fog =
          spawn_runtime_mobj level fog_info spawn_x spawn_y
            level.sectors.(sector).floorheight
        in
        start_named_sound level (SoundOriginMobj new_fog.index) "sfx_telept";
        let spawn_z =
          if corpse.info.flags land Mobj_info.mf_spawnceiling <> 0 then
            level.sectors.(sector).ceilingheight - corpse.info.height
          else level.sectors.(sector).floorheight
        in
        let respawned =
          spawn_runtime_mobj level ~angle:(ang45 * (corpse.spawnpoint.angle / 45))
            ~spawnpoint:corpse.spawnpoint corpse.info spawn_x spawn_y spawn_z
        in
        if corpse.spawnpoint.options land mtf_ambush <> 0 then
          respawned.flags <- respawned.flags lor mf_ambush;
        respawned.reactiontime <- 18;
        remove_mobj level mobj_index

let rec set_psprite level (player : player_state) position state_index =
  require_index "psprite" player.psprites position;
  let psp = player.psprites.(position) in
  if state_index = 0 then (
    psp.ps_state <- 0;
    psp.ps_state_name <- "S_NULL";
    psp.ps_tics <- -1)
  else
    let state = Mobj_info.state state_index in
    psp.ps_state <- state_index;
    psp.ps_state_name <- state.state_name;
    psp.ps_sprite <- state.sprite;
    psp.ps_frame <- state.frame;
    psp.ps_tics <- state.tics;
    run_psprite_action level player psp state;
    if psp.ps_state <> 0 && psp.ps_tics = 0 then
      set_psprite level player position (Mobj_info.state psp.ps_state).nextstate

and bring_up_weapon level (player : player_state) =
  if player.pendingweapon = wp_nochange then
    player.pendingweapon <- player.readyweapon;
  if player.pendingweapon = wp_chainsaw then
    start_named_sound level (SoundOriginMobj player.mobj_index) "sfx_sawup";
  let newstate = weapon_upstate.(player.pendingweapon) in
  player.pendingweapon <- wp_nochange;
  player.psprites.(ps_weapon).sy <- weaponbottom;
  set_psprite level player ps_weapon newstate

and lower_weapon level (player : player_state) (psp : psprite) =
  psp.sy <- psp.sy + lowerspeed;
  if psp.sy >= weaponbottom then
    if player.dead then (
      psp.sy <- weaponbottom;
      ())
    else if player.health <= 0 then set_psprite level player ps_weapon 0
    else (
      player.readyweapon <- player.pendingweapon;
      bring_up_weapon level player)

and raise_weapon level (player : player_state) (psp : psprite) =
  psp.sy <- psp.sy - raisespeed;
  if psp.sy <= weapontop then (
    psp.sy <- weapontop;
    set_psprite level player ps_weapon weapon_readystate.(player.readyweapon))

and fire_weapon level (player : player_state) =
  if check_player_ammo level player then (
    let player_mobj = level.setup.mobjs.(player.mobj_index) in
    ignore (!set_mobj_state_hook level player_mobj 154);
    set_psprite level player ps_weapon weapon_atkstate.(player.readyweapon);
    !noise_alert_hook level ~target_index:player.mobj_index ~emitter_index:player.mobj_index)

and player_bullet_slope level player_mobj =
  let slope, target =
    !aim_line_attack_hook level player_mobj player_mobj.angle missile_range
  in
  match target with
  | Some _ -> slope
  | None ->
      let slope, target =
        !aim_line_attack_hook level player_mobj
          (player_mobj.angle + (1 lsl 26))
          missile_range
      in
      (match target with
      | Some _ -> slope
      | None ->
          let slope, _ =
            !aim_line_attack_hook level player_mobj
              (player_mobj.angle - (1 lsl 26))
              missile_range
          in
          slope)

and player_gunshot level player_mobj ~slope ~accurate =
  let damage = 5 * ((Random.p_random level.setup.rng mod 3) + 1) in
  let angle =
    if accurate then player_mobj.angle
    else
      player_mobj.angle
      + ((Random.p_random level.setup.rng - Random.p_random level.setup.rng) lsl 18)
  in
  !line_attack_hook level player_mobj angle missile_range slope damage

and fire_pistol level player =
  let player_mobj = level.setup.mobjs.(player.mobj_index) in
  start_named_sound level (SoundOriginMobj player.mobj_index) "sfx_pistol";
  ignore (!set_mobj_state_hook level player_mobj 155);
  player.ammo.(weapon_ammo.(player.readyweapon)) <-
    player.ammo.(weapon_ammo.(player.readyweapon)) - 1;
  set_psprite level player ps_flash weapon_flashstate.(player.readyweapon);
  let slope = player_bullet_slope level player_mobj in
  player_gunshot level player_mobj ~slope ~accurate:(player.refire = 0)

and fire_shotgun level player =
  let player_mobj = level.setup.mobjs.(player.mobj_index) in
  start_named_sound level (SoundOriginMobj player.mobj_index) "sfx_shotgn";
  ignore (!set_mobj_state_hook level player_mobj 155);
  player.ammo.(weapon_ammo.(player.readyweapon)) <-
    player.ammo.(weapon_ammo.(player.readyweapon)) - 1;
  set_psprite level player ps_flash weapon_flashstate.(player.readyweapon);
  let slope = player_bullet_slope level player_mobj in
  for _ = 1 to 7 do
    player_gunshot level player_mobj ~slope ~accurate:false
  done

and fire_shotgun2 level player =
  let player_mobj = level.setup.mobjs.(player.mobj_index) in
  start_named_sound level (SoundOriginMobj player.mobj_index) "sfx_dshtgn";
  ignore (!set_mobj_state_hook level player_mobj 155);
  player.ammo.(weapon_ammo.(player.readyweapon)) <-
    player.ammo.(weapon_ammo.(player.readyweapon)) - 2;
  set_psprite level player ps_flash weapon_flashstate.(player.readyweapon);
  let slope = player_bullet_slope level player_mobj in
  for _ = 1 to 20 do
    let damage = 5 * ((Random.p_random level.setup.rng mod 3) + 1) in
    let angle =
      player_mobj.angle
      + ((Random.p_random level.setup.rng - Random.p_random level.setup.rng) lsl 19)
    in
    let pellet_slope =
      slope + ((Random.p_random level.setup.rng - Random.p_random level.setup.rng) lsl 5)
    in
    !line_attack_hook level player_mobj angle missile_range pellet_slope damage
  done

and fire_cgun level player psp =
  let player_mobj = level.setup.mobjs.(player.mobj_index) in
  start_named_sound level (SoundOriginMobj player.mobj_index) "sfx_pistol";
  if player.ammo.(weapon_ammo.(player.readyweapon)) <> 0 then (
    ignore (!set_mobj_state_hook level player_mobj 155);
    player.ammo.(weapon_ammo.(player.readyweapon)) <-
      player.ammo.(weapon_ammo.(player.readyweapon)) - 1;
    set_psprite level player ps_flash
      (weapon_flashstate.(player.readyweapon) + psp.ps_state - 52);
    let slope = player_bullet_slope level player_mobj in
    player_gunshot level player_mobj ~slope ~accurate:(player.refire = 0))

and spawn_player_missile level source type_name =
  let angle = ref source.angle in
  let slope, target =
    !aim_line_attack_hook level source !angle missile_range
  in
  let slope =
    match target with
    | Some _ -> slope
    | None ->
        angle := source.angle + (1 lsl 26);
        let slope, target = !aim_line_attack_hook level source !angle missile_range in
        (match target with
        | Some _ -> slope
        | None ->
            angle := source.angle - (1 lsl 26);
            let slope, target =
              !aim_line_attack_hook level source !angle missile_range
            in
            (match target with
            | Some _ -> slope
            | None ->
                angle := source.angle;
                0))
  in
  match mobj_info_by_name type_name with
  | None -> Doom_error.error "unknown player missile mobj type %s" type_name
  | Some info ->
      let missile =
        spawn_runtime_mobj level info source.x source.y
          (source.z + (32 * Fixed.fracunit))
          ~angle:!angle ~target:(Some source.index)
      in
      if missile.info.seesound <> 0 then
        start_sound level (SoundOriginMobj missile.index) missile.info.seesound;
      missile.momx <- Fixed.mul missile.info.speed (Tables.fine_cosine !angle);
      missile.momy <- Fixed.mul missile.info.speed (Tables.fine_sine !angle);
      missile.momz <- Fixed.mul missile.info.speed slope;
      missile.tics <- missile.tics - (Random.p_random level.setup.rng land 3);
      if missile.tics < 1 then missile.tics <- 1;
      missile.x <- missile.x + (missile.momx asr 1);
      missile.y <- missile.y + (missile.momy asr 1);
      missile.z <- missile.z + (missile.momz asr 1);
      !check_missile_spawn_hook level missile;
      missile

and fire_missile level player =
  let player_mobj = level.setup.mobjs.(player.mobj_index) in
  player.ammo.(weapon_ammo.(player.readyweapon)) <-
    player.ammo.(weapon_ammo.(player.readyweapon)) - 1;
  ignore (spawn_player_missile level player_mobj "MT_ROCKET")

and fire_plasma level player =
  let player_mobj = level.setup.mobjs.(player.mobj_index) in
  player.ammo.(weapon_ammo.(player.readyweapon)) <-
    player.ammo.(weapon_ammo.(player.readyweapon)) - 1;
  set_psprite level player ps_flash
    (weapon_flashstate.(player.readyweapon)
    + (Random.p_random level.setup.rng land 1));
  ignore (spawn_player_missile level player_mobj "MT_PLASMA")

and fire_bfg level player =
  let player_mobj = level.setup.mobjs.(player.mobj_index) in
  player.ammo.(weapon_ammo.(player.readyweapon)) <-
    player.ammo.(weapon_ammo.(player.readyweapon)) - bfgcells;
  ignore (spawn_player_missile level player_mobj "MT_BFG")

and gun_flash level player =
  let player_mobj = level.setup.mobjs.(player.mobj_index) in
  ignore (!set_mobj_state_hook level player_mobj 155);
  set_psprite level player ps_flash weapon_flashstate.(player.readyweapon)

and bfg_sound level player =
  start_named_sound level (SoundOriginMobj player.mobj_index) "sfx_bfg"

and punch level player =
  let player_mobj = level.setup.mobjs.(player.mobj_index) in
  let damage = ((Random.p_random level.setup.rng mod 10) + 1) lsl 1 in
  let damage =
    if player.powers.(pw_strength) <> 0 then damage * 10 else damage
  in
  let angle =
    player_mobj.angle
    + ((Random.p_random level.setup.rng - Random.p_random level.setup.rng) lsl 18)
  in
  let slope, target = !aim_line_attack_hook level player_mobj angle melee_range in
  !line_attack_hook level player_mobj angle melee_range slope damage;
  match target with
  | None -> ()
  | Some target_index ->
      let target = level.setup.mobjs.(target_index) in
      start_named_sound level (SoundOriginMobj player.mobj_index) "sfx_punch";
      player_mobj.angle <-
        Tables.point_to_angle2 player_mobj.x player_mobj.y target.x target.y

and saw level player =
  let player_mobj = level.setup.mobjs.(player.mobj_index) in
  let damage = 2 * ((Random.p_random level.setup.rng mod 10) + 1) in
  let angle =
    player_mobj.angle
    + ((Random.p_random level.setup.rng - Random.p_random level.setup.rng) lsl 18)
  in
  let slope, target =
    !aim_line_attack_hook level player_mobj angle (melee_range + Fixed.fracunit)
  in
  !line_attack_hook level player_mobj angle (melee_range + Fixed.fracunit) slope
    damage;
  match target with
  | None -> start_named_sound level (SoundOriginMobj player.mobj_index) "sfx_sawful"
  | Some target_index ->
      let target = level.setup.mobjs.(target_index) in
      start_named_sound level (SoundOriginMobj player.mobj_index) "sfx_sawhit";
      let exact =
        Tables.point_to_angle2 player_mobj.x player_mobj.y target.x target.y
      in
      let delta = angle_sub_unsigned exact player_mobj.angle in
      let step = ang90 / 20 in
      let bias = ang90 / 21 in
      if delta > ang180 then
        if delta < angle_max - step then
          player_mobj.angle <- angle_uint32 (exact + bias)
        else player_mobj.angle <- angle_uint32 (player_mobj.angle - step)
      else if delta > step then player_mobj.angle <- angle_uint32 (exact - bias)
      else player_mobj.angle <- angle_uint32 (player_mobj.angle + step);
      player_mobj.flags <- player_mobj.flags lor mf_justattacked

and weapon_ready level (player : player_state) (psp : psprite) =
  let player_mobj = level.setup.mobjs.(player.mobj_index) in
  if player_mobj.state = 154 || player_mobj.state = 155 then
    ignore (!set_mobj_state_hook level player_mobj 149);
  if player.readyweapon = wp_chainsaw && psp.ps_state = weapon_readystate.(wp_chainsaw)
  then start_named_sound level (SoundOriginMobj player.mobj_index) "sfx_sawidl";
  if player.pendingweapon <> wp_nochange || player.health <= 0 then
    set_psprite level player ps_weapon weapon_downstate.(player.readyweapon)
  else if player.attack_button then (
    if
      (not player.attackdown)
      || (player.readyweapon <> wp_missile && player.readyweapon <> wp_bfg)
    then (
      player.attackdown <- true;
      fire_weapon level player))
  else player.attackdown <- false

and refire_weapon level (player : player_state) =
  if player.attack_button && player.pendingweapon = wp_nochange && player.health > 0
  then (
    player.refire <- player.refire + 1;
    fire_weapon level player)
  else (
    player.refire <- 0;
    ignore (check_player_ammo level player))

and run_psprite_action level player psp (state : Mobj_info.state) =
  match state.action_name with
  | "A_WeaponReady" -> weapon_ready level player psp
  | "A_ReFire" -> refire_weapon level player
  | "A_FirePistol" -> fire_pistol level player
  | "A_FireShotgun" -> fire_shotgun level player
  | "A_FireShotgun2" -> fire_shotgun2 level player
  | "A_FireCGun" -> fire_cgun level player psp
  | "A_FireMissile" -> fire_missile level player
  | "A_FirePlasma" -> fire_plasma level player
  | "A_FireBFG" -> fire_bfg level player
  | "A_GunFlash" -> gun_flash level player
  | "A_BFGsound" -> bfg_sound level player
  | "A_Light0" -> player.extralight <- 0
  | "A_Light1" -> player.extralight <- 1
  | "A_Light2" -> player.extralight <- 2
  | "A_Punch" -> punch level player
  | "A_Saw" -> saw level player
  | "A_OpenShotgun2" ->
      start_named_sound level (SoundOriginMobj player.mobj_index) "sfx_dbopn"
  | "A_LoadShotgun2" ->
      start_named_sound level (SoundOriginMobj player.mobj_index) "sfx_dbload"
  | "A_CloseShotgun2" ->
      start_named_sound level (SoundOriginMobj player.mobj_index) "sfx_dbcls";
      refire_weapon level player
  | "A_Lower" -> lower_weapon level player psp
  | "A_Raise" -> raise_weapon level player psp
  | "A_CheckReload" -> ignore (check_player_ammo level player)
  | _ -> ()

let move_psprites level (player : player_state) =
  Array.iteri
    (fun position psp ->
      if psp.ps_state <> 0 && psp.ps_tics <> -1 then (
        psp.ps_tics <- psp.ps_tics - 1;
        if psp.ps_tics = 0 then
          set_psprite level player position (Mobj_info.state psp.ps_state).nextstate))
    player.psprites;
  player.psprites.(ps_flash).sx <- player.psprites.(ps_weapon).sx;
  player.psprites.(ps_flash).sy <- player.psprites.(ps_weapon).sy

let setup_psprites level (player : player_state) =
  Array.iter
    (fun psp ->
      psp.ps_state <- 0;
      psp.ps_state_name <- "S_NULL";
      psp.ps_sprite <- (Mobj_info.state 0).sprite;
      psp.ps_frame <- (Mobj_info.state 0).frame;
      psp.ps_tics <- -1)
    player.psprites;
  player.pendingweapon <- player.readyweapon;
  bring_up_weapon level player

let respawn_spot_open level player spawnpoint =
  let mobj = level.setup.mobjs.(player.mobj_index) in
  let x = spawnpoint.Map_data.x * Fixed.fracunit in
  let y = spawnpoint.Map_data.y * Fixed.fracunit in
  (!check_position_hook level mobj.index x y).ok

let spawn_respawn_fog level spawnpoint =
  match mobj_info_by_name "MT_TFOG" with
  | None -> Doom_error.error "G_CheckSpot: MT_TFOG not found"
  | Some fog_info ->
      let x = spawnpoint.Map_data.x * Fixed.fracunit in
      let y = spawnpoint.Map_data.y * Fixed.fracunit in
      let angle = ang45 * (spawnpoint.angle / 45) in
      let fog_x = x + Fixed.mul (20 * Fixed.fracunit) (Tables.fine_cosine angle) in
      let fog_y = y + Fixed.mul (20 * Fixed.fracunit) (Tables.fine_sine angle) in
      let subsector = point_in_subsector level.nodes level.subsectors x y in
      let sector =
        match level.subsectors.(subsector).sector with
        | Some sector -> sector
        | None -> Doom_error.error "subsector %d has no sector" subsector
      in
      let fog =
        spawn_runtime_mobj level fog_info fog_x fog_y
          level.sectors.(sector).floorheight
      in
      start_named_sound level (SoundOriginMobj fog.index) "sfx_telept"

let choose_deathmatch_reborn_spot level player =
  let selections = Array.length level.setup.deathmatchstarts in
  if selections < 4 then
    Doom_error.error "Only %i deathmatch spots, 4 required" selections;
  let rec try_random attempts =
    if attempts = 20 then None
    else
      let spot =
        level.setup.deathmatchstarts.(Random.p_random level.setup.rng mod selections)
      in
      if respawn_spot_open level player spot then Some spot
      else try_random (attempts + 1)
  in
  match try_random 0 with
  | Some spot -> spot
  | None -> (
      match level.setup.playerstarts.(0) with
      | Some spot -> spot
      | None -> level.setup.mobjs.(player.mobj_index).spawnpoint)

let player_number level player =
  let rec loop i =
    if i >= Array.length level.setup.players then 0
    else
      match level.setup.players.(i) with
      | Some p when p == player -> i
      | _ -> loop (i + 1)
  in
  loop 0

let choose_netgame_reborn_spot level player =
  let player_index = player_number level player in
  let own_start =
    if player_index < Array.length level.setup.playerstarts then
      level.setup.playerstarts.(player_index)
    else None
  in
  match own_start with
  | Some spot when respawn_spot_open level player spot -> spot
  | _ ->
      let fallback = ref own_start in
      let chosen = ref None in
      Array.iteri
        (fun i spot_opt ->
          match (!chosen, spot_opt) with
          | None, Some spot ->
              if !fallback = None then fallback := Some spot;
              if respawn_spot_open level player spot then chosen := Some spot
          | _ -> ())
        level.setup.playerstarts;
      (match !chosen with
      | Some spot -> spot
      | None -> (
          match !fallback with
          | Some spot -> spot
          | None -> level.setup.mobjs.(player.mobj_index).spawnpoint))

let player_translation_flags player_index =
  if player_index <= 0 then 0 else player_index lsl Mobj_info.mf_transshift

let queue_player_body level mobj_index =
  if level.setup.body_queue_slot >= body_queue_size then (
    match level.setup.body_queue.(level.setup.body_queue_slot mod body_queue_size) with
    | Some old_index -> remove_mobj level old_index
    | None -> ());
  level.setup.body_queue.(level.setup.body_queue_slot mod body_queue_size) <-
    Some mobj_index;
  level.setup.body_queue_slot <- level.setup.body_queue_slot + 1

let player_reborn level (player : player_state) =
  let killcount = player.killcount in
  let itemcount = player.itemcount in
  let secretcount = player.secretcount in
  let frags = Array.copy player.frags in
  let player_index = player_number level player in
  let old_mobj = level.setup.mobjs.(player.mobj_index) in
  let spawnpoint =
    if level.setup.deathmatch_mode <> 0 then choose_deathmatch_reborn_spot level player
    else choose_netgame_reborn_spot level player
  in
  let translation_flags = player_translation_flags player_index in
  player.health <- 100;
  player.armorpoints <- 0;
  player.armortype <- 0;
  Array.fill player.cards 0 (Array.length player.cards) false;
  Array.fill player.powers 0 (Array.length player.powers) 0;
  Array.fill player.weaponowned 0 (Array.length player.weaponowned) false;
  player.weaponowned.(wp_fist) <- true;
  player.weaponowned.(wp_pistol) <- true;
  Array.fill player.ammo 0 (Array.length player.ammo) 0;
  player.ammo.(am_clip) <- initial_ammo.(am_clip);
  Array.blit maxammo 0 player.maxammo 0 (Array.length player.maxammo);
  player.backpack <- false;
  player.itemcount <- itemcount;
  player.killcount <- killcount;
  player.secretcount <- secretcount;
  Array.blit frags 0 player.frags 0 (Array.length player.frags);
  player.bonuscount <- 0;
  player.damagecount <- 0;
  player.message <- None;
  player.extralight <- 0;
  player.fixedcolormap <- 0;
  player.viewheight <- viewheight;
  player.deltaviewheight <- 0;
  player.bob <- 0;
  player.attacker <- None;
  player.dead <- false;
  player.reborn <- false;
  player.godmode <- false;
  player.noclip <- false;
  player.nomomentum <- false;
  player.droppedweapon <- None;
  player.readyweapon <- wp_pistol;
  player.pendingweapon <- wp_pistol;
  player.cmd_forwardmove <- 0;
  player.cmd_sidemove <- 0;
  player.cmd_angleturn <- 0;
  player.cmd_buttons <- 0;
  player.attack_button <- false;
  player.attackdown <- true;
  player.usedown <- true;
  player.refire <- 0;
  queue_player_body level old_mobj.index;
  spawn_respawn_fog level spawnpoint;
  let player_spawnpoint = { spawnpoint with Map_data.type_ = player_index + 1 } in
  let spawn_x = player_spawnpoint.Map_data.x * Fixed.fracunit in
  let spawn_y = player_spawnpoint.y * Fixed.fracunit in
  let subsector = point_in_subsector level.nodes level.subsectors spawn_x spawn_y in
  let sector =
    match level.subsectors.(subsector).sector with
    | Some sector -> sector
    | None -> Doom_error.error "subsector %d has no sector" subsector
  in
  let mobj =
    spawn_runtime_mobj level ~angle:(ang45 * (player_spawnpoint.angle / 45))
      ~spawnpoint:player_spawnpoint Mobj_info.table.(0) spawn_x spawn_y
      level.sectors.(sector).floorheight
  in
  player.mobj_index <- mobj.index;
  mobj.health <- player.health;
  mobj.flags <- mobj.info.flags lor translation_flags;
  mobj.momx <- 0;
  mobj.momy <- 0;
  mobj.momz <- 0;
  mobj.reactiontime <- 0;
  mobj.threshold <- 0;
  mobj.target <- None;
  mobj.tracer <- None;
  mobj.movedir <- di_nodir;
  mobj.movecount <- 0;
  mobj.removed <- false;
  if level.setup.deathmatch_mode <> 0 then
    Array.fill player.cards 0 (Array.length player.cards) true;
  mobj.z <- mobj.floorz;
  player.viewz <- mobj.z + player.viewheight;
  setup_psprites level player

let player_finish_level level (player : player_state) =
  Array.fill player.powers 0 (Array.length player.powers) 0;
  Array.fill player.cards 0 (Array.length player.cards) false;
  let mobj = level.setup.mobjs.(player.mobj_index) in
  mobj.flags <- mobj.flags land lnot mf_shadow;
  player.extralight <- 0;
  player.fixedcolormap <- 0;
  player.damagecount <- 0;
  player.bonuscount <- 0;
  player.message <- None

let finish_players_for_exit level =
  Array.iter
    (function
      | Some player -> player_finish_level level player
      | None -> ())
    level.setup.players

let player_thrust level (player : player_state) angle move =
  let mobj = level.setup.mobjs.(player.mobj_index) in
  mobj.momx <- mobj.momx + Fixed.mul move (Tables.fine_cosine angle);
  mobj.momy <- mobj.momy + Fixed.mul move (Tables.fine_sine angle)

let calc_player_height level (player : player_state) ~onground =
  let mobj = level.setup.mobjs.(player.mobj_index) in
  player.bob <- Fixed.mul mobj.momx mobj.momx + Fixed.mul mobj.momy mobj.momy;
  player.bob <- player.bob asr 2;
  if player.bob > maxbob then player.bob <- maxbob;
  if player.nomomentum || not onground then
    player.viewz <- mobj.z + player.viewheight
  else (
    let bob_angle =
      ((Tables.fineangles / 20) * level.setup.gametic) lsl Tables.angletofine_shift
    in
    let bob = Fixed.mul (player.bob / 2) (Tables.fine_sine bob_angle) in
    if not player.dead then (
      player.viewheight <- player.viewheight + player.deltaviewheight;
      if player.viewheight > viewheight then (
        player.viewheight <- viewheight;
        player.deltaviewheight <- 0);
      if player.viewheight < viewheight / 2 then (
        player.viewheight <- viewheight / 2;
        if player.deltaviewheight <= 0 then player.deltaviewheight <- 1);
      if player.deltaviewheight <> 0 then (
        player.deltaviewheight <- player.deltaviewheight + (Fixed.fracunit / 4);
        if player.deltaviewheight = 0 then player.deltaviewheight <- 1));
    player.viewz <- mobj.z + player.viewheight + bob;
    if player.viewz > mobj.ceilingz - (4 * Fixed.fracunit) then
      player.viewz <- mobj.ceilingz - (4 * Fixed.fracunit))

let move_player level (player : player_state) =
  let mobj = level.setup.mobjs.(player.mobj_index) in
  mobj.angle <- mobj.angle + (player.cmd_angleturn lsl 16);
  let onground = mobj.z <= mobj.floorz in
  if player.cmd_forwardmove <> 0 && onground then
    player_thrust level player mobj.angle (player.cmd_forwardmove * 2048);
  if player.cmd_sidemove <> 0 && onground then
    player_thrust level player (mobj.angle - ang90) (player.cmd_sidemove * 2048);
  if
    (player.cmd_forwardmove <> 0 || player.cmd_sidemove <> 0)
    && mobj.state_name = "S_PLAY"
  then ignore (!set_mobj_state_hook level mobj 150);
  onground

let update_player_power_timers level (player : player_state) =
  let mobj = level.setup.mobjs.(player.mobj_index) in
  if player.powers.(pw_strength) <> 0 then
    player.powers.(pw_strength) <- player.powers.(pw_strength) + 1;
  if player.powers.(pw_invulnerability) <> 0 then
    player.powers.(pw_invulnerability) <- player.powers.(pw_invulnerability) - 1;
  if player.powers.(pw_invisibility) <> 0 then (
    player.powers.(pw_invisibility) <- player.powers.(pw_invisibility) - 1;
    if player.powers.(pw_invisibility) = 0 then
      mobj.flags <- mobj.flags land lnot mf_shadow);
  if player.powers.(pw_infrared) <> 0 then
    player.powers.(pw_infrared) <- player.powers.(pw_infrared) - 1;
  if player.powers.(pw_ironfeet) <> 0 then
    player.powers.(pw_ironfeet) <- player.powers.(pw_ironfeet) - 1;
  if player.damagecount <> 0 then player.damagecount <- player.damagecount - 1;
  if player.bonuscount <> 0 then player.bonuscount <- player.bonuscount - 1;
  if player.powers.(pw_invulnerability) <> 0 then
    if player.powers.(pw_invulnerability) > (4 * 32)
       || player.powers.(pw_invulnerability) land 8 <> 0
    then player.fixedcolormap <- inversecolormap
    else player.fixedcolormap <- 0
  else if player.powers.(pw_infrared) <> 0 then
    if player.powers.(pw_infrared) > (4 * 32)
       || player.powers.(pw_infrared) land 8 <> 0
    then player.fixedcolormap <- 1
    else player.fixedcolormap <- 0
  else player.fixedcolormap <- 0

let other_line_sector (line : line) sector_index =
  match (line.frontsector, line.backsector) with
  | Some front, Some back when front = sector_index -> Some back
  | Some front, Some back when back = sector_index -> Some front
  | _ -> None

let lowest_ceiling_surrounding level sector_index =
  let sector = level.sectors.(sector_index) in
  Array.fold_left
    (fun height line_index ->
      match other_line_sector level.lines.(line_index) sector_index with
      | None -> height
      | Some other -> min height level.sectors.(other).ceilingheight)
    max_int sector.line_indices

let highest_ceiling_surrounding level sector_index =
  let sector = level.sectors.(sector_index) in
  Array.fold_left
    (fun height line_index ->
      match other_line_sector level.lines.(line_index) sector_index with
      | None -> height
      | Some other -> max height level.sectors.(other).ceilingheight)
    min_int sector.line_indices
  |> fun height -> if height = min_int then sector.ceilingheight else height

let lowest_floor_surrounding level sector_index =
  let sector = level.sectors.(sector_index) in
  Array.fold_left
    (fun height line_index ->
      match other_line_sector level.lines.(line_index) sector_index with
      | None -> height
      | Some other -> min height level.sectors.(other).floorheight)
    sector.floorheight sector.line_indices

let highest_floor_surrounding level sector_index =
  let sector = level.sectors.(sector_index) in
  Array.fold_left
    (fun height line_index ->
      match other_line_sector level.lines.(line_index) sector_index with
      | None -> height
      | Some other -> max height level.sectors.(other).floorheight)
    min_int sector.line_indices

let next_highest_floor level sector_index =
  let sector = level.sectors.(sector_index) in
  Array.fold_left
    (fun best line_index ->
      match other_line_sector level.lines.(line_index) sector_index with
      | None -> best
      | Some other ->
          let height = level.sectors.(other).floorheight in
          if height > sector.floorheight && height < best then height else best)
    max_int sector.line_indices
  |> fun height -> if height = max_int then sector.floorheight else height

let min_surrounding_light level sector_index start =
  let sector = level.sectors.(sector_index) in
  Array.fold_left
    (fun light line_index ->
      match other_line_sector level.lines.(line_index) sector_index with
      | None -> light
      | Some other -> min light level.sectors.(other).lightlevel)
    start sector.line_indices

let max_surrounding_light level sector_index start =
  let sector = level.sectors.(sector_index) in
  Array.fold_left
    (fun light line_index ->
      match other_line_sector level.lines.(line_index) sector_index with
      | None -> light
      | Some other -> max light level.sectors.(other).lightlevel)
    start sector.line_indices

let lower_and_change_target level sector_index destheight =
  let sector = level.sectors.(sector_index) in
  Array.fold_left
    (fun change line_index ->
      match change with
      | Some _ -> change
      | None -> (
          match other_line_sector level.lines.(line_index) sector_index with
          | Some other when level.sectors.(other).floorheight = destheight ->
              Some (level.sectors.(other).floorpic, level.sectors.(other).special)
          | _ -> None))
    None sector.line_indices

let raise_to_texture_amount level sector_index =
  let sector = level.sectors.(sector_index) in
  Array.fold_left
    (fun best line_index ->
      match other_line_sector level.lines.(line_index) sector_index with
      | None -> best
      | Some _ ->
          let front_side, back_side = level.lines.(line_index).sidenum in
          let consider best side_index =
            if side_index < 0 then best
            else
              match
                Texture_info.height_for_name level.texture_heights
                  level.sides.(side_index).bottomtexture
              with
              | None -> best
              | Some height -> (
                  match best with
                  | None -> Some height
                  | Some current -> Some (min current height))
          in
          consider (consider best front_side) back_side)
    None sector.line_indices

let door_active level sector_index =
  List.exists
    (fun door -> door.door_sector = sector_index)
    level.setup.door_thinkers

let floor_active level sector_index =
  List.exists
    (fun floor -> floor.floor_sector = sector_index)
    level.setup.floor_thinkers

let plat_active level sector_index =
  List.exists
    (fun plat -> plat.plat_sector = sector_index)
    level.setup.plat_thinkers

let plat_speed = Fixed.fracunit
let plat_wait = 35 * 3
let strobe_bright_time = 5
let fast_dark_time = 15
let slow_dark_time = 35
let glow_speed = 8

let reactivate_in_stasis_plat level tag =
  List.iter
    (fun plat ->
      if plat.plat_status = PlatInStasis
         && level.sectors.(plat.plat_sector).tag = tag
      then plat.plat_status <- plat.plat_oldstatus)
    level.setup.plat_thinkers

let stop_plat level tag =
  List.iter
    (fun plat ->
      if plat.plat_status <> PlatInStasis
         && level.sectors.(plat.plat_sector).tag = tag
      then (
        plat.plat_oldstatus <- plat.plat_status;
        plat.plat_status <- PlatInStasis))
    level.setup.plat_thinkers

let start_plat level line_index kind amount =
  let line = level.lines.(line_index) in
  if kind = PlatPerpetualRaiseKind then reactivate_in_stasis_plat level line.tag;
  level.sectors |> Array.to_list |> List.mapi (fun i s -> (i, s))
  |> List.iter (fun (sector_index, (sector : sector)) ->
         if sector.tag = line.tag && not (plat_active level sector_index) then (
           let low = ref sector.floorheight in
           let high = ref sector.floorheight in
           let speed = ref plat_speed in
           let wait = ref plat_wait in
           let status = ref PlatDown in
           (match kind with
           | PlatRaiseToNearestAndChangeKind ->
               speed := plat_speed / 2;
               Option.iter
                 (fun front ->
                   sector.floorpic <- level.sectors.(front).floorpic;
                   sector.special <- 0)
                 line.frontsector;
               high := next_highest_floor level sector_index;
               wait := 0;
               status := PlatUp;
               start_named_sound level (SoundOriginMobj (-1)) "sfx_stnmov"
           | PlatRaiseAndChangeKind ->
               speed := plat_speed / 2;
               Option.iter
                 (fun front -> sector.floorpic <- level.sectors.(front).floorpic)
                 line.frontsector;
               high := sector.floorheight + (amount * Fixed.fracunit);
               wait := 0;
               status := PlatUp;
               start_named_sound level (SoundOriginMobj (-1)) "sfx_stnmov"
           | PlatDownWaitUpStayKind | PlatBlazeDownWaitUpStayKind ->
               speed :=
                 (match kind with
                 | PlatDownWaitUpStayKind -> plat_speed * 4
                 | PlatBlazeDownWaitUpStayKind -> plat_speed * 8
                 | _ -> !speed);
               low := min (lowest_floor_surrounding level sector_index) sector.floorheight;
               high := sector.floorheight;
               wait := plat_wait;
               status := PlatDown;
               start_named_sound level (SoundOriginMobj (-1)) "sfx_pstart"
           | PlatPerpetualRaiseKind ->
               speed := plat_speed;
               low := min (lowest_floor_surrounding level sector_index) sector.floorheight;
               high := max (highest_floor_surrounding level sector_index) sector.floorheight;
               wait := plat_wait;
               status :=
                 if Random.p_random level.setup.rng land 1 = 0 then PlatUp else PlatDown;
               start_named_sound level (SoundOriginMobj (-1)) "sfx_pstart");
           level.setup.plat_thinkers <-
             {
               plat_sector = sector_index;
               plat_kind = kind;
               plat_speed = !speed;
               plat_low = !low;
               plat_high = !high;
               plat_wait = !wait;
               plat_count = 0;
               plat_status = !status;
               plat_oldstatus = !status;
               plat_crush = false;
             }
             :: level.setup.plat_thinkers))

let light_active level sector_index =
  List.exists
    (fun light -> light.light_sector = sector_index)
    level.setup.light_thinkers

let add_strobe_light level sector_index darktime in_sync =
  let sector = level.sectors.(sector_index) in
  let minlight =
    min_surrounding_light level sector_index sector.lightlevel
    |> fun light -> if light = sector.lightlevel then 0 else light
  in
  sector.special <- 0;
  level.setup.light_thinkers <-
    {
      light_sector = sector_index;
      light_kind = StrobeKind;
      light_darktime = darktime;
      light_brighttime = strobe_bright_time;
      light_maxlight = sector.lightlevel;
      light_minlight = minlight;
      light_direction = 0;
      light_count =
        (if in_sync then 1 else (Random.p_random level.setup.rng land 7) + 1);
    }
    :: level.setup.light_thinkers

let start_strobe_light level tag =
  Array.iteri
    (fun sector_index (sector : sector) ->
      if sector.tag = tag && not (light_active level sector_index) then
        add_strobe_light level sector_index slow_dark_time false)
    level.sectors

let add_light_flash level sector_index =
  let sector = level.sectors.(sector_index) in
  sector.special <- 0;
  level.setup.light_thinkers <-
    {
      light_sector = sector_index;
      light_kind = LightFlashKind;
      light_darktime = 7;
      light_brighttime = 64;
      light_maxlight = sector.lightlevel;
      light_minlight = min_surrounding_light level sector_index sector.lightlevel;
      light_direction = 0;
      light_count = (Random.p_random level.setup.rng land 64) + 1;
    }
    :: level.setup.light_thinkers

let add_fire_flicker level sector_index =
  let sector = level.sectors.(sector_index) in
  sector.special <- 0;
  level.setup.light_thinkers <-
    {
      light_sector = sector_index;
      light_kind = FireFlickerKind;
      light_darktime = 0;
      light_brighttime = 0;
      light_maxlight = sector.lightlevel;
      light_minlight =
        min_surrounding_light level sector_index sector.lightlevel + 16;
      light_direction = 0;
      light_count = 4;
    }
    :: level.setup.light_thinkers

let add_glowing_light level sector_index =
  let sector = level.sectors.(sector_index) in
  sector.special <- 0;
  level.setup.light_thinkers <-
    {
      light_sector = sector_index;
      light_kind = GlowKind;
      light_darktime = 0;
      light_brighttime = 0;
      light_maxlight = sector.lightlevel;
      light_minlight = min_surrounding_light level sector_index sector.lightlevel;
      light_direction = -1;
      light_count = 0;
    }
    :: level.setup.light_thinkers

let turn_tag_lights_off level tag =
  Array.iteri
    (fun sector_index (sector : sector) ->
      if sector.tag = tag then
        sector.lightlevel <-
          min_surrounding_light level sector_index sector.lightlevel)
    level.sectors

let turn_tag_lights_on level tag bright =
  Array.iteri
    (fun sector_index (sector : sector) ->
      if sector.tag = tag then
        sector.lightlevel <-
          (if bright = 0 then max_surrounding_light level sector_index 0
           else bright))
    level.sectors

let ceiling_active level sector_index =
  List.exists
    (fun ceiling -> ceiling.ceiling_sector = sector_index)
    level.setup.ceiling_thinkers

let ceiling_speed = Fixed.fracunit

let reactivate_in_stasis_ceiling level tag =
  List.iter
    (fun ceiling ->
      if ceiling.ceiling_direction = 0
         && level.sectors.(ceiling.ceiling_sector).tag = tag
      then ceiling.ceiling_direction <- ceiling.ceiling_olddirection)
    level.setup.ceiling_thinkers

let stop_ceiling_crush level tag =
  let stopped = ref false in
  List.iter
    (fun ceiling ->
      if ceiling.ceiling_direction <> 0
         && level.sectors.(ceiling.ceiling_sector).tag = tag
      then (
        ceiling.ceiling_olddirection <- ceiling.ceiling_direction;
        ceiling.ceiling_direction <- 0;
        stopped := true))
    level.setup.ceiling_thinkers;
  !stopped

let start_ceiling_mover level tag kind =
  (match kind with
  | CeilingFastCrushAndRaiseKind | CeilingSilentCrushAndRaiseKind
  | CeilingCrushAndRaiseKind ->
      reactivate_in_stasis_ceiling level tag
  | CeilingLowerToFloorKind | CeilingRaiseToHighestKind
  | CeilingLowerAndCrushKind ->
      ());
  level.sectors |> Array.to_list |> List.mapi (fun i s -> (i, s))
  |> List.iter (fun (sector_index, (sector : sector)) ->
         if sector.tag = tag && not (ceiling_active level sector_index) then
           let bottomheight, topheight, direction, speed, crush =
             match kind with
             | CeilingLowerToFloorKind ->
                 (sector.floorheight, sector.ceilingheight, -1, ceiling_speed, false)
             | CeilingRaiseToHighestKind ->
                 ( sector.floorheight,
                   highest_ceiling_surrounding level sector_index,
                   1,
                   ceiling_speed,
                   false )
             | CeilingLowerAndCrushKind ->
                 ( sector.floorheight + (8 * Fixed.fracunit),
                   sector.ceilingheight,
                   -1,
                   ceiling_speed,
                   true )
             | CeilingCrushAndRaiseKind | CeilingSilentCrushAndRaiseKind ->
                 ( sector.floorheight + (8 * Fixed.fracunit),
                   sector.ceilingheight,
                   -1,
                   ceiling_speed,
                   true )
             | CeilingFastCrushAndRaiseKind ->
                 ( sector.floorheight + (8 * Fixed.fracunit),
                   sector.ceilingheight,
                   -1,
                   ceiling_speed * 2,
                   true )
           in
           if direction = 1 && topheight <> sector.ceilingheight
              || direction = -1 && bottomheight <> sector.ceilingheight
           then
             level.setup.ceiling_thinkers <-
               {
                 ceiling_sector = sector_index;
                 ceiling_kind = kind;
                 ceiling_bottomheight = bottomheight;
                 ceiling_topheight = topheight;
                 ceiling_speed = speed;
                 ceiling_direction = direction;
                 ceiling_olddirection = direction;
                 ceiling_crush = crush;
               }
               :: level.setup.ceiling_thinkers)

let start_floor_mover level tag kind =
  level.sectors |> Array.to_list |> List.mapi (fun i s -> (i, s))
  |> List.iter (fun (sector_index, (sector : sector)) ->
         if sector.tag = tag && not (floor_active level sector_index) then
           let destheight, direction =
             match kind with
             | FloorLowerKind ->
                 (highest_floor_surrounding level sector_index, -1)
             | FloorLowerAndChangeKind ->
                 (lowest_floor_surrounding level sector_index, -1)
             | FloorLowerToLowestKind ->
                 (lowest_floor_surrounding level sector_index, -1)
             | FloorTurboLowerKind ->
                 let dest = highest_floor_surrounding level sector_index in
                 let dest =
                   if dest <> sector.floorheight then dest + (8 * Fixed.fracunit)
                   else dest
                 in
                 (dest, -1)
             | FloorRaiseKind ->
                 let dest =
                   min
                     (lowest_ceiling_surrounding level sector_index)
                     sector.ceilingheight
                 in
                 (dest, 1)
             | FloorRaiseCrushKind ->
                 let dest =
                   min
                     (lowest_ceiling_surrounding level sector_index)
                     sector.ceilingheight
                   - (8 * Fixed.fracunit)
                 in
                 (dest, 1)
             | FloorRaiseToNearestKind | FloorRaiseTurboKind ->
                 (next_highest_floor level sector_index, 1)
             | FloorRaiseBy24Kind ->
                 (sector.floorheight + (24 * Fixed.fracunit), 1)
             | FloorRaiseBy24AndChangeKind ->
                 (sector.floorheight + (24 * Fixed.fracunit), 1)
             | FloorRaiseBy512Kind ->
                 (sector.floorheight + (512 * Fixed.fracunit), 1)
             | FloorRaiseToTextureKind ->
                 let amount =
                   match raise_to_texture_amount level sector_index with
                   | Some height -> height
                   | None -> placeholder_texture_height
                 in
                 (sector.floorheight + amount, 1)
             | FloorBuildStairKind | FloorDonutRaiseKind -> (sector.floorheight, 1)
           in
           let floor_change =
             match kind with
             | FloorLowerAndChangeKind ->
                 lower_and_change_target level sector_index destheight
             | FloorRaiseBy24AndChangeKind -> (
                 match level.lines |> Array.to_list |> List.find_opt (fun line -> line.tag = tag) with
                 | Some line -> (
                     match line.frontsector with
                     | Some front ->
                         Some (level.sectors.(front).floorpic, level.sectors.(front).special)
                     | None -> None)
                 | None -> None)
             | _ -> None
           in
           Option.iter
             (fun (floorpic, special) ->
               if kind = FloorRaiseBy24AndChangeKind then (
                 sector.floorpic <- floorpic;
                 sector.special <- special))
             floor_change;
           if destheight <> sector.floorheight then
             level.setup.floor_thinkers <-
               {
                 floor_sector = sector_index;
                 floor_kind = kind;
                 floor_destheight = destheight;
                 floor_speed =
                   (match kind with
                   | FloorTurboLowerKind -> floor_speed * 4
                   | FloorRaiseTurboKind -> floor_speed * 4
                   | FloorLowerKind | FloorLowerAndChangeKind
                   | FloorLowerToLowestKind | FloorRaiseKind
                   | FloorRaiseCrushKind | FloorRaiseToNearestKind | FloorRaiseBy24Kind
                   | FloorRaiseBy24AndChangeKind
                   | FloorRaiseBy512Kind | FloorRaiseToTextureKind
                   | FloorBuildStairKind | FloorDonutRaiseKind ->
                       floor_speed);
                 floor_direction = direction;
                 floor_crush =
                   (match kind with FloorRaiseCrushKind -> true | _ -> false);
                 floor_change;
               }
               :: level.setup.floor_thinkers)

let add_floor_thinker level sector_index kind destheight speed direction crush change =
  level.setup.floor_thinkers <-
    {
      floor_sector = sector_index;
      floor_kind = kind;
      floor_destheight = destheight;
      floor_speed = speed;
      floor_direction = direction;
      floor_crush = crush;
      floor_change = change;
    }
    :: level.setup.floor_thinkers

let start_build_stairs level tag turbo =
  let stairsize = (if turbo then 16 else 8) * Fixed.fracunit in
  let speed = if turbo then floor_speed * 4 else floor_speed / 4 in
  Array.iteri
    (fun sector_index (sector : sector) ->
      if sector.tag = tag && not (floor_active level sector_index) then (
        let texture = sector.floorpic in
        let rec build current_index height =
          let current = level.sectors.(current_index) in
          add_floor_thinker level current_index FloorBuildStairKind height speed 1 false None;
          let next =
            Array.fold_left
              (fun found line_index ->
                match found with
                | Some _ -> found
                | None -> (
                    let line = level.lines.(line_index) in
                    match (line.frontsector, line.backsector) with
                    | Some front, Some back
                      when front = current_index
                           && level.sectors.(back).floorpic = texture ->
                        Some back
                    | _ -> None))
              None current.line_indices
          in
          match next with
          | Some next_index ->
              let next_height = height + stairsize in
              if not (floor_active level next_index) then
                build next_index next_height
          | None -> ()
        in
        build sector_index (sector.floorheight + stairsize)))
    level.sectors

let start_donut level tag =
  Array.iteri
    (fun s1_index (s1 : sector) ->
      if s1.tag = tag && not (floor_active level s1_index)
         && Array.length s1.line_indices > 0
      then
        match other_line_sector level.lines.(s1.line_indices.(0)) s1_index with
        | None -> ()
        | Some s2_index ->
            let s2 = level.sectors.(s2_index) in
            let model =
              Array.fold_left
                (fun found line_index ->
                  match found with
                  | Some _ -> found
                  | None -> (
                      let line = level.lines.(line_index) in
                      match line.backsector with
                      | Some back when back <> s1_index -> Some back
                      | _ -> None))
                None s2.line_indices
            in
            (match model with
            | None -> ()
            | Some s3_index ->
                let s3 = level.sectors.(s3_index) in
                if not (floor_active level s2_index) then
                  add_floor_thinker level s2_index FloorDonutRaiseKind
                    s3.floorheight (floor_speed / 2) 1 false
                    (Some (s3.floorpic, 0));
                add_floor_thinker level s1_index FloorLowerKind s3.floorheight
                  (floor_speed / 2) (-1) false None))
    level.sectors

let do_teleport level line_index side mobj_index =
  let line = level.lines.(line_index) in
  let thing = level.setup.mobjs.(mobj_index) in
  if thing.flags land mf_missile <> 0 || side then false
  else
    let destination =
      Array.find_opt
        (fun mobj ->
          (not mobj.removed)
          && mobj.info.name = "MT_TELEPORTMAN"
          && level.sectors.(mobj.sector).tag = line.tag)
        level.setup.mobjs
    in
    match destination with
    | None -> false
    | Some dest ->
        let oldx = thing.x in
        let oldy = thing.y in
        let oldz = thing.z in
        let moved, _ = !teleport_move_hook level mobj_index dest.x dest.y in
        if not moved then false
        else (
          thing.z <- thing.floorz;
          Option.iter
            (fun player -> player.viewz <- thing.z + player.viewheight)
            (player_for_mobj level thing);
          let fog_info =
            match mobj_info_by_name "MT_TFOG" with
            | Some info -> info
            | None -> Doom_error.error "EV_Teleport: MT_TFOG not found"
          in
          let source_fog = spawn_runtime_mobj level fog_info oldx oldy oldz in
          start_named_sound level (SoundOriginMobj source_fog.index) "sfx_telept";
          let fog_x =
            dest.x + Fixed.mul (20 * Fixed.fracunit) (Tables.fine_cosine dest.angle)
          in
          let fog_y =
            dest.y + Fixed.mul (20 * Fixed.fracunit) (Tables.fine_sine dest.angle)
          in
          let dest_fog = spawn_runtime_mobj level fog_info fog_x fog_y thing.z in
          start_named_sound level (SoundOriginMobj dest_fog.index) "sfx_telept";
          Option.iter
            (fun _player -> thing.reactiontime <- 18)
            (player_for_mobj level thing);
          thing.angle <- dest.angle;
          thing.momx <- 0;
          thing.momy <- 0;
          thing.momz <- 0;
          true)

let start_vertical_door level ?line_index tag kind =
  let sectors =
    if tag <> 0 then
      level.sectors |> Array.to_list |> List.mapi (fun i s -> (i, s))
      |> List.filter_map (fun (i, (sector : sector)) ->
             if sector.tag = tag then Some i else None)
    else
      match line_index with
      | Some line_index -> (
          match level.lines.(line_index).backsector with
          | Some sector -> [ sector ]
          | None -> [])
      | None -> []
  in
  List.iter
    (fun sector_index ->
      if not (door_active level sector_index) then
        let sector = level.sectors.(sector_index) in
        let topheight =
          match kind with
          | DoorCloseThenOpenKind -> sector.ceilingheight
          | DoorOpenStay | DoorRaiseThenClose | DoorCloseStay
          | DoorRaiseIn5MinsKind | DoorBlazeOpenStay | DoorBlazeRaiseThenClose
          | DoorBlazeCloseStay ->
              lowest_ceiling_surrounding level sector_index - (4 * Fixed.fracunit)
        in
        let speed =
          match kind with
          | DoorOpenStay | DoorRaiseThenClose | DoorCloseStay
          | DoorCloseThenOpenKind | DoorRaiseIn5MinsKind ->
              vdoor_speed
          | DoorBlazeOpenStay | DoorBlazeRaiseThenClose | DoorBlazeCloseStay ->
              vdoor_speed * 4
        in
        let direction =
          match kind with
          | DoorCloseStay | DoorCloseThenOpenKind | DoorBlazeCloseStay -> -1
          | DoorOpenStay | DoorRaiseThenClose | DoorRaiseIn5MinsKind
          | DoorBlazeOpenStay
          | DoorBlazeRaiseThenClose ->
              1
        in
        if direction = -1 || topheight <> sector.ceilingheight then (
          level.setup.door_thinkers <-
            {
              door_sector = sector_index;
              door_kind = kind;
              door_topheight = topheight;
              door_speed = speed;
              door_direction = direction;
              door_olddirection = direction;
              door_topwait = vdoor_wait;
              door_topcountdown = 0;
            }
            :: level.setup.door_thinkers;
          start_named_sound level (SoundOriginMobj (-1))
            (match kind with
            | DoorOpenStay | DoorRaiseThenClose ->
                "sfx_doropn"
            | DoorCloseStay | DoorCloseThenOpenKind -> "sfx_dorcls"
            | DoorRaiseIn5MinsKind -> "sfx_doropn"
            | DoorBlazeOpenStay | DoorBlazeRaiseThenClose -> "sfx_bdopn"
            | DoorBlazeCloseStay -> "sfx_bdcls")))
    sectors

let spawn_door_close_in_30 level sector_index =
  let sector = level.sectors.(sector_index) in
  if not (door_active level sector_index) then (
    sector.special <- 0;
    level.setup.door_thinkers <-
      {
        door_sector = sector_index;
        door_kind = DoorRaiseThenClose;
        door_topheight =
          lowest_ceiling_surrounding level sector_index - (4 * Fixed.fracunit);
        door_speed = vdoor_speed;
        door_direction = 0;
        door_olddirection = -1;
        door_topwait = vdoor_wait;
        door_topcountdown = 30 * 35;
      }
      :: level.setup.door_thinkers)

let spawn_door_raise_in_5_mins level sector_index =
  let sector = level.sectors.(sector_index) in
  if not (door_active level sector_index) then (
    sector.special <- 0;
    level.setup.door_thinkers <-
      {
        door_sector = sector_index;
        door_kind = DoorRaiseIn5MinsKind;
        door_topheight =
          lowest_ceiling_surrounding level sector_index - (4 * Fixed.fracunit);
        door_speed = vdoor_speed;
        door_direction = 2;
        door_olddirection = 1;
        door_topwait = vdoor_wait;
        door_topcountdown = 5 * 60 * 35;
      }
      :: level.setup.door_thinkers)

let player_in_special_sector level (player : player_state) =
  let mobj = level.setup.mobjs.(player.mobj_index) in
  let sector = level.sectors.(mobj.sector) in
  if mobj.z <> sector.floorheight then ()
  else
    match sector.special with
    | 0 -> ()
    | 5 ->
        if player.powers.(pw_ironfeet) = 0 && level.setup.gametic land 0x1f = 0
        then ignore (!damage_mobj_hook level mobj.index 10)
    | 7 ->
        if player.powers.(pw_ironfeet) = 0 && level.setup.gametic land 0x1f = 0
        then ignore (!damage_mobj_hook level mobj.index 5)
    | 4 | 16 ->
        if
          (player.powers.(pw_ironfeet) = 0
          || Random.p_random level.setup.rng < 5)
          && level.setup.gametic land 0x1f = 0
        then ignore (!damage_mobj_hook level mobj.index 20)
    | 9 ->
        player.secretcount <- player.secretcount + 1;
        sector.special <- 0
    | 11 ->
        player.godmode <- false;
        if level.setup.gametic land 0x1f = 0 then
          ignore (!damage_mobj_hook level mobj.index 20);
        if player.health <= 10 then (
          finish_players_for_exit level;
          level.setup.special_events <-
            ExitLevel { source = Some mobj.index } :: level.setup.special_events)
    | special ->
        Doom_error.error "P_PlayerInSpecialSector: unknown special %d" special

let start_button level line_index where texture =
  if
    not
      (List.exists
         (fun button -> button.button_timer <> 0 && button.button_line = line_index)
         level.setup.button_thinkers)
  then
    level.setup.button_thinkers <-
      { button_line = line_index; button_where = where; button_texture = texture; button_timer = button_time }
      :: level.setup.button_thinkers

let change_switch_texture level line_index special use_again =
  let line = level.lines.(line_index) in
  if not use_again then line.special <- 0;
  let front_side, _ = line.sidenum in
  if front_side >= 0 then
    let side = level.sides.(front_side) in
    let try_texture where get set =
      match switch_replacement (get side) with
      | None -> false
      | Some replacement ->
          let old = get side in
          set side replacement;
          if use_again then start_button level line_index where old;
          start_named_sound level SoundOriginGlobal
            (if special = 11 then "sfx_swtchx" else "sfx_swtchn");
          true
    in
    if
      not
        (try_texture ButtonTop
           (fun side -> side.toptexture)
           (fun side texture -> side.toptexture <- texture))
    then
      if
        not
          (try_texture ButtonMiddle
             (fun side -> side.midtexture)
             (fun side texture -> side.midtexture <- texture))
      then
        ignore
          (try_texture ButtonBottom
             (fun side -> side.bottomtexture)
             (fun side texture -> side.bottomtexture <- texture))

let record_line_special level line_index side source_index =
  let line = level.lines.(line_index) in
  let original_special = line.special in
  let source = Some source_index in
  let activated = ref true in
  let locked_door_allowed () =
    match lock_requirement_for_special line.special with
    | None -> true
    | Some (card, skull) -> (
        let source_mobj = level.setup.mobjs.(source_index) in
        match player_for_mobj level source_mobj with
        | None -> false
        | Some player ->
            if player_has_card_pair player card skull then true
            else (
              start_named_sound level SoundOriginGlobal "sfx_oof";
              false))
  in
  let if_unlocked f =
    if locked_door_allowed () then f () else activated := false
  in
  (match line.special with
  | 1 | 4 | 29 | 63 | 90 ->
      start_vertical_door level ~line_index line.tag DoorRaiseThenClose
  | 26 | 27 | 28 ->
      if_unlocked (fun () ->
          start_vertical_door level ~line_index line.tag DoorRaiseThenClose)
  | 2 | 31 | 46 | 61 | 86 | 103 ->
      start_vertical_door level ~line_index line.tag DoorOpenStay
  | 32 | 33 | 34 ->
      if_unlocked (fun () ->
          start_vertical_door level ~line_index line.tag DoorOpenStay)
  | 3 | 42 | 50 | 75 ->
      start_vertical_door level ~line_index line.tag DoorCloseStay
  | 16 | 76 ->
      start_vertical_door level ~line_index line.tag DoorCloseThenOpenKind
  | 105 | 108 | 111 | 114 | 117 ->
      start_vertical_door level ~line_index line.tag DoorBlazeRaiseThenClose
  | 106 | 109 | 112 | 115 | 118 ->
      start_vertical_door level ~line_index line.tag DoorBlazeOpenStay
  | 99 | 133 | 134 | 135 | 136 | 137 ->
      if_unlocked (fun () ->
          start_vertical_door level ~line_index line.tag DoorBlazeOpenStay)
  | 107 | 110 | 113 | 116 ->
      start_vertical_door level ~line_index line.tag DoorBlazeCloseStay
  | 14 | 67 ->
      start_plat level line_index PlatRaiseAndChangeKind 32
  | 15 | 66 ->
      start_plat level line_index PlatRaiseAndChangeKind 24
  | 20 | 22 | 47 | 68 | 95 ->
      start_plat level line_index PlatRaiseToNearestAndChangeKind 0
  | 21 | 10 | 62 | 88 ->
      start_plat level line_index PlatDownWaitUpStayKind 0
  | 53 | 87 ->
      start_plat level line_index PlatPerpetualRaiseKind 0
  | 54 | 89 ->
      stop_plat level line.tag
  | 120 | 121 | 122 | 123 ->
      start_plat level line_index PlatBlazeDownWaitUpStayKind 0
  | 12 | 80 ->
      turn_tag_lights_on level line.tag 0
  | 13 | 81 | 138 ->
      turn_tag_lights_on level line.tag 255
  | 35 | 79 | 139 ->
      turn_tag_lights_on level line.tag 35
  | 104 ->
      turn_tag_lights_off level line.tag
  | 17 ->
      start_strobe_light level line.tag
  | 39 | 97 ->
      if not (do_teleport level line_index side source_index) then
        activated := false
  | 125 | 126 ->
      if is_player level.setup.mobjs.(source_index) then activated := false
      else if not (do_teleport level line_index side source_index) then
        activated := false
  | 9 ->
      start_donut level line.tag
  | 7 | 8 ->
      start_build_stairs level line.tag false
  | 100 | 127 ->
      start_build_stairs level line.tag true
  | 19 | 45 | 83 | 102 ->
      start_floor_mover level line.tag FloorLowerKind
  | 37 | 84 ->
      start_floor_mover level line.tag FloorLowerAndChangeKind
  | 23 | 38 | 60 | 82 ->
      start_floor_mover level line.tag FloorLowerToLowestKind
  | 36 | 70 | 71 | 98 ->
      start_floor_mover level line.tag FloorTurboLowerKind
  | 5 | 24 | 64 | 91 | 101 ->
      start_floor_mover level line.tag FloorRaiseKind
  | 55 | 56 | 65 | 94 ->
      start_floor_mover level line.tag FloorRaiseCrushKind
  | 18 | 69 | 119 | 128 ->
      start_floor_mover level line.tag FloorRaiseToNearestKind
  | 129 | 130 | 131 | 132 ->
      start_floor_mover level line.tag FloorRaiseTurboKind
  | 58 | 92 ->
      start_floor_mover level line.tag FloorRaiseBy24Kind
  | 59 | 93 ->
      start_floor_mover level line.tag FloorRaiseBy24AndChangeKind
  | 140 ->
      start_floor_mover level line.tag FloorRaiseBy512Kind
  | 30 | 96 ->
      start_floor_mover level line.tag FloorRaiseToTextureKind
  | 6 | 77 ->
      start_ceiling_mover level line.tag CeilingFastCrushAndRaiseKind
  | 25 | 49 | 73 ->
      start_ceiling_mover level line.tag CeilingCrushAndRaiseKind
  | 40 ->
      start_ceiling_mover level line.tag CeilingRaiseToHighestKind;
      start_floor_mover level line.tag FloorLowerToLowestKind
  | 41 | 43 ->
      start_ceiling_mover level line.tag CeilingLowerToFloorKind
  | 44 | 72 ->
      start_ceiling_mover level line.tag CeilingLowerAndCrushKind
  | 57 | 74 ->
      ignore (stop_ceiling_crush level line.tag)
  | 141 ->
      start_ceiling_mover level line.tag CeilingSilentCrushAndRaiseKind
  | _ -> ());
  let event =
    match line.special with
    | 1 | 2 | 4 | 26 | 27 | 28 | 29 | 31 | 32 | 33 | 34 | 46 | 61 | 63 | 86
    | 90 | 103 ->
        DoorOpen { tag = line.tag; source }
    | 99 | 105 | 106 | 108 | 109 | 111 | 112 | 114 | 115 | 117 | 118 | 133
    | 134 | 135 | 136 | 137 ->
        DoorBlazeOpen { tag = line.tag; source }
    | 3 | 42 | 50 | 75 -> DoorClose { tag = line.tag; source }
    | 16 | 76 -> DoorCloseThenOpen { tag = line.tag; source }
    | 107 | 110 | 113 | 116 -> DoorBlazeClose { tag = line.tag; source }
    | 11 | 52 -> ExitLevel { source }
    | 51 | 124 -> SecretExitLevel { source }
    | 19 | 45 | 83 | 102 -> FloorLower { tag = line.tag; source }
    | 37 | 84 -> FloorLowerAndChange { tag = line.tag; source }
    | 23 | 38 | 60 | 82 -> FloorLowerToLowest { tag = line.tag; source }
    | 36 | 70 | 71 | 98 -> FloorTurboLower { tag = line.tag; source }
    | 5 | 24 | 64 | 91 | 101 -> FloorRaise { tag = line.tag; source }
    | 55 | 56 | 65 | 94 -> FloorRaiseCrush { tag = line.tag; source }
    | 18 | 69 | 119 | 128 -> FloorRaiseToNearest { tag = line.tag; source }
    | 129 | 130 | 131 | 132 -> FloorRaiseTurbo { tag = line.tag; source }
    | 58 | 92 -> FloorRaiseBy24 { tag = line.tag; source }
    | 59 | 93 -> FloorRaiseBy24AndChange { tag = line.tag; source }
    | 140 -> FloorRaiseBy512 { tag = line.tag; source }
    | 30 | 96 -> FloorRaiseToTexture { tag = line.tag; source }
    | 7 | 8 -> StairsBuild { tag = line.tag; step = 8; source }
    | 100 | 127 -> StairsBuild { tag = line.tag; step = 16; source }
    | 9 -> DonutChange { tag = line.tag; source }
    | 40 -> CeilingRaiseToHighest { tag = line.tag; source }
    | 41 | 43 -> CeilingLowerToFloor { tag = line.tag; source }
    | 44 | 72 -> CeilingLowerAndCrush { tag = line.tag; source }
    | 25 | 49 | 73 -> CeilingCrushAndRaise { tag = line.tag; source }
    | 6 | 77 -> CeilingFastCrushAndRaise { tag = line.tag; source }
    | 141 -> CeilingSilentCrushAndRaise { tag = line.tag; source }
    | 57 | 74 -> CeilingCrushStop { tag = line.tag; source }
    | 14 | 67 -> PlatRaiseAndChange { tag = line.tag; amount = 32; source }
    | 15 | 66 -> PlatRaiseAndChange { tag = line.tag; amount = 24; source }
    | 20 | 22 | 47 | 68 | 95 -> PlatRaiseToNearestAndChange { tag = line.tag; source }
    | 21 | 10 | 62 | 88 -> PlatDownWaitUpStay { tag = line.tag; source }
    | 53 | 87 -> PlatPerpetualRaise { tag = line.tag; source }
    | 54 | 89 -> PlatStop { tag = line.tag; source }
    | 120 | 121 | 122 | 123 -> PlatBlazeDownWaitUpStay { tag = line.tag; source }
    | 12 | 80 -> LightTurnOn { tag = line.tag; bright = 0; source }
    | 13 | 81 | 138 -> LightTurnOn { tag = line.tag; bright = 255; source }
    | 35 | 79 | 139 -> LightTurnOn { tag = line.tag; bright = 35; source }
    | 104 -> LightTurnOff { tag = line.tag; source }
    | 17 -> LightStartStrobing { tag = line.tag; source }
    | 39 | 97 | 125 | 126 -> Teleport { tag = line.tag; source }
    | special ->
        LineSpecialActivated
          {
            line_index;
            special;
            tag = line.tag;
            side = if side then 1 else 0;
            source;
          }
  in
  if !activated then (
    (match event with
    | ExitLevel _ | SecretExitLevel _ -> finish_players_for_exit level
    | _ -> ());
    level.setup.special_events <- event :: level.setup.special_events;
    change_switch_texture level line_index original_special
      (not (line_special_clears_after_activation original_special)))

let line_special_usable_by_mobj level source_index line_index =
  let line = level.lines.(line_index) in
  let source = level.setup.mobjs.(source_index) in
  line.special <> 0
  && (is_player source
      || (line.flags land Map_data.ml_secret = 0
         && List.mem line.special [ 1; 32; 33; 34 ]))

let use_special_line level source_index line_index side =
  let line = level.lines.(line_index) in
  if side && line.special <> 124 then false
  else if line.special = 0 then false
  else if not (line_special_usable_by_mobj level source_index line_index) then false
  else (
    record_line_special level line_index side source_index;
    true)

let use_blocked_special_lines level mobj_index special_lines =
  let mobj = level.setup.mobjs.(mobj_index) in
  let used =
    List.exists
      (fun line_index ->
        use_special_line level mobj_index line_index false)
      special_lines
  in
  if used then mobj.movedir <- di_nodir;
  used

let use_lines level (player : player_state) =
  let mobj = level.setup.mobjs.(player.mobj_index) in
  let x2 = mobj.x + Fixed.mul use_range (Tables.fine_cosine mobj.angle) in
  let y2 = mobj.y + Fixed.mul use_range (Tables.fine_sine mobj.angle) in
  let trav = function
    | ThingIntercept _ -> true
    | LineIntercept { line_index; _ } ->
        let line = level.lines.(line_index) in
        if line.special = 0 then
          let opening = line_opening level.sectors line in
          if opening.openrange <= 0 then (
            start_named_sound level (SoundOriginMobj mobj.index) "sfx_noway";
            false)
          else true
        else
          let side = point_on_line_side level.vertexes mobj.x mobj.y line in
          ignore (use_special_line level mobj.index line_index side);
          false
  in
  ignore (path_traverse level mobj.x mobj.y x2 y2 pt_addlines trav)

let shoot_special_line level shooter line_index =
  let line = level.lines.(line_index) in
  let player_shooter = is_player shooter in
  let allowed =
    player_shooter
    ||
    match line.special with
    | 46 -> true
    | _ -> false
  in
  if not allowed then false
  else
    match line.special with
    | 24 | 46 | 47 ->
        record_line_special level line_index false shooter.index;
        true
    | _ -> false

let player_think level (player : player_state) =
  let mobj = level.setup.mobjs.(player.mobj_index) in
  if player.noclip then mobj.flags <- mobj.flags lor mf_noclip
  else mobj.flags <- mobj.flags land lnot mf_noclip;
  if mobj.flags land mf_justattacked <> 0 then (
    player.cmd_angleturn <- 0;
    player.cmd_forwardmove <- 0xc800 / 512;
    player.cmd_sidemove <- 0;
    mobj.flags <- mobj.flags land lnot mf_justattacked);
  if player.dead then (
    move_psprites level player;
    if player.viewheight > 6 * Fixed.fracunit then
      player.viewheight <- player.viewheight - Fixed.fracunit;
    if player.viewheight < 6 * Fixed.fracunit then
      player.viewheight <- 6 * Fixed.fracunit;
    player.deltaviewheight <- 0;
    calc_player_height level player ~onground:(mobj.z <= mobj.floorz);
    (match player.attacker with
    | Some attacker_index
      when attacker_index >= 0
           && attacker_index < Array.length level.setup.mobjs
           && attacker_index <> mobj.index ->
        let attacker = level.setup.mobjs.(attacker_index) in
        let angle =
          Tables.point_to_angle2 mobj.x mobj.y attacker.x attacker.y
        in
        let delta = angle_sub_unsigned angle mobj.angle in
        let ang5 = ang90 / 18 in
        if delta < ang5 || delta > angle_uint32 (-ang5) then (
          mobj.angle <- angle;
          if player.damagecount <> 0 then
            player.damagecount <- player.damagecount - 1)
        else if delta < ang180 then mobj.angle <- angle_uint32 (mobj.angle + ang5)
        else mobj.angle <- angle_uint32 (mobj.angle - ang5)
    | _ ->
        if player.damagecount <> 0 then
          player.damagecount <- player.damagecount - 1);
    if player.cmd_buttons land bt_use <> 0 then player.reborn <- true)
  else (
    let onground =
      if mobj.reactiontime <> 0 then (
        mobj.reactiontime <- mobj.reactiontime - 1;
        mobj.z <= mobj.floorz)
      else move_player level player
    in
    calc_player_height level player ~onground;
    if level.sectors.(mobj.sector).special <> 0 then
      player_in_special_sector level player;
    if player.cmd_buttons land bt_special <> 0 then player.cmd_buttons <- 0;
    if player.cmd_buttons land bt_change <> 0 then (
      let newweapon =
        (player.cmd_buttons land bt_weaponmask) lsr bt_weaponshift
      in
      let newweapon =
        if
          newweapon = wp_fist && player.weaponowned.(wp_chainsaw)
          && not
               (player.readyweapon = wp_chainsaw
               && player.powers.(pw_strength) <> 0)
        then wp_chainsaw
        else if
          level.setup.commercial && newweapon = wp_shotgun
          && player.weaponowned.(wp_supershotgun)
          && player.readyweapon <> wp_supershotgun
        then wp_supershotgun
        else newweapon
      in
      if
        newweapon >= 0 && newweapon < numweapons
        && player.weaponowned.(newweapon)
        && newweapon <> player.readyweapon
        && ((newweapon <> wp_plasma && newweapon <> wp_bfg)
           || not level.setup.shareware)
      then player.pendingweapon <- newweapon);
    if player.cmd_buttons land bt_use <> 0 then (
      if not player.usedown then use_lines level player;
      player.usedown <- true)
    else player.usedown <- false;
    player.attack_button <- player.cmd_buttons land bt_attack <> 0;
    move_psprites level player;
    update_player_power_timers level player)

let scream_sound level (mobj : mobj) =
  let podth1 = sound_required "sfx_podth1" in
  let podth3 = sound_required "sfx_podth3" in
  let bgdth1 = sound_required "sfx_bgdth1" in
  let bgdth2 = sound_required "sfx_bgdth2" in
  let sound =
    if mobj.info.deathsound >= podth1 && mobj.info.deathsound <= podth3 then
      podth1 + (Random.p_random level.setup.rng mod 3)
    else if mobj.info.deathsound >= bgdth1 && mobj.info.deathsound <= bgdth2 then
      bgdth1 + (Random.p_random level.setup.rng mod 2)
    else mobj.info.deathsound
  in
  let origin =
    match mobj.info.name with
    | "MT_SPIDER" | "MT_CYBORG" -> SoundOriginGlobal
    | _ -> SoundOriginMobj mobj.index
  in
  start_sound level origin sound

let sight_sound level (mobj : mobj) =
  let posit1 = sound_required "sfx_posit1" in
  let posit3 = sound_required "sfx_posit3" in
  let bgsit1 = sound_required "sfx_bgsit1" in
  let bgsit2 = sound_required "sfx_bgsit2" in
  let sound =
    if mobj.info.seesound >= posit1 && mobj.info.seesound <= posit3 then
      posit1 + (Random.p_random level.setup.rng mod 3)
    else if mobj.info.seesound >= bgsit1 && mobj.info.seesound <= bgsit2 then
      bgsit1 + (Random.p_random level.setup.rng mod 2)
    else mobj.info.seesound
  in
  let origin =
    match mobj.info.name with
    | "MT_SPIDER" | "MT_CYBORG" -> SoundOriginGlobal
    | _ -> SoundOriginMobj mobj.index
  in
  start_sound level origin sound

let check_sight level (from_mobj : mobj) (to_mobj : mobj) =
  let numsectors = Array.length level.sectors in
  if from_mobj.sector < 0 || from_mobj.sector >= numsectors || to_mobj.sector < 0
     || to_mobj.sector >= numsectors
  then false
  else
    let pnum = from_mobj.sector * numsectors + to_mobj.sector in
    let bytenum = pnum lsr 3 in
    let bitnum = 1 lsl (pnum land 7) in
    if
      bytenum < Bytes.length level.rejectmatrix
      && Char.code (Bytes.get level.rejectmatrix bytenum) land bitnum <> 0
    then false
    else
      let sightzstart =
        from_mobj.z + from_mobj.height - (from_mobj.height asr 2)
      in
      let topslope = ref (to_mobj.z + to_mobj.height - sightzstart) in
      let bottomslope = ref (to_mobj.z - sightzstart) in
      let strace =
        {
          x = from_mobj.x;
          y = from_mobj.y;
          dx = to_mobj.x - from_mobj.x;
          dy = to_mobj.y - from_mobj.y;
        }
      in
      let checked_lines = Array.make (Array.length level.lines) false in
      let cross_subsector subsector_index =
        require_index "sight subsector" level.subsectors subsector_index;
        let subsector = level.subsectors.(subsector_index) in
        let rec loop offset remaining =
          if remaining = 0 then true
          else (
            require_index "sight seg" level.segs offset;
            let seg = level.segs.(offset) in
            require_index "sight linedef" level.lines seg.linedef;
            let line = level.lines.(seg.linedef) in
            if checked_lines.(seg.linedef) then loop (offset + 1) (remaining - 1)
            else (
              checked_lines.(seg.linedef) <- true;
              let v1 = level.vertexes.(line.v1) in
              let v2 = level.vertexes.(line.v2) in
              let s1 = divline_side v1.x v1.y strace in
              let s2 = divline_side v2.x v2.y strace in
              if s1 = s2 then loop (offset + 1) (remaining - 1)
              else
                let divl =
                  { x = v1.x; y = v1.y; dx = v2.x - v1.x; dy = v2.y - v1.y }
                in
                let s1 = divline_side strace.x strace.y divl in
                let s2 = divline_side to_mobj.x to_mobj.y divl in
                if s1 = s2 then loop (offset + 1) (remaining - 1)
                else if line.flags land Map_data.ml_twosided = 0 then false
                else
                  match (line.frontsector, line.backsector) with
                  | Some front_index, Some back_index ->
                      let front = level.sectors.(front_index) in
                      let back = level.sectors.(back_index) in
                      if
                        front.floorheight = back.floorheight
                        && front.ceilingheight = back.ceilingheight
                      then loop (offset + 1) (remaining - 1)
                      else
                        let opentop =
                          min front.ceilingheight back.ceilingheight
                        in
                        let openbottom =
                          max front.floorheight back.floorheight
                        in
                        if openbottom >= opentop then false
                        else
                          let frac = intercept_vector strace divl in
                          if front.floorheight <> back.floorheight then (
                            let slope =
                              Fixed.div (openbottom - sightzstart) frac
                            in
                            if slope > !bottomslope then bottomslope := slope);
                          if front.ceilingheight <> back.ceilingheight then (
                            let slope = Fixed.div (opentop - sightzstart) frac in
                            if slope < !topslope then topslope := slope);
                          !topslope > !bottomslope
                          && loop (offset + 1) (remaining - 1)
                  | _ -> false))
        in
        loop subsector.firstline subsector.numlines
      in
      let rec cross_bsp_node bspnum =
        if bspnum land Map_data.nf_subsector <> 0 then
          let subsector =
            if bspnum = -1 then 0 else bspnum land lnot Map_data.nf_subsector
          in
          cross_subsector subsector
        else (
          require_index "sight node" level.nodes bspnum;
          let node = level.nodes.(bspnum) in
          let node_divline =
            { x = node.x; y = node.y; dx = node.dx; dy = node.dy }
          in
          let side =
            match divline_side strace.x strace.y node_divline with
            | 2 -> 0
            | side -> side
          in
          let child0, child1 = node.children in
          let first = if side = 0 then child0 else child1 in
          let second = if side = 0 then child1 else child0 in
          cross_bsp_node first
          &&
          let end_side = divline_side to_mobj.x to_mobj.y node_divline in
          if side = end_side then true else cross_bsp_node second)
      in
      if Array.length level.nodes = 0 then cross_subsector 0
      else cross_bsp_node (Array.length level.nodes - 1)

let look_for_players ?(allaround = false) level (actor : mobj) =
  let stop = (actor.lastlook - 1) land 3 in
  let advance () = actor.lastlook <- (actor.lastlook + 1) land 3 in
  let player_visible player =
    let player_mobj = level.setup.mobjs.(player.mobj_index) in
    player.health > 0 && player_mobj.flags land mf_shootable <> 0
    && check_sight level actor player_mobj
    &&
    (allaround
    ||
    let angle =
      (Tables.point_to_angle2 actor.x actor.y player_mobj.x player_mobj.y
      - actor.angle)
      land 0xffffffff
    in
    angle <= ang90 || angle >= ang270
    || approx_distance (player_mobj.x - actor.x) (player_mobj.y - actor.y)
       <= melee_range)
  in
  let rec loop active_checked iterations =
    if iterations > maxplayers * (maxplayers + 1) then false
    else
      match level.setup.players.(actor.lastlook) with
      | None ->
          advance ();
          loop active_checked (iterations + 1)
      | Some player ->
          if active_checked = 2 || actor.lastlook = stop then false
          else if player_visible player then (
            actor.target <- Some player.mobj_index;
            true)
          else (
            advance ();
            loop (active_checked + 1) (iterations + 1))
  in
  loop 0 0

let actor_sees_target level (actor : mobj) target_index =
  let target = level.setup.mobjs.(target_index) in
  target.flags land mf_shootable <> 0
  && (actor.flags land mf_ambush = 0 || check_sight level actor target)

let chase_axis_dirs (actor : mobj) (target : mobj) =
  let deltax = target.x - actor.x in
  let deltay = target.y - actor.y in
  let xdir =
    if deltax > 10 * Fixed.fracunit then di_east
    else if deltax < -10 * Fixed.fracunit then di_west
    else di_nodir
  in
  let ydir =
    if deltay < -10 * Fixed.fracunit then di_south
    else if deltay > 10 * Fixed.fracunit then di_north
    else di_nodir
  in
  (deltax, deltay, xdir, ydir)

let can_chase_walk_direction level (actor : mobj) dir =
  if dir < 0 || dir >= 8 then false
  else
    let tryx = actor.x + Fixed.mul actor.info.speed xspeed.(dir) in
    let tryy = actor.y + Fixed.mul actor.info.speed yspeed.(dir) in
    let position = !check_position_hook level actor.index tryx tryy in
    if not position.ok then false
    else if
      List.exists
        (line_special_usable_by_mobj level actor.index)
        position.special_lines
    then true
    else
      position.ceilingz - position.floorz >= actor.height
      && (actor.flags land mf_teleport <> 0
          || position.ceilingz - actor.z >= actor.height)
      && (actor.flags land mf_teleport <> 0
          || position.floorz - actor.z <= 24 * Fixed.fracunit)
      && (actor.flags land (mf_dropoff lor mf_float) <> 0
          || position.floorz - position.dropoffz <= 24 * Fixed.fracunit)

let try_chase_dir level actor dir =
  actor.movedir <- dir;
  if can_chase_walk_direction level actor dir then (
    actor.movecount <- Random.p_random level.setup.rng land 15;
    true)
  else false

let new_chase_dir level (actor : mobj) (target : mobj) =
  let olddir = actor.movedir in
  let turnaround = opposite.(olddir) in
  let deltax, deltay, xdir, ydir = chase_axis_dirs actor target in
  let direct =
    if xdir <> di_nodir && ydir <> di_nodir then
      Some diags.(((if deltay < 0 then 1 else 0) lsl 1) + if deltax > 0 then 1 else 0)
    else None
  in
  match direct with
  | Some dir when dir <> turnaround && try_chase_dir level actor dir -> ()
  | _ ->
      let d1, d2 =
        if Random.p_random level.setup.rng > 200 || abs deltay > abs deltax then
          (ydir, xdir)
        else (xdir, ydir)
      in
      let d1 = if d1 = turnaround then di_nodir else d1 in
      let d2 = if d2 = turnaround then di_nodir else d2 in
      if d1 <> di_nodir && try_chase_dir level actor d1 then ()
      else if d2 <> di_nodir && try_chase_dir level actor d2 then ()
      else if olddir <> di_nodir && try_chase_dir level actor olddir then ()
      else
        let try_range dirs =
          List.exists
            (fun dir -> dir <> turnaround && try_chase_dir level actor dir)
            dirs
        in
        if
          (if Random.p_random level.setup.rng land 1 <> 0 then
             try_range [ di_east; di_northeast; di_north; di_northwest; di_west; di_southwest; di_south; di_southeast ]
           else
             try_range [ di_southeast; di_south; di_southwest; di_west; di_northwest; di_north; di_northeast; di_east ])
        then ()
        else if turnaround <> di_nodir && try_chase_dir level actor turnaround then ()
        else actor.movedir <- di_nodir

let apply_chase_momentum (actor : mobj) =
  if actor.movedir >= 0 && actor.movedir < 8 then (
    actor.momx <- Fixed.mul actor.info.speed xspeed.(actor.movedir);
    actor.momy <- Fixed.mul actor.info.speed yspeed.(actor.movedir))

let face_target level (actor : mobj) =
  match actor.target with
  | None -> ()
  | Some target_index ->
      let target = level.setup.mobjs.(target_index) in
      actor.flags <- actor.flags land lnot mf_ambush;
      actor.angle <- Tables.point_to_angle2 actor.x actor.y target.x target.y;
      if target.flags land mf_shadow <> 0 then
        actor.angle <-
          actor.angle
          + ((Random.p_random level.setup.rng - Random.p_random level.setup.rng)
            lsl 21)

let check_melee_range level (actor : mobj) =
  match actor.target with
  | None -> false
  | Some target_index ->
      let target = level.setup.mobjs.(target_index) in
      let dist = approx_distance (target.x - actor.x) (target.y - actor.y) in
      dist < melee_range - (20 * Fixed.fracunit) + target.info.radius
      && check_sight level actor target

let check_missile_range level (actor : mobj) =
  match actor.target with
  | None -> false
  | Some target_index ->
      let target = level.setup.mobjs.(target_index) in
      if not (check_sight level actor target) then false
      else if actor.flags land mf_justhit <> 0 then (
        actor.flags <- actor.flags land lnot mf_justhit;
        true)
      else if actor.reactiontime <> 0 then false
      else
        let dist =
          approx_distance (actor.x - target.x) (actor.y - target.y)
          - (64 * Fixed.fracunit)
        in
        let dist =
          if actor.info.meleestate = 0 then dist - (128 * Fixed.fracunit)
          else dist
        in
        let dist = dist asr Fixed.fracbits in
        let dist =
          match actor.info.name with
          | "MT_VILE" -> if dist > 14 * 64 then None else Some dist
          | "MT_UNDEAD" -> if dist < 196 then None else Some (dist asr 1)
          | "MT_CYBORG" | "MT_SPIDER" | "MT_SKULL" -> Some (dist asr 1)
          | _ -> Some dist
        in
        match dist with
        | None -> false
        | Some dist ->
          let dist = min 200 dist in
          let dist =
            if actor.info.name = "MT_CYBORG" && dist > 160 then 160 else dist
          in
          Random.p_random level.setup.rng >= dist

let spawn_missile level (source : mobj) (dest : mobj) type_name =
  match mobj_info_by_name type_name with
  | None -> Doom_error.error "unknown missile mobj type %s" type_name
  | Some info ->
      let z = source.z + (32 * Fixed.fracunit) in
      let missile =
        spawn_runtime_mobj level info source.x source.y z ~target:(Some source.index)
      in
      if missile.info.seesound <> 0 then
        start_sound level (SoundOriginMobj missile.index) missile.info.seesound;
      let angle = Tables.point_to_angle2 source.x source.y dest.x dest.y in
      let angle =
        if dest.flags land mf_shadow <> 0 then
          angle
          + ((Random.p_random level.setup.rng - Random.p_random level.setup.rng)
            lsl 20)
        else angle
      in
      missile.angle <- angle;
      missile.momx <- Fixed.mul missile.info.speed (Tables.fine_cosine angle);
      missile.momy <- Fixed.mul missile.info.speed (Tables.fine_sine angle);
      let dist = approx_distance (dest.x - source.x) (dest.y - source.y) in
      let dist = max 1 (dist / missile.info.speed) in
      missile.momz <- (dest.z - source.z) / dist;
      missile.tics <- missile.tics - (Random.p_random level.setup.rng land 3);
      if missile.tics < 1 then missile.tics <- 1;
      missile.x <- missile.x + (missile.momx asr 1);
      missile.y <- missile.y + (missile.momy asr 1);
      missile.z <- missile.z + (missile.momz asr 1);
      !check_missile_spawn_hook level missile;
      missile

let noise_alert level ~target_index ~emitter_index =
  require_index "noise target" level.setup.mobjs target_index;
  require_index "noise emitter" level.setup.mobjs emitter_index;
  let traversed = Array.make (Array.length level.sectors) max_int in
  let rec recursive_sound sector_index soundblocks =
    let traversal = soundblocks + 1 in
    if traversed.(sector_index) <= traversal then ()
    else (
      traversed.(sector_index) <- traversal;
      level.sectors.(sector_index).soundtarget <- Some target_index;
      Array.iter
        (fun line_index ->
          let line = level.lines.(line_index) in
          if line.flags land Map_data.ml_twosided <> 0 then
            match other_line_sector line sector_index with
            | None -> ()
            | Some other ->
                if (line_opening level.sectors line).openrange > 0 then
                  if line.flags land Map_data.ml_soundblock <> 0 then (
                    if soundblocks = 0 then recursive_sound other 1)
                  else recursive_sound other soundblocks)
        level.sectors.(sector_index).line_indices)
  in
  recursive_sound level.setup.mobjs.(emitter_index).sector 0

let () = noise_alert_hook := noise_alert

let rec set_mobj_state level (mobj : mobj) state_index =
  if state_index = 0 then (
    mobj.state <- 0;
    mobj.state_name <- "S_NULL";
    mobj.sprite <- (Mobj_info.state 0).sprite;
    mobj.frame <- (Mobj_info.state 0).frame;
    mobj.tics <- -1;
    remove_mobj level mobj.index;
    false)
  else
    let state = Mobj_info.state state_index in
    mobj.state <- state_index;
    mobj.state_name <- state.state_name;
    mobj.sprite <- state.sprite;
    mobj.frame <- state.frame;
    mobj.tics <- state.tics;
    run_mobj_action level mobj state;
    (* Zero-tic state chains advance exactly as P_SetMobjState does. *)
    if mobj.tics = 0 then set_mobj_state level mobj state.nextstate else true

and run_mobj_action level (mobj : mobj) (state : Mobj_info.state) =
  match state.action_name with
  | "A_Look" ->
      mobj.threshold <- 0;
      let saw_target =
        match level.sectors.(mobj.sector).soundtarget with
        | Some target_index ->
            let target = level.setup.mobjs.(target_index) in
            let saw =
              target.flags land mf_shootable <> 0
              && actor_sees_target level mobj target_index
            in
            if saw then mobj.target <- Some target_index;
            saw
        | None -> false
      in
      if saw_target || look_for_players level mobj then (
        sight_sound level mobj;
        if mobj.info.seestate <> 0 then
          ignore (set_mobj_state level mobj mobj.info.seestate))
  | "A_Chase" -> chase level mobj
  | "A_VileChase" -> vile_chase level mobj
  | "A_FaceTarget" -> face_target level mobj
  | "A_CPosRefire" -> refire level mobj 40
  | "A_SpidRefire" -> refire level mobj 10
  | "A_PosAttack" -> single_bullet_attack level mobj "sfx_pistol"
  | "A_CPosAttack" -> single_bullet_attack level mobj "sfx_shotgn"
  | "A_SPosAttack" -> shotgun_attack level mobj
  | "A_SkelWhoosh" -> skel_whoosh level mobj
  | "A_SkelFist" -> skel_fist level mobj
  | "A_SkelMissile" -> skel_missile level mobj
  | "A_Tracer" -> tracer_chase level mobj
  | "A_FatRaise" -> fat_raise level mobj
  | "A_FatAttack1" -> fat_attack1 level mobj
  | "A_FatAttack2" -> fat_attack2 level mobj
  | "A_FatAttack3" -> fat_attack3 level mobj
  | "A_SkullAttack" -> skull_attack level mobj
  | "A_PainAttack" -> pain_attack level mobj
  | "A_PainDie" -> pain_die level mobj
  | "A_Explode" -> radius_attack level mobj mobj.target 128
  | "A_KeenDie" -> keen_die level mobj
  | "A_BossDeath" -> boss_death level mobj
  | "A_BrainAwake" -> brain_awake level
  | "A_BrainPain" -> start_named_sound level SoundOriginGlobal "sfx_bospn"
  | "A_BrainScream" -> brain_scream level mobj
  | "A_BrainExplode" -> brain_explode level mobj
  | "A_BrainDie" ->
      finish_players_for_exit level;
      level.setup.special_events <-
        ExitLevel { source = Some mobj.index } :: level.setup.special_events
  | "A_BrainSpit" -> brain_spit level mobj
  | "A_BFGSpray" -> bfg_spray level mobj
  | "A_SpawnSound" -> spawn_sound level mobj
  | "A_SpawnFly" -> spawn_fly level mobj
  | "A_VileStart" -> start_named_sound level (SoundOriginMobj mobj.index) "sfx_vilatk"
  | "A_StartFire" -> start_fire level mobj
  | "A_FireCrackle" -> fire_crackle level mobj
  | "A_Fire" -> move_fire level mobj
  | "A_VileTarget" -> vile_target level mobj
  | "A_VileAttack" -> vile_attack level mobj
  | "A_SargAttack" ->
      Option.iter
        (fun target_index ->
          face_target level mobj;
          if check_melee_range level mobj then
            ignore
              (damage_mobj ~inflictor_index:mobj.index ~source_index:mobj.index
                 level target_index
                 ((Random.p_random level.setup.rng mod 10 + 1) * 4)))
        mobj.target
  | "A_TroopAttack" ->
      Option.iter
        (fun target_index ->
          face_target level mobj;
          if check_melee_range level mobj then (
            start_named_sound level (SoundOriginMobj mobj.index) "sfx_claw";
            ignore
              (damage_mobj ~inflictor_index:mobj.index ~source_index:mobj.index
                 level target_index
                 ((Random.p_random level.setup.rng mod 8 + 1) * 3)))
          else
            ignore
              (spawn_missile level mobj level.setup.mobjs.(target_index)
                 "MT_TROOPSHOT"))
        mobj.target
  | "A_HeadAttack" ->
      Option.iter
        (fun target_index ->
          face_target level mobj;
          if check_melee_range level mobj then
            ignore
              (damage_mobj ~inflictor_index:mobj.index ~source_index:mobj.index
                 level target_index
                 ((Random.p_random level.setup.rng mod 6 + 1) * 10))
          else
            ignore
              (spawn_missile level mobj level.setup.mobjs.(target_index)
                 "MT_HEADSHOT"))
        mobj.target
  | "A_BruisAttack" ->
      if check_melee_range level mobj then (
        start_named_sound level (SoundOriginMobj mobj.index) "sfx_claw";
        Option.iter
          (fun target_index ->
            ignore
              (damage_mobj ~inflictor_index:mobj.index ~source_index:mobj.index
                 level target_index
                 ((Random.p_random level.setup.rng mod 8 + 1) * 10)))
          mobj.target)
      else
        Option.iter
          (fun target_index ->
            ignore
              (spawn_missile level mobj level.setup.mobjs.(target_index)
                 "MT_BRUISERSHOT"))
          mobj.target
  | "A_CyberAttack" ->
      face_target level mobj;
      Option.iter
        (fun target_index ->
          ignore (spawn_missile level mobj level.setup.mobjs.(target_index) "MT_ROCKET"))
        mobj.target
  | "A_BspiAttack" ->
      face_target level mobj;
      Option.iter
        (fun target_index ->
          ignore
            (spawn_missile level mobj level.setup.mobjs.(target_index)
               "MT_ARACHPLAZ"))
        mobj.target
  | "A_Fall" -> mobj.flags <- mobj.flags land lnot mf_solid
  | "A_Pain" -> start_sound level (SoundOriginMobj mobj.index) mobj.info.painsound
  | "A_Scream" -> scream_sound level mobj
  | "A_XScream" ->
      start_named_sound level (SoundOriginMobj mobj.index) "sfx_slop"
  | "A_PlayerScream" ->
      let sound =
        if level.setup.commercial && mobj.health < -50 then "sfx_pdiehi"
        else "sfx_pldeth"
      in
      start_named_sound level (SoundOriginMobj mobj.index) sound
  | "A_Hoof" ->
      start_named_sound level (SoundOriginMobj mobj.index) "sfx_hoof";
      chase level mobj
  | "A_Metal" ->
      start_named_sound level (SoundOriginMobj mobj.index) "sfx_metal";
      chase level mobj
  | "A_BabyMetal" ->
      start_named_sound level (SoundOriginMobj mobj.index) "sfx_bspwlk";
      chase level mobj
  | _ -> ()

and chase level mobj =
  (if mobj.reactiontime <> 0 then mobj.reactiontime <- mobj.reactiontime - 1);
  (if mobj.threshold <> 0 then
    match mobj.target with
    | None -> mobj.threshold <- 0
    | Some target_index ->
        let target = level.setup.mobjs.(target_index) in
        if target.health <= 0 then mobj.threshold <- 0
        else mobj.threshold <- mobj.threshold - 1);
  (if mobj.movedir < 8 then (
    mobj.angle <- mobj.angle land (7 lsl 29);
    let delta = mobj.angle - (mobj.movedir lsl 29) in
    if delta > 0 then mobj.angle <- mobj.angle - (ang90 / 2)
    else if delta < 0 then mobj.angle <- mobj.angle + (ang90 / 2)));
  match mobj.target with
  | Some target_index
    when level.setup.mobjs.(target_index).flags land mf_shootable <> 0 ->
      if mobj.flags land mf_justattacked <> 0 then (
        mobj.flags <- mobj.flags land lnot mf_justattacked;
        if level.setup.skill <> Nightmare then
          new_chase_dir level mobj level.setup.mobjs.(target_index))
      else (
        if mobj.info.meleestate <> 0 && check_melee_range level mobj then (
          if mobj.info.attacksound <> 0 then
            start_sound level (SoundOriginMobj mobj.index) mobj.info.attacksound;
          ignore (set_mobj_state level mobj mobj.info.meleestate))
        else if
          mobj.info.missilestate <> 0
          && (level.setup.skill = Nightmare || mobj.movecount = 0)
          && check_missile_range level mobj
        then (
          ignore (set_mobj_state level mobj mobj.info.missilestate);
          mobj.flags <- mobj.flags lor mf_justattacked)
        else (
          let found_netgame_target =
            level.setup.netgame && mobj.threshold = 0
            && not (check_sight level mobj level.setup.mobjs.(target_index))
            && look_for_players ~allaround:true level mobj
          in
          if not found_netgame_target then (
            mobj.movecount <- mobj.movecount - 1;
            if mobj.movecount < 0 || mobj.movedir = di_nodir then
              new_chase_dir level mobj level.setup.mobjs.(target_index)
            else if mobj.movedir <> di_nodir then
              apply_chase_momentum mobj;
            if mobj.info.activesound <> 0 && Random.p_random level.setup.rng < 3
            then start_sound level (SoundOriginMobj mobj.index) mobj.info.activesound)))
  | _ ->
      if look_for_players ~allaround:true level mobj then ()
      else if mobj.info.spawnstate <> 0 then
        ignore (set_mobj_state level mobj mobj.info.spawnstate)

and corpse_can_be_raised level actor corpse tryx tryy =
  corpse.flags land mf_corpse <> 0
  && corpse.tics = -1
  && corpse.info.raisestate <> 0
  &&
  let maxdist = corpse.info.radius + (require_mobj_info "MT_VILE").radius in
  abs (corpse.x - tryx) <= maxdist
  && abs (corpse.y - tryy) <= maxdist
  &&
  let old_height = corpse.height in
  corpse.momx <- 0;
  corpse.momy <- 0;
  corpse.height <- corpse.height lsl 2;
  let ok = (!check_position_hook level corpse.index corpse.x corpse.y).ok in
  corpse.height <- old_height;
  ok

and vile_chase level actor =
  let raised = ref false in
  if actor.movedir <> di_nodir && actor.movedir >= 0 && actor.movedir < 8 then (
    let tryx = actor.x + (actor.info.speed * xspeed.(actor.movedir)) in
    let tryy = actor.y + (actor.info.speed * yspeed.(actor.movedir)) in
    let xl = (tryx - level.blockmap.origin.x - (maxradius * 2)) asr mapblockshift in
    let xh = (tryx - level.blockmap.origin.x + (maxradius * 2)) asr mapblockshift in
    let yl = (tryy - level.blockmap.origin.y - (maxradius * 2)) asr mapblockshift in
    let yh = (tryy - level.blockmap.origin.y + (maxradius * 2)) asr mapblockshift in
    for bx = xl to xh do
      for by = yl to yh do
        if not !raised then
          ignore
            (block_things_iterator level bx by (fun corpse_index corpse ->
                 if corpse_can_be_raised level actor corpse tryx tryy then (
                   let old_target = actor.target in
                   actor.target <- Some corpse_index;
                   face_target level actor;
                   actor.target <- old_target;
                   ignore (set_mobj_state level actor 266);
                   start_named_sound level (SoundOriginMobj corpse.index) "sfx_slop";
                   ignore (set_mobj_state level corpse corpse.info.raisestate);
                   corpse.height <- corpse.height lsl 2;
                   corpse.flags <- corpse.info.flags;
                   corpse.health <- corpse.info.spawnhealth;
                   corpse.target <- None;
                   raised := true;
                   false)
                 else true))
      done
    done);
  if not !raised then chase level actor

and aim_line_attack level (shooter : mobj) angle distance =
  let x2 = shooter.x + Fixed.mul distance (Tables.fine_cosine angle) in
  let y2 = shooter.y + Fixed.mul distance (Tables.fine_sine angle) in
  let shootz = shooter.z + (shooter.height asr 1) + (8 * Fixed.fracunit) in
  let topslope = ref ((100 * Fixed.fracunit) / 160) in
  let bottomslope = ref (-(100 * Fixed.fracunit) / 160) in
  let aimed_slope = ref 0 in
  let target = ref None in
  let trav = function
    | LineIntercept { line_index; frac } ->
        let line = level.lines.(line_index) in
        if line.flags land Map_data.ml_twosided = 0 then false
        else
          let opening = line_opening level.sectors line in
          if opening.openbottom >= opening.opentop then false
          else
            let dist = max 1 (Fixed.mul distance frac) in
            if line.frontsector <> line.backsector then (
              let slope = Fixed.div (opening.openbottom - shootz) dist in
              if slope > !bottomslope then bottomslope := slope;
              let slope = Fixed.div (opening.opentop - shootz) dist in
              if slope < !topslope then topslope := slope);
            !topslope > !bottomslope
    | ThingIntercept { mobj_index; frac } ->
        let thing = level.setup.mobjs.(mobj_index) in
        if thing.index = shooter.index || thing.flags land mf_shootable = 0 then true
        else
          let dist = max 1 (Fixed.mul distance frac) in
          let thingtopslope = Fixed.div (thing.z + thing.height - shootz) dist in
          if thingtopslope < !bottomslope then true
          else
            let thingbottomslope = Fixed.div (thing.z - shootz) dist in
            if thingbottomslope > !topslope then true
            else (
              let thingtopslope = min thingtopslope !topslope in
              let thingbottomslope = max thingbottomslope !bottomslope in
              aimed_slope := (thingtopslope + thingbottomslope) / 2;
              target := Some thing.index;
              false)
  in
  ignore (path_traverse level shooter.x shooter.y x2 y2 (pt_addlines lor pt_addthings) trav);
  (!aimed_slope, !target)

and line_attack level (shooter : mobj) angle distance slope damage =
  let x2 = shooter.x + Fixed.mul distance (Tables.fine_cosine angle) in
  let y2 = shooter.y + Fixed.mul distance (Tables.fine_sine angle) in
  let shootz = shooter.z + (shooter.height asr 1) + (8 * Fixed.fracunit) in
  let impact_position frac backoff =
    let impact_frac = frac - Fixed.div (backoff * Fixed.fracunit) distance in
    let impact_dist = Fixed.mul impact_frac distance in
    ( shooter.x + Fixed.mul impact_frac (x2 - shooter.x),
      shooter.y + Fixed.mul impact_frac (y2 - shooter.y),
      shootz + Fixed.mul slope impact_dist )
  in
  let spawn_puff x y z =
    let puff =
      spawn_runtime_mobj level (require_mobj_info "MT_PUFF") x y
        (z
        + ((Random.p_random level.setup.rng - Random.p_random level.setup.rng)
          lsl 10))
    in
    puff.momz <- Fixed.fracunit;
    puff.tics <- puff.tics - (Random.p_random level.setup.rng land 3);
    if puff.tics < 1 then puff.tics <- 1;
    if distance = melee_range then ignore (set_mobj_state level puff 95)
  in
  let spawn_blood x y z damage =
    let blood =
      spawn_runtime_mobj level (require_mobj_info "MT_BLOOD") x y
        (z
        + ((Random.p_random level.setup.rng - Random.p_random level.setup.rng)
          lsl 10))
    in
    blood.momz <- 2 * Fixed.fracunit;
    blood.tics <- blood.tics - (Random.p_random level.setup.rng land 3);
    if blood.tics < 1 then blood.tics <- 1;
    if damage <= 12 && damage >= 9 then ignore (set_mobj_state level blood 91)
    else if damage < 9 then ignore (set_mobj_state level blood 92)
  in
  let sky_ceiling sector_index =
    sector_index >= 0
    && sector_index < Array.length level.sectors
    && String.uppercase_ascii level.sectors.(sector_index).ceilingpic = "F_SKY1"
  in
  let sky_hit_suppresses_puff (line : line) z =
    match line.frontsector with
    | None -> false
    | Some front ->
        sky_ceiling front
        && (z > level.sectors.(front).ceilingheight
           ||
           match line.backsector with
           | Some back -> sky_ceiling back
           | None -> false)
  in
  let trav = function
    | LineIntercept { line_index; frac } ->
        let line = level.lines.(line_index) in
        if line.special <> 0 then ignore (shoot_special_line level shooter line_index);
        if line.flags land Map_data.ml_twosided = 0 then (
          let x, y, z = impact_position frac 4 in
          if not (sky_hit_suppresses_puff line z) then spawn_puff x y z;
          false)
        else
          let opening = line_opening level.sectors line in
          let dist = max 1 (Fixed.mul distance frac) in
          let blocked_by_floor =
            line.frontsector <> line.backsector
            && Fixed.div (opening.openbottom - shootz) dist > slope
          in
          let blocked_by_ceiling =
            line.frontsector <> line.backsector
            && Fixed.div (opening.opentop - shootz) dist < slope
          in
          let blocked =
            opening.openbottom >= opening.opentop || blocked_by_floor
            || blocked_by_ceiling
          in
          if blocked then (
            let x, y, z = impact_position frac 4 in
            if not (sky_hit_suppresses_puff line z) then spawn_puff x y z;
            false)
          else true
    | ThingIntercept { mobj_index; frac } ->
        let thing = level.setup.mobjs.(mobj_index) in
        if thing.index = shooter.index || thing.flags land mf_shootable = 0 then true
        else
          let dist = max 1 (Fixed.mul distance frac) in
          let thingtopslope = Fixed.div (thing.z + thing.height - shootz) dist in
          if thingtopslope < slope then true
          else
            let thingbottomslope = Fixed.div (thing.z - shootz) dist in
            if thingbottomslope > slope then true
            else (
              let x, y, z = impact_position frac 10 in
              if thing.flags land mf_noblood <> 0 then spawn_puff x y z
              else spawn_blood x y z damage;
              if damage <> 0 then
                ignore
                  (damage_mobj ~inflictor_index:shooter.index
                     ~source_index:shooter.index level thing.index damage);
              false)
  in
  ignore (path_traverse level shooter.x shooter.y x2 y2 (pt_addlines lor pt_addthings) trav)

and monster_bullet_damage rng = (Random.p_random rng mod 5 + 1) * 3

and single_bullet_attack level actor sound_name =
  match actor.target with
  | None -> ()
  | Some _ ->
      face_target level actor;
      let base_angle = actor.angle in
      let slope, _ = aim_line_attack level actor base_angle missile_range in
      start_named_sound level (SoundOriginMobj actor.index) sound_name;
      let angle =
        base_angle
        + ((Random.p_random level.setup.rng - Random.p_random level.setup.rng) lsl 20)
      in
      line_attack level actor angle missile_range slope
        (monster_bullet_damage level.setup.rng)

and shotgun_attack level actor =
  match actor.target with
  | None -> ()
  | Some _ ->
      start_named_sound level (SoundOriginMobj actor.index) "sfx_shotgn";
      face_target level actor;
      let base_angle = actor.angle in
      let slope, _ = aim_line_attack level actor base_angle missile_range in
      for _ = 1 to 3 do
        let angle =
          base_angle
          + ((Random.p_random level.setup.rng - Random.p_random level.setup.rng) lsl 20)
        in
        line_attack level actor angle missile_range slope
          (monster_bullet_damage level.setup.rng)
      done

and skel_whoosh level actor =
  match actor.target with
  | None -> ()
  | Some _ ->
      face_target level actor;
      start_named_sound level (SoundOriginMobj actor.index) "sfx_skeswg"

and skel_fist level actor =
  match actor.target with
  | None -> ()
  | Some target_index ->
      face_target level actor;
      if check_melee_range level actor then (
        start_named_sound level (SoundOriginMobj actor.index) "sfx_skepch";
        ignore
          (damage_mobj ~inflictor_index:actor.index ~source_index:actor.index level
             target_index ((Random.p_random level.setup.rng mod 10 + 1) * 6)))

and skel_missile level actor =
  match actor.target with
  | None -> ()
  | Some target_index ->
      face_target level actor;
      actor.z <- actor.z + (16 * Fixed.fracunit);
      let missile = spawn_missile level actor level.setup.mobjs.(target_index) "MT_TRACER" in
      actor.z <- actor.z - (16 * Fixed.fracunit);
      missile.x <- missile.x + missile.momx;
      missile.y <- missile.y + missile.momy;
      missile.tracer <- Some target_index

and tracer_chase level actor =
  if level.setup.gametic land 3 = 0 then
    let puff =
      spawn_runtime_mobj level (require_mobj_info "MT_PUFF") actor.x actor.y
        (actor.z
        + ((Random.p_random level.setup.rng - Random.p_random level.setup.rng)
          lsl 10))
    in
    puff.momz <- Fixed.fracunit;
    puff.tics <- puff.tics - (Random.p_random level.setup.rng land 3);
    if puff.tics < 1 then puff.tics <- 1;
    let smoke =
      spawn_runtime_mobj level (require_mobj_info "MT_SMOKE")
        (actor.x - actor.momx) (actor.y - actor.momy) actor.z
    in
    smoke.momz <- Fixed.fracunit;
    smoke.tics <- smoke.tics - (Random.p_random level.setup.rng land 3);
    if smoke.tics < 1 then smoke.tics <- 1;
    match actor.tracer with
    | Some target_index ->
        let dest = level.setup.mobjs.(target_index) in
        if dest.health > 0 then (
          let exact = Tables.point_to_angle2 actor.x actor.y dest.x dest.y in
          if exact <> actor.angle then
            if exact - actor.angle > 0x80000000 then (
              actor.angle <- actor.angle - trace_angle;
              if exact - actor.angle < 0x80000000 then actor.angle <- exact)
            else (
              actor.angle <- actor.angle + trace_angle;
              if exact - actor.angle > 0x80000000 then actor.angle <- exact);
          actor.momx <- Fixed.mul actor.info.speed (Tables.fine_cosine actor.angle);
          actor.momy <- Fixed.mul actor.info.speed (Tables.fine_sine actor.angle);
          let dist = approx_distance (dest.x - actor.x) (dest.y - actor.y) in
          let dist = max 1 (dist / actor.info.speed) in
          let slope = (dest.z + (40 * Fixed.fracunit) - actor.z) / dist in
          if slope < actor.momz then actor.momz <- actor.momz - (Fixed.fracunit / 8)
          else actor.momz <- actor.momz + (Fixed.fracunit / 8))
    | None -> ()

and update_missile_angle_momentum missile angle_delta =
  missile.angle <- missile.angle + angle_delta;
  missile.momx <- Fixed.mul missile.info.speed (Tables.fine_cosine missile.angle);
  missile.momy <- Fixed.mul missile.info.speed (Tables.fine_sine missile.angle)

and fat_raise level actor =
  face_target level actor;
  start_named_sound level (SoundOriginMobj actor.index) "sfx_manatk"

and fat_attack1 level actor =
  match actor.target with
  | None -> ()
  | Some target_index ->
      face_target level actor;
      actor.angle <- actor.angle + fat_spread;
      ignore (spawn_missile level actor level.setup.mobjs.(target_index) "MT_FATSHOT");
      let missile =
        spawn_missile level actor level.setup.mobjs.(target_index) "MT_FATSHOT"
      in
      update_missile_angle_momentum missile fat_spread

and fat_attack2 level actor =
  match actor.target with
  | None -> ()
  | Some target_index ->
      face_target level actor;
      actor.angle <- actor.angle - fat_spread;
      ignore (spawn_missile level actor level.setup.mobjs.(target_index) "MT_FATSHOT");
      let missile =
        spawn_missile level actor level.setup.mobjs.(target_index) "MT_FATSHOT"
      in
      update_missile_angle_momentum missile (-(fat_spread * 2))

and fat_attack3 level actor =
  match actor.target with
  | None -> ()
  | Some target_index ->
      face_target level actor;
      let missile =
        spawn_missile level actor level.setup.mobjs.(target_index) "MT_FATSHOT"
      in
      update_missile_angle_momentum missile (-(fat_spread / 2));
      let missile =
        spawn_missile level actor level.setup.mobjs.(target_index) "MT_FATSHOT"
      in
      update_missile_angle_momentum missile (fat_spread / 2)

and skull_attack level actor =
  match actor.target with
  | None -> ()
  | Some target_index ->
      let dest = level.setup.mobjs.(target_index) in
      actor.flags <- actor.flags lor mf_skullfly;
      if actor.info.attacksound <> 0 then
        start_sound level (SoundOriginMobj actor.index) actor.info.attacksound;
      face_target level actor;
      actor.momx <- Fixed.mul skull_speed (Tables.fine_cosine actor.angle);
      actor.momy <- Fixed.mul skull_speed (Tables.fine_sine actor.angle);
      let dist = approx_distance (dest.x - actor.x) (dest.y - actor.y) in
      let dist = max 1 (dist / skull_speed) in
      actor.momz <- (dest.z + (dest.height asr 1) - actor.z) / dist

and pain_shoot_skull level actor angle =
  let skull_count =
    Array.fold_left
      (fun count (mobj : mobj) ->
        if (not mobj.removed) && mobj.info.name = "MT_SKULL" then count + 1
        else count)
      0 level.setup.mobjs
  in
  if skull_count <= 20 then
    match mobj_info_by_name "MT_SKULL" with
    | None -> Doom_error.error "unknown lost soul mobj type MT_SKULL"
    | Some skull_info ->
        let prestep =
          (4 * Fixed.fracunit) + (3 * (actor.info.radius + skull_info.radius) / 2)
        in
        let x = actor.x + Fixed.mul prestep (Tables.fine_cosine angle) in
        let y = actor.y + Fixed.mul prestep (Tables.fine_sine angle) in
        let z = actor.z + (8 * Fixed.fracunit) in
        let skull = spawn_runtime_mobj level skull_info x y z in
        let moved, _ = !try_move_hook level skull.index skull.x skull.y in
        if not moved then
          ignore
            (damage_mobj ~inflictor_index:actor.index ~source_index:actor.index level
               skull.index 10000)
        else (
          skull.target <- actor.target;
          skull_attack level skull)

and pain_attack level actor =
  match actor.target with
  | None -> ()
  | Some _ ->
      face_target level actor;
      pain_shoot_skull level actor actor.angle

and pain_die level actor =
  actor.flags <- actor.flags land lnot mf_solid;
  pain_shoot_skull level actor (actor.angle + ang90);
  pain_shoot_skull level actor (actor.angle + ang180);
  pain_shoot_skull level actor (actor.angle + ang270)

and radius_attack level spot source_index damage =
  let damage_source_index =
    match source_index with
    | Some _ -> source_index
    | None -> Some spot.index
  in
  let dist = (damage * Fixed.fracunit) + maxradius in
  let xl = (spot.x - dist - level.blockmap.origin.x) asr mapblockshift in
  let xh = (spot.x + dist - level.blockmap.origin.x) asr mapblockshift in
  let yl = (spot.y - dist - level.blockmap.origin.y) asr mapblockshift in
  let yh = (spot.y + dist - level.blockmap.origin.y) asr mapblockshift in
  for by = yl to yh do
    for bx = xl to xh do
      ignore
        (block_things_iterator level bx by (fun target_index target ->
             if target.flags land mf_shootable = 0 then true
             else if target.info.name = "MT_CYBORG" || target.info.name = "MT_SPIDER"
             then true
             else
               let dx = abs (target.x - spot.x) in
               let dy = abs (target.y - spot.y) in
               let dist = ((max dx dy) - target.radius) asr Fixed.fracbits in
               let dist = max 0 dist in
               if dist >= damage then true
               else if check_sight level target spot then (
                 ignore
                   (damage_mobj ~inflictor_index:spot.index
                      ?source_index:damage_source_index level target_index
                      (damage - dist));
                 true)
               else true))
    done
  done

and keen_die level actor =
  actor.flags <- actor.flags land lnot mf_solid;
  let other_live_keen =
    Array.exists
      (fun (mobj : mobj) ->
        mobj.index <> actor.index
        && (not mobj.removed)
        && mobj.info.name = actor.info.name
        && mobj.health > 0)
      level.setup.mobjs
  in
  if not other_live_keen then (
    start_vertical_door level 666 DoorOpenStay;
    level.setup.special_events <-
      DoorOpen { tag = 666; source = Some actor.index } :: level.setup.special_events)

and parse_level_name name =
  let upper = String.uppercase_ascii name in
  let len = String.length upper in
  if len = 4 && upper.[0] = 'M' && upper.[1] = 'A' && upper.[2] = 'P' then
    match int_of_string_opt (String.sub upper 3 1) with
    | Some map -> Some (true, 0, map)
    | None -> None
  else if len = 5 && String.sub upper 0 3 = "MAP" then
    match int_of_string_opt (String.sub upper 3 2) with
    | Some map -> Some (true, 0, map)
    | None -> None
  else if len = 4 && upper.[0] = 'E' && upper.[2] = 'M' then
    match
      ( int_of_string_opt (String.sub upper 1 1),
        int_of_string_opt (String.sub upper 3 1) )
    with
    | Some episode, Some map -> Some (false, episode, map)
    | _ -> None
  else None

and boss_death_event level actor =
  match parse_level_name level.name with
  | Some (true, _, 7) when level.setup.commercial -> (
      match actor.info.name with
      | "MT_FATSO" -> Some (FloorLowerToLowest { tag = 666; source = Some actor.index })
      | "MT_BABY" -> Some (FloorRaiseToTexture { tag = 667; source = Some actor.index })
      | _ -> None)
  | Some (false, 1, 8) when actor.info.name = "MT_BRUISER" ->
      Some (FloorLowerToLowest { tag = 666; source = Some actor.index })
  | Some (false, 2, 8) when actor.info.name = "MT_CYBORG" ->
      Some (ExitLevel { source = Some actor.index })
  | Some (false, 3, 8) when actor.info.name = "MT_SPIDER" ->
      Some (ExitLevel { source = Some actor.index })
  | Some (false, 4, 6) when actor.info.name = "MT_CYBORG" ->
      Some (DoorBlazeOpen { tag = 666; source = Some actor.index })
  | Some (false, 4, 8) when actor.info.name = "MT_SPIDER" ->
      Some (FloorLowerToLowest { tag = 666; source = Some actor.index })
  | _ -> None

and boss_death level actor =
  match boss_death_event level actor with
  | None -> ()
  | Some event ->
      let player_alive =
        Array.exists
          (function
            | Some (player : player_state) -> player.health > 0
            | None -> false)
          level.setup.players
      in
      let other_live_boss =
        Array.exists
          (fun (mobj : mobj) ->
            mobj.index <> actor.index
            && (not mobj.removed)
            && mobj.info.name = actor.info.name
            && mobj.health > 0)
          level.setup.mobjs
      in
      if player_alive && not other_live_boss then (
        (match event with
        | FloorLowerToLowest { tag; _ } ->
            start_floor_mover level tag FloorLowerToLowestKind
        | FloorRaiseToTexture { tag; _ } ->
            start_floor_mover level tag FloorRaiseToTextureKind
        | DoorBlazeOpen { tag; _ } ->
            start_vertical_door level tag DoorBlazeOpenStay
        | _ -> ());
        (match event with
        | ExitLevel _ | SecretExitLevel _ -> finish_players_for_exit level
        | _ -> ());
        level.setup.special_events <- event :: level.setup.special_events)

and require_mobj_info name : Mobj_info.t =
  match mobj_info_by_name name with
  | Some info -> info
  | None -> Doom_error.error "unknown mobj type %s" name

and brain_awake level =
  let targets =
    level.setup.mobjs
    |> Array.to_list
    |> List.filter_map (fun (mobj : mobj) ->
           if (not mobj.removed) && mobj.info.name = "MT_BOSSTARGET" then
             Some mobj.index
           else None)
    |> Array.of_list
  in
  level.setup.brain_targets <- targets;
  level.setup.brain_target_on <- 0;
  start_named_sound level SoundOriginGlobal "sfx_bossit"

and brain_explode level actor =
  let x =
    actor.x
    + ((Random.p_random level.setup.rng - Random.p_random level.setup.rng)
      * 2048)
  in
  let y = actor.y in
	  let z = 128 + (Random.p_random level.setup.rng * 2 * Fixed.fracunit) in
	  let explosion = spawn_runtime_mobj level (require_mobj_info "MT_ROCKET") x y z in
	  explosion.momz <- Random.p_random level.setup.rng * 512;
	  ignore (set_mobj_state level explosion 799);
	  explosion.tics <- explosion.tics - (Random.p_random level.setup.rng land 7);
	  if explosion.tics < 1 then explosion.tics <- 1

and brain_scream level actor =
  let rocket_info = require_mobj_info "MT_ROCKET" in
  let x = ref (actor.x - (196 * Fixed.fracunit)) in
  while !x < actor.x + (320 * Fixed.fracunit) do
    let y = actor.y - (320 * Fixed.fracunit) in
	    let z = 128 + (Random.p_random level.setup.rng * 2 * Fixed.fracunit) in
	    let th = spawn_runtime_mobj level rocket_info !x y z in
	    th.momz <- Random.p_random level.setup.rng * 512;
	    ignore (set_mobj_state level th 799);
	    th.tics <- th.tics - (Random.p_random level.setup.rng land 7);
    if th.tics < 1 then th.tics <- 1;
    x := !x + (8 * Fixed.fracunit)
  done;
  start_named_sound level SoundOriginGlobal "sfx_bosdth"

and brain_spit level actor =
  level.setup.brain_easy <- not level.setup.brain_easy;
  if
    (level.setup.skill = Baby || level.setup.skill = Easy)
    && not level.setup.brain_easy
  then ()
  else if Array.length level.setup.brain_targets = 0 then ()
  else
    let target_index =
      level.setup.brain_targets.(
        level.setup.brain_target_on mod Array.length level.setup.brain_targets)
    in
    level.setup.brain_target_on <-
      (level.setup.brain_target_on + 1) mod Array.length level.setup.brain_targets;
    let target = level.setup.mobjs.(target_index) in
    let missile = spawn_missile level actor target "MT_SPAWNSHOT" in
    missile.target <- Some target_index;
    let spawn_state = Mobj_info.state missile.info.spawnstate in
    if missile.momy <> 0 && spawn_state.tics <> 0 then
      missile.reactiontime <- ((target.y - actor.y) / missile.momy) / spawn_state.tics;
    start_named_sound level SoundOriginGlobal "sfx_bospit"

and brain_spawn_type r =
  if r < 50 then "MT_TROOP"
  else if r < 90 then "MT_SERGEANT"
  else if r < 120 then "MT_SHADOWS"
  else if r < 130 then "MT_PAIN"
  else if r < 160 then "MT_HEAD"
  else if r < 162 then "MT_VILE"
  else if r < 172 then "MT_UNDEAD"
  else if r < 192 then "MT_BABY"
  else if r < 222 then "MT_FATSO"
  else if r < 246 then "MT_KNIGHT"
  else "MT_BRUISER"

and bfg_spray level actor =
  match actor.target with
  | None -> ()
  | Some source_index ->
      let source = level.setup.mobjs.(source_index) in
      for i = 0 to 39 do
        let angle = actor.angle - (ang90 / 2) + ((ang90 / 40) * i) in
        let _, target = aim_line_attack level source angle bfg_spray_range in
        match target with
        | None -> ()
        | Some target_index ->
            let target_mobj = level.setup.mobjs.(target_index) in
            ignore
              (spawn_runtime_mobj level (require_mobj_info "MT_EXTRABFG")
                 target_mobj.x target_mobj.y
                 (target_mobj.z + (target_mobj.height asr 2)));
            let damage = ref 0 in
            for _ = 1 to 15 do
              damage := !damage + ((Random.p_random level.setup.rng land 7) + 1)
            done;
            ignore
              (damage_mobj ~inflictor_index:source_index ~source_index level
                 target_index !damage)
      done

and spawn_sound level cube =
  start_named_sound level (SoundOriginMobj cube.index) "sfx_boscub";
  spawn_fly level cube

and spawn_fly level cube =
  cube.reactiontime <- cube.reactiontime - 1;
  if cube.reactiontime <> 0 then ()
  else
    match cube.target with
    | None -> ()
    | Some target_index ->
        let target = level.setup.mobjs.(target_index) in
        let fog =
          spawn_runtime_mobj level (require_mobj_info "MT_SPAWNFIRE") target.x
            target.y target.z
        in
        start_named_sound level (SoundOriginMobj fog.index) "sfx_telept";
        let monster_info =
          require_mobj_info (brain_spawn_type (Random.p_random level.setup.rng))
        in
        let monster =
          spawn_runtime_mobj level monster_info target.x target.y target.z
        in
        if look_for_players ~allaround:true level monster && monster.info.seestate <> 0 then
          ignore (set_mobj_state level monster monster.info.seestate);
        ignore (!teleport_move_hook level monster.index monster.x monster.y);
        remove_mobj level cube.index

and move_fire level fire =
  match (fire.target, fire.tracer) with
  | Some owner_index, Some dest_index ->
      let owner = level.setup.mobjs.(owner_index) in
      let dest = level.setup.mobjs.(dest_index) in
      if check_sight level owner dest then (
        unset_thing_position level fire.index;
        fire.x <- dest.x + Fixed.mul (24 * Fixed.fracunit) (Tables.fine_cosine dest.angle);
        fire.y <- dest.y + Fixed.mul (24 * Fixed.fracunit) (Tables.fine_sine dest.angle);
        fire.z <- dest.z;
        set_thing_position level fire.index)
  | _ -> ()

and start_fire level fire =
  start_named_sound level (SoundOriginMobj fire.index) "sfx_flamst";
  move_fire level fire

and fire_crackle level fire =
  start_named_sound level (SoundOriginMobj fire.index) "sfx_flame";
  move_fire level fire

and vile_target level actor =
  match actor.target with
  | None -> ()
  | Some target_index -> (
      face_target level actor;
      match mobj_info_by_name "MT_FIRE" with
      | None -> Doom_error.error "unknown fire mobj type MT_FIRE"
      | Some fire_info ->
          let target = level.setup.mobjs.(target_index) in
          let fire = spawn_runtime_mobj level fire_info target.x target.x target.z in
          actor.tracer <- Some fire.index;
          fire.target <- Some actor.index;
          fire.tracer <- Some target_index;
          move_fire level fire)

and vile_attack level actor =
  match actor.target with
  | None -> ()
  | Some target_index ->
      let target = level.setup.mobjs.(target_index) in
      face_target level actor;
      if check_sight level actor target then (
        start_named_sound level (SoundOriginMobj actor.index) "sfx_barexp";
        ignore
          (damage_mobj ~inflictor_index:actor.index ~source_index:actor.index level
             target_index 20);
        target.momz <- (1000 * Fixed.fracunit) / target.info.mass;
        match actor.tracer with
        | None -> ()
        | Some fire_index ->
            let fire = level.setup.mobjs.(fire_index) in
            fire.x <-
              target.x - Fixed.mul (24 * Fixed.fracunit) (Tables.fine_cosine actor.angle);
            fire.y <-
              target.y - Fixed.mul (24 * Fixed.fracunit) (Tables.fine_sine actor.angle);
            radius_attack level fire (Some actor.index) 70)

and refire level actor random_limit =
  face_target level actor;
  if Random.p_random level.setup.rng >= random_limit then
    match actor.target with
    | Some target_index ->
        let target = level.setup.mobjs.(target_index) in
        if target.health <= 0 || not (check_sight level actor target) then
          if actor.info.seestate <> 0 then
            ignore (set_mobj_state level actor actor.info.seestate)
    | None ->
        if actor.info.seestate <> 0 then
          ignore (set_mobj_state level actor actor.info.seestate)

and melee_attack level actor ~sound_name ~damage =
  match actor.target with
  | None -> ()
  | Some target_index ->
      face_target level actor;
      if check_melee_range level actor then (
        Option.iter
          (fun sound_name ->
            start_named_sound level (SoundOriginMobj actor.index) sound_name)
          sound_name;
        ignore
          (damage_mobj ~inflictor_index:actor.index ~source_index:actor.index level
             target_index (damage level.setup.rng)))

and kill_mobj ?source_index level target =
  target.flags <- target.flags land lnot (mf_shootable lor mf_float lor mf_skullfly);
  if target.info.name <> "MT_SKULL" then
    target.flags <- target.flags land lnot mf_nogravity;
  target.flags <- target.flags lor mf_corpse lor mf_dropoff;
  target.height <- target.height asr 2;
  (match player_for_mobj level target with
  | Some player ->
      target.flags <- target.flags land lnot mf_solid;
      player.dead <- true;
      player.droppedweapon <- Some player.readyweapon;
      set_psprite level player ps_weapon weapon_downstate.(player.readyweapon)
  | None -> ());
  let deathstate =
    if target.health < -target.info.spawnhealth && target.info.xdeathstate <> 0
    then target.info.xdeathstate
    else target.info.deathstate
  in
  ignore (set_mobj_state level target deathstate);
  target.tics <- target.tics - (Random.p_random level.setup.rng land 3);
  if target.tics < 1 then target.tics <- 1;
  (match source_index with
  | Some source_index -> (
      let source = level.setup.mobjs.(source_index) in
      match player_for_mobj level source with
      | Some player ->
          (if target.flags land Mobj_info.mf_countkill <> 0 then
             player.killcount <- player.killcount + 1);
          (match player_index_for_mobj level target with
          | Some target_player_index ->
              player.frags.(target_player_index) <-
                player.frags.(target_player_index) + 1
          | None -> ())
      | None ->
          if
            (not level.setup.netgame)
            && target.flags land Mobj_info.mf_countkill <> 0
          then
            match level.setup.players.(0) with
            | Some player -> player.killcount <- player.killcount + 1
            | None -> ())
  | None -> (
      (if
         (not level.setup.netgame)
         && target.flags land Mobj_info.mf_countkill <> 0
       then
        match level.setup.players.(0) with
        | Some player -> player.killcount <- player.killcount + 1
        | None -> ());
      match (player_for_mobj level target, player_index_for_mobj level target) with
      | Some player, Some target_player_index ->
          player.frags.(target_player_index) <-
            player.frags.(target_player_index) + 1
      | _ -> ()));
  match dropped_item_info target with
  | Some info -> spawn_dropped_item level target info
  | None -> ()

and damage_mobj ?inflictor_index ?source_index level target_index damage =
  let target = level.setup.mobjs.(target_index) in
  if target.flags land mf_shootable = 0 || target.health <= 0 then false
  else (
    if target.flags land mf_skullfly <> 0 then (
      target.momx <- 0;
      target.momy <- 0;
      target.momz <- 0);
    let damage =
      match player_for_mobj level target with
      | Some _ when level.setup.skill = Baby -> damage asr 1
      | _ -> damage
    in
    apply_damage_thrust ?inflictor_index ?source_index level target damage;
    let ignored_damage = ref false in
    let damage =
      match player_for_mobj level target with
      | None -> damage
      | Some player ->
          player.health <- target.health;
          let damage =
            if level.sectors.(target.sector).special = 11 && damage >= target.health
            then target.health - 1
            else damage
          in
          let damage =
            if
              damage < 1000
              && (player.godmode || player.powers.(pw_invulnerability) <> 0)
            then (
              ignored_damage := true;
              0)
            else damage
          in
          let damage =
            if player.armortype <> 0 then
              let saved =
                if player.armortype = 1 then damage / 3 else damage / 2
              in
              let saved =
                if player.armorpoints <= saved then (
                  let saved = player.armorpoints in
                  player.armortype <- 0;
                  saved)
                else saved
              in
              player.armorpoints <- player.armorpoints - saved;
              damage - saved
            else damage
          in
          player.health <- max 0 (player.health - damage);
          player.attacker <- source_index;
          player.damagecount <- min 100 (player.damagecount + damage);
          (if not !ignored_damage then
             match player_index_for_mobj level target with
             | Some 0 ->
                 let temp_damage = min damage 100 in
                 level.setup.tactile_events <-
                   {
                     tactile_player = 0;
                     tactile_strength = 40;
                     tactile_time = 10;
                     tactile_count = 40 + (temp_damage * 2);
                   }
                   :: level.setup.tactile_events
             | Some _ | None -> ());
          damage
    in
    if !ignored_damage then false
    else (
    target.health <- target.health - damage;
    (match player_for_mobj level target with
    | Some player -> target.health <- player.health
    | None -> ());
    if target.health <= 0 then (
      kill_mobj ?source_index level target;
      true)
    else (
      if
        Random.p_random level.setup.rng < target.info.painchance
        && target.flags land mf_skullfly = 0
      then (
        target.flags <- target.flags lor mf_justhit;
        if target.info.painstate <> 0 then
          ignore (set_mobj_state level target target.info.painstate));
      target.reactiontime <- 0;
      (match source_index with
      | Some source_index ->
          let source = level.setup.mobjs.(source_index) in
          if
            (target.threshold = 0 || target.info.name = "MT_VILE")
            && source.index <> target.index
            && source.info.name <> "MT_VILE"
          then (
            target.target <- Some source_index;
            target.threshold <- base_threshold;
            if target.state = target.info.spawnstate && target.info.seestate <> 0
            then ignore (set_mobj_state level target target.info.seestate))
      | None -> ());
      false)))

let check_thing_for_position level moving x y other_index other =
  if other.flags land (mf_solid lor Mobj_info.mf_special lor mf_shootable) = 0 then
    (true, [])
  else
    let blockdist = other.radius + moving.radius in
    if
      abs (other.x - x) >= blockdist
      || abs (other.y - y) >= blockdist
      || other.index = moving.index
    then (true, [])
    else if moving.flags land mf_skullfly <> 0 then (
      let damage = roll_damage level.setup.rng moving.info.damage in
      ignore
        (damage_mobj ~inflictor_index:moving.index ~source_index:moving.index
           level other_index damage);
      moving.momx <- 0;
      moving.momy <- 0;
      moving.momz <- 0;
      moving.flags <- moving.flags land lnot mf_skullfly;
      (false, [ SkullDamaged { target = other_index; damage } ]))
    else if moving.flags land mf_missile <> 0 then
      if
        moving.z > other.z + other.height
        || moving.z + moving.height < other.z
      then (true, [])
      else
        let same_source_species =
          match moving.target with
          | Some source_index ->
              let source = level.setup.mobjs.(source_index) in
              if source.index = other.index then `Source
              else if same_species source other then `SameSpecies
              else `Other
          | None -> `Other
        in
        if same_source_species = `Source then (true, [])
        else if same_source_species = `SameSpecies && not (is_player other) then
          (false, [ MissileBlocked other_index ])
      else if other.flags land mf_shootable = 0 then
        ( other.flags land mf_solid = 0,
          if other.flags land mf_solid = 0 then [] else [ MissileBlocked other_index ] )
      else
        let damage = roll_damage level.setup.rng moving.info.damage in
        ignore
          (damage_mobj ~inflictor_index:moving.index ?source_index:moving.target
             level other_index damage);
        (false, [ MissileDamaged { target = other_index; damage } ])
    else if other.flags land Mobj_info.mf_special <> 0 then
      let interactions =
        if moving.flags land mf_pickup <> 0 && touch_special_thing level other_index moving.index then
          [ PickedUp other_index ]
        else []
      in
      (other.flags land mf_solid = 0, interactions)
    else (other.flags land mf_solid = 0, [])

let check_line_for_position level moving bbox (state : position_check) line_index
    (line : line) =
  if
    bbox.(boxright) <= line.bbox.(boxleft)
    || bbox.(boxleft) >= line.bbox.(boxright)
    || bbox.(boxtop) <= line.bbox.(boxbottom)
    || bbox.(boxbottom) >= line.bbox.(boxtop)
    || box_on_line_side level.vertexes bbox line <> -1
  then Some state
  else if line.backsector = None then None
  else if
    moving.flags land mf_missile = 0
    && (line.flags land Map_data.ml_blocking <> 0
       || ((not (is_player moving)) && line.flags land Map_data.ml_blockmonsters <> 0))
  then None
  else
    let opening = line_opening level.sectors line in
    let ceilingz, ceilingline =
      if opening.opentop < state.ceilingz then (opening.opentop, Some line_index)
      else (state.ceilingz, state.ceilingline)
    in
    let floorz = max state.floorz opening.openbottom in
    let dropoffz = min state.dropoffz opening.lowfloor in
    let special_lines =
      if line.special <> 0 then line_index :: state.special_lines
      else state.special_lines
    in
    Some { state with floorz; ceilingz; dropoffz; ceilingline; special_lines }

let check_position level mobj_index x y =
  let moving = level.setup.mobjs.(mobj_index) in
  let bbox =
    [|
      y + moving.radius;
      y - moving.radius;
      x - moving.radius;
      x + moving.radius;
    |]
  in
  let subsector = point_in_subsector level.nodes level.subsectors x y in
  let sector =
    match level.subsectors.(subsector).sector with
    | Some sector -> sector
    | None -> Doom_error.error "subsector %d has no sector" subsector
  in
  let base =
    {
      ok = true;
      floorz = level.sectors.(sector).floorheight;
      ceilingz = level.sectors.(sector).ceilingheight;
      dropoffz = level.sectors.(sector).floorheight;
      ceilingline = None;
      special_lines = [];
      thing_interactions = [];
    }
  in
  if moving.flags land mf_noclip <> 0 then base
  else
    let xl = (bbox.(boxleft) - level.blockmap.origin.x - maxradius) asr mapblockshift in
    let xh = (bbox.(boxright) - level.blockmap.origin.x + maxradius) asr mapblockshift in
    let yl = (bbox.(boxbottom) - level.blockmap.origin.y - maxradius) asr mapblockshift in
    let yh = (bbox.(boxtop) - level.blockmap.origin.y + maxradius) asr mapblockshift in
    let blocked = ref false in
    let thing_interactions = ref [] in
    for bx = xl to xh do
      for by = yl to yh do
        if not !blocked then
          ignore
            (block_things_iterator level bx by (fun other_index other ->
                 let ok, interactions =
                   check_thing_for_position level moving x y other_index other
                 in
                 thing_interactions := interactions @ !thing_interactions;
                 if not ok then (
                   blocked := true;
                   false)
                 else true))
      done
    done;
    let base = { base with thing_interactions = List.rev !thing_interactions } in
    if !blocked then { base with ok = false }
    else
      let xl = (bbox.(boxleft) - level.blockmap.origin.x) asr mapblockshift in
      let xh = (bbox.(boxright) - level.blockmap.origin.x) asr mapblockshift in
      let yl = (bbox.(boxbottom) - level.blockmap.origin.y) asr mapblockshift in
      let yh = (bbox.(boxtop) - level.blockmap.origin.y) asr mapblockshift in
      let state = ref (Some base) in
      let checked_lines = Array.make (Array.length level.lines) false in
	    for bx = xl to xh do
	      for by = yl to yh do
	        match !state with
	        | None -> ()
	        | Some current ->
	            ignore
	              (block_lines_iterator level bx by (fun line_index line ->
	                   if checked_lines.(line_index) then true
	                   else (
	                     checked_lines.(line_index) <- true;
	                     match
	                       check_line_for_position level moving bbox current
	                         line_index line
	                     with
	                     | None ->
	                         state := None;
	                         false
	                     | Some next ->
	                         state := Some next;
	                         true)))
	      done
	    done;
      match !state with None -> { base with ok = false } | Some state -> state

let base_position_at level x y =
  let subsector = point_in_subsector level.nodes level.subsectors x y in
  let sector =
    match level.subsectors.(subsector).sector with
    | Some sector -> sector
    | None -> Doom_error.error "subsector %d has no sector" subsector
  in
  let sector = level.sectors.(sector) in
  {
    ok = true;
    floorz = sector.floorheight;
    ceilingz = sector.ceilingheight;
    dropoffz = sector.floorheight;
    ceilingline = None;
    special_lines = [];
    thing_interactions = [];
  }

let things_overlapping_position level moving x y =
  let bbox =
    [|
      y + moving.radius;
      y - moving.radius;
      x - moving.radius;
      x + moving.radius;
    |]
  in
  let xl = (bbox.(boxleft) - level.blockmap.origin.x - maxradius) asr mapblockshift in
  let xh = (bbox.(boxright) - level.blockmap.origin.x + maxradius) asr mapblockshift in
  let yl = (bbox.(boxbottom) - level.blockmap.origin.y - maxradius) asr mapblockshift in
  let yh = (bbox.(boxtop) - level.blockmap.origin.y + maxradius) asr mapblockshift in
  let hits = ref [] in
  for bx = xl to xh do
    for by = yl to yh do
      ignore
        (block_things_iterator level bx by (fun other_index other ->
             if
               other.flags land (mf_solid lor Mobj_info.mf_special lor mf_shootable)
               <> 0
               && other.index <> moving.index
               && abs (other.x - x) < other.radius + moving.radius
               && abs (other.y - y) < other.radius + moving.radius
             then hits := other_index :: !hits;
             true))
    done
  done;
  List.rev !hits

let stompable_things_at_position level moving x y =
  let bbox =
    [|
      y + moving.radius;
      y - moving.radius;
      x - moving.radius;
      x + moving.radius;
    |]
  in
  let xl = (bbox.(boxleft) - level.blockmap.origin.x - maxradius) asr mapblockshift in
  let xh = (bbox.(boxright) - level.blockmap.origin.x + maxradius) asr mapblockshift in
  let yl = (bbox.(boxbottom) - level.blockmap.origin.y - maxradius) asr mapblockshift in
  let yh = (bbox.(boxtop) - level.blockmap.origin.y + maxradius) asr mapblockshift in
  let hits = ref [] in
  for bx = xl to xh do
    for by = yl to yh do
      ignore
        (block_things_iterator level bx by (fun other_index other ->
             if
               other.flags land mf_shootable <> 0
               && other.index <> moving.index
               && abs (other.x - x) < other.radius + moving.radius
               && abs (other.y - y) < other.radius + moving.radius
             then hits := other_index :: !hits;
             true))
    done
  done;
  List.rev !hits

let line_crossed level oldx oldy x y line =
  point_on_line_side level.vertexes x y line
  <> point_on_line_side level.vertexes oldx oldy line

let cross_special_line level line_index oldside mobj_index =
  let line = level.lines.(line_index) in
  let mobj = level.setup.mobjs.(mobj_index) in
  let player_crossing = is_player mobj in
  let projectile_crossing =
    match mobj.info.name with
    | "MT_ROCKET" | "MT_PLASMA" | "MT_BFG" | "MT_TROOPSHOT" | "MT_HEADSHOT"
    | "MT_BRUISERSHOT" ->
        true
    | _ -> false
  in
  let monster_allowed =
    match line.special with
    | 4 | 10 | 39 | 88 | 97 | 125 | 126 -> true
    | _ -> false
  in
  if (not player_crossing) && (projectile_crossing || not monster_allowed) then
    false
  else
    match line.special with
    | 2 | 86 -> record_line_special level line_index oldside mobj_index; true
    | 4 | 90 -> record_line_special level line_index oldside mobj_index; true
    | 23 | 38 | 60 | 82 -> record_line_special level line_index oldside mobj_index; true
    | 30 | 96 -> record_line_special level line_index oldside mobj_index; true
    | 52 -> record_line_special level line_index oldside mobj_index; true
    | 108 | 109 | 105 | 106 ->
        record_line_special level line_index oldside mobj_index;
        true
    | (39 | 97) when player_crossing ->
        record_line_special level line_index oldside mobj_index;
        true
    | (125 | 126) when not player_crossing ->
        record_line_special level line_index oldside mobj_index;
        true
    | (3 | 5 | 6 | 8 | 10 | 12 | 13 | 16 | 17 | 19 | 22 | 25 | 35 | 36 | 37
      | 40 | 44 | 53 | 54 | 56 | 57 | 58 | 59 | 72 | 73 | 74 | 75 | 76 | 77
      | 79 | 80 | 81 | 83 | 84 | 87 | 88 | 89 | 91 | 92 | 93 | 94 | 95 | 98
      | 100 | 104 | 107 | 110 | 119 | 120 | 121 | 124 | 128 | 129 | 130 | 141)
      ->
        record_line_special level line_index oldside mobj_index;
        true
    | _ -> false

let try_move level mobj_index x y =
  let mobj = level.setup.mobjs.(mobj_index) in
  let position = check_position level mobj_index x y in
  if not position.ok then (false, [])
  else if mobj.flags land mf_noclip = 0 then
    if position.ceilingz - position.floorz < mobj.height then
      (false, position.special_lines)
    else if
      mobj.flags land mf_teleport = 0
      && position.ceilingz - mobj.z < mobj.height
    then (false, position.special_lines)
    else if
      mobj.flags land mf_teleport = 0
      && position.floorz - mobj.z > 24 * Fixed.fracunit
    then (false, position.special_lines)
    else if
      mobj.flags land (mf_dropoff lor mf_float) = 0
      && position.floorz - position.dropoffz > 24 * Fixed.fracunit
    then (false, position.special_lines)
    else
      let oldx = mobj.x in
      let oldy = mobj.y in
      unset_thing_position level mobj_index;
      mobj.floorz <- position.floorz;
      mobj.ceilingz <- position.ceilingz;
      mobj.x <- x;
      mobj.y <- y;
      set_thing_position level mobj_index;
      let crossed_specials =
        if mobj.flags land (mf_teleport lor mf_noclip) <> 0 then []
        else
          position.special_lines
          |> List.filter (fun line_index ->
                 let crossed =
                   line_crossed level oldx oldy x y level.lines.(line_index)
                 in
                 if crossed then (
                   let oldside =
                     point_on_line_side level.vertexes oldx oldy
                       level.lines.(line_index)
                   in
                   ignore (cross_special_line level line_index oldside mobj_index));
                 crossed)
      in
      (true, crossed_specials)
  else
    let oldx = mobj.x in
    let oldy = mobj.y in
    unset_thing_position level mobj_index;
    mobj.floorz <- position.floorz;
    mobj.ceilingz <- position.ceilingz;
    mobj.x <- x;
    mobj.y <- y;
    set_thing_position level mobj_index;
    let crossed_specials =
      if mobj.flags land (mf_teleport lor mf_noclip) <> 0 then []
      else
        position.special_lines
        |> List.filter (fun line_index ->
               let crossed =
                 line_crossed level oldx oldy x y level.lines.(line_index)
               in
               if crossed then (
                 let oldside =
                   point_on_line_side level.vertexes oldx oldy
                     level.lines.(line_index)
                 in
                 ignore (cross_special_line level line_index oldside mobj_index));
               crossed)
    in
    (true, crossed_specials)

let explode_missile level (mobj : mobj) =
  mobj.momx <- 0;
  mobj.momy <- 0;
  mobj.momz <- 0;
  ignore (set_mobj_state level mobj mobj.info.deathstate);
  mobj.tics <- mobj.tics - (Random.p_random level.setup.rng land 3);
  if mobj.tics < 1 then mobj.tics <- 1;
  mobj.flags <- mobj.flags land lnot mf_missile;
  if mobj.info.deathsound <> 0 then
    start_sound level (SoundOriginMobj mobj.index) mobj.info.deathsound

let ceiling_line_is_sky level line_index =
  let line = level.lines.(line_index) in
  match line.backsector with
  | None -> false
  | Some sector_index ->
      String.uppercase_ascii level.sectors.(sector_index).ceilingpic = "F_SKY1"

let remove_missile_on_sky_ceiling level mobj_index x y =
  let position = check_position level mobj_index x y in
  match position.ceilingline with
  | Some line_index when ceiling_line_is_sky level line_index ->
      remove_mobj level mobj_index;
      true
  | _ -> false

let () =
  set_mobj_state_hook := set_mobj_state;
  set_psprite_hook := set_psprite;
  aim_line_attack_hook := aim_line_attack;
  line_attack_hook := line_attack;
  damage_mobj_hook := (fun level target_index damage -> damage_mobj level target_index damage);
  check_position_hook := check_position;
  try_move_hook := try_move;
  check_missile_spawn_hook :=
    (fun level missile ->
      let moved, _ = try_move level missile.index missile.x missile.y in
      if
        (not moved)
        && not
             (remove_missile_on_sky_ceiling level missile.index missile.x missile.y)
      then explode_missile level missile)

let clamp_move value =
  if value > maxmove then maxmove else if value < -maxmove then -maxmove else value

let slide_line_move level (mobj : mobj) line xmove ymove =
  match line.slopetype with
  | ST_HORIZONTAL -> (xmove, 0)
  | ST_VERTICAL -> (0, ymove)
  | ST_POSITIVE | ST_NEGATIVE ->
      let side = point_on_line_side level.vertexes mobj.x mobj.y line in
      let lineangle = Tables.point_to_angle2 0 0 line.dx line.dy in
      let lineangle = if side then lineangle + ang180 else lineangle in
      let moveangle = Tables.point_to_angle2 0 0 xmove ymove in
      let deltaangle =
        let delta = moveangle - lineangle in
        if delta > ang180 then delta + ang180 else delta
      in
      let movelen = approx_distance xmove ymove in
      let newlen = Fixed.mul movelen (Tables.fine_cosine deltaangle) in
      ( Fixed.mul newlen (Tables.fine_cosine lineangle),
        Fixed.mul newlen (Tables.fine_sine lineangle) )

let slide_blocking_line level (mobj : mobj) intercept =
  match intercept with
  | ThingIntercept _ -> None
  | LineIntercept { frac; line_index } ->
      let line = level.lines.(line_index) in
      if line.flags land Map_data.ml_twosided = 0 then
        if point_on_line_side level.vertexes mobj.x mobj.y line then None
        else Some (frac, line_index)
      else
        let opening = line_opening level.sectors line in
        if opening.openrange < mobj.height then Some (frac, line_index)
        else if opening.opentop - mobj.z < mobj.height then Some (frac, line_index)
        else if opening.openbottom - mobj.z > 24 * Fixed.fracunit then
          Some (frac, line_index)
        else None

let slide_move level mobj_index =
  let mobj = level.setup.mobjs.(mobj_index) in
  let stairstep () =
    let moved_y, _ = try_move level mobj_index mobj.x (mobj.y + mobj.momy) in
    if not moved_y then ignore (try_move level mobj_index (mobj.x + mobj.momx) mobj.y)
  in
  let rec retry hitcount =
    if hitcount = 3 then stairstep ()
    else
      let leadx, trailx =
        if mobj.momx > 0 then (mobj.x + mobj.radius, mobj.x - mobj.radius)
        else (mobj.x - mobj.radius, mobj.x + mobj.radius)
      in
      let leady, traily =
        if mobj.momy > 0 then (mobj.y + mobj.radius, mobj.y - mobj.radius)
        else (mobj.y - mobj.radius, mobj.y + mobj.radius)
      in
      let best = ref None in
      let consider intercept =
        match slide_blocking_line level mobj intercept with
        | None -> true
        | Some (frac, line_index) ->
            (match !best with
            | None -> best := Some (frac, line_index)
            | Some (best_frac, _) when frac < best_frac ->
                best := Some (frac, line_index)
            | Some _ -> ());
            false
      in
      ignore
        (path_traverse level leadx leady (leadx + mobj.momx)
           (leady + mobj.momy) pt_addlines consider);
      ignore
        (path_traverse level trailx leady (trailx + mobj.momx)
           (leady + mobj.momy) pt_addlines consider);
      ignore
        (path_traverse level leadx traily (leadx + mobj.momx)
           (traily + mobj.momy) pt_addlines consider);
      match !best with
      | None -> stairstep ()
      | Some (bestslidefrac, line_index) ->
          let bestslidefrac = bestslidefrac - 0x800 in
          if bestslidefrac > 0 then (
            let newx = Fixed.mul mobj.momx bestslidefrac in
            let newy = Fixed.mul mobj.momy bestslidefrac in
            let moved, _ = try_move level mobj_index (mobj.x + newx) (mobj.y + newy) in
            if not moved then stairstep ());
          let remaining = Fixed.fracunit - (bestslidefrac + 0x800) in
          let remaining = min remaining Fixed.fracunit in
          if remaining > 0 then (
            let xmove = Fixed.mul mobj.momx remaining in
            let ymove = Fixed.mul mobj.momy remaining in
            let xmove, ymove =
              slide_line_move level mobj level.lines.(line_index) xmove ymove
            in
            mobj.momx <- xmove;
            mobj.momy <- ymove;
            let moved, _ = try_move level mobj_index (mobj.x + xmove) (mobj.y + ymove) in
            if not moved then retry (hitcount + 1))
  in
  retry 1

let xy_movement level mobj_index =
  let mobj = level.setup.mobjs.(mobj_index) in
  if mobj.momx = 0 && mobj.momy = 0 then (
    if mobj.flags land mf_skullfly <> 0 then (
      mobj.flags <- mobj.flags land lnot mf_skullfly;
      mobj.momx <- 0;
      mobj.momy <- 0;
      mobj.momz <- 0;
      ignore (set_mobj_state level mobj mobj.info.spawnstate));
    true)
  else (
    mobj.momx <- clamp_move mobj.momx;
    mobj.momy <- clamp_move mobj.momy;
    let rec move_chunks xmove ymove =
      if xmove = 0 && ymove = 0 then true
      else
        let ptryx, ptryy, next_xmove, next_ymove =
          if abs xmove > maxmove / 2 || abs ymove > maxmove / 2 then
            (mobj.x + (xmove / 2), mobj.y + (ymove / 2), xmove / 2, ymove / 2)
          else (mobj.x + xmove, mobj.y + ymove, 0, 0)
        in
        let moved, special_lines = try_move level mobj_index ptryx ptryy in
        if moved then (
          mobj.flags <- mobj.flags land lnot mf_infloat;
          move_chunks next_xmove next_ymove)
        else if player_for_mobj level mobj <> None then (
          slide_move level mobj_index;
          true)
        else if mobj.flags land mf_missile <> 0 then (
          if not (remove_missile_on_sky_ceiling level mobj_index ptryx ptryy) then
            explode_missile level mobj;
          false)
        else (
          ignore (use_blocked_special_lines level mobj_index special_lines);
          mobj.momx <- 0;
          mobj.momy <- 0;
          true)
    in
    let still_present = move_chunks mobj.momx mobj.momy in
    if still_present && not mobj.removed then (
      if mobj.flags land (mf_missile lor mf_skullfly) <> 0 then true
      else if mobj.z > mobj.floorz then true
      else if abs mobj.momx < stopspeed && abs mobj.momy < stopspeed then (
        mobj.momx <- 0;
        mobj.momy <- 0;
        true)
      else (
        mobj.momx <- Fixed.mul mobj.momx friction;
        mobj.momy <- Fixed.mul mobj.momy friction;
        true))
    else still_present)

let z_movement level mobj_index =
  let mobj = level.setup.mobjs.(mobj_index) in
  mobj.z <- mobj.z + mobj.momz;
  (match mobj.target with
  | Some target_index
    when mobj.flags land mf_float <> 0
         && mobj.flags land (mf_skullfly lor mf_infloat) = 0 ->
      let target = level.setup.mobjs.(target_index) in
      let dist = approx_distance (mobj.x - target.x) (mobj.y - target.y) in
      let delta = target.z + (mobj.height asr 1) - mobj.z in
      if delta < 0 && dist < -(delta * 3) then mobj.z <- mobj.z - floatspeed
      else if delta > 0 && dist < delta * 3 then mobj.z <- mobj.z + floatspeed
  | _ -> ());
  if mobj.z <= mobj.floorz then (
    if mobj.flags land mf_skullfly <> 0 then mobj.momz <- -mobj.momz;
    if mobj.momz < 0 then mobj.momz <- 0;
    mobj.z <- mobj.floorz;
    if mobj.flags land mf_missile <> 0 && mobj.flags land mf_noclip = 0 then (
      explode_missile level mobj;
      false)
    else true)
  else (
    if mobj.flags land mf_nogravity = 0 then
      if mobj.momz = 0 then mobj.momz <- -2 * gravity
      else mobj.momz <- mobj.momz - gravity;
    if mobj.z + mobj.height > mobj.ceilingz then (
      if mobj.momz > 0 then mobj.momz <- 0;
      mobj.z <- mobj.ceilingz - mobj.height;
      if mobj.flags land mf_skullfly <> 0 then mobj.momz <- -mobj.momz;
      if mobj.flags land mf_missile <> 0 && mobj.flags land mf_noclip = 0 then (
        explode_missile level mobj;
        false)
      else true)
    else true)

let run_mobj_thinker level mobj_index =
  let mobj = level.setup.mobjs.(mobj_index) in
  if mobj.removed then false
  else if
    (mobj.momx <> 0 || mobj.momy <> 0 || mobj.flags land mf_skullfly <> 0)
    && not (xy_movement level mobj_index)
  then false
  else if
    (mobj.z <> mobj.floorz || mobj.momz <> 0) && not (z_movement level mobj_index)
  then false
  else if mobj.tics <> -1 then (
    mobj.tics <- mobj.tics - 1;
    if mobj.tics = 0 then
      let state = Mobj_info.state mobj.state in
      set_mobj_state level mobj state.nextstate
    else true)
  else (
    if
      mobj.flags land Mobj_info.mf_countkill <> 0
      && level.setup.skill = Nightmare
    then (
      mobj.movecount <- mobj.movecount + 1;
      if
        mobj.movecount >= 12 * 35
        && level.setup.gametic land 31 = 0
        && Random.p_random level.setup.rng <= 4
      then respawn_monster level mobj_index);
    not mobj.removed)

let run_door_thinker level door =
  let sector = level.sectors.(door.door_sector) in
  match door.door_direction with
  | 1 ->
    if sector.ceilingheight + door.door_speed >= door.door_topheight then (
      sector.ceilingheight <- door.door_topheight;
      match door.door_kind with
      | DoorRaiseThenClose | DoorBlazeRaiseThenClose ->
          door.door_direction <- 0;
          door.door_topcountdown <- door.door_topwait;
          true
      | DoorOpenStay | DoorBlazeOpenStay ->
          door.door_direction <- 0;
          false
      | DoorCloseThenOpenKind | DoorCloseStay | DoorRaiseIn5MinsKind
      | DoorBlazeCloseStay ->
          false)
    else (
      sector.ceilingheight <- sector.ceilingheight + door.door_speed;
      true)
  | 0 -> (
      door.door_topcountdown <- door.door_topcountdown - 1;
      if door.door_topcountdown <= 0 then (
        let next_direction =
          match door.door_kind with
          | DoorCloseThenOpenKind | DoorRaiseIn5MinsKind -> 1
          | DoorOpenStay | DoorRaiseThenClose | DoorCloseStay
          | DoorBlazeOpenStay | DoorBlazeRaiseThenClose | DoorBlazeCloseStay ->
              -1
        in
        door.door_direction <- next_direction;
        door.door_olddirection <- next_direction;
        start_named_sound level (SoundOriginMobj (-1))
          (match door.door_kind with
          | DoorBlazeRaiseThenClose | DoorBlazeOpenStay -> "sfx_bdcls"
          | DoorBlazeCloseStay -> "sfx_bdcls"
          | DoorCloseThenOpenKind -> "sfx_doropn"
          | DoorRaiseIn5MinsKind -> "sfx_doropn"
          | DoorRaiseThenClose | DoorOpenStay | DoorCloseStay -> "sfx_dorcls");
        true)
      else true)
  | -1 ->
      if sector.ceilingheight - door.door_speed <= sector.floorheight then (
        sector.ceilingheight <- sector.floorheight;
        match door.door_kind with
        | DoorCloseThenOpenKind ->
            door.door_direction <- 0;
            door.door_olddirection <- 1;
            door.door_topcountdown <- 35 * 30;
            true
        | DoorBlazeRaiseThenClose | DoorBlazeOpenStay | DoorBlazeCloseStay ->
            start_named_sound level (SoundOriginMobj (-1)) "sfx_bdcls";
            false
        | DoorRaiseThenClose | DoorOpenStay | DoorCloseStay
        | DoorRaiseIn5MinsKind ->
            false)
      else (
        sector.ceilingheight <- sector.ceilingheight - door.door_speed;
        true)
  | 2 -> (
      door.door_topcountdown <- door.door_topcountdown - 1;
      if door.door_topcountdown <= 0 then (
        door.door_kind <- DoorRaiseThenClose;
        door.door_direction <- 1;
        door.door_olddirection <- 1;
        start_named_sound level (SoundOriginMobj (-1)) "sfx_doropn";
        true)
      else true)
  | _ -> false

let change_sector level sector_index crush =
  let clip_thing mobj_index =
    let mobj = level.setup.mobjs.(mobj_index) in
    let onfloor = mobj.z = mobj.floorz in
    let position = check_position level mobj_index mobj.x mobj.y in
    mobj.floorz <- position.floorz;
    mobj.ceilingz <- position.ceilingz;
    if onfloor then mobj.z <- mobj.floorz
    else if mobj.z + mobj.height > mobj.ceilingz then
      mobj.z <- mobj.ceilingz - mobj.height;
    position.ceilingz - position.floorz >= mobj.height
  in
  let nofit = ref false in
  let thinglist = level.sectors.(sector_index).thinglist in
  List.iter
    (fun mobj_index ->
      if mobj_index >= 0 && mobj_index < Array.length level.setup.mobjs then
        let mobj = level.setup.mobjs.(mobj_index) in
        if not mobj.removed then
          if clip_thing mobj_index then ()
          else if mobj.health <= 0 then (
            ignore (set_mobj_state level mobj 0);
            mobj.flags <- mobj.flags land lnot mf_solid;
            mobj.height <- 0)
          else if mobj.flags land mf_dropped <> 0 then remove_mobj level mobj_index
          else if mobj.flags land mf_shootable <> 0 then (
            nofit := true;
            if crush && level.setup.gametic land 3 = 0 then (
              ignore (damage_mobj level mobj_index 10);
              let blood =
                spawn_runtime_mobj level (require_mobj_info "MT_BLOOD") mobj.x
                  mobj.y (mobj.z + (mobj.height asr 1))
              in
              blood.momx <-
                (Random.p_random level.setup.rng - Random.p_random level.setup.rng)
                lsl 12;
              blood.momy <-
                (Random.p_random level.setup.rng - Random.p_random level.setup.rng)
                lsl 12)))
    thinglist;
  !nofit

let run_floor_thinker level floor =
  let sector = level.sectors.(floor.floor_sector) in
  if floor.floor_direction = -1 then
    if sector.floorheight - floor.floor_speed <= floor.floor_destheight then (
      let lastheight = sector.floorheight in
      sector.floorheight <- floor.floor_destheight;
      if change_sector level floor.floor_sector floor.floor_crush then (
        sector.floorheight <- lastheight;
        ignore (change_sector level floor.floor_sector floor.floor_crush));
      Option.iter
        (fun (floorpic, special) ->
          sector.floorpic <- floorpic;
          sector.special <- special)
        floor.floor_change;
      start_named_sound level (SoundOriginMobj (-1)) "sfx_pstop";
      false)
    else (
      let lastheight = sector.floorheight in
      sector.floorheight <- sector.floorheight - floor.floor_speed;
      if change_sector level floor.floor_sector floor.floor_crush then (
        sector.floorheight <- lastheight;
        ignore (change_sector level floor.floor_sector floor.floor_crush));
      if level.setup.gametic land 7 = 0 then
        start_named_sound level (SoundOriginMobj (-1)) "sfx_stnmov";
      true)
  else if floor.floor_direction = 1 then
    if sector.floorheight + floor.floor_speed >= floor.floor_destheight then (
      let lastheight = sector.floorheight in
      sector.floorheight <- floor.floor_destheight;
      if change_sector level floor.floor_sector floor.floor_crush then (
        sector.floorheight <- lastheight;
        ignore (change_sector level floor.floor_sector floor.floor_crush));
      Option.iter
        (fun (floorpic, special) ->
          sector.floorpic <- floorpic;
          sector.special <- special)
        floor.floor_change;
      start_named_sound level (SoundOriginMobj (-1)) "sfx_pstop";
      false)
    else (
      sector.floorheight <- sector.floorheight + floor.floor_speed;
      ignore (change_sector level floor.floor_sector floor.floor_crush);
      if level.setup.gametic land 7 = 0 then
        start_named_sound level (SoundOriginMobj (-1)) "sfx_stnmov";
      true)
  else false

let run_plat_thinker level plat =
  let sector = level.sectors.(plat.plat_sector) in
  let move_floor dest crush =
    let lastheight = sector.floorheight in
    sector.floorheight <- dest;
    let blocked = change_sector level plat.plat_sector crush in
    if blocked then (
      sector.floorheight <- lastheight;
      ignore (change_sector level plat.plat_sector crush));
    blocked
  in
  match plat.plat_status with
  | PlatUp ->
      let blocked =
        if sector.floorheight + plat.plat_speed >= plat.plat_high then (
          ignore (move_floor plat.plat_high plat.plat_crush);
          false)
        else move_floor (sector.floorheight + plat.plat_speed) plat.plat_crush
      in
      if blocked && not plat.plat_crush then (
        plat.plat_count <- plat.plat_wait;
        plat.plat_status <- PlatDown;
        start_named_sound level (SoundOriginMobj (-1)) "sfx_pstart";
        true)
      else if sector.floorheight = plat.plat_high then (
        plat.plat_count <- plat.plat_wait;
        plat.plat_status <- PlatWaiting;
        start_named_sound level (SoundOriginMobj (-1)) "sfx_pstop";
        match plat.plat_kind with
        | PlatDownWaitUpStayKind | PlatBlazeDownWaitUpStayKind
        | PlatRaiseAndChangeKind | PlatRaiseToNearestAndChangeKind ->
            false
        | PlatPerpetualRaiseKind -> true)
      else (
        (match plat.plat_kind with
        | PlatRaiseAndChangeKind | PlatRaiseToNearestAndChangeKind ->
            if level.setup.gametic land 7 = 0 then
              start_named_sound level (SoundOriginMobj (-1)) "sfx_stnmov"
        | PlatPerpetualRaiseKind | PlatDownWaitUpStayKind
        | PlatBlazeDownWaitUpStayKind ->
            ());
        true)
  | PlatDown ->
      if sector.floorheight - plat.plat_speed <= plat.plat_low then (
        ignore (move_floor plat.plat_low false);
        plat.plat_count <- plat.plat_wait;
        plat.plat_status <- PlatWaiting;
        start_named_sound level (SoundOriginMobj (-1)) "sfx_pstop";
        true)
      else (
        ignore (move_floor (sector.floorheight - plat.plat_speed) false);
        true)
  | PlatWaiting ->
      plat.plat_count <- plat.plat_count - 1;
      if plat.plat_count = 0 then (
        plat.plat_status <-
          (if sector.floorheight = plat.plat_low then PlatUp else PlatDown);
        start_named_sound level (SoundOriginMobj (-1)) "sfx_pstart");
      true
  | PlatInStasis -> true

let run_light_thinker level light =
  let sector = level.sectors.(light.light_sector) in
  (match light.light_kind with
  | StrobeKind ->
      light.light_count <- light.light_count - 1;
      if light.light_count = 0 then
        if sector.lightlevel = light.light_minlight then (
          sector.lightlevel <- light.light_maxlight;
          light.light_count <- light.light_brighttime)
        else (
          sector.lightlevel <- light.light_minlight;
          light.light_count <- light.light_darktime)
  | LightFlashKind ->
      light.light_count <- light.light_count - 1;
      if light.light_count = 0 then
        if sector.lightlevel = light.light_maxlight then (
          sector.lightlevel <- light.light_minlight;
          light.light_count <-
            (Random.p_random level.setup.rng land light.light_darktime) + 1)
        else (
          sector.lightlevel <- light.light_maxlight;
          light.light_count <-
            (Random.p_random level.setup.rng land light.light_brighttime) + 1)
  | FireFlickerKind ->
      light.light_count <- light.light_count - 1;
      if light.light_count = 0 then (
        let amount = (Random.p_random level.setup.rng land 3) * 16 in
        sector.lightlevel <-
          (if sector.lightlevel - amount < light.light_minlight then
             light.light_minlight
           else light.light_maxlight - amount);
        light.light_count <- 4)
  | GlowKind ->
      if light.light_direction = -1 then (
        sector.lightlevel <- sector.lightlevel - glow_speed;
        if sector.lightlevel <= light.light_minlight then (
          sector.lightlevel <- sector.lightlevel + glow_speed;
          light.light_direction <- 1))
      else if light.light_direction = 1 then (
        sector.lightlevel <- sector.lightlevel + glow_speed;
        if sector.lightlevel >= light.light_maxlight then (
          sector.lightlevel <- sector.lightlevel - glow_speed;
          light.light_direction <- -1)));
  true

let run_button_thinker level button =
  button.button_timer <- button.button_timer - 1;
  if button.button_timer > 0 then true
  else (
    let line = level.lines.(button.button_line) in
    let front_side, _ = line.sidenum in
    if front_side >= 0 then (
      let side = level.sides.(front_side) in
      (match button.button_where with
      | ButtonTop -> side.toptexture <- button.button_texture
      | ButtonMiddle -> side.midtexture <- button.button_texture
      | ButtonBottom -> side.bottomtexture <- button.button_texture);
      start_named_sound level SoundOriginGlobal "sfx_swtchn");
    false)

let run_ceiling_thinker level ceiling =
  let sector = level.sectors.(ceiling.ceiling_sector) in
  let move_to height crush =
    let lastheight = sector.ceilingheight in
    sector.ceilingheight <- height;
    let blocked = change_sector level ceiling.ceiling_sector crush in
    if blocked then (
      sector.ceilingheight <- lastheight;
      ignore (change_sector level ceiling.ceiling_sector crush));
    blocked
  in
  let keep_moving () =
    if level.setup.gametic land 7 = 0
       && ceiling.ceiling_kind <> CeilingSilentCrushAndRaiseKind
    then
      start_named_sound level (SoundOriginMobj (-1)) "sfx_stnmov";
    true
  in
  match ceiling.ceiling_direction with
  | 0 -> true
  | -1 ->
      if sector.ceilingheight - ceiling.ceiling_speed <= ceiling.ceiling_bottomheight
      then (
        ignore (move_to ceiling.ceiling_bottomheight ceiling.ceiling_crush);
        match ceiling.ceiling_kind with
        | CeilingSilentCrushAndRaiseKind ->
            start_named_sound level (SoundOriginMobj (-1)) "sfx_pstop";
            ceiling.ceiling_speed <- ceiling_speed;
            ceiling.ceiling_direction <- 1;
            true
        | CeilingCrushAndRaiseKind ->
            ceiling.ceiling_speed <- ceiling_speed;
            ceiling.ceiling_direction <- 1;
            true
        | CeilingFastCrushAndRaiseKind ->
            ceiling.ceiling_direction <- 1;
            true
        | CeilingLowerAndCrushKind | CeilingLowerToFloorKind -> false
        | CeilingRaiseToHighestKind -> false)
      else (
        let blocked =
          move_to
            (sector.ceilingheight - ceiling.ceiling_speed)
            ceiling.ceiling_crush
        in
        (if blocked then
           match ceiling.ceiling_kind with
           | CeilingSilentCrushAndRaiseKind | CeilingCrushAndRaiseKind
           | CeilingLowerAndCrushKind ->
               ceiling.ceiling_speed <- ceiling_speed / 8
           | CeilingLowerToFloorKind | CeilingRaiseToHighestKind
           | CeilingFastCrushAndRaiseKind ->
               ());
        keep_moving ())
  | 1 ->
      if sector.ceilingheight + ceiling.ceiling_speed >= ceiling.ceiling_topheight
      then (
        ignore (move_to ceiling.ceiling_topheight false);
        match ceiling.ceiling_kind with
        | CeilingRaiseToHighestKind -> false
        | CeilingSilentCrushAndRaiseKind ->
            start_named_sound level (SoundOriginMobj (-1)) "sfx_pstop";
            ceiling.ceiling_direction <- -1;
            true
        | CeilingFastCrushAndRaiseKind | CeilingCrushAndRaiseKind ->
            ceiling.ceiling_direction <- -1;
            true
        | CeilingLowerAndCrushKind | CeilingLowerToFloorKind -> false)
      else (
        ignore (move_to (sector.ceilingheight + ceiling.ceiling_speed) false);
        keep_moving ())
  | _ -> false

let run_thinkers level =
  level.setup.gametic <- level.setup.gametic + 1;
  (match level.setup.level_time_count with
  | None -> ()
  | Some count ->
      let next = count - 1 in
      if next <= 0 then (
        level.setup.level_time_count <- None;
        finish_players_for_exit level;
        level.setup.special_events <-
          ExitLevel { source = None } :: level.setup.special_events)
      else level.setup.level_time_count <- Some next);
  Array.iter
    (fun line_index ->
      if line_index >= 0 && line_index < Array.length level.lines then
        let line = level.lines.(line_index) in
        if line.special = 48 then
        let front_side, _ = line.sidenum in
        if front_side >= 0 && front_side < Array.length level.sides then
          level.sides.(front_side).textureoffset <-
            level.sides.(front_side).textureoffset + Fixed.fracunit)
    level.setup.line_specials;
  Array.iter
    (fun mobj_index ->
      if mobj_index >= 0 && mobj_index < Array.length level.setup.mobjs then
        ignore (run_mobj_thinker level mobj_index))
    level.setup.thinkers;
  Array.iter
    (function
      | Some player -> player_think level player
      | None -> ())
    level.setup.players;
  if level.setup.netgame then
    Array.iter
      (function
        | Some player when player.reborn -> player_reborn level player
        | _ -> ())
      level.setup.players;
  level.setup.door_thinkers <-
    List.filter (run_door_thinker level) level.setup.door_thinkers;
  level.setup.floor_thinkers <-
    List.filter (run_floor_thinker level) level.setup.floor_thinkers;
  level.setup.ceiling_thinkers <-
    List.filter (run_ceiling_thinker level) level.setup.ceiling_thinkers;
  level.setup.plat_thinkers <-
    List.filter (run_plat_thinker level) level.setup.plat_thinkers;
  level.setup.light_thinkers <-
    List.filter (run_light_thinker level) level.setup.light_thinkers;
  level.setup.button_thinkers <-
    List.filter (run_button_thinker level) level.setup.button_thinkers;
  respawn_specials level;
  level.setup.thinkers <-
    Array.of_list
      (Array.fold_right
         (fun mobj_index acc ->
           if mobj_index >= 0 && mobj_index < Array.length level.setup.mobjs
              && not level.setup.mobjs.(mobj_index).removed
           then mobj_index :: acc
           else acc)
         level.setup.thinkers [])

let spawn_sector_specials level =
  Array.iteri
    (fun sector_index (sector : sector) ->
      match sector.special with
      | 1 -> add_light_flash level sector_index
      | 2 -> add_strobe_light level sector_index fast_dark_time false
      | 3 -> add_strobe_light level sector_index slow_dark_time false
      | 4 ->
          add_strobe_light level sector_index fast_dark_time false;
          sector.special <- 4
      | 8 -> add_glowing_light level sector_index
      | 9 -> ()
      | 12 -> add_strobe_light level sector_index slow_dark_time true
      | 13 -> add_strobe_light level sector_index fast_dark_time true
      | 17 -> add_fire_flicker level sector_index
      | 10 -> spawn_door_close_in_30 level sector_index
      | 14 -> spawn_door_raise_in_5_mins level sector_index
      | _ -> ())
    level.sectors

let spawn_line_specials level =
  level.setup.line_specials <-
    level.lines
    |> Array.mapi (fun line_index line -> if line.special = 48 then Some line_index else None)
    |> Array.to_list
    |> List.filter_map Fun.id
    |> Array.of_list

let thing_height_clip level mobj_index =
  let mobj = level.setup.mobjs.(mobj_index) in
  let onfloor = mobj.z = mobj.floorz in
  let position = check_position level mobj_index mobj.x mobj.y in
  mobj.floorz <- position.floorz;
  mobj.ceilingz <- position.ceilingz;
  if onfloor then mobj.z <- mobj.floorz
  else if mobj.z + mobj.height > mobj.ceilingz then
    mobj.z <- mobj.ceilingz - mobj.height;
  position.ceilingz - position.floorz >= mobj.height

let is_map30 level = String.uppercase_ascii level.name = "MAP30"

let teleport_move level mobj_index x y =
  let mobj = level.setup.mobjs.(mobj_index) in
  let position = base_position_at level x y in
  let contacts = stompable_things_at_position level mobj x y in
  let can_stomp = is_player mobj || is_map30 level in
  if (not can_stomp) && contacts <> [] then (false, [])
  else (
    List.iter
      (fun other_index ->
        ignore (damage_mobj ~source_index:mobj_index level other_index 10000))
      contacts;
    unset_thing_position level mobj_index;
    mobj.floorz <- position.floorz;
    mobj.ceilingz <- position.ceilingz;
    mobj.x <- x;
    mobj.y <- y;
    set_thing_position level mobj_index;
    (true, contacts))

let () = teleport_move_hook := teleport_move

let spawn_map_things (options : spawn_options) sectors subsectors nodes blockmap
    things =
  let playerstarts = Array.make maxplayers None in
  let deathmatchstarts = ref [] in
  let spawned = ref [] in
  let mobjs = ref [] in
  let total_kills = ref 0 in
  let total_items = ref 0 in
  let rng = Random.create () in
  let spawn (info : Mobj_info.t) thing class_ flags =
    let index = List.length !mobjs in
    let flags =
      if info.name = "MT_PLAYER" && thing.Map_data.type_ > 1 then
        flags lor ((thing.type_ - 1) lsl Mobj_info.mf_transshift)
      else flags
    in
    let mobj = spawn_mobj options sectors subsectors nodes blockmap rng index info thing flags in
    if class_ = Mobj && mobj.tics > 0 then
      mobj.tics <- 1 + (Random.p_random rng mod mobj.tics);
    mobjs := mobj :: !mobjs;
    spawned :=
      {
        thing;
        class_;
        angle = mobj.angle;
        flags;
        z_on_ceiling = info.Mobj_info.flags land Mobj_info.mf_spawnceiling <> 0;
      }
      :: !spawned
  in
  Array.iter
    (fun (thing : Map_data.thing) ->
      if thing.type_ = 11 then (
        if List.length !deathmatchstarts < max_deathmatch_starts then
          deathmatchstarts := thing :: !deathmatchstarts)
      else if thing.type_ >= 1 && thing.type_ <= maxplayers then (
        playerstarts.(thing.type_ - 1) <- Some thing;
        if not options.deathmatch then spawn Mobj_info.table.(0) thing Player_start Mobj_info.table.(0).flags)
      else if
        (not options.commercial)
        && List.mem thing.type_ doom2_only_monsters
      then ()
      else if should_spawn_by_skill options thing then
        match Mobj_info.by_doomednum thing.type_ with
        | None ->
            Doom_error.error "P_SpawnMapThing: Unknown type %i at (%i, %i)"
              thing.type_ thing.x thing.y
        | Some info ->
            if options.deathmatch && info.flags land Mobj_info.mf_notdmatch <> 0 then ()
            else if
              options.nomonsters
              && (info.name = "MT_SKULL"
                 || info.flags land Mobj_info.mf_countkill <> 0)
            then ()
            else (
              if info.flags land Mobj_info.mf_countkill <> 0 then incr total_kills;
              if info.flags land Mobj_info.mf_countitem <> 0 then incr total_items;
              let flags =
                if thing.options land mtf_ambush <> 0 then
                  info.flags lor Mobj_info.mf_ambush
                else info.flags
              in
              spawn info thing Mobj flags))
    things;
  let () =
    if options.deathmatch && !deathmatchstarts <> [] then
      let starts = List.rev !deathmatchstarts in
      let selections = List.length starts in
      if selections < 4 then
        Doom_error.error "Only %i deathmatch spots, 4 required" selections;
      let start = List.nth starts (Random.p_random rng mod selections) in
      let player_start = { start with Map_data.type_ = 1 } in
      spawn Mobj_info.table.(0) player_start Deathmatch_start Mobj_info.table.(0).flags
  in
  let mobjs = !mobjs |> List.rev |> Array.of_list in
  let mobjs =
    Array.mapi (fun index mobj -> { mobj with index }) mobjs
  in
  let players = Array.make maxplayers None in
  Array.iter
    (fun mobj ->
      if is_player mobj && mobj.spawnpoint.Map_data.type_ >= 1
         && mobj.spawnpoint.type_ <= maxplayers
      then
        let player =
          let cards = Array.make numcards false in
          let () =
            if options.deathmatch then
              Array.fill cards 0 (Array.length cards) true
          in
          {
            mobj_index = mobj.index;
            health = mobj.health;
            armorpoints = 0;
            armortype = 0;
            cards;
            powers = Array.make numpowers 0;
            weaponowned =
              Array.init numweapons (fun weapon ->
                  weapon = wp_fist || weapon = wp_pistol);
            ammo = Array.copy initial_ammo;
            maxammo = Array.copy maxammo;
            backpack = false;
            itemcount = 0;
            killcount = 0;
            secretcount = 0;
            frags = Array.make maxplayers 0;
            bonuscount = 0;
            damagecount = 0;
            message = None;
            extralight = 0;
            fixedcolormap = 0;
            viewz = Fixed.fracunit;
            viewheight;
            deltaviewheight = 0;
            bob = 0;
            attacker = None;
            dead = false;
            reborn = false;
            godmode = false;
            noclip = false;
            nomomentum = false;
            droppedweapon = None;
            pendingweapon = wp_pistol;
            readyweapon = wp_pistol;
            cmd_forwardmove = 0;
            cmd_sidemove = 0;
            cmd_angleturn = 0;
            cmd_buttons = 0;
            attack_button = false;
            attackdown = false;
            usedown = false;
            refire = 0;
            psprites =
              Array.init numpsprites (fun _ ->
                  {
                    ps_state = 0;
                    ps_state_name = "S_NULL";
                    ps_sprite = (Mobj_info.state 0).sprite;
                    ps_frame = (Mobj_info.state 0).frame;
                    ps_tics = -1;
                    sx = Fixed.fracunit;
                    sy = weaponbottom;
                  });
          }
        in
        players.(mobj.spawnpoint.type_ - 1) <- Some player)
    mobjs;
  let blocklinks = link_mobjs sectors blockmap mobjs in
  {
    skill = options.skill;
    commercial = options.commercial;
    shareware = options.shareware;
    deathmatch = options.deathmatch;
    deathmatch_mode =
      (if options.deathmatch && options.deathmatch_mode = 0 then 1
       else options.deathmatch_mode);
    netgame = options.netgame;
    playerstarts;
    deathmatchstarts = !deathmatchstarts |> List.rev |> Array.of_list;
    spawned_things = !spawned |> List.rev |> Array.of_list;
    mobjs;
    players;
    thinkers = Array.map (fun mobj -> mobj.index) mobjs;
    blocklinks;
    sound_events = [];
    special_events = [];
    tactile_events = [];
    door_thinkers = [];
    floor_thinkers = [];
    ceiling_thinkers = [];
    plat_thinkers = [];
    light_thinkers = [];
    button_thinkers = [];
    line_specials = [||];
    brain_targets = [||];
    brain_target_on = 0;
    brain_easy = false;
    gametic = 0;
    level_time_count =
      (if options.deathmatch then
         match options.timer_minutes with
         | Some minutes -> Some (minutes * 60 * 35)
         | None ->
             if options.avg_timer then Some (20 * 60 * 35) else None
       else None);
    item_respawn_queue = Array.make item_queue_size None;
    item_respawn_head = 0;
    item_respawn_tail = 0;
    body_queue = Array.make body_queue_size None;
    body_queue_slot = 0;
    rng;
    total_kills = !total_kills;
    total_items = !total_items;
    total_secret =
      Array.fold_left
        (fun count (sector : sector) ->
          if sector.special = 9 then count + 1 else count)
        0 sectors;
  }

let group_lines (sectors : sector array) (vertexes : vertex array)
    (lines : line array) (subsectors : subsector array) (segs : seg array)
    blockmap =
  Array.iteri
    (fun i ss ->
      require_index "subsector firstseg" segs ss.firstline;
      if ss.numlines > 0 then ss.sector <- Some segs.(ss.firstline).frontsector
      else Doom_error.error "subsector %d has no segs" i)
    subsectors;
  let per_sector = Array.make (Array.length sectors) [] in
  Array.iteri
    (fun i (line : line) ->
      let add sector =
        require_index "line sector" sectors sector;
        per_sector.(sector) <- i :: per_sector.(sector)
      in
      Option.iter add line.frontsector;
      match line.backsector with
      | Some back when Some back <> line.frontsector -> add back
      | _ -> ())
    lines;
  Array.iteri
    (fun sector_index sector ->
      let line_indices = List.rev per_sector.(sector_index) |> Array.of_list in
      sector.line_indices <- line_indices;
      if Array.length line_indices > 0 then (
        let bbox =
          [|
            Int32.to_int Int32.min_int;
            Int32.to_int Int32.max_int;
            Int32.to_int Int32.max_int;
            Int32.to_int Int32.min_int;
          |]
        in
        let add_point (p : vertex) =
          bbox.(boxtop) <- max bbox.(boxtop) p.y;
          bbox.(boxbottom) <- min bbox.(boxbottom) p.y;
          bbox.(boxleft) <- min bbox.(boxleft) p.x;
          bbox.(boxright) <- max bbox.(boxright) p.x
        in
        Array.iter
          (fun line_index ->
            let line : line = lines.(line_index) in
            add_point vertexes.(line.v1);
            add_point vertexes.(line.v2))
          line_indices;
        sector.soundorg <-
          {
            x = (bbox.(boxright) + bbox.(boxleft)) / 2;
            y = (bbox.(boxtop) + bbox.(boxbottom)) / 2;
          };
        let clamp lo hi v = max lo (min hi v) in
        let block_top =
          (bbox.(boxtop) - blockmap.origin.y + maxradius) asr mapblockshift
        in
        let block_bottom =
          (bbox.(boxbottom) - blockmap.origin.y - maxradius) asr mapblockshift
        in
        let block_right =
          (bbox.(boxright) - blockmap.origin.x + maxradius) asr mapblockshift
        in
        let block_left =
          (bbox.(boxleft) - blockmap.origin.x - maxradius) asr mapblockshift
        in
        sector.blockbox.(boxtop) <- clamp 0 (blockmap.height - 1) block_top;
        sector.blockbox.(boxbottom) <- clamp 0 (blockmap.height - 1) block_bottom;
        sector.blockbox.(boxright) <- clamp 0 (blockmap.width - 1) block_right;
        sector.blockbox.(boxleft) <- clamp 0 (blockmap.width - 1) block_left))
    sectors

let level_lump wad label offset =
  Wad.cache_lump_num wad (label + Map_data.lump_index_to_offset offset)

let map_name ~commercial ~episode ~map =
  if commercial then Printf.sprintf "MAP%02d" map
  else Printf.sprintf "E%dM%d" episode map

let commercial_map_name name =
  let name = String.uppercase_ascii name in
  String.length name >= 3 && String.sub name 0 3 = "MAP"

let spawn_options_for_map_name ?(base = default_spawn_options) name =
  { base with commercial = commercial_map_name name }

let load_by_name ?(spawn_options = default_spawn_options) wad name =
  let label = Wad.get_num_for_name wad name in
  let blockmap = load_blockmap (level_lump wad label ML_BLOCKMAP) in
  let vertexes = load_vertexes (level_lump wad label ML_VERTEXES) in
  let sectors = load_sectors (level_lump wad label ML_SECTORS) in
  let sides = load_sides sectors (level_lump wad label ML_SIDEDEFS) in
  let lines = load_lines vertexes sides (level_lump wad label ML_LINEDEFS) in
  let subsectors = load_subsectors (level_lump wad label ML_SSECTORS) in
  let nodes = load_nodes (level_lump wad label ML_NODES) in
  let segs = load_segs vertexes sides lines (level_lump wad label ML_SEGS) in
  let rejectmatrix = level_lump wad label ML_REJECT in
  let texture_heights = Texture_info.load_heights wad in
  group_lines sectors vertexes lines subsectors segs blockmap;
  let things = Map_data.parse_things (level_lump wad label ML_THINGS) in
  let setup =
    spawn_map_things { spawn_options with commercial = spawn_options.commercial }
      sectors subsectors nodes blockmap things
  in
  let level =
    {
    name = String.uppercase_ascii name;
    vertexes;
    sectors;
    sides;
    lines;
    subsectors;
    nodes;
    segs;
    blockmap;
    rejectmatrix;
    things;
    texture_heights;
    setup;
    }
  in
  Array.iter
    (function Some player -> setup_psprites level player | None -> ())
    level.setup.players;
  spawn_sector_specials level;
  spawn_line_specials level;
  level

let setup_level ?spawn_options wad ~commercial ~episode ~map =
  let spawn_options =
    match spawn_options with
    | None -> { default_spawn_options with commercial }
    | Some options -> { options with commercial }
  in
  load_by_name ~spawn_options wad (map_name ~commercial ~episode ~map)
