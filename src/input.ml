type command = {
  forwardmove : int;
  sidemove : int;
  angleturn : int;
  buttons : int;
}

let key_forward = 1
let key_backward = 2
let key_left = 4
let key_right = 8
let key_turn_left = 16
let key_turn_right = 32
let key_use = 64
let key_attack = 128
let key_run = 256
let key_weapon_1 = 512
let key_weapon_2 = 1024
let key_weapon_3 = 2048
let key_weapon_4 = 4096
let key_weapon_5 = 8192
let key_weapon_6 = 16384
let key_weapon_7 = 32768

let command_from_mask ?(mouse_dx = 0) mask =
  let running = mask land key_run <> 0 in
  let forward_speed = if running then 0x32 else 0x19 in
  let side_speed = if running then 0x28 else 0x18 in
  let turn_speed = if running then 1280 else 640 in
  let forwardmove =
    (if mask land key_forward <> 0 then forward_speed else 0)
    - (if mask land key_backward <> 0 then forward_speed else 0)
  in
  let sidemove =
    (if mask land key_right <> 0 then side_speed else 0)
    - (if mask land key_left <> 0 then side_speed else 0)
  in
  let angleturn =
    (if mask land key_turn_left <> 0 then turn_speed else 0)
    - (if mask land key_turn_right <> 0 then turn_speed else 0)
    - (mouse_dx * 8)
  in
  let buttons =
    (if mask land key_use <> 0 then Level.bt_use else 0)
    lor if mask land key_attack <> 0 then Level.bt_attack else 0
  in
  let weapon_button key weapon buttons =
    if mask land key <> 0 then
      buttons lor Level.bt_change lor (weapon lsl Level.bt_weaponshift)
    else buttons
  in
  let buttons =
    buttons
    |> weapon_button key_weapon_1 Level.wp_fist
    |> weapon_button key_weapon_2 Level.wp_pistol
    |> weapon_button key_weapon_3 Level.wp_shotgun
    |> weapon_button key_weapon_4 Level.wp_chaingun
    |> weapon_button key_weapon_5 Level.wp_missile
    |> weapon_button key_weapon_6 Level.wp_plasma
    |> weapon_button key_weapon_7 Level.wp_bfg
  in
  { forwardmove; sidemove; angleturn; buttons }
