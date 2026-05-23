type window = nativeint
type audio = nativeint

external init : string -> int -> int -> window = "doomport_sdl_init"
external init_audio : int -> audio = "doomport_sdl_init_audio"
external queue_audio : audio -> bytes -> unit = "doomport_sdl_queue_audio"
external close_audio : audio -> unit = "doomport_sdl_close_audio"
external clear : window -> int -> int -> int -> unit = "doomport_sdl_clear"

external draw_line :
  window -> int -> int -> int -> int -> int -> int -> int -> unit
  = "doomport_sdl_draw_line_byte" "doomport_sdl_draw_line"

external fill_rect :
  window -> int -> int -> int -> int -> int -> int -> int -> unit
  = "doomport_sdl_fill_rect_byte" "doomport_sdl_fill_rect"

external draw_rgba :
  window -> bytes -> int -> int -> int -> int -> int -> int -> unit
  = "doomport_sdl_draw_rgba_byte" "doomport_sdl_draw_rgba"

external present : window -> unit = "doomport_sdl_present"
external read_pixels : window -> int -> int -> bytes = "doomport_sdl_read_pixels"
external poll_event : unit -> int = "doomport_sdl_poll_event"
external key_mask : unit -> int = "doomport_sdl_key_mask"
external mouse_delta_x : unit -> int = "doomport_sdl_mouse_delta_x"
external set_relative_mouse : bool -> unit = "doomport_sdl_set_relative_mouse"
external delay : int -> unit = "doomport_sdl_delay"
external destroy : window -> unit = "doomport_sdl_destroy"

let event_none = 0
let event_quit = 1
let event_escape = 2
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
