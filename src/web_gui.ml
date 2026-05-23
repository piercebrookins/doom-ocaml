let width = 640
let height = 400

type assets = {
  wad : Doomport.Wad.t;
  palette : Doomport.Gfx.rgb array;
  textures : (string, Doomport.Gfx.texture) Hashtbl.t;
}

let usage () =
  Printf.eprintf
    "usage: doom-ocaml-web-gui --smoke <file.wad> <map> <frames> | \
     --export-html <file.wad> <map> <output.html>\n%!";
  exit 2

let uppercase_starts_with s prefix =
  let s = String.uppercase_ascii s in
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let spawn_options_for_map_name map_name =
  Doomport.Level.spawn_options_for_map_name map_name

let set_pixel pixels x y r g b =
  if x >= 0 && x < width && y >= 0 && y < height then (
    let off = ((y * width) + x) * 4 in
    Bytes.set pixels off (Char.chr r);
    Bytes.set pixels (off + 1) (Char.chr g);
    Bytes.set pixels (off + 2) (Char.chr b);
    Bytes.set pixels (off + 3) (Char.chr 255))

let fill pixels r g b =
  for y = 0 to height - 1 do
    for x = 0 to width - 1 do
      set_pixel pixels x y r g b
    done
  done

let fill_rect pixels x y w h r g b =
  for yy = max 0 y to min (height - 1) (y + h - 1) do
    for xx = max 0 x to min (width - 1) (x + w - 1) do
      set_pixel pixels xx yy r g b
    done
  done

let draw_line pixels x0 y0 x1 y1 r g b =
  let dx = abs (x1 - x0) in
  let sx = if x0 < x1 then 1 else -1 in
  let dy = -abs (y1 - y0) in
  let sy = if y0 < y1 then 1 else -1 in
  let rec loop x y err =
    set_pixel pixels x y r g b;
    if x <> x1 || y <> y1 then
      let e2 = 2 * err in
      let x, err = if e2 >= dy then (x + sx, err + dy) else (x, err) in
      let y, err = if e2 <= dx then (y + sy, err + dx) else (y, err) in
      loop x y err
  in
  loop x0 y0 (dx + dy)

let angle_to_radians angle =
  Int64.(
    to_float (logand (of_int angle) 0xffffffffL)
    *. 2.0 *. Float.pi /. 4294967296.0)

let angle_diff_unsigned a b =
  Int64.(
    to_int
      (logand
         (sub (logand (of_int a) 0xffffffffL) (logand (of_int b) 0xffffffffL))
         0xffffffffL))

let sprite_rotation view_angle thing_angle =
  let shifted =
    angle_diff_unsigned view_angle thing_angle
    + ((Doomport.Level.ang45 / 2) * 9)
  in
  ((shifted lsr 29) land 7) + 1

let sprite_rotation_for_viewer (viewer : Doomport.Level.mobj)
    (thing : Doomport.Level.mobj) =
  let view_angle =
    Doomport.Tables.point_to_angle2 thing.x thing.y viewer.x viewer.y
  in
  sprite_rotation view_angle thing.angle

let line_color (line : Doomport.Level.line) =
  if line.backsector = None then (184, 182, 170)
  else if line.special <> 0 then (212, 150, 68)
  else (72, 98, 116)

let create_assets wad =
  let palette = Doomport.Gfx.load_palette wad in
  { wad; palette; textures = Doomport.Gfx.load_textures wad palette }

let texture_for_line assets (level : Doomport.Level.t) (line : Doomport.Level.line) =
  let side_index, _ = line.sidenum in
  if side_index < 0 || side_index >= Array.length level.sides then None
  else
    let side = level.sides.(side_index) in
    let name =
      if line.backsector = None then side.midtexture
      else if side.midtexture <> "" && side.midtexture <> "-" then side.midtexture
      else if side.bottomtexture <> "" && side.bottomtexture <> "-" then
        side.bottomtexture
      else side.toptexture
    in
    match Doomport.Gfx.texture_for_name assets.textures name with
    | None -> None
    | Some texture -> Some (side, texture)

let texture_color assets (texture : Doomport.Gfx.texture) tex_x tex_y =
  let x = ((tex_x mod texture.width) + texture.width) mod texture.width in
  let y = ((tex_y mod texture.height) + texture.height) mod texture.height in
  match texture.indexes.((y * texture.width) + x) with
  | None -> None
  | Some index ->
      let color = assets.palette.(index land 0xff) in
      Some (color.r, color.g, color.b)

let draw_patch_scaled assets pixels (patch : Doomport.Gfx.rgba_patch) dst_x dst_y
    dst_w dst_h =
  for y = 0 to dst_h - 1 do
    let src_y = y * patch.height / max 1 dst_h in
    let screen_y = dst_y + y in
    if screen_y >= 0 && screen_y < height then
      for x = 0 to dst_w - 1 do
        let src_x = x * patch.width / max 1 dst_w in
        let screen_x = dst_x + x in
        if screen_x >= 0 && screen_x < width then
          match patch.indexes.((src_y * patch.width) + src_x) with
          | None -> ()
          | Some index ->
              let color : Doomport.Gfx.rgb = assets.palette.(index land 0xff) in
              set_pixel pixels screen_x screen_y color.r color.g color.b
      done
  done

let load_patch_opt assets name =
  match Doomport.Wad.check_num_for_name assets.wad name with
  | None -> None
  | Some _ -> Some (Doomport.Gfx.load_patch assets.wad assets.palette name)

let draw_status_bar assets pixels (player : Doomport.Level.player_state) =
  let status_h = 64 in
  let status_y = height - status_h in
  let sx x = x * width / 320 in
  let sy y = status_y + ((y - 168) * status_h / 32) in
  let draw_patch name x y =
    match load_patch_opt assets name with
    | None -> ()
    | Some patch ->
        draw_patch_scaled assets pixels patch
          (sx x - (patch.leftoffset * width / 320))
          (sy y - (patch.topoffset * status_h / 32))
          (max 1 (patch.width * width / 320))
          (max 1 (patch.height * status_h / 32))
  in
  let max_digits digits =
    let rec loop acc n = if n = 0 then acc - 1 else loop (acc * 10) (n - 1) in
    loop 1 digits
  in
  let draw_tall_number x y digits value =
    let value = max 0 (min value (max_digits digits)) in
    match load_patch_opt assets "STTNUM0" with
    | None -> ()
    | Some zero ->
        let digit_w = zero.width in
        let rec loop x remaining value =
          if remaining > 0 && value > 0 then (
            let digit = value mod 10 in
            draw_patch (Printf.sprintf "STTNUM%d" digit) (x - digit_w) y;
            loop (x - digit_w) (remaining - 1) (value / 10))
        in
        if value = 0 then draw_patch "STTNUM0" (x - digit_w) y
        else loop x digits value
  in
  match load_patch_opt assets "STBAR" with
  | None ->
      fill_rect pixels 0 (height - 48) width 48 36 36 36;
      let health_w = max 0 (min 200 player.health) * 2 in
      fill_rect pixels 24 (height - 32) health_w 12 154 38 38;
      fill_rect pixels 24 (height - 16) (min 200 player.armorpoints * 2) 8 42
        94 170
  | Some stbar ->
      draw_patch_scaled assets pixels stbar 0 status_y width status_h;
      let ammo =
        let ammo_type = Doomport.Level.weapon_ammo.(player.readyweapon) in
        if ammo_type >= Array.length player.ammo then 1994
        else player.ammo.(ammo_type)
      in
      if ammo <> 1994 then draw_tall_number 44 171 3 ammo;
      draw_tall_number 90 171 3 player.health;
      draw_patch "STTPRCNT" 90 171;
      draw_tall_number 221 171 3 player.armorpoints;
      draw_patch "STTPRCNT" 221 171;
      let pain = max 0 (min 4 ((100 - max 0 player.health) / 20)) in
      draw_patch
        (if player.health <= 0 then "STFDEAD0" else Printf.sprintf "STFST%d0" pain)
        143 168;
      if player.cards.(0) then draw_patch "STKEYS0" 239 171;
      if player.cards.(3) then draw_patch "STKEYS3" 239 171;
      if player.cards.(1) then draw_patch "STKEYS1" 239 181;
      if player.cards.(4) then draw_patch "STKEYS4" 239 181;
      if player.cards.(2) then draw_patch "STKEYS2" 239 191;
      if player.cards.(5) then draw_patch "STKEYS5" 239 191

let render_first_person assets (level : Doomport.Level.t) =
  let pixels = Bytes.make (width * height * 4) '\000' in
  fill_rect pixels 0 0 width (height / 2) 45 58 76;
  fill_rect pixels 0 (height / 2) width (height / 2) 39 34 29;
  match level.setup.players.(0) with
  | None -> pixels
  | Some player ->
      let mobj = level.setup.mobjs.(player.mobj_index) in
      let frac = float_of_int Doomport.Fixed.fracunit in
      let px = float_of_int mobj.x /. frac in
      let py = float_of_int mobj.y /. frac in
      let angle = angle_to_radians mobj.angle in
      let cos_a = cos angle in
      let sin_a = sin angle in
      let focal = (float_of_int width /. 2.0) /. tan (Float.pi /. 4.0) in
      let near = 3.0 in
      let wall_depth = Array.make width infinity in
      let project (v : Doomport.Level.vertex) =
        let dx = (float_of_int v.x /. frac) -. px in
        let dy = (float_of_int v.y /. frac) -. py in
        ((dx *. cos_a) +. (dy *. sin_a), (-.dx *. sin_a) +. (dy *. cos_a))
      in
      let project_line f1 r1 f2 r2 =
        let f1, r1, f2, r2 =
          if f1 < near && f2 > near then
            let t = (near -. f1) /. (f2 -. f1) in
            (near, r1 +. (t *. (r2 -. r1)), f2, r2)
          else if f2 < near && f1 > near then
            let t = (near -. f2) /. (f1 -. f2) in
            (f1, r1, near, r2 +. (t *. (r1 -. r2)))
          else (f1, r1, f2, r2)
        in
        if f1 <= near || f2 <= near then None
        else
          let sx1 = (width / 2) + int_of_float (r1 /. f1 *. focal) in
          let sx2 = (width / 2) + int_of_float (r2 /. f2 *. focal) in
          Some (sx1, sx2, f1, f2)
      in
      let visible =
        Array.to_list level.lines
        |> List.filter_map (fun (line : Doomport.Level.line) ->
               let v1 = level.vertexes.(line.v1) in
               let v2 = level.vertexes.(line.v2) in
               let f1, r1 = project v1 in
               let f2, r2 = project v2 in
               match project_line f1 r1 f2 r2 with
               | None -> None
               | Some (sx1, sx2, f1, f2) ->
                   if max sx1 sx2 < 0 || min sx1 sx2 >= width then None
                   else Some ((f1 +. f2) /. 2.0, line, sx1, sx2, f1, f2))
        |> List.sort (fun (d1, _, _, _, _, _) (d2, _, _, _, _, _) ->
               compare d2 d1)
      in
      List.iter
        (fun (_depth, line, sx1, sx2, f1, f2) ->
          let left = max 0 (min sx1 sx2) in
          let right = min (width - 1) (max sx1 sx2) in
          if right > left then
            let fallback_r, fallback_g, fallback_b = line_color line in
            let texture = texture_for_line assets level line in
            for x = left to right do
              let t =
                if sx2 = sx1 then 0.0
                else float_of_int (x - sx1) /. float_of_int (sx2 - sx1)
              in
              let depth = max near (f1 +. (t *. (f2 -. f1))) in
              let wall_h = max 4 (min height (int_of_float (9000.0 /. depth))) in
              let top = (height - wall_h) / 2 in
              let shade = max 48 (min 255 (int_of_float (260.0 -. depth *. 2.0))) in
              let tex_x =
                match texture with
                | None -> 0
                | Some (side, tex) ->
                    (side.textureoffset / Doomport.Fixed.fracunit)
                    + int_of_float (t *. float_of_int tex.width)
              in
              for y = max 0 top to min (height - 1) (top + wall_h) do
                let r, g, b =
                  match texture with
                  | None -> (fallback_r, fallback_g, fallback_b)
                  | Some (side, tex) -> (
                      let tex_y =
                        (side.rowoffset / Doomport.Fixed.fracunit)
                        + ((y - top) * tex.height / max 1 wall_h)
                      in
                      match texture_color assets tex tex_x tex_y with
                      | None -> (fallback_r, fallback_g, fallback_b)
                      | Some color -> color)
                in
                set_pixel pixels x y (r * shade / 255) (g * shade / 255)
                  (b * shade / 255)
              done
              ;
              if depth < wall_depth.(x) then wall_depth.(x) <- depth
            done)
        visible;
      let things =
        Array.to_list level.setup.mobjs
        |> List.filter_map (fun (thing : Doomport.Level.mobj) ->
               if thing.removed || thing.index = mobj.index || thing.flags land 8 <> 0
               then None
               else
                 let dx = (float_of_int thing.x /. frac) -. px in
                 let dy = (float_of_int thing.y /. frac) -. py in
                 let forward = (dx *. cos_a) +. (dy *. sin_a) in
                 if forward <= near then None
                 else
                   let right = (-.dx *. sin_a) +. (dy *. cos_a) in
                   let sx = (width / 2) + int_of_float (right /. forward *. focal) in
                   if sx < -width || sx > width * 2 then None
                   else Some (forward, sx, thing))
        |> List.sort (fun (a, _, _) (b, _, _) -> compare b a)
      in
      List.iter
        (fun (forward, sx, (thing : Doomport.Level.mobj)) ->
          let thing_z = float_of_int thing.z /. frac in
          let thing_top = float_of_int (thing.z + thing.height) /. frac in
          let y1 =
            (height / 2)
            - int_of_float (((thing_top -. (float_of_int player.viewz /. frac)) /. forward) *. focal)
          in
          let y2 =
            (height / 2)
            - int_of_float (((thing_z -. (float_of_int player.viewz /. frac)) /. forward) *. focal)
          in
          let draw_h = max 4 (abs (y2 - y1)) in
          let rotation = sprite_rotation_for_viewer mobj thing in
          match
            Doomport.Gfx.load_sprite_patch ~rotation assets.wad assets.palette
              thing.sprite thing.frame
          with
          | Some patch ->
              let draw_w =
                max 4
                  (int_of_float
                     (float_of_int patch.width *. float_of_int draw_h
                    /. float_of_int (max 1 patch.height)))
              in
              let draw_x = sx - (draw_w / 2) - patch.leftoffset in
              for py = 0 to draw_h - 1 do
                let src_y = py * patch.height / max 1 draw_h in
                let screen_y = y1 + py in
                if screen_y >= 0 && screen_y < height then
                  for px = 0 to draw_w - 1 do
                    let screen_x = draw_x + px in
                    if
                      screen_x >= 0 && screen_x < width
                      && forward < wall_depth.(screen_x)
                    then
                      let src_x = px * patch.width / max 1 draw_w in
                      match patch.indexes.((src_y * patch.width) + src_x) with
                      | None -> ()
                      | Some index ->
                          let color : Doomport.Gfx.rgb =
                            assets.palette.(index land 0xff)
                          in
                          let shade =
                            max 64 (min 255 (int_of_float (260.0 -. forward *. 2.0)))
                          in
                          set_pixel pixels screen_x screen_y
                            (color.r * shade / 255)
                            (color.g * shade / 255)
                            (color.b * shade / 255)
                  done
              done
          | None ->
              let w =
                max 4
                  (int_of_float
                     ((float_of_int thing.radius /. frac) *. 2.0 /. forward *. focal))
              in
              let r, g, b =
                if thing.flags land Doomport.Mobj_info.mf_countkill <> 0 then
                  (190, 54, 46)
                else if thing.flags land Doomport.Mobj_info.mf_countitem <> 0 then
                  (74, 182, 112)
                else (82, 164, 222)
              in
              if sx >= 0 && sx < width && forward < wall_depth.(sx) then
                fill_rect pixels (sx - (w / 2)) y1 w draw_h r g b)
        things;
      let weapon_psprite = player.psprites.(Doomport.Level.ps_weapon) in
      (match
         Doomport.Gfx.load_sprite_patch assets.wad assets.palette
           weapon_psprite.ps_sprite weapon_psprite.ps_frame
       with
      | Some patch ->
          let scale = 3 in
          draw_patch_scaled assets pixels patch
            ((width / 2) - (patch.leftoffset * scale))
            (height - ((patch.height - patch.topoffset) * scale) - 20)
            (patch.width * scale) (patch.height * scale)
      | None ->
          fill_rect pixels ((width - 96) / 2) (height - 124) 96 76 70 76 76);
      let flash_psprite = player.psprites.(Doomport.Level.ps_flash) in
      (if flash_psprite.ps_state <> 0 then
         match
           Doomport.Gfx.load_sprite_patch assets.wad assets.palette
             flash_psprite.ps_sprite flash_psprite.ps_frame
         with
         | Some patch ->
             let scale = 3 in
             draw_patch_scaled assets pixels patch
               ((width / 2) - (patch.leftoffset * scale))
               (height - ((patch.height - patch.topoffset) * scale) - 20)
               (patch.width * scale) (patch.height * scale)
         | None ->
             fill_rect pixels ((width / 2) - 24) (height - 148) 48 48 236 190 82);
      draw_status_bar assets pixels player;
      pixels

let render_automap (level : Doomport.Level.t) =
  let pixels = Bytes.make (width * height * 4) '\000' in
  fill pixels 10 12 15;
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
    level.vertexes;
  let margin = 24 in
  let frac = Doomport.Fixed.fracunit in
  let span_x = max 1 ((!max_x - !min_x) / frac) in
  let span_y = max 1 ((!max_y - !min_y) / frac) in
  let scale =
    min
      (float_of_int (width - (2 * margin)) /. float_of_int span_x)
      (float_of_int (height - (2 * margin)) /. float_of_int span_y)
  in
  let screen_x x =
    margin
    + int_of_float (float_of_int ((x - !min_x) / frac) *. scale)
  in
  let screen_y y =
    height - margin
    - int_of_float (float_of_int ((y - !min_y) / frac) *. scale)
  in
  Array.iter
    (fun (line : Doomport.Level.line) ->
      let v1 = level.vertexes.(line.v1) in
      let v2 = level.vertexes.(line.v2) in
      let r, g, b =
        if line.backsector = None then (230, 235, 232)
        else if line.special <> 0 then (244, 190, 80)
        else (78, 115, 138)
      in
      draw_line pixels (screen_x v1.x) (screen_y v1.y) (screen_x v2.x)
        (screen_y v2.y) r g b)
    level.lines;
  (match level.setup.players.(0) with
  | None -> ()
  | Some player ->
      let mobj = level.setup.mobjs.(player.mobj_index) in
      let x = screen_x mobj.x in
      let y = screen_y mobj.y in
      for yy = y - 4 to y + 4 do
        for xx = x - 4 to x + 4 do
          set_pixel pixels xx yy 80 220 120
        done
      done;
      let angle =
        Int64.(
          to_float (logand (of_int mobj.angle) 0xffffffffL)
          *. 2.0 *. Float.pi /. 4294967296.0)
      in
      let fx = x + int_of_float (cos angle *. 20.0) in
      let fy = y - int_of_float (sin angle *. 20.0) in
      draw_line pixels x y fx fy 80 220 120);
  pixels

let apply_mask level mask =
  match level.Doomport.Level.setup.players.(0) with
  | None -> ()
  | Some player ->
      let command = Doomport.Input.command_from_mask mask in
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
    let a = Char.code (Bytes.get pixels (off + 3)) in
    if a <> 0 && (r <> 0 || g <> 0 || b <> 0) then incr nonzero;
    checksum := (!checksum + ((i + 1) * ((r lsl 16) + (g lsl 8) + b + a))) mod 1_000_000_007
  done;
  (!checksum, !nonzero)

let smoke wad_path map_name frames =
  let wad = Doomport.Wad.init_file wad_path in
  let assets = create_assets wad in
  let spawn_options = spawn_options_for_map_name map_name in
  let level = Doomport.Level.load_by_name ~spawn_options wad map_name in
  (match level.setup.players.(0) with
  | None -> ()
  | Some player -> (
      let player_mobj = level.setup.mobjs.(player.mobj_index) in
      match
        Array.to_list level.setup.mobjs
        |> List.find_opt (fun (thing : Doomport.Level.mobj) ->
               (not thing.removed)
               && thing.index <> player_mobj.index
               && thing.flags land 8 = 0
               && thing.sprite <> "SPR_NULL")
      with
      | None -> ()
      | Some thing ->
          let angle = angle_to_radians player_mobj.angle in
          let dist = 96 * Doomport.Fixed.fracunit in
          let x = player_mobj.x + int_of_float (cos angle *. float_of_int dist) in
          let y = player_mobj.y + int_of_float (sin angle *. float_of_int dist) in
          Doomport.Level.move_thing level thing.index x y));
  let pixels = ref (render_first_person assets level) in
  for _ = 1 to frames do
    apply_mask level Doomport.Input.key_forward;
    Doomport.Level.run_thinkers level;
    pixels := render_first_person assets level
  done;
  let checksum, nonzero = frame_stats !pixels in
  if nonzero = 0 then failwith "web GUI smoke rendered a blank frame";
  Printf.printf
    "%s: web_gui_frames=%d gametic=%d lines=%d mobjs=%d pixels=%d checksum=%d\n"
    level.name frames level.setup.gametic (Array.length level.lines)
    (Array.length level.setup.mobjs) nonzero checksum

let html map_name vertices lines render_lines sectors bsp_nodes subsectors flats textures
    palette colormaps fine_sines tan_to_angles fine_tangents doom_randoms
    sky_texture actors teleport_dests sprites weapon hud replay sounds player_x player_y
    player_angle current_sector shareware_mode =
  Printf.sprintf
    {|<!doctype html>
<meta charset="utf-8">
<title>doom-ocaml web gui</title>
<style>
html,body{margin:0;width:100%%;height:100%%;background:#0a0c0f;color:#d8ddd8;font:14px system-ui,sans-serif;display:grid;place-items:center;overflow:hidden}
canvas{display:block;width:min(100vw,calc(100vh * 4 / 3));height:min(100vh,calc(100vw * 3 / 4));image-rendering:pixelated;background:#0a0c0f}
</style>
<canvas id="screen" width="%d" height="%d"></canvas>
<script>
const W=%d,H=%d,canvas=document.getElementById('screen'),ctx=canvas.getContext('2d');
const viewH=H-64,horizon=viewH/2;
const mapName=%s;
const vertices=%s;
const lines=%s;
const renderLines=%s;
const sectors=%s;
const bspNodes=%s;
const subsectors=%s;
const flats=%s;
const textures=%s;
const flatAnims=[['NUKAGE1','NUKAGE2','NUKAGE3'],['FWATER1','FWATER2','FWATER3','FWATER4'],['SWATER1','SWATER2','SWATER3','SWATER4'],['LAVA1','LAVA2','LAVA3','LAVA4'],['BLOOD1','BLOOD2','BLOOD3'],['RROCK05','RROCK06','RROCK07','RROCK08'],['SLIME01','SLIME02','SLIME03','SLIME04'],['SLIME05','SLIME06','SLIME07','SLIME08'],['SLIME09','SLIME10','SLIME11','SLIME12']];
const textureAnims=[['BLODGR1','BLODGR2','BLODGR3','BLODGR4'],['SLADRIP1','SLADRIP2','SLADRIP3'],['BLODRIP1','BLODRIP2','BLODRIP3','BLODRIP4'],['FIREWALA','FIREWALB','FIREWALL'],['GSTFONT1','GSTFONT2','GSTFONT3'],['FIRELAV3','FIRELAVA'],['FIREMAG1','FIREMAG2','FIREMAG3'],['FIREBLU1','FIREBLU2'],['ROCKRED1','ROCKRED2','ROCKRED3'],['BFALL1','BFALL2','BFALL3','BFALL4'],['SFALL1','SFALL2','SFALL3','SFALL4'],['WFALL1','WFALL2','WFALL3','WFALL4'],['DBRAIN1','DBRAIN2','DBRAIN3','DBRAIN4']];
const palette=%s;
const colormaps=%s;
const fineSines=%s;
const tanToAngles=%s;
const fineTangents=%s;
const doomRandoms=%s;
const skyTexture=%s;
const actors=%s;
const teleportDests=%s;
const sprites=%s;
const weapon=%s;
const hud=%s;
const replay=%s;
const sounds=%s;
for(const l of lines) l.mapped=!!l.mapped;
let px=%d, py=%d, angle=%d, currentSector=%d;
let playerFloorZ=sectors[currentSector]?.fh||0, playerCeilingZ=sectors[currentSector]?.ch||128;
const bossDeathHandled=new Set();
let replayViewZ=null;
let replayExtraLight=0, replayFixedColormap=0, manualExtraLightUntil=0, renderExtraLight=0, renderFixedColormap=0;
let manualBobPhase=0, manualBob=0, manualViewHeight=41, manualDeltaViewHeight=0, manualMomZ=0, manualZOffset=0;
let ammo=hud.ammo, lastFire=0, lastHurt=0, currentWeapon=weapon, currentWeaponId=hud.readyWeapon||2;
let lastAi=performance.now(), lastPowerTick=performance.now(), powerTickRemainder=0;
let damageFlashUntil=0, bonusFlashUntil=0, weaponFlashUntil=0;
let manualDamageCount=0, manualBonusCount=0;
let hudMessageUntil=0;
let activeFlash=null, activeFlashUntil=0, activeFlashLight=0;
let exitState=null, automap=false, mapGrid=false, mapScale=1.0, mouseFire=false;
let menuActive=false, menuItem=0, paused=false, soundMenu=false, soundItem=0;
const menuItems=['RESUME','SAVE GAME','LOAD GAME','RESTART LEVEL'];
const browserConfig=(()=>{ try{return JSON.parse(localStorage.getItem('doom-ocaml-config')||localStorage.getItem('doomport-config')||'{}')||{};}catch(_e){return {};} })();
let showMessages=browserConfig.showMessages!==false;
let useGamma=Math.max(0,Math.min(4,browserConfig.useGamma||0));
let sfxVolume=Math.max(0,Math.min(15,browserConfig.sfxVolume===undefined?15:browserConfig.sfxVolume|0));
let musicVolume=Math.max(0,Math.min(15,browserConfig.musicVolume===undefined?8:browserConfig.musicVolume|0));
let screenSize=Math.max(0,Math.min(8,browserConfig.screenSize===undefined?8:browserConfig.screenSize|0));
let detailLevel=Math.max(0,Math.min(1,browserConfig.detailLevel||0));
const gammaScales=[1.0,1.08,1.17,1.28,1.40];
let manualAttackDown=false;
let playerShadow=false;
let prndIndex=0, rndIndex=0, manualGametic=0;
const powers={invuln:0,invis:0,infrared:0,ironfeet:0,strength:0};
const markpoints=Array.from({length:10},()=>({x:-1,y:-1}));
let markpointnum=0;
const weaponReady={1:'SPR_PUNG:0:0',2:'SPR_PISG:0:0',3:'SPR_SHTG:0:0',4:'SPR_CHGG:0:0',5:'SPR_MISG:0:0',6:'SPR_PLSG:0:0',7:'SPR_BFGG:0:0',8:'SPR_SAWG:2:0',9:'SPR_SHT2:0:0'};
const weaponFlashSprite={2:['SPR_PISF:0:0'],3:['SPR_SHTF:0:0','SPR_SHTF:1:0'],4:['SPR_CHGF:0:0','SPR_CHGF:1:0'],5:['SPR_MISF:0:0','SPR_MISF:1:0','SPR_MISF:2:0','SPR_MISF:3:0'],6:['SPR_PLSF:0:0','SPR_PLSF:1:0'],7:['SPR_BFGF:0:0','SPR_BFGF:1:0'],9:['SPR_SHT2:8:0','SPR_SHT2:9:0']};
const weaponAmmo={1:null,2:'clip',3:'shell',4:'clip',5:'rocket',6:'cell',7:'cell',8:null,9:'shell'};
const weaponCost={1:0,2:1,3:1,4:1,5:1,6:1,7:40,8:0,9:2};
const weaponRefireDelay={1:629,2:543,3:1257,4:229,5:571,6:657,7:1714,8:229,9:1571};
const weaponSound={2:'pistol',3:'shotgn',4:'pistol',5:'rlaunc',6:'plasma',7:'bfg',9:'dshtgn'};
const weaponFlashLight={'SPR_PISF:0:0':1,'SPR_SHTF:0:0':1,'SPR_SHTF:1:0':2,'SPR_CHGF:0:0':1,'SPR_CHGF:1:0':2,'SPR_MISF:0:0':1,'SPR_MISF:1:0':1,'SPR_MISF:2:0':2,'SPR_MISF:3:0':2,'SPR_PLSF:0:0':1,'SPR_PLSF:1:0':1,'SPR_BFGF:0:0':1,'SPR_BFGF:1:0':2,'SPR_SHT2:8:0':1,'SPR_SHT2:9:0':2};
let chainFlashToggle=0;
const commercialMode=mapName.startsWith('MAP');
const sharewareMode=%s;
const deathSound={
  SPR_POSS:'podth',SPR_SPOS:'podth',SPR_CPOS:'podth',SPR_SSWV:'ssdth',SPR_TROO:'bgdth',SPR_SARG:'sgtdth',
  SPR_HEAD:'cacdth',SPR_BOSS:'brsdth',SPR_BOS2:'kntdth',SPR_SKEL:'skedth',
  SPR_FATT:'mandth',SPR_SPID:'spidth',SPR_BSPI:'bspdth',SPR_CYBR:'cybdth',
  SPR_PAIN:'pedth',SPR_SKUL:'firxpl',SPR_VILE:'vildth',SPR_KEEN:'keendt',SPR_BAR1:'barexp'
};
const painSound={
  SPR_POSS:'popain',SPR_SPOS:'popain',SPR_CPOS:'popain',SPR_SSWV:'popain',SPR_TROO:'popain',
  SPR_SARG:'dmpain',SPR_HEAD:'dmpain',SPR_BOSS:'dmpain',SPR_BOS2:'dmpain',
  SPR_SKEL:'popain',SPR_FATT:'mnpain',SPR_SPID:'dmpain',SPR_BSPI:'dmpain',
  SPR_CYBR:'dmpain',SPR_PAIN:'pepain',SPR_SKUL:'dmpain',SPR_VILE:'vipain',SPR_KEEN:'keenpn'
};
const painChance={
  SPR_POSS:200,SPR_SPOS:170,SPR_CPOS:170,SPR_SSWV:170,SPR_TROO:200,
  SPR_SARG:180,SPR_HEAD:128,SPR_BOSS:50,SPR_BOS2:50,
  SPR_SKEL:100,SPR_FATT:80,SPR_SPID:40,SPR_BSPI:128,
  SPR_CYBR:20,SPR_PAIN:128,SPR_SKUL:256,SPR_VILE:10,SPR_KEEN:256
};
const actorMass={
  SPR_POSS:100,SPR_SPOS:100,SPR_CPOS:100,SPR_SSWV:100,SPR_TROO:100,
  SPR_SARG:400,SPR_HEAD:400,SPR_BOSS:1000,SPR_BOS2:1000,
  SPR_SKEL:500,SPR_FATT:1000,SPR_SPID:1000,SPR_BSPI:600,
  SPR_CYBR:1000,SPR_PAIN:400,SPR_SKUL:50,SPR_VILE:500,SPR_KEEN:10000000,
  SPR_BAR1:100
};
const spawnHealth={SPR_POSS:20,SPR_SPOS:30,SPR_CPOS:70,SPR_SSWV:50,SPR_TROO:60};
const corpseSprite={
  SPR_POSS:'SPR_POSS:11:0',SPR_SPOS:'SPR_SPOS:11:0',SPR_CPOS:'SPR_CPOS:14:0',SPR_SSWV:'SPR_SSWV:12:0',
  SPR_TROO:'SPR_TROO:12:0',SPR_SARG:'SPR_SARG:13:0',SPR_HEAD:'SPR_HEAD:11:0',
  SPR_BOSS:'SPR_BOSS:14:0',SPR_BOS2:'SPR_BOS2:14:0',SPR_SKEL:'SPR_SKEL:16:0',
  SPR_FATT:'SPR_FATT:19:0',SPR_SPID:'SPR_SPID:18:0',SPR_BSPI:'SPR_BSPI:15:0',
  SPR_CYBR:'SPR_CYBR:15:0',SPR_PAIN:'SPR_PAIN:10:0',SPR_SKUL:'SPR_SKUL:9:0',
  SPR_VILE:'SPR_VILE:25:0',SPR_KEEN:'SPR_KEEN:11:0'
};
const xcorpseSprite={
  SPR_POSS:'SPR_POSS:20:0',SPR_SPOS:'SPR_SPOS:20:0',SPR_CPOS:'SPR_CPOS:19:0',
  SPR_SSWV:'SPR_SSWV:21:0',SPR_TROO:'SPR_TROO:20:0'
};
const painSprite={
  SPR_POSS:'SPR_POSS:6:0',SPR_SPOS:'SPR_SPOS:6:0',SPR_CPOS:'SPR_CPOS:6:0',SPR_SSWV:'SPR_SSWV:6:0',
  SPR_TROO:'SPR_TROO:7:0',SPR_SARG:'SPR_SARG:7:0',SPR_HEAD:'SPR_HEAD:4:0',
  SPR_BOSS:'SPR_BOSS:7:0',SPR_BOS2:'SPR_BOS2:7:0',SPR_SKEL:'SPR_SKEL:11:0',
  SPR_FATT:'SPR_FATT:9:0',SPR_BSPI:'SPR_BSPI:8:0',SPR_PAIN:'SPR_PAIN:6:0',
  SPR_VILE:'SPR_VILE:16:0',SPR_KEEN:'SPR_KEEN:5:0'
};
const dropSprite={SPR_POSS:'SPR_CLIP:0:0',SPR_SSWV:'SPR_CLIP:0:0',SPR_SPOS:'SPR_SHOT:0:0',SPR_CPOS:'SPR_MGUN:0:0'};
const rangedEnemy={
  SPR_POSS:{range:520,delay:1350,pellets:1,sound:'pistol'},
  SPR_SPOS:{range:460,delay:1650,pellets:3,sound:'shotgn'},
  SPR_CPOS:{range:520,delay:1150,pellets:1,sound:'shotgn'},
  SPR_SSWV:{range:520,delay:1150,hitscanBurst:2,burstInterval:170,pellets:1,sound:'shotgn'},
  SPR_SPID:{range:700,delay:260,hitscanBurst:2,burstInterval:115,pellets:3,sound:'shotgn'},
  SPR_TROO:{range:420,delay:1750,missile:{kind:'fireball',spr:'SPR_BAL1:0:0',damageBase:3,speed:6,color:'#ff8a2a',core:'#ffe06a'},sound:'firsht'},
  SPR_HEAD:{range:560,delay:1850,missile:{kind:'headshot',spr:'SPR_BAL2:0:0',damageBase:5,speed:6,color:'#e64c4c',core:'#ffd0a0'},sound:'firsht'},
  SPR_BOSS:{range:640,delay:1900,missile:{kind:'bruisershot',spr:'SPR_BAL7:0:0',damageBase:8,speed:7,color:'#7dff4a',core:'#eaffba'},sound:'firsht'},
  SPR_BOS2:{range:640,delay:1900,missile:{kind:'bruisershot',spr:'SPR_BAL7:0:0',damageBase:8,speed:7,color:'#7dff4a',core:'#eaffba'},sound:'firsht'},
  SPR_BSPI:{range:700,delay:260,missile:{kind:'arachplaz',spr:'SPR_APLS:0:0',damageBase:5,speed:10,color:'#4fb8ff',core:'#dff7ff'},sound:'plasma'},
  SPR_FATT:{range:700,delay:2100,fat:true,missile:{kind:'fatshot',spr:'SPR_MANF:0:0',damageBase:8,speed:7,color:'#ff9b2f',core:'#fff0a0'},sound:'manatk'},
  SPR_CYBR:{range:820,delay:2100,burst:3,burstInterval:340,missile:{kind:'rocket',spr:'SPR_MISL:0:0',damageBase:20,speed:8,radius:128,color:'#d8d2b0',core:'#ff5a24'},sound:'rlaunc'},
  SPR_PAIN:{range:520,delay:1900,pain:true,sound:'sklatk'},
  SPR_VILE:{range:640,delay:2400,vile:true,sound:'vilatk'},
  SPR_SKEL:{range:680,delay:1900,missile:{kind:'tracer',spr:'SPR_FATB:0:0',damageBase:10,speed:7,color:'#d8d2b0',core:'#ff5a24',tracer:true},sound:'skeatk'}
};
const meleeEnemyBase=new Set(['SPR_TROO','SPR_SARG','SPR_HEAD','SPR_BOSS','SPR_BOS2','SPR_SKEL','SPR_SKUL']);
const ammoPool={
  clip:Math.max(0,hud.ammoPool?.clip ?? hud.ammo),
  shell:Math.max(0,hud.ammoPool?.shell ?? 0),
  rocket:Math.max(0,hud.ammoPool?.rocket ?? 0),
  cell:Math.max(0,hud.ammoPool?.cell ?? 0)
};
const maxAmmo={
  clip:hud.maxAmmo?.clip ?? 200,
  shell:hud.maxAmmo?.shell ?? 50,
  rocket:hud.maxAmmo?.rocket ?? 50,
  cell:hud.maxAmmo?.cell ?? 300
};
const ownedWeapons=new Set((hud.ownedWeapons&&hud.ownedWeapons.length)?hud.ownedWeapons:[2]);
ownedWeapons.add(1);
let replayMode=replay.length>0, replayStart=performance.now();
let audioCtx=null;
const projectiles=[];
const effects=[];
const delayedAttacks=[];
const delayedPlayerShots=[];
const delayedExplosions=[];
const delayedBfgSprays=[];
const activeSoundOrigins=new Map();
const activeSoundChannels=[];
const maxSoundChannels=8;
const soundPriorityMap={
  pistol:64,shotgn:64,sgcock:64,dshtgn:64,dbopn:64,dbcls:64,dbload:64,plasma:64,bfg:64,
  sawup:64,sawidl:118,sawful:64,sawhit:64,rlaunc:64,rxplod:70,firsht:70,firxpl:70,
  pstart:100,pstop:100,doropn:100,dorcls:100,stnmov:119,swtchn:78,swtchx:78,
  plpain:96,dmpain:96,popain:96,vipain:96,mnpain:96,pepain:96,slop:78,itemup:78,wpnup:78,
  oof:96,telept:32,posit1:98,posit2:98,posit3:98,bgsit1:98,bgsit2:98,sgtsit:98,cacsit:98,
  brssit:94,cybsit:92,spisit:90,bspsit:90,kntsit:90,vilsit:90,mansit:90,pesit:90,
  sklatk:70,sgtatk:70,skepch:70,vilatk:70,claw:70,skeswg:70,pldeth:32,pdiehi:32,
  podth:70,podth1:70,podth2:70,podth3:70,bgdth:70,bgdth1:70,bgdth2:70,sgtdth:70,cacdth:70,skldth:70,
  brsdth:32,cybdth:32,spidth:32,bspdth:32,vildth:32,kntdth:32,pedth:32,skedth:32,
  posact:120,bgact:120,dmact:120,bspact:100,bspwlk:100,vilact:100,noway:78,barexp:60,
  punch:64,hoof:70,metal:70,chgun:64,tink:60,bdopn:100,bdcls:100,itmbk:100,
  flame:32,flamst:32,getpow:60,bospit:70,boscub:70,bossit:70,bospn:70,bosdth:70,
  manatk:70,mandth:70,sssit:70,ssdth:70,keenpn:70,keendt:70,skeact:70,skesit:70,skeatk:70,radio:60
};
const floorThinkers=[];
const ceilingThinkers=[];
const platformThinkers=[];
const buttonThinkers=[];
const switchPairs=[
  ['SW1BRCOM','SW2BRCOM'],['SW1BRN1','SW2BRN1'],['SW1BRN2','SW2BRN2'],['SW1BRNGN','SW2BRNGN'],
  ['SW1BROWN','SW2BROWN'],['SW1COMM','SW2COMM'],['SW1COMP','SW2COMP'],['SW1DIRT','SW2DIRT'],
  ['SW1EXIT','SW2EXIT'],['SW1GRAY','SW2GRAY'],['SW1GRAY1','SW2GRAY1'],['SW1METAL','SW2METAL'],
  ['SW1PIPE','SW2PIPE'],['SW1SLAD','SW2SLAD'],['SW1STARG','SW2STARG'],['SW1STON1','SW2STON1'],
  ['SW1STON2','SW2STON2'],['SW1STONE','SW2STONE'],['SW1STRTN','SW2STRTN'],['SW1BLUE','SW2BLUE'],
  ['SW1CMT','SW2CMT'],['SW1GARG','SW2GARG'],['SW1GSTON','SW2GSTON'],['SW1HOT','SW2HOT'],
  ['SW1LION','SW2LION'],['SW1SATYR','SW2SATYR'],['SW1SKIN','SW2SKIN'],['SW1VINE','SW2VINE'],
  ['SW1WOOD','SW2WOOD'],['SW1PANEL','SW2PANEL'],['SW1ROCK','SW2ROCK'],['SW1MET2','SW2MET2'],
  ['SW1WDMET','SW2WDMET'],['SW1BRIK','SW2BRIK'],['SW1MOD1','SW2MOD1'],['SW1ZIM','SW2ZIM'],
  ['SW1STON6','SW2STON6'],['SW1TEK','SW2TEK'],['SW1MARB','SW2MARB'],['SW1SKULL','SW2SKULL']
];
const switchTextureMap=new Map();
for(const [a,b] of switchPairs){ switchTextureMap.set(a,b); switchTextureMap.set(b,a); }
let nextActorId=actors.reduce((m,a)=>Math.max(m,a.id||0),0)+1;
const actorById=new Map(actors.map(a=>[a.id,a]));
const keys=new Set();
let teleportFreezeUntil=0;
let deathViewHeight=41, deathLookAngle=null, deathFlash=0, deathWeaponLower=0, deathWeaponDropping=false;
function stopReplay(){ replayMode=false; replayViewZ=null; }
function saveBrowserConfig(){
  try{ localStorage.setItem('doom-ocaml-config',JSON.stringify({showMessages,useGamma,sfxVolume,musicVolume,screenSize,detailLevel})); }catch(_e){}
}
function showSystemMessage(message,now=performance.now()){
  hud.message=message;
  hudMessageUntil=now+2600;
}
function toggleMessages(){
  showMessages=!showMessages;
  saveBrowserConfig();
  showSystemMessage(showMessages?'MESSAGES ON':'MESSAGES OFF');
  playSound('swtchn','menu');
}
function cycleGamma(){
  useGamma=(useGamma+1)%%5;
  saveBrowserConfig();
  showSystemMessage(['GAMMA CORRECTION OFF','GAMMA CORRECTION LEVEL 1','GAMMA CORRECTION LEVEL 2','GAMMA CORRECTION LEVEL 3','GAMMA CORRECTION LEVEL 4'][useGamma]);
}
function changeSfxVolume(delta){
  sfxVolume=Math.max(0,Math.min(15,sfxVolume+delta));
  saveBrowserConfig();
  showSystemMessage('SFX VOLUME '+sfxVolume);
  playSound('stnmov','menu');
}
function changeMusicVolume(delta){
  musicVolume=Math.max(0,Math.min(15,musicVolume+delta));
  saveBrowserConfig();
  showSystemMessage('MUSIC VOLUME '+musicVolume);
  playSound('stnmov','menu');
}
function changeScreenSize(delta){
  screenSize=Math.max(0,Math.min(8,screenSize+delta));
  saveBrowserConfig();
  showSystemMessage('SCREEN SIZE '+screenSize);
  playSound('stnmov','menu');
}
function toggleDetail(){
  detailLevel=1-detailLevel;
  saveBrowserConfig();
  showSystemMessage(detailLevel?'LOW DETAIL':'HIGH DETAIL');
  playSound('swtchn','menu');
}
function restartLevel(){ window.location.reload(); }
function saveGameState(){
  const snapshot={
    version:1,mapName,px,py,angle,currentSector,playerFloorZ,playerCeilingZ,
    manualGametic,manualViewHeight,manualDeltaViewHeight,manualZOffset,manualMomZ,
    hud,ammoPool,maxAmmo,ownedWeapons:Array.from(ownedWeapons),currentWeaponId,currentWeapon,
    powers,playerShadow,showMessages,useGamma,sfxVolume,musicVolume,screenSize,detailLevel,actors,sectors,lines,renderLines,floorThinkers,ceilingThinkers,
    platformThinkers,buttonThinkers,projectiles,effects
  };
  try{
    localStorage.setItem('doom-ocaml-save-'+mapName,JSON.stringify(snapshot));
    setHudMessage('GAME SAVED.',performance.now());
    playSound('swtchn','menu');
    return true;
  }catch(_e){
    setHudMessage('SAVE FAILED.',performance.now());
    playSound('oof','menu');
    return false;
  }
}
function restoreArray(target,source){
  target.length=0;
  for(const item of source||[]) target.push(item);
}
function loadGameState(){
  let raw=null;
  try{ raw=localStorage.getItem('doom-ocaml-save-'+mapName)||localStorage.getItem('doomport-save-'+mapName); }catch(_e){}
  if(!raw){ setHudMessage('NO SAVEGAME.',performance.now()); playSound('oof','menu'); return false; }
  try{
    const s=JSON.parse(raw);
    if(!s||s.version!==1||s.mapName!==mapName) throw new Error('bad save');
    px=s.px; py=s.py; angle=s.angle>>>0; currentSector=s.currentSector;
    playerFloorZ=s.playerFloorZ; playerCeilingZ=s.playerCeilingZ;
    manualGametic=s.manualGametic||0; manualViewHeight=s.manualViewHeight||41;
    manualDeltaViewHeight=s.manualDeltaViewHeight||0; manualZOffset=s.manualZOffset||0; manualMomZ=s.manualMomZ||0;
    Object.assign(hud,s.hud||{});
    Object.assign(ammoPool,s.ammoPool||{});
    Object.assign(maxAmmo,s.maxAmmo||{});
    ownedWeapons.clear(); for(const w of s.ownedWeapons||[]) ownedWeapons.add(w);
    currentWeaponId=s.currentWeaponId||2; currentWeapon=s.currentWeapon||currentWeapon;
    Object.assign(powers,s.powers||{});
    playerShadow=!!s.playerShadow;
    if(s.showMessages!==undefined) showMessages=!!s.showMessages;
    if(s.useGamma!==undefined) useGamma=Math.max(0,Math.min(4,s.useGamma|0));
    if(s.sfxVolume!==undefined) sfxVolume=Math.max(0,Math.min(15,s.sfxVolume|0));
    if(s.musicVolume!==undefined) musicVolume=Math.max(0,Math.min(15,s.musicVolume|0));
    if(s.screenSize!==undefined) screenSize=Math.max(0,Math.min(8,s.screenSize|0));
    if(s.detailLevel!==undefined) detailLevel=Math.max(0,Math.min(1,s.detailLevel|0));
    saveBrowserConfig();
    restoreArray(actors,s.actors); actorById.clear(); for(const a of actors) actorById.set(a.id,a);
    restoreArray(sectors,s.sectors); restoreArray(lines,s.lines); restoreArray(renderLines,s.renderLines);
    restoreArray(floorThinkers,s.floorThinkers); restoreArray(ceilingThinkers,s.ceilingThinkers);
    restoreArray(platformThinkers,s.platformThinkers); restoreArray(buttonThinkers,s.buttonThinkers);
    restoreArray(projectiles,s.projectiles); restoreArray(effects,s.effects);
    syncLineSectorHeights(); syncLineSectorLights(); updateCurrentSectorFromBsp(); refreshHudAmmo();
    replayMode=false; replayViewZ=null; menuActive=false; paused=false; mouseFire=false; manualAttackDown=false;
    setHudMessage('GAME LOADED.',performance.now());
    playSound('swtchx','menu');
    return true;
  }catch(_e){
    setHudMessage('LOAD FAILED.',performance.now());
    playSound('oof','menu');
    return false;
  }
}
function activateMenuItem(){
  if(menuItem===0){ menuActive=false; paused=false; }
  else if(menuItem===1) saveGameState();
  else if(menuItem===2) loadGameState();
  else if(menuItem===3) restartLevel();
}
function menuResponder(e){
  if(e.code==='Escape'){ menuActive=!menuActive; paused=menuActive; soundMenu=false; e.preventDefault(); return true; }
  if(e.code==='Pause'){ paused=!paused; menuActive=false; e.preventDefault(); return true; }
  if(e.code==='F4'){ menuActive=true; paused=true; soundMenu=true; soundItem=0; playSound('swtchn','menu'); e.preventDefault(); return true; }
  if(e.code==='F5'){ toggleDetail(); e.preventDefault(); return true; }
  if(e.code==='F8'){ toggleMessages(); e.preventDefault(); return true; }
  if(e.code==='F11'){ cycleGamma(); e.preventDefault(); return true; }
  if(e.code==='F6'){ stopReplay(); saveGameState(); e.preventDefault(); return true; }
  if(e.code==='F9'){ stopReplay(); loadGameState(); e.preventDefault(); return true; }
  if(!automap&&!menuActive&&(e.code==='Minus'||e.code==='NumpadSubtract')){ changeScreenSize(-1); e.preventDefault(); return true; }
  if(!automap&&!menuActive&&(e.code==='Equal'||e.code==='NumpadAdd')){ changeScreenSize(1); e.preventDefault(); return true; }
  if(!menuActive) return false;
  if(soundMenu){
    if(e.code==='ArrowUp'||e.code==='ArrowDown'){ soundItem=1-soundItem; playSound('pstop','menu'); e.preventDefault(); return true; }
    if(e.code==='ArrowLeft'){ if(soundItem===0) changeSfxVolume(-1); else changeMusicVolume(-1); e.preventDefault(); return true; }
    if(e.code==='ArrowRight'){ if(soundItem===0) changeSfxVolume(1); else changeMusicVolume(1); e.preventDefault(); return true; }
    if(e.code==='Enter'||e.code==='NumpadEnter'){ soundMenu=false; e.preventDefault(); return true; }
    return true;
  }
  if(e.code==='ArrowUp'){ menuItem=(menuItem+menuItems.length-1)%%menuItems.length; playSound('pstop','menu'); e.preventDefault(); return true; }
  if(e.code==='ArrowDown'){ menuItem=(menuItem+1)%%menuItems.length; playSound('pstop','menu'); e.preventDefault(); return true; }
  if(e.code==='Enter'||e.code==='NumpadEnter'){ playSound('swtchn','menu'); activateMenuItem(); e.preventDefault(); return true; }
  return true;
}
addEventListener('keydown',e=>{keys.add(e.code); if(!e.repeat){ if(menuResponder(e)) return; stopReplay(); handleWeaponKey(e.code); if(e.code==='KeyE') useLine(); if(e.code==='Tab'){ automap=!automap; e.preventDefault(); } if(automap&&(e.code==='Equal'||e.code==='NumpadAdd')){ mapScale=Math.min(16,mapScale*1.2); e.preventDefault(); } if(automap&&(e.code==='Minus'||e.code==='NumpadSubtract')){ mapScale=Math.max(0.125,mapScale/1.2); e.preventDefault(); } if(automap&&(e.code==='Digit0'||e.code==='Numpad0')){ mapScale=1.0; e.preventDefault(); } if(automap&&e.code==='KeyG'){ mapGrid=!mapGrid; e.preventDefault(); } if(automap&&e.code==='KeyM'){ markpoints[markpointnum]={x:px,y:py}; markpointnum=(markpointnum+1)%%10; e.preventDefault(); } if(automap&&e.code==='KeyC'){ for(const m of markpoints){m.x=-1;m.y=-1;} markpointnum=0; e.preventDefault(); } }});
addEventListener('keyup',e=>{keys.delete(e.code);});
canvas.addEventListener('click',()=>{ if(document.pointerLockElement!==canvas) canvas.requestPointerLock?.(); });
canvas.addEventListener('contextmenu',e=>e.preventDefault());
canvas.addEventListener('mousedown',e=>{ if(menuActive||paused){ e.preventDefault(); return; } stopReplay(); if(e.button===0) mouseFire=true; if(e.button===2) useLine(); e.preventDefault(); });
canvas.addEventListener('mouseup',e=>{ if(e.button===0) mouseFire=false; });
addEventListener('blur',()=>{ mouseFire=false; });
function pRandom(){ prndIndex=(prndIndex+1)&255; return doomRandoms[prndIndex]; }
function mRandom(){ rndIndex=(rndIndex+1)&255; return doomRandoms[rndIndex]; }
function pRandomDelay(max){ return pRandom()*max/256; }
function powerTics(seconds){ return Math.trunc(seconds*35); }
function updatePowerTimers(now){
  powerTickRemainder+=Math.max(0,Math.min(250,now-lastPowerTick))*35/1000;
  lastPowerTick=now;
  const dt=Math.max(0,Math.min(8,Math.trunc(powerTickRemainder)));
  powerTickRemainder-=dt;
  if(dt<=0) return;
  manualGametic+=dt;
  if(powers.strength>0) powers.strength+=dt;
  if(powers.invuln>0) powers.invuln=Math.max(0,powers.invuln-dt);
  if(powers.invis>0){
    powers.invis=Math.max(0,powers.invis-dt);
    if(powers.invis===0) playerShadow=false;
  }
  if(powers.infrared>0) powers.infrared=Math.max(0,powers.infrared-dt);
  if(powers.ironfeet>0) powers.ironfeet=Math.max(0,powers.ironfeet-dt);
  manualDamageCount=Math.max(0,manualDamageCount-dt);
  manualBonusCount=Math.max(0,manualBonusCount-dt);
}
function manualFixedColormap(){
  if(powers.invuln>0) return (powers.invuln>128||(powers.invuln&8)!==0)?32:0;
  if(powers.infrared>0) return (powers.infrared>128||(powers.infrared&8)!==0)?1:0;
  return 0;
}
function bulletDamage(){ return 5*((pRandom()%%3)+1); }
function monsterBulletSpread(){ return (pRandom()-pRandom())<<20; }
function monsterBulletDamage(){ return ((pRandom()%%5)+1)*3; }
function monsterMeleeDamage(base){
  if(base==='SPR_TROO') return ((pRandom()%%8)+1)*3;
  if(base==='SPR_SARG') return ((pRandom()%%10)+1)*4;
  if(base==='SPR_HEAD') return ((pRandom()%%6)+1)*10;
  if(base==='SPR_BOSS'||base==='SPR_BOS2') return ((pRandom()%%8)+1)*10;
  if(base==='SPR_SKEL') return ((pRandom()%%10)+1)*6;
  return ((pRandom()%%8)+1)*3;
}
function playerShadowAimJitter(){
  return playerShadow ? ((pRandom()-pRandom())<<21) : 0;
}
function actorDeathSound(base){
  const sound=deathSound[base];
  if(sound==='podth') return 'podth'+((pRandom()%%3)+1);
  if(sound==='bgdth') return 'bgdth'+((pRandom()%%2)+1);
  return sound||'podth1';
}
function missileDamage(base){ return ((pRandom()%%8)+1)*base; }
function hitscanDamageForWeapon(id){
  if(id===3){ let total=0; for(let i=0;i<7;i++) total+=bulletDamage(); return total; }
  if(id===9){ let total=0; for(let i=0;i<20;i++) total+=bulletDamage(); return total; }
  if(id===1) return 2*((pRandom()%%10)+1)*(powers.strength>0?10:1);
  if(id===8) return 2*((pRandom()%%10)+1);
  return bulletDamage();
}
function gunshotPellet(accurate,wide=false){
  const damage=bulletDamage();
  const spread=wide?19:18;
  const angleOffset=accurate?0:((pRandom()-pRandom())<<spread);
  const slopeOffset=wide?((pRandom()-pRandom())<<5):0;
  return {damage,angleOffset,slopeOffset};
}
function hitscanPelletsForWeapon(id,accurate){
  const pellets=[];
  if(id===3){ for(let i=0;i<7;i++) pellets.push(gunshotPellet(false,false)); return pellets; }
  if(id===9){ for(let i=0;i<20;i++) pellets.push(gunshotPellet(false,true)); return pellets; }
  pellets.push(gunshotPellet(accurate,false));
  return pellets;
}
function doomApproxDistance(dx,dy){
  dx=Math.abs(dx); dy=Math.abs(dy);
  return dx<dy ? dx+dy-(dx/2) : dx+dy-(dy/2);
}
function doomRadiusDistance(dx,dy,radius=0){
  const dist=Math.max(Math.abs(dx),Math.abs(dy))-radius;
  return Math.max(0,dist);
}
function radiusDamageImmune(a){
  return a.base==='SPR_CYBR'||a.base==='SPR_SPID';
}
addEventListener('mousemove',e=>{ if(document.pointerLockElement===canvas&&!automap&&!menuActive&&!paused&&hud.health>0&&!exitState) angle-=Math.trunc(e.movementX*0x180000); });
function pointLineDistance(px,py,ax,ay,bx,by){
  const dx=bx-ax,dy=by-ay,len2=dx*dx+dy*dy||1;
  const t=Math.max(0,Math.min(1,((px-ax)*dx+(py-ay)*dy)/len2));
  const x=ax+t*dx,y=ay+t*dy;
  return Math.hypot(px-x,py-y);
}
function crossingFloorDelta(l, fallbackSector=currentSector){
  const sec=sectors[fallbackSector]||{fh:0,ch:128};
  if(!l.back) return {step:Infinity,drop:Infinity,open:0};
  const curIsFront=fallbackSector===l.fs, curIsBack=fallbackSector===l.bs;
  const curFloor=curIsFront?l.ff:(curIsBack?l.bf:(sec.fh||0));
  const otherFloor=curIsFront?l.bf:(curIsBack?l.ff:Math.max(l.ff,l.bf));
  const openTop=Math.min(l.fc,l.bc), openBottom=Math.max(l.ff,l.bf);
  return {step:otherFloor-curFloor,drop:curFloor-Math.min(l.ff,l.bf),open:openTop-openBottom};
}
function lineAllowsPlayerMove(l){
  if(l.open) return true;
  if(!l.playerPassable) return false;
  const d=crossingFloorDelta(l,currentSector);
  return d.open>=56&&d.step<=24&&d.drop<=24;
}
function lineAllowsActorMove(actor,l){
  if(l.open) return true;
  if(!l.monsterPassable) return false;
  const d=crossingFloorDelta(l,actorSector(actor));
  return d.open>=Math.max(1,actor.h||56)&&d.step<=24&&d.drop<=24;
}
function playerMoveHeights(nx,ny){
  const secIndex=sectorFromPoint(nx,ny);
  const sec=sectors[secIndex]||sectors[currentSector]||{fh:0,ch:128};
  let floor=sec.fh||0, ceiling=sec.ch===undefined?128:sec.ch, drop=floor;
  for(const l of lines){
    if(!l.back) continue;
    const a=vertices[l.v1], b=vertices[l.v2];
    if(pointLineDistance(nx,ny,a[0],a[1],b[0],b[1])>=14) continue;
    const openTop=Math.min(l.fc,l.bc), openBottom=Math.max(l.ff,l.bf), low=Math.min(l.ff,l.bf);
    ceiling=Math.min(ceiling,openTop);
    floor=Math.max(floor,openBottom);
    drop=Math.min(drop,low);
  }
  return {sector:secIndex,floor,ceiling,drop};
}
function actorMoveHeights(actor,nx,ny){
  const secIndex=sectorFromPoint(nx,ny);
  const sec=sectors[secIndex]||sectors[actorSector(actor)]||{fh:0,ch:128};
  const ar=Math.max(14,Math.min(64,actor.r||20));
  let floor=sec.fh||0, ceiling=sec.ch===undefined?128:sec.ch, drop=floor;
  for(const l of lines){
    if(!l.back) continue;
    const a=vertices[l.v1], b=vertices[l.v2];
    if(pointLineDistance(nx,ny,a[0],a[1],b[0],b[1])>=ar) continue;
    const openTop=Math.min(l.fc,l.bc), openBottom=Math.max(l.ff,l.bf), low=Math.min(l.ff,l.bf);
    ceiling=Math.min(ceiling,openTop);
    floor=Math.max(floor,openBottom);
    drop=Math.min(drop,low);
  }
  return {sector:secIndex,floor,ceiling,drop};
}
function canMove(nx,ny){
  for(const l of lines){
    if(lineAllowsPlayerMove(l)) continue;
    const a=vertices[l.v1], b=vertices[l.v2];
    if(pointLineDistance(nx,ny,a[0],a[1],b[0],b[1])<14) return false;
  }
  for(const a of actors){
    if(a.dead||a.special||!a.solid) continue;
    const radius=Math.max(14,Math.min(64,(a.r||20)+14));
    if(doomApproxDistance(a.x-nx,a.y-ny)<radius) return false;
  }
  const h=playerMoveHeights(nx,ny);
  if(h.ceiling-h.floor<56) return false;
  if(h.ceiling-playerFloorZ<56) return false;
  if(h.floor-playerFloorZ>24) return false;
  if(h.floor-h.drop>24) return false;
  return true;
}
function actorCanMove(actor,nx,ny){
  const ar=Math.max(14,Math.min(64,actor.r||20));
  for(const l of lines){
    if(lineAllowsActorMove(actor,l)) continue;
    const a=vertices[l.v1], b=vertices[l.v2];
    if(pointLineDistance(nx,ny,a[0],a[1],b[0],b[1])<ar) return false;
  }
  if(doomApproxDistance(px-nx,py-ny)<ar+14) return false;
  for(const other of actors){
    if(other===actor||other.dead||other.special||!other.solid) continue;
    const rr=ar+Math.max(14,Math.min(64,other.r||20));
    if(doomApproxDistance(other.x-nx,other.y-ny)<rr) return false;
  }
  const h=actorMoveHeights(actor,nx,ny), actorFloor=actor.floorz===undefined?(actor.z||0):actor.floorz, height=Math.max(1,actor.h||56);
  if(h.ceiling-h.floor<height) return false;
  if(h.ceiling-(actor.z||actorFloor)<height) return false;
  if(h.floor-actorFloor>24) return false;
  if(h.floor-h.drop>24) return false;
  return true;
}
function commitActorMoveHeights(actor,nx,ny){
  const h=actorMoveHeights(actor,nx,ny);
  const onFloor=Math.abs((actor.z||0)-(actor.floorz===undefined?(actor.z||0):actor.floorz))<.01;
  actor.sector=h.sector;
  actor.floorz=h.floor;
  actor.ceilingz=h.ceiling;
  if(onFloor) actor.z=h.floor;
  else if((actor.z||0)+(actor.h||56)>h.ceiling) actor.z=Math.max(h.floor,h.ceiling-(actor.h||56));
}
function segmentIntersection(ax,ay,bx,by,cx,cy,dx,dy){
  const rX=bx-ax,rY=by-ay,sX=dx-cx,sY=dy-cy,den=rX*sY-rY*sX;
  if(Math.abs(den)<1e-9) return null;
  const qX=cx-ax,qY=cy-ay,t=(qX*sY-qY*sX)/den,u=(qX*rY-qY*rX)/den;
  if(t<0||t>1||u<0||u>1) return null;
  return {t,u,x:ax+t*rX,y:ay+t*rY};
}
function pointOnLineSide(x,y,l){
  const a=vertices[l.v1], b=vertices[l.v2];
  const dx=b[0]-a[0], dy=b[1]-a[1];
  if(dx===0) return x<=a[0] ? dy>0 : dy<0;
  if(dy===0) return y<=a[1] ? dx<0 : dx>0;
  const relx=x-a[0], rely=y-a[1];
  return rely*dx >= dy*relx;
}
function pointOnVisibleSegSide(x,y,v){
  const dx=v.bx-v.ax, dy=v.by-v.ay;
  if(dx===0) return x<=v.ax ? dy>0 : dy<0;
  if(dy===0) return y<=v.ay ? dx<0 : dx>0;
  const relx=x-v.ax, rely=y-v.ay;
  return rely*dx >= dy*relx;
}
function blockedByLine(ax,ay,bx,by){
  for(const l of lines){
    const a=vertices[l.v1], b=vertices[l.v2];
    const hit=segmentIntersection(ax,ay,bx,by,a[0],a[1],b[0],b[1]);
    if(!hit||hit.t<=0.01||hit.t>=0.99) continue;
    if(!l.back||!(l.passable||l.open)) return true;
  }
  return false;
}
function projectileLineImpact(ax,ay,bx,by,z){
  for(const l of lines){
    const a=vertices[l.v1], b=vertices[l.v2];
    const hit=segmentIntersection(ax,ay,bx,by,a[0],a[1],b[0],b[1]);
    if(!hit||hit.t<=0.01||hit.t>=0.99) continue;
    if(!l.back) return 'wall';
    const openBottom=Math.max(l.ff,l.bf), openTop=Math.min(l.fc,l.bc);
    if(openBottom>=openTop) return 'wall';
    if(z<openBottom) return 'wall';
    if(z>openTop){
      const fs=sectors[l.fs], bs=sectors[l.bs];
      if((fs&&fs.ceil==='F_SKY1')||(bs&&bs.ceil==='F_SKY1')) return 'sky';
      return 'wall';
    }
  }
  return null;
}
function projectileMoveHeights(p){
  const secIndex=sectorFromPoint(p.x,p.y);
  const sec=sectors[secIndex]||sectors[currentSector]||{fh:0,ch:128,ceil:''};
  p.sector=secIndex;
  p.floorz=sec.fh||0;
  p.ceilingz=sec.ch===undefined?128:sec.ch;
  p.ceilingFlat=sec.ceil||'';
}
function shotBlockedByLine(ax,ay,az,bx,by,bz){
  for(const l of lines){
    const a=vertices[l.v1], b=vertices[l.v2];
    const hit=segmentIntersection(ax,ay,bx,by,a[0],a[1],b[0],b[1]);
    if(!hit||hit.t<=0.01||hit.t>=0.99) continue;
    if(!l.back) return true;
    const z=az+(bz-az)*hit.t;
    const openBottom=Math.max(l.ff,l.bf), openTop=Math.min(l.fc,l.bc);
    if(openBottom>=openTop||z<openBottom||z>openTop) return true;
  }
  return false;
}
function sightTraceClear(source,target){
  const sightzstart=(source.z||0)+(source.h||56)-Math.trunc((source.h||56)/4);
  let topslope=((target.z||0)+(target.h||56))-sightzstart;
  let bottomslope=(target.z||0)-sightzstart;
  const hits=[];
  const checked=new Set();
  for(const l of lines){
    const key=l.li!==undefined?l.li:lines.indexOf(l);
    if(checked.has(key)) continue;
    checked.add(key);
    const a=vertices[l.v1], b=vertices[l.v2];
    const hit=segmentIntersection(source.x,source.y,target.x,target.y,a[0],a[1],b[0],b[1]);
    if(!hit||hit.t<=0.01||hit.t>=0.99) continue;
    hits.push({l,t:hit.t});
  }
  hits.sort((a,b)=>a.t-b.t);
  for(const h of hits){
    const l=h.l;
    if(!l.back) return false;
    if(l.ff===l.bf&&l.fc===l.bc) continue;
    const opentop=Math.min(l.fc,l.bc), openbottom=Math.max(l.ff,l.bf);
    if(openbottom>=opentop) return false;
    if(l.ff!==l.bf){
      const slope=(openbottom-sightzstart)/h.t;
      if(slope>bottomslope) bottomslope=slope;
    }
    if(l.fc!==l.bc){
      const slope=(opentop-sightzstart)/h.t;
      if(slope<topslope) topslope=slope;
    }
    if(topslope<=bottomslope) return false;
  }
  return true;
}
function traceBlockedBetween(source,target){
  return !sightTraceClear(source,target);
}
function playerTraceBlockedTo(target){
  const sec=sectors[currentSector]||{fh:0};
  const sz=(sec.fh||0)+41;
  const tz=(target.z||0)+Math.max(8,(target.h||56)/2);
  return shotBlockedByLine(px,py,sz,target.x,target.y,tz);
}
function hasHudKey(card,skull){
  const names=new Set(hud.keys.map(k=>k.name));
  return names.has('STKEYS'+card)||names.has('STKEYS'+skull);
}
function doorUnlocked(special){
  if(special===26||special===32||special===99||special===133) return hasHudKey(0,3);
  if(special===27||special===34||special===136||special===137) return hasHudKey(1,4);
  if(special===28||special===33||special===134||special===135) return hasHudKey(2,5);
  return true;
}
function doorCloses(special){
  return special===1||special===26||special===27||special===28||special===117;
}
function pointOnBspSide(x,y,n){
  const fx=Math.trunc(x*65536), fy=Math.trunc(y*65536);
  if(n.dx===0) return fx<=n.x ? n.dy>0 : n.dy<0;
  if(n.dy===0) return fy<=n.y ? n.dx<0 : n.dx>0;
  const dx=fx-n.x, dy=fy-n.y;
  if(((n.dy^n.dx^dx^dy)&0x80000000)!==0) return ((n.dy^dx)&0x80000000)!==0;
  const left=Math.floor(n.dy/65536)*dx;
  const right=dy*Math.floor(n.dx/65536);
  return right>=left;
}
function doomBackfaceSeg(ax,ay,bx,by){
  return angleSub(pointToDoomAngle(ax,ay),pointToDoomAngle(bx,by))>=ANG180;
}
const ANGLE_MAX=4294967296, ANG90=1073741824, ANG180=2147483648, ANG270=3221225472, CLIPANGLE=536870912;
function pointToDoomAngleFrom(ox,oy,x,y){
  let dx=x-ox, dy=y-oy;
  if(dx===0&&dy===0) return 0;
  if(dx>=0){
    if(dy>=0){
      return (dx>dy ? tanToAngle(slopeDiv(Math.trunc(dy*65536),Math.trunc(dx*65536)))
        : 1073741824-1-tanToAngle(slopeDiv(Math.trunc(dx*65536),Math.trunc(dy*65536))))>>>0;
    }
    dy=-dy;
    return (dx>dy ? -tanToAngle(slopeDiv(Math.trunc(dy*65536),Math.trunc(dx*65536)))
      : 3221225472+tanToAngle(slopeDiv(Math.trunc(dx*65536),Math.trunc(dy*65536))))>>>0;
  }
  dx=-dx;
  if(dy>=0){
    return (dx>dy ? 2147483648-1-tanToAngle(slopeDiv(Math.trunc(dy*65536),Math.trunc(dx*65536)))
      : 1073741824+tanToAngle(slopeDiv(Math.trunc(dx*65536),Math.trunc(dy*65536))))>>>0;
  }
  dy=-dy;
  return (dx>dy ? 2147483648+tanToAngle(slopeDiv(Math.trunc(dy*65536),Math.trunc(dx*65536)))
    : 3221225472-1-tanToAngle(slopeDiv(Math.trunc(dx*65536),Math.trunc(dy*65536))))>>>0;
}
function pointToDoomAngle(x,y){ return pointToDoomAngleFrom(px,py,x,y); }
function angleSub(a,b){ return (a-b)>>>0; }
function signedAngleDiff(a,b){
  const d=angleSub(a,b);
  return d>=ANG180 ? d-ANGLE_MAX : d;
}
function doomClipSeg(ax,ay,bx,by){
  let angle1=pointToDoomAngle(ax,ay);
  let angle2=pointToDoomAngle(bx,by);
  const span=angleSub(angle1,angle2);
  if(span>=ANG180) return null;
  let rel1=signedAngleDiff(angle1,angle);
  let rel2=signedAngleDiff(angle2,angle);
  let tspan=rel1+CLIPANGLE;
  if(tspan>2*CLIPANGLE){
    tspan-=2*CLIPANGLE;
    if(tspan>=span) return null;
    rel1=CLIPANGLE;
  }
  tspan=CLIPANGLE-rel2;
  if(tspan>2*CLIPANGLE){
    tspan-=2*CLIPANGLE;
    if(tspan>=span) return null;
    rel2=-CLIPANGLE;
  }
  return {rel1,rel2};
}
function doomScreenXForRelativeAngle(rel){
  const idx=Math.max(0,Math.min(4095,Math.floor((rel+1073741824)/524288)));
  return textureMapping.viewangletox[idx];
}
function pointScreenX(x,y){
  return doomScreenXForRelativeAngle(signedAngleDiff(pointToDoomAngle(x,y),angle));
}
function spriteBounds(screenX,baseZ,topOffset,viewz,scale,spr){
  const left=screenX-(spr.left||0)*scale;
  const top=horizon-((baseZ+(topOffset||0)-viewz)*scale);
  return {
    left,top,
    x1:Math.max(0,Math.trunc(left)),
    x2:Math.min(W-1,Math.trunc(left+spr.w*scale)-1),
    y1:Math.max(0,Math.trunc(top)),
    y2:Math.min(viewH-1,Math.trunc(top+spr.h*scale)-1)
  };
}
function maskedPostRows(topscreen,scale,length,ceilingclip,floorclip){
  let yl=Math.ceil(topscreen);
  let yh=Math.floor(topscreen+(scale*length)-(1/65536));
  if(yh>=floorclip) yh=floorclip-1;
  if(yl<=ceilingclip) yl=ceilingclip+1;
  return yl<=yh?{yl,yh}:null;
}
function doomProjectSprite(x,y,z,viewz,spr,flip=false){
  const thingx=Math.trunc(x*65536), thingy=Math.trunc(y*65536);
  const trX=thingx-Math.trunc(px*65536), trY=thingy-Math.trunc(py*65536);
  const viewcos=fineCosine(angle), viewsin=fineSine(angle);
  let gxt=fixedMul(trX,viewcos), gyt=-fixedMul(trY,viewsin);
  const tz=gxt-gyt;
  if(tz<4*65536) return null;
  const xscale=fixedDiv((W/2)*65536,tz);
  gxt=-fixedMul(trX,viewsin);
  gyt=fixedMul(trY,viewcos);
  const tx=-(gyt+gxt);
  if(Math.abs(tx)>(tz*4)) return null;
  const txLeft=tx-Math.trunc((spr.left||0)*65536);
  const x1=Math.trunc(((W/2)*65536+fixedMul(txLeft,xscale))/65536);
  if(x1>W) return null;
  const txRight=txLeft+Math.trunc((spr.w||0)*65536);
  const x2=Math.trunc(((W/2)*65536+fixedMul(txRight,xscale))/65536)-1;
  if(x2<0) return null;
  const clippedX1=Math.max(0,x1), clippedX2=Math.min(W-1,x2);
  const iscale=fixedDiv(65536,xscale);
  let startfrac=flip?Math.trunc((spr.w||0)*65536)-1:0;
  const xiscale=flip?-iscale:iscale;
  if(clippedX1>x1) startfrac+=xiscale*(clippedX1-x1);
  const scale=xscale/65536;
  const texturemid=(z+(spr.top||0)-viewz)*65536;
  const top=horizon-(texturemid*scale/65536);
  return {
    tx,tz,xscale,scale,depth:tz/65536,gx:x,gy:y,x1,x2,clippedX1,clippedX2,
    y1:Math.max(0,Math.ceil(top)),
    y2:Math.min(viewH-1,Math.floor(top+((spr.h||0)*scale)-(1/65536))),
    top,startfrac,xiscale
  };
}
function float32(v){ return Math.fround(v); }
function fineTangent(index){
  index=index&4095;
  return fineTangents[index];
}
function fixedMul(a,b){ return Math.trunc((a*b)/65536); }
function fixedDiv(a,b){ return Math.trunc((a*65536)/b); }
function fineSineIndex(index){
  index=((index%%8192)+8192)%%8192;
  return fineSines[index];
}
function fineSine(angle){ return fineSineIndex((angle>>>0)>>>19); }
function fineCosine(angle){ return fineSineIndex(((angle>>>0)>>>19)+2048); }
function angleVector(angle){ return {x:fineCosine(angle)/65536,y:fineSine(angle)/65536}; }
function calcViewBob(dx,dy){
  const momx=Math.trunc(dx*65536), momy=Math.trunc(dy*65536);
  let bob=Math.trunc(((momx*momx+momy*momy)/65536)/4);
  bob=Math.min(bob,16*65536);
  const angleIndex=(Math.trunc(8192/20*manualGametic))&8191;
  manualBob=fixedMul(Math.trunc(bob/2),fineSineIndex(angleIndex))/65536;
  manualBobPhase=(angleIndex/8192)*Math.PI*2;
  if(manualViewHeight<41||manualDeltaViewHeight!==0){
    manualViewHeight+=manualDeltaViewHeight;
    if(manualViewHeight>41){ manualViewHeight=41; manualDeltaViewHeight=0; }
    if(manualViewHeight<20.5){
      manualViewHeight=20.5;
      if(manualDeltaViewHeight<=0) manualDeltaViewHeight=1;
    }
    if(manualDeltaViewHeight!==0){
      manualDeltaViewHeight+=0.25;
      if(manualDeltaViewHeight===0) manualDeltaViewHeight=1;
    }
  }
  if(manualMomZ!==0||manualZOffset!==0){
    manualZOffset+=manualMomZ;
    manualMomZ-=1;
    if(manualZOffset<=0){
      manualZOffset=0;
      manualMomZ=0;
    }else if(manualZOffset>32){
      manualZOffset=32;
      manualMomZ=Math.min(manualMomZ,0);
    }
  }
}
function slopeDiv(num,den){
  if(den<512) return 2048;
  const ans=Math.trunc((num*8)/Math.trunc(den/256));
  return ans<=2048?ans:2048;
}
function tanToAngle(slope){
  slope=Math.max(0,Math.min(2048,slope|0));
  return tanToAngles[slope];
}
function initTextureMapping(){
  const centerx=W/2, centerxfrac=centerx*65536;
  const focalLength=Math.trunc((centerxfrac*65536)/fineTangent(2048+1024));
  const viewangletox=new Int32Array(4096);
  for(let i=0;i<4096;i++){
    const ft=fineTangent(i);
    let t;
    if(ft>65536*2) t=-1;
    else if(ft<-(65536*2)) t=W+1;
    else{
      t=fixedMul(ft,focalLength);
      t=Math.trunc((centerxfrac-t+65535)/65536);
      if(t<-1) t=-1; else if(t>W+1) t=W+1;
    }
    viewangletox[i]=t;
  }
  const xtoviewangle=new Int32Array(W+1);
  for(let x=0;x<=W;x++){
    let i=0;
    while(i<4096&&viewangletox[i]>x) i++;
    xtoviewangle[x]=(i*524288)-1073741824;
  }
  for(let i=0;i<4096;i++){
    if(viewangletox[i]===-1) viewangletox[i]=0;
    else if(viewangletox[i]===W+1) viewangletox[i]=W;
  }
  return {viewangletox,xtoviewangle,clipangle:xtoviewangle[0]};
}
const textureMapping=initTextureMapping();
function pointToDist(x,y){
  let dx=Math.abs(x-px), dy=Math.abs(y-py);
  if(dy>dx){ const t=dx; dx=dy; dy=t; }
  if(dx===0) return 0;
  const slope=slopeDiv(Math.trunc(dy*65536),Math.trunc(dx*65536));
  const fine=(tanToAngle(slope)+1073741824)>>>19;
  const sine=fineSineIndex(fine);
  return sine===0?0:(dx*65536)/sine;
}
function wallTextureColumn(v,x,focal){
  const rwNormal=(v.l.angle+1073741824)>>>0;
  const rwAngle1=pointToDoomAngle(v.ax,v.ay);
  let offsetAngle=angleSub(rwNormal,rwAngle1);
  if(offsetAngle>2147483648) offsetAngle=-offsetAngle;
  if(offsetAngle>1073741824) offsetAngle=1073741824;
  const hyp=pointToDist(v.ax,v.ay);
  let rwOffset=hyp*fineSine(offsetAngle)/65536;
  if(angleSub(rwNormal,rwAngle1)<2147483648) rwOffset=-rwOffset;
  rwOffset+=(v.l.xo||0);
  const rwCenter=(1073741824+(angle>>>0)-rwNormal)>>>0;
  const xto=textureMapping.xtoviewangle[Math.max(0,Math.min(W,x|0))];
  const tangent=fineTangent((rwCenter+xto)>>>19)/65536;
  const distanceOffset=Math.min(1073741824,Math.min(angleSub(rwNormal,rwAngle1),angleSub(rwAngle1,rwNormal)));
  const rwDistance=hyp*fineSine(1073741824-distanceOffset)/65536;
  return Math.floor(rwOffset-(tangent*rwDistance));
}
function wallDistance(v){
  const rwNormal=(v.l.angle+1073741824)>>>0;
  const rwAngle1=pointToDoomAngle(v.ax,v.ay);
  const offsetAngle=Math.min(1073741824,Math.min(angleSub(rwNormal,rwAngle1),angleSub(rwAngle1,rwNormal)));
  return pointToDist(v.ax,v.ay)*fineSine(1073741824-offsetAngle)/65536;
}
function wallScale(v,x){
  const rwNormal=(v.l.angle+1073741824)>>>0;
  const rwDistance=v.rwDistance||wallDistance(v);
  const visAngle=(angle+textureMapping.xtoviewangle[Math.max(0,Math.min(W,x|0))])>>>0;
  const anglea=(1073741824+(visAngle-(angle>>>0)))>>>0;
  const angleb=(1073741824+(visAngle-rwNormal))>>>0;
  const sinea=fineSine(anglea), sineb=fineSine(angleb);
  const num=fixedMul(W/2*65536,sineb);
  const den=fixedMul(Math.trunc(rwDistance*65536),sinea);
  if(den>(num>>16)){
    let scale=Math.trunc((num*65536)/den);
    if(scale<256) scale=256;
    else if(scale>64*65536) scale=64*65536;
    return scale;
  }
  return 64*65536;
}
function wallScreenY(worldZ,viewz,scale){
  return horizon-((worldZ-viewz)*scale/65536);
}
function wallTextureY(texMid,viewz,scale,y){
  const iscale=4294967295/Math.max(1,scale);
  return Math.floor((texMid-viewz)+((y-horizon)*iscale/65536));
}
function doomWallRows(yTop,yBot){
  const top=Math.min(yTop,yBot), bottom=Math.max(yTop,yBot);
  return {top:Math.max(0,Math.ceil(top)), bottom:Math.min(viewH-1,Math.floor(bottom))};
}
function doomWallColumnClip(yTop,yBot,ceilingclip,floorclip,markCeiling,markFloor){
  const projected=doomWallRows(yTop,yBot);
  const yl=Math.max(projected.top,ceilingclip+1);
  const yh=projected.bottom>=floorclip ? floorclip-1 : projected.bottom;
  let ceilingSpan=null, floorSpan=null;
  if(markCeiling){
    const top=ceilingclip+1, bottom=Math.min(yl-1,floorclip-1);
    if(top<=bottom) ceilingSpan={top,bottom};
  }
  if(markFloor){
    const top=Math.max(yh+1,ceilingclip+1), bottom=floorclip-1;
    if(top<=bottom) floorSpan={top,bottom};
  }
  return {yl,yh,ceilingSpan,floorSpan};
}
function pointInSubsector(x,y){
  if(!bspNodes.length) return 0;
  let nodeIndex=bspNodes.length-1;
  for(let guard=0;guard<bspNodes.length+subsectors.length+8;guard++){
    if((nodeIndex&32768)!==0) return nodeIndex&~32768;
    const n=bspNodes[nodeIndex];
    if(!n) return 0;
    const side=pointOnBspSide(x,y,n)?1:0;
    nodeIndex=side?n.c1:n.c0;
  }
  return 0;
}
function sectorFromPoint(x,y){
  const ss=pointInSubsector(x,y);
  const sector=subsectors[ss];
  if(sector===undefined) return currentSector;
  const sectorIndex=typeof sector==='number'?sector:sector.sector;
  return sectorIndex===undefined||sectorIndex<0 ? currentSector : sectorIndex;
}
function actorSector(a){
  const sector=sectorFromPoint(a.x,a.y);
  if(sector!==undefined&&sector>=0) a.sector=sector;
  return a.sector===undefined ? currentSector : a.sector;
}
function thingSectorLight(t){
  const sector=sectorFromPoint(t.x,t.y);
  const sec=sectors[sector]||sectors[currentSector]||{light:160};
  return sec.light||160;
}
function syncPlayerHeightClip(){
  const s=sectors[currentSector]||sectors[0]||{fh:0,ch:128};
  playerFloorZ=s.fh||0;
  playerCeilingZ=s.ch===undefined?128:s.ch;
}
function updateCurrentSectorFromBsp(){
  currentSector=sectorFromPoint(px,py);
  syncPlayerHeightClip();
}
function commitPlayerMoveHeights(nx,ny){
  const h=playerMoveHeights(nx,ny);
  currentSector=h.sector;
  playerFloorZ=h.floor;
  playerCeilingZ=h.ceiling;
}
function visitBspRenderLines(visit,bboxVisible){
  if(!bspNodes.length){ for(const rl of renderLines) visit(rl); return; }
  const checkCoord=[
    [3,0,2,1],[3,0,2,0],[3,1,2,0],null,
    [2,0,2,1],null,[3,1,3,0],null,
    [2,0,3,1],[2,1,3,1],[2,1,3,0]
  ];
  const angleBBoxVisible=box=>{
    if(!box) return true;
    const top=box[0], bottom=box[1], left=box[2], right=box[3];
    const boxx=px<=left?0:(px<right?1:2);
    const boxy=py>=top?0:(py>bottom?1:2);
    const boxpos=(boxy<<2)+boxx;
    if(boxpos===5) return true;
    const c=checkCoord[boxpos];
    if(!c) return true;
    const coords=[top,bottom,left,right];
    let angle1=signedAngleDiff(pointToDoomAngle(coords[c[0]],coords[c[1]]),angle);
    let angle2=signedAngleDiff(pointToDoomAngle(coords[c[2]],coords[c[3]]),angle);
    const span=angleSub(angle1,angle2);
    if(span>=ANG180) return true;
    let tspan=angle1+CLIPANGLE;
    if(tspan>2*CLIPANGLE){
      tspan-=2*CLIPANGLE;
      if(tspan>=span) return false;
      angle1=CLIPANGLE;
    }
    tspan=CLIPANGLE-angle2;
    if(tspan>2*CLIPANGLE){
      tspan-=2*CLIPANGLE;
      if(tspan>=span) return false;
      angle2=-CLIPANGLE;
    }
    const sx1=doomScreenXForRelativeAngle(angle1), sx2=doomScreenXForRelativeAngle(angle2);
    if(sx1===sx2) return false;
    return bboxVisible ? bboxVisible(box,sx1,Math.max(sx1,sx2-1)) : true;
  };
  const addSubsector=nodeIndex=>{
    const ssIndex=nodeIndex&~32768;
    const ss=subsectors[ssIndex];
    if(!ss) return;
    const first=typeof ss==='number'?0:ss.first;
    const count=typeof ss==='number'?0:ss.count;
    if(count<=0) return;
    for(let i=0;i<count;i++){
      const rl=renderLines[first+i];
      if(rl) visit(rl);
    }
  };
  const walk=nodeIndex=>{
    if((nodeIndex&32768)!==0){ addSubsector(nodeIndex); return; }
    const n=bspNodes[nodeIndex];
    if(!n) return;
    const side=pointOnBspSide(px,py,n)?1:0;
    walk(side?n.c1:n.c0);
    if(angleBBoxVisible(n.bbox ? n.bbox[side^1] : null)) walk(side?n.c0:n.c1);
  };
  walk(bspNodes.length-1);
}
function syncRenderLineState(line){
  for(const rl of renderLines){
    if(rl.li!==line.li) continue;
    rl.open=line.open;
    rl.passable=line.passable;
    rl.playerPassable=line.playerPassable;
    rl.monsterPassable=line.monsterPassable;
    rl.special=line.special;
    rl.mid=line.mid; rl.top=line.top; rl.bot=line.bot; rl.tex=line.tex;
    refreshLineOpening(rl);
  }
}
function browserButtonSpecial(s){
  return s===42||s===43||s===45||s===60||s===61||s===62||s===63||s===64||s===65||s===66||s===67||s===68||s===69||s===70||s===114||s===115||s===116||s===123||s===132||s===99||s===134||s===136||s===138||s===139;
}
function browserSwitchSpecial(s){
  return s===7||s===9||s===11||s===14||s===15||s===18||s===20||s===21||s===23||s===29||s===41||s===49||s===50||s===51||s===55||s===101||s===102||s===103||s===111||s===112||s===113||s===122||s===127||s===131||s===133||s===135||s===137||s===140;
}
function changeSwitchTexture(l,useAgain,lineSpecial){
  if(!useAgain) l.special=0;
  const slots=['top','mid','bot'];
  for(const slot of slots){
    const old=l[slot];
    const next=switchTextureMap.get(old);
    if(!next||!textures[next]) continue;
    l[slot]=next;
    if(slot==='mid') l.tex=next;
    if(useAgain) buttonThinkers.push({li:l.li,slot,texture:old,restoreAt:performance.now()+1000});
    playSound(lineSpecial===11?'swtchx':'swtchn','switch:'+l.li);
    syncRenderLineState(l);
    return true;
  }
  syncRenderLineState(l);
  return false;
}
function updateButtonThinkers(now){
  for(let i=buttonThinkers.length-1;i>=0;i--){
    const b=buttonThinkers[i];
    if(now<b.restoreAt) continue;
    buttonThinkers.splice(i,1);
    const l=lines.find(line=>line.li===b.li);
    if(!l) continue;
    l[b.slot]=b.texture;
    if(b.slot==='mid') l.tex=b.texture;
    syncRenderLineState(l);
    playSound('swtchn','switch:'+b.li);
  }
}
function triggerExit(secret){
  exitState=secret?'SECRET EXIT':'LEVEL COMPLETE';
}
function syncLineSectorHeights(){
  for(const l of lines){
    const fs=sectors[l.fs], bs=sectors[l.bs];
    if(fs){ l.ff=fs.fh; l.fc=fs.ch; }
    if(bs){ l.bf=bs.fh; l.bc=bs.ch; }
    refreshLineOpening(l);
  }
  for(const l of renderLines){
    const fs=sectors[l.fs], bs=sectors[l.bs];
    if(fs){ l.ff=fs.fh; l.fc=fs.ch; }
    if(bs){ l.bf=bs.fh; l.bc=bs.ch; }
    refreshLineOpening(l);
  }
}
function syncLineSectorLights(){
  for(const l of lines){
    const fs=sectors[l.fs];
    if(fs) l.light=fs.light;
  }
  for(const l of renderLines){
    const fs=sectors[l.fs];
    if(fs) l.light=fs.light;
  }
}
function refreshLineOpening(l){
  if(!l.back||l.bs<0){ l.renderPassable=false; return; }
  const openTop=Math.min(l.fc,l.bc), openBottom=Math.max(l.ff,l.bf);
  l.renderPassable=openTop>openBottom;
}
function noiseAlertPlayer(){
  const traversed=Array(sectors.length).fill(999999);
  const recursiveSound=(sectorIndex,soundblocks)=>{
    if(sectorIndex<0||sectorIndex>=sectors.length) return;
    const traversal=soundblocks+1;
    if(traversed[sectorIndex]<=traversal) return;
    traversed[sectorIndex]=traversal;
    if(sectors[sectorIndex]) sectors[sectorIndex].soundtarget='player';
    for(const l of lines){
      if(!l.back||l.bs<0) continue;
      let other=-1;
      if(l.fs===sectorIndex) other=l.bs;
      else if(l.bs===sectorIndex) other=l.fs;
      else continue;
      const openTop=Math.min(l.fc,l.bc), openBottom=Math.max(l.ff,l.bf);
      if(openTop<=openBottom) continue;
      if((l.flags&64)!==0){
        if(soundblocks===0) recursiveSound(other,1);
      }else recursiveSound(other,soundblocks);
    }
  };
  recursiveSound(currentSector,0);
}
function wakeActorFromSoundTarget(a,now){
  const sec=sectors[actorSector(a)];
  if(!sec||sec.soundtarget!=='player'||hud.health<=0) return false;
  if(a.ambush&&traceBlockedBetween(a,{x:px,y:py,z:playerFloorZ,h:56})) return false;
  a.target='player';
  a.threshold=Math.max(a.threshold||0,100);
  a.alertedUntil=now+3200;
  return true;
}
function neighboringFloorHeights(sectorIndex){
  const heights=[];
  for(const l of lines){
    if(l.fs===sectorIndex&&l.bs>=0&&sectors[l.bs]) heights.push(sectors[l.bs].fh);
    else if(l.bs===sectorIndex&&l.fs>=0&&sectors[l.fs]) heights.push(sectors[l.fs].fh);
  }
  return heights;
}
function neighboringCeilingHeights(sectorIndex){
  const heights=[];
  for(const l of lines){
    if(l.fs===sectorIndex&&l.bs>=0&&sectors[l.bs]) heights.push(sectors[l.bs].ch);
    else if(l.bs===sectorIndex&&l.fs>=0&&sectors[l.fs]) heights.push(sectors[l.fs].ch);
  }
  return heights;
}
function neighboringLights(sectorIndex){
  const values=[];
  for(const l of lines){
    if(l.fs===sectorIndex&&l.bs>=0&&sectors[l.bs]) values.push(sectors[l.bs].light);
    else if(l.bs===sectorIndex&&l.fs>=0&&sectors[l.fs]) values.push(sectors[l.fs].light);
  }
  return values;
}
function minNeighborLight(sectorIndex,fallback){
  const values=neighboringLights(sectorIndex);
  return values.length?Math.min(...values):fallback;
}
function maxNeighborLight(sectorIndex,fallback=0){
  const values=neighboringLights(sectorIndex);
  return values.length?Math.max(fallback,...values):fallback;
}
function doorSectorForLine(l){
  if(l.bs<0) return -1;
  const fs=sectors[l.fs], bs=sectors[l.bs];
  if(!fs||!bs) return -1;
  if(bs.ch<fs.ch) return l.bs;
  if(fs.ch<bs.ch) return l.fs;
  if(currentSector===l.fs) return l.bs;
  if(currentSector===l.bs) return l.fs;
  return l.bs;
}
function openDoorLine(l,sound='doropn',speed=2){
  if(!l.back||l.bs<0) return false;
  const sectorIndex=doorSectorForLine(l);
  const s=sectors[sectorIndex];
  if(!s) return false;
  if(s.doorClosedCh===undefined) s.doorClosedCh=s.ch;
  const neighbors=neighboringCeilingHeights(sectorIndex).filter(h=>h>s.fh);
  const target=(neighbors.length?Math.min(...neighbors):Math.max(s.ch,s.fh+72))-4;
  s.doorTargetCh=Math.max(s.fh+4,target);
  s.doorDir=1;
  s.doorSpeed=speed;
  s.doorWait=0;
  l.doorSector=sectorIndex;
  l.open=true;
  l.passable=false; l.playerPassable=false; l.monsterPassable=false;
  refreshLineOpening(l);
  syncRenderLineState(l);
  playSound(sound,'door:'+sectorIndex);
  return true;
}
function closeDoorLine(l,sound='dorcls'){
  if(!l.back||l.bs<0) return false;
  const sectorIndex=doorSectorForLine(l);
  const s=sectors[sectorIndex];
  if(!s) return false;
  if(s.doorClosedCh===undefined) s.doorClosedCh=s.fh;
  s.doorTargetCh=s.doorClosedCh;
  s.doorDir=-1;
  s.doorWait=0;
  s.doorSpeed=s.doorSpeed||2;
  l.doorSector=sectorIndex;
  l.open=true;
  l.passable=false;
  l.playerPassable=false;
  l.monsterPassable=false;
  refreshLineOpening(l);
  l.closeAt=0;
  syncRenderLineState(l);
  playSound(sound,'door:'+sectorIndex);
  return true;
}
function startFloorMove(sectorIndex,dest,speed=1,crush=false){
  const s=sectors[sectorIndex];
  if(!s||dest===s.fh) return false;
  const existing=floorThinkers.find(f=>f.sector===sectorIndex);
  if(existing){
    existing.dest=dest;
    existing.dir=dest>s.fh?1:-1;
    existing.speed=speed;
    existing.crush=crush;
    return true;
  }
  floorThinkers.push({sector:sectorIndex,dest,dir:dest>s.fh?1:-1,speed,crush});
  return true;
}
function lowerTaggedFloorsToLowest(tag){
  let changed=false;
  for(let i=0;i<sectors.length;i++){
    const s=sectors[i];
    if(!s||s.tag!==tag) continue;
    const neighbors=neighboringFloorHeights(i);
    if(!neighbors.length) continue;
    const dest=Math.min(...neighbors);
    if(dest<s.fh) changed=startFloorMove(i,dest,1,false)||changed;
  }
  if(changed) playSound('stnmov','floor:'+tag);
  return changed;
}
function lowerTaggedFloors(tag){
  let changed=false;
  for(let i=0;i<sectors.length;i++){
    const s=sectors[i];
    if(!s||s.tag!==tag) continue;
    const neighbors=neighboringFloorHeights(i).filter(h=>h<s.fh);
    const dest=neighbors.length?Math.max(...neighbors):s.fh-24;
    if(dest<s.fh) changed=startFloorMove(i,dest,1,false)||changed;
  }
  if(changed) playSound('stnmov','floor:'+tag);
  return changed;
}
function raiseTaggedFloors(tag,amount=24){
  let changed=false;
  for(let i=0;i<sectors.length;i++){
    const s=sectors[i];
    if(!s||s.tag!==tag) continue;
    const dest=Math.min(s.ch,s.fh+amount);
    if(dest>s.fh) changed=startFloorMove(i,dest,1,false)||changed;
  }
  if(changed) playSound('stnmov','floor:'+tag);
  return changed;
}
function raiseTaggedFloorsToNearest(tag){
  let changed=false;
  for(let i=0;i<sectors.length;i++){
    const s=sectors[i];
    if(!s||s.tag!==tag) continue;
    const neighbors=neighboringFloorHeights(i).filter(h=>h>s.fh);
    const dest=neighbors.length?Math.min(...neighbors):Math.min(s.ch,s.fh+24);
    if(dest>s.fh) changed=startFloorMove(i,Math.min(s.ch,dest),1,false)||changed;
  }
  if(changed) playSound('stnmov','floor:'+tag);
  return changed;
}
function raiseTaggedFloorsToTexture(tag){
  let changed=false;
  for(let i=0;i<sectors.length;i++){
    const s=sectors[i];
    if(!s||s.tag!==tag) continue;
    const heights=[];
    for(const l of lines){
      if(l.fs===i||l.bs===i){
        const tex=l.bot&&l.bot!=='-'?textures[l.bot]:null;
        if(tex&&tex.h) heights.push(tex.h);
      }
    }
    const amount=heights.length?Math.min(...heights):24;
    const dest=Math.min(s.ch,s.fh+amount);
    if(dest>s.fh) changed=startFloorMove(i,dest,1,false)||changed;
  }
  if(changed) playSound('stnmov','floor:'+tag);
  return changed;
}
function buildTaggedStairs(tag,turbo=false){
  let changed=false;
  const step=turbo?16:8;
  const visited=new Set();
  let frontier=[];
  for(let i=0;i<sectors.length;i++){
    const s=sectors[i];
    if(s&&s.tag===tag){ frontier.push(i); visited.add(i); }
  }
  let heightOffset=step;
  while(frontier.length){
    const next=[];
    for(const si of frontier){
      const s=sectors[si];
      if(!s) continue;
      const dest=Math.min(s.ch,s.fh+heightOffset);
      if(dest>s.fh) changed=startFloorMove(si,dest,turbo?4:.25,false)||changed;
      for(const l of lines){
        const ni=l.fs===si?l.bs:(l.bs===si?l.fs:-1);
        if(ni<0||visited.has(ni)||!sectors[ni]) continue;
        if(sectors[ni].floor!==s.floor) continue;
        visited.add(ni);
        next.push(ni);
      }
    }
    frontier=next;
    heightOffset+=step;
  }
  if(changed) playSound('stnmov','floor:'+tag);
  return changed;
}
function runTaggedDonut(tag){
  let changed=false;
  for(let i=0;i<sectors.length;i++){
    const s1=sectors[i];
    if(!s1||s1.tag!==tag) continue;
    let ring=-1, model=-1;
    for(const l of lines){
      if(l.fs===i&&l.bs>=0){ ring=l.bs; break; }
      if(l.bs===i&&l.fs>=0){ ring=l.fs; break; }
    }
    if(ring<0||!sectors[ring]) continue;
    for(const l of lines){
      const ni=l.fs===ring?l.bs:(l.bs===ring?l.fs:-1);
      if(ni>=0&&ni!==i&&sectors[ni]){ model=ni; break; }
    }
    if(model<0) continue;
    const target=sectors[model].fh;
    changed=startFloorMove(i,target,.5,false)||changed;
    changed=startFloorMove(ring,target,.5,false)||changed;
    sectors[ring].floor=sectors[model].floor;
    sectors[ring].special=0;
  }
  if(changed) playSound('stnmov','floor:'+tag);
  return changed;
}
function startCeilingMove(sectorIndex,dest,speed=1,crush=false,bounce=false){
  const s=sectors[sectorIndex];
  if(!s||dest===s.ch) return false;
  const existing=ceilingThinkers.find(c=>c.sector===sectorIndex);
  if(existing){
    existing.dest=dest;
    existing.dir=dest>s.ch?1:-1;
    existing.speed=speed;
    existing.crush=crush;
    existing.bounce=bounce;
    return true;
  }
  ceilingThinkers.push({sector:sectorIndex,dest,dir:dest>s.ch?1:-1,speed,crush,bounce,top:s.ch,bottom:dest});
  return true;
}
function lowerTaggedCeilings(tag,crush=false){
  let changed=false;
  for(let i=0;i<sectors.length;i++){
    const s=sectors[i];
    if(!s||s.tag!==tag) continue;
    const dest=Math.max(s.fh+(crush?8:0),s.fh);
    if(dest<s.ch) changed=startCeilingMove(i,dest,crush?2:1,crush,false)||changed;
  }
  if(changed) playSound(crush?'stnmov':'dorcls','ceiling:'+tag);
  return changed;
}
function raiseTaggedCeilingsToHighest(tag){
  let changed=false;
  for(let i=0;i<sectors.length;i++){
    const s=sectors[i];
    if(!s||s.tag!==tag) continue;
    const neighbors=neighboringCeilingHeights(i).filter(h=>h>s.ch);
    if(neighbors.length) changed=startCeilingMove(i,Math.max(...neighbors),1,false,false)||changed;
  }
  if(changed) playSound('stnmov','ceiling:'+tag);
  return changed;
}
function stopTaggedCeilings(tag){
  const before=ceilingThinkers.length;
  for(let i=ceilingThinkers.length-1;i>=0;i--){
    const s=sectors[ceilingThinkers[i].sector];
    if(s&&s.tag===tag) ceilingThinkers.splice(i,1);
  }
  if(before!==ceilingThinkers.length){ playSound('pstop','ceiling:'+tag); return true; }
  playSound('pstop','ceiling:'+tag);
  return tag!==0;
}
function stopTaggedPlatforms(tag){
  const before=platformThinkers.length;
  for(let i=platformThinkers.length-1;i>=0;i--){
    const s=sectors[platformThinkers[i].sector];
    if(s&&s.tag===tag) platformThinkers.splice(i,1);
  }
  playSound('pstop','platform:'+tag);
  return before!==platformThinkers.length || tag!==0;
}
function startPlatformMove(sectorIndex,low,high,speed=1,wait=105,type='perpetual',status='down'){
  const s=sectors[sectorIndex];
  if(!s) return false;
  const existing=platformThinkers.find(p=>p.sector===sectorIndex);
  if(existing){
    existing.low=low; existing.high=high; existing.speed=speed; existing.wait=wait;
    existing.type=type; existing.status=status; existing.count=0;
    return true;
  }
  platformThinkers.push({sector:sectorIndex,low,high,speed,wait,type,status,count:0});
  return true;
}
function downWaitUpTaggedPlatforms(tag,blaze=false){
  let changed=false;
  for(let i=0;i<sectors.length;i++){
    const s=sectors[i];
    if(!s||s.tag!==tag) continue;
    const lows=neighboringFloorHeights(i);
    const low=lows.length?Math.min(s.fh,Math.min(...lows)):s.fh;
    changed=startPlatformMove(i,low,s.fh,blaze?4:2,105,'downWaitUpStay','down')||changed;
  }
  if(changed) playSound('pstart','platform:'+tag);
  return changed;
}
function perpetualTaggedPlatforms(tag){
  let changed=false;
  for(let i=0;i<sectors.length;i++){
    const s=sectors[i];
    if(!s||s.tag!==tag) continue;
    const lows=neighboringFloorHeights(i).filter(h=>h<s.fh);
    const highs=neighboringFloorHeights(i).filter(h=>h>s.fh);
    const low=lows.length?Math.max(...lows):s.fh;
    const high=highs.length?Math.min(...highs):s.fh;
    if(low!==high) changed=startPlatformMove(i,low,high,1,105,'perpetual',((pRandom()&1)?'up':'down'))||changed;
  }
  if(changed) playSound('pstart','platform:'+tag);
  return changed;
}
function closeTaggedDoors(tag){
  let changed=false;
  for(const l of lines){
    const fs=sectors[l.fs], bs=sectors[l.bs];
    if((fs&&fs.tag===tag)||(bs&&bs.tag===tag)){
      if(l.open) changed=closeDoorLine(l)||changed;
    }
  }
  return changed;
}
function normalTaggedDoors(tag,closeDelay=4300){
  let changed=false;
  for(const l of lines){
    const fs=sectors[l.fs], bs=sectors[l.bs];
    if((fs&&fs.tag===tag)||(bs&&bs.tag===tag)){
      if(openDoorLine(l,'doropn')){ l.closeAt=performance.now()+closeDelay; syncRenderLineState(l); changed=true; }
    }
  }
  return changed;
}
function turnTagLightsOn(tag,bright){
  let changed=false;
  for(let i=0;i<sectors.length;i++){
    const s=sectors[i];
    if(!s||s.tag!==tag) continue;
    s.light=bright===0?maxNeighborLight(i,0):bright;
    changed=true;
  }
  if(changed) syncLineSectorLights();
  return changed;
}
function turnTagLightsOff(tag){
  let changed=false;
  for(let i=0;i<sectors.length;i++){
    const s=sectors[i];
    if(!s||s.tag!==tag) continue;
    s.light=minNeighborLight(i,s.light);
    changed=true;
  }
  if(changed) syncLineSectorLights();
  return changed;
}
const lightThinkers=[];
function addStrobeLight(sectorIndex,darktime,inSync=false){
  const s=sectors[sectorIndex];
  if(!s||lightThinkers.some(l=>l.sector===sectorIndex)) return false;
  let min=minNeighborLight(sectorIndex,s.light);
  if(min===s.light) min=0;
  s.special=0;
  lightThinkers.push({kind:'strobe',sector:sectorIndex,darktime,brighttime:5,max:s.light,min,count:inSync?1:((pRandom()&7)+1)});
  return true;
}
function startStrobeLights(tag){
  let changed=false;
  for(let i=0;i<sectors.length;i++){
    const s=sectors[i];
    if(s&&s.tag===tag) changed=addStrobeLight(i,35,false)||changed;
  }
  return changed;
}
function addGlowLight(sectorIndex){
  const s=sectors[sectorIndex];
  if(!s||lightThinkers.some(l=>l.sector===sectorIndex)) return false;
  s.special=0;
  lightThinkers.push({kind:'glow',sector:sectorIndex,max:s.light,min:minNeighborLight(sectorIndex,s.light),dir:-1});
  return true;
}
function addFireFlicker(sectorIndex){
  const s=sectors[sectorIndex];
  if(!s||lightThinkers.some(l=>l.sector===sectorIndex)) return false;
  s.special=0;
  lightThinkers.push({kind:'fire',sector:sectorIndex,max:s.light,min:minNeighborLight(sectorIndex,s.light)+16,count:4});
  return true;
}
function spawnSectorLightThinkers(){
  for(let i=0;i<sectors.length;i++){
    const s=sectors[i];
    if(!s) continue;
    if(s.special===2) addStrobeLight(i,5,false);
    else if(s.special===3) addStrobeLight(i,35,false);
    else if(s.special===4) addStrobeLight(i,5,false);
    else if(s.special===8) addGlowLight(i);
    else if(s.special===12) addStrobeLight(i,35,true);
    else if(s.special===13) addStrobeLight(i,5,true);
    else if(s.special===17) addFireFlicker(i);
  }
  syncLineSectorLights();
}
let lastLightGametic=0;
function updateLightThinkers(){
  if(manualGametic===lastLightGametic) return;
  let changed=false;
  const steps=Math.min(8,Math.max(0,manualGametic-lastLightGametic));
  lastLightGametic=manualGametic;
  for(let step=0;step<steps;step++){
    for(const l of lightThinkers){
      const s=sectors[l.sector];
      if(!s) continue;
      if(l.kind==='strobe'){
        l.count--;
        if(l.count<=0){
          if(s.light===l.min){ s.light=l.max; l.count=l.brighttime; }
          else { s.light=l.min; l.count=l.darktime; }
          changed=true;
        }
      }else if(l.kind==='glow'){
        s.light+=l.dir*8;
        if(s.light<=l.min){ s.light=l.min; l.dir=1; }
        else if(s.light>=l.max){ s.light=l.max; l.dir=-1; }
        changed=true;
      }else if(l.kind==='fire'){
        l.count--;
        if(l.count<=0){
          const amount=(pRandom()&3)*16;
          s.light=Math.max(l.min,l.max-amount);
          l.count=4;
          changed=true;
        }
      }
    }
  }
  if(changed) syncLineSectorLights();
}
spawnSectorLightThinkers();
function blazeOpenTaggedDoors(tag){
  let changed=false;
  for(const l of lines){
    const fs=sectors[l.fs], bs=sectors[l.bs];
    if((fs&&fs.tag===tag)||(bs&&bs.tag===tag)){
      changed=openDoorLine(l,'bdopn')||changed;
    }
  }
  return changed;
}
function openTaggedDoors(tag){
  let changed=false;
  for(const l of lines){
    const fs=sectors[l.fs], bs=sectors[l.bs];
    if((fs&&fs.tag===tag)||(bs&&bs.tag===tag)){
      changed=openDoorLine(l,'doropn')||changed;
    }
  }
  return changed;
}
function allBossesDead(base,except){
  return !actors.some(a=>a!==except&&a.base===base&&!a.dead&&a.shootable&&!a.special);
}
function applyBossDeath(a){
  if(hud.health<=0||!allBossesDead(a.base,a)) return;
  if(mapName==='MAP07'){
    if(a.base==='SPR_FATT'&&!bossDeathHandled.has('MAP07-FATT')){ if(lowerTaggedFloorsToLowest(666)) bossDeathHandled.add('MAP07-FATT'); return; }
    if(a.base==='SPR_BSPI'&&!bossDeathHandled.has('MAP07-BSPI')){ if(raiseTaggedFloors(667,24)) bossDeathHandled.add('MAP07-BSPI'); return; }
  }
  if(mapName==='E1M8'&&a.base==='SPR_BOSS'&&!bossDeathHandled.has('E1M8-BOSS')){ if(lowerTaggedFloorsToLowest(666)) bossDeathHandled.add('E1M8-BOSS'); return; }
  if(mapName==='E2M8'&&a.base==='SPR_CYBR'&&!bossDeathHandled.has('E2M8-CYBR')){ triggerExit(false); bossDeathHandled.add('E2M8-CYBR'); return; }
  if(mapName==='E3M8'&&a.base==='SPR_SPID'&&!bossDeathHandled.has('E3M8-SPID')){ triggerExit(false); bossDeathHandled.add('E3M8-SPID'); return; }
  if(mapName==='E4M6'&&a.base==='SPR_CYBR'&&!bossDeathHandled.has('E4M6-CYBR')){ if(blazeOpenTaggedDoors(666)) bossDeathHandled.add('E4M6-CYBR'); return; }
  if(mapName==='E4M8'&&a.base==='SPR_SPID'&&!bossDeathHandled.has('E4M8-SPID')){ if(lowerTaggedFloorsToLowest(666)) bossDeathHandled.add('E4M8-SPID'); return; }
  if(mapName==='MAP32'&&a.base==='SPR_KEEN'&&!bossDeathHandled.has('MAP32-KEEN')){ if(openTaggedDoors(666)) bossDeathHandled.add('MAP32-KEEN'); return; }
}
function dispatchBrowserLineSpecial(l,s,activation,side=0){
  const tag=l.tag||0;
  let handled=false, repeat=false;
  if((s===99||s===133||s===134||s===135||s===136||s===137)&&!doorUnlocked(s)){
    playSound('oof');
    return true;
  }
  switch(s){
    case 2: handled=openTaggedDoors(tag); break;
    case 3: handled=closeTaggedDoors(tag); break;
    case 4: handled=normalTaggedDoors(tag); break;
    case 5: handled=raiseTaggedFloors(tag,24); break;
    case 6: handled=lowerTaggedCeilings(tag,true); break;
    case 7: handled=buildTaggedStairs(tag,false); break;
    case 8: handled=buildTaggedStairs(tag,true); break;
    case 9: handled=runTaggedDonut(tag); break;
    case 10: handled=downWaitUpTaggedPlatforms(tag,false); break;
    case 12: handled=turnTagLightsOn(tag,0); break;
    case 13: handled=turnTagLightsOn(tag,255); break;
    case 14: handled=raiseTaggedFloors(tag,32); break;
    case 15: handled=raiseTaggedFloors(tag,24); break;
    case 16: handled=closeTaggedDoors(tag); break;
    case 17: handled=startStrobeLights(tag); break;
    case 18: handled=raiseTaggedFloorsToNearest(tag); break;
    case 19: handled=lowerTaggedFloors(tag); break;
    case 20:
    case 22: handled=raiseTaggedFloorsToNearest(tag); break;
    case 21: handled=activation==='use'?downWaitUpTaggedPlatforms(tag,false):lowerTaggedFloorsToLowest(tag); break;
    case 24: handled=raiseTaggedFloors(tag,24); break;
    case 25: handled=lowerTaggedCeilings(tag,true); break;
    case 29: handled=normalTaggedDoors(tag); break;
    case 30: handled=raiseTaggedFloorsToTexture(tag); break;
    case 31: handled=openTaggedDoors(tag); break;
    case 35: handled=turnTagLightsOn(tag,35); break;
    case 36: handled=lowerTaggedFloors(tag); break;
    case 37: handled=lowerTaggedFloors(tag); break;
    case 23:
    case 38: handled=lowerTaggedFloorsToLowest(tag); break;
    case 39: handled=activation==='cross'&&side===1 ? false : teleportPlayer(tag,false); break;
    case 40: { const a=lowerTaggedFloorsToLowest(tag), b=raiseTaggedCeilingsToHighest(tag); handled=a||b; break; }
    case 41: handled=lowerTaggedCeilings(tag,false); break;
    case 42: handled=closeTaggedDoors(tag); break;
    case 43: handled=lowerTaggedCeilings(tag,false); repeat=true; break;
    case 44: handled=lowerTaggedCeilings(tag,true); break;
    case 45: handled=lowerTaggedFloors(tag); break;
    case 46: handled=openTaggedDoors(tag); repeat=true; break;
    case 47: handled=raiseTaggedFloorsToNearest(tag); break;
    case 49: handled=lowerTaggedCeilings(tag,true); break;
    case 50: handled=closeTaggedDoors(tag); break;
    case 51: triggerExit(true); handled=true; break;
    case 52: triggerExit(false); handled=true; repeat=true; break;
    case 53: handled=perpetualTaggedPlatforms(tag); break;
    case 54: handled=false; break;
    case 55:
    case 56: handled=raiseTaggedFloors(tag,24); break;
    case 57: handled=false; break;
    case 60: handled=lowerTaggedFloorsToLowest(tag); break;
    case 61: handled=openTaggedDoors(tag); break;
    case 62: handled=activation==='use'?downWaitUpTaggedPlatforms(tag,false):lowerTaggedFloorsToLowest(tag); break;
    case 63: handled=normalTaggedDoors(tag); break;
    case 64: handled=raiseTaggedFloors(tag,24); break;
    case 65: handled=raiseTaggedFloors(tag,24); repeat=true; break;
    case 66: handled=raiseTaggedFloors(tag,24); repeat=true; break;
    case 67: handled=raiseTaggedFloors(tag,32); repeat=true; break;
    case 68: handled=raiseTaggedFloorsToNearest(tag); repeat=true; break;
    case 69: handled=raiseTaggedFloorsToNearest(tag); repeat=true; break;
    case 70:
    case 71: handled=lowerTaggedFloors(tag); repeat=true; break;
    case 72: handled=lowerTaggedCeilings(tag,true); repeat=true; break;
    case 73: handled=lowerTaggedCeilings(tag,true); repeat=true; break;
    case 74: handled=stopTaggedCeilings(tag); repeat=true; break;
    case 75: handled=closeTaggedDoors(tag); repeat=true; break;
    case 76: handled=closeTaggedDoors(tag); repeat=true; break;
    case 77: handled=lowerTaggedCeilings(tag,true); repeat=true; break;
    case 58: handled=raiseTaggedFloors(tag,24); break;
    case 59: handled=raiseTaggedFloors(tag,24); break;
    case 79: handled=turnTagLightsOn(tag,35); repeat=true; break;
    case 80: handled=turnTagLightsOn(tag,0); repeat=true; break;
    case 81: handled=turnTagLightsOn(tag,255); repeat=true; break;
    case 82: handled=lowerTaggedFloorsToLowest(tag); repeat=true; break;
    case 83: handled=lowerTaggedFloors(tag); repeat=true; break;
    case 84: handled=lowerTaggedFloors(tag); repeat=true; break;
    case 86: handled=openTaggedDoors(tag); repeat=true; break;
    case 87: handled=perpetualTaggedPlatforms(tag); repeat=true; break;
    case 88: handled=downWaitUpTaggedPlatforms(tag,false); repeat=true; break;
    case 89: handled=stopTaggedPlatforms(tag); repeat=true; break;
    case 90: handled=normalTaggedDoors(tag); repeat=true; break;
    case 91: handled=raiseTaggedFloors(tag,24); repeat=true; break;
    case 92: handled=raiseTaggedFloors(tag,24); repeat=true; break;
    case 93: handled=raiseTaggedFloors(tag,24); repeat=true; break;
    case 94: handled=raiseTaggedFloors(tag,24); repeat=true; break;
    case 95: handled=raiseTaggedFloorsToNearest(tag); repeat=true; break;
    case 96: handled=raiseTaggedFloorsToTexture(tag); repeat=true; break;
    case 97: handled=activation==='cross'&&side===1 ? false : teleportPlayer(tag,true); repeat=true; break;
    case 98: handled=lowerTaggedFloors(tag); repeat=true; break;
    case 100: handled=buildTaggedStairs(tag,true); break;
    case 101: handled=raiseTaggedFloors(tag,24); break;
    case 102: handled=lowerTaggedFloors(tag); break;
    case 103: handled=openTaggedDoors(tag); break;
    case 104: handled=turnTagLightsOff(tag); break;
    case 105: handled=normalTaggedDoors(tag); repeat=true; break;
    case 106: handled=openTaggedDoors(tag); repeat=true; break;
    case 107: handled=closeTaggedDoors(tag); repeat=true; break;
    case 99:
    case 133:
    case 134:
    case 135:
    case 136:
    case 137:
      handled=blazeOpenTaggedDoors(tag); break;
    case 108: handled=blazeOpenTaggedDoors(tag); break;
    case 109: handled=blazeOpenTaggedDoors(tag); break;
    case 110: handled=closeTaggedDoors(tag); break;
    case 111: handled=normalTaggedDoors(tag); break;
    case 112: handled=openTaggedDoors(tag); break;
    case 113: handled=closeTaggedDoors(tag); break;
    case 114: handled=normalTaggedDoors(tag); repeat=true; break;
    case 115: handled=openTaggedDoors(tag); repeat=true; break;
    case 116: handled=closeTaggedDoors(tag); repeat=true; break;
    case 117: handled=normalTaggedDoors(tag); repeat=true; break;
    case 118: handled=openTaggedDoors(tag); repeat=true; break;
    case 119: handled=raiseTaggedFloorsToNearest(tag); break;
    case 120: handled=downWaitUpTaggedPlatforms(tag,true); repeat=true; break;
    case 121: handled=downWaitUpTaggedPlatforms(tag,true); break;
    case 122: handled=downWaitUpTaggedPlatforms(tag,true); break;
    case 123: handled=downWaitUpTaggedPlatforms(tag,true); repeat=true; break;
    case 124: triggerExit(true); handled=true; repeat=true; break;
    case 127: handled=buildTaggedStairs(tag,true); break;
    case 128: handled=raiseTaggedFloorsToNearest(tag); repeat=true; break;
    case 129: handled=raiseTaggedFloorsToNearest(tag); repeat=true; break;
    case 130: handled=raiseTaggedFloorsToNearest(tag); break;
    case 131: handled=raiseTaggedFloorsToNearest(tag); break;
    case 132: handled=raiseTaggedFloorsToNearest(tag); repeat=true; break;
    case 138: handled=turnTagLightsOn(tag,255); repeat=true; break;
    case 139: handled=turnTagLightsOn(tag,35); repeat=true; break;
    case 140: handled=raiseTaggedFloors(tag,512); break;
    case 141: handled=lowerTaggedCeilings(tag,true); break;
  }
  const switchVisual=activation==='use'&&(browserSwitchSpecial(s)||browserButtonSpecial(s));
  if(handled&&switchVisual) changeSwitchTexture(l,browserButtonSpecial(s),s);
  if(handled&&!repeat&&!switchVisual){ l.special=0; syncRenderLineState(l); }
  return handled;
}
function flash(kind,now=performance.now()){
  if(kind==='damage') damageFlashUntil=now+180;
  else if(kind==='bonus'){ manualBonusCount=Math.min(100,manualBonusCount+6); bonusFlashUntil=now+220; }
  else if(kind==='weapon') weaponFlashUntil=now+90;
}
function useLine(){
  if(exitState) return false;
  const v=angleVector(angle), ux=v.x, uy=v.y;
  const ex=px+ux*64, ey=py+uy*64;
  const hits=[];
  for(const l of lines){
    const a=vertices[l.v1], b=vertices[l.v2], hit=segmentIntersection(px,py,ex,ey,a[0],a[1],b[0],b[1]);
    if(hit) hits.push({l,hit});
  }
  hits.sort((a,b)=>a.hit.t-b.hit.t);
  let best=null;
  for(const candidate of hits){
    const l=candidate.l;
    if(!l.special){
      if(!(l.passable||l.open)){ playSound('oof'); return false; }
      continue;
    }
    best=candidate;
    break;
  }
  if(!best){ playSound('oof'); return false; }
  const s=best.l.special;
  if(pointOnLineSide(px,py,best.l)&&s!==124){ playSound('oof'); return false; }
  if(s===11||s===51){
    changeSwitchTexture(best.l,false,s);
    triggerExit(s===51);
    return true;
  }
  if(!(s===1||s===26||s===27||s===28||s===31||s===32||s===33||s===34||s===117||s===118)){
    if(dispatchBrowserLineSpecial(best.l,s,'use')) return true;
    playSound('oof');
    return false;
  }
  const manual=(s===1||s===26||s===27||s===28||s===31||s===32||s===33||s===34||s===117||s===118);
  if(!manual){ playSound('oof'); return false; }
  if(!doorUnlocked(s)){ playSound('oof'); return false; }
  const blaze=(s===117||s===118);
  openDoorLine(best.l,blaze?'bdopn':'doropn',blaze?8:2);
  best.l.closeAt=doorCloses(s)?performance.now()+4300:0;
  if(s===31||s===32||s===33||s===34||s===118){
    best.l.special=0;
    syncRenderLineState(best.l);
  }
  return true;
}
function updateDoors(now){
  let changed=false;
  const steppedDoorSectors=new Set();
  for(const l of lines){
    if(l.doorSector!==undefined){
      const s=sectors[l.doorSector];
      const stepped=steppedDoorSectors.has(l.doorSector);
      if(s&&s.doorDir&&!stepped){
        steppedDoorSectors.add(l.doorSector);
        const speed=s.doorSpeed||2;
        if(s.doorDir>0){
          s.ch=Math.min(s.doorTargetCh,s.ch+speed);
          if(s.ch>=s.doorTargetCh){
            s.ch=s.doorTargetCh;
            s.doorDir=0;
            if(l.closeAt&&!s.doorWait) s.doorWait=150;
          }
          if(s.ch-s.fh>=56){
            l.passable=true; l.playerPassable=true; l.monsterPassable=true;
          }
          l.open=true;
          changed=true;
        }else{
          const a=vertices[l.v1], b=vertices[l.v2];
          if(pointLineDistance(px,py,a[0],a[1],b[0],b[1])<28){
            s.doorDir=1;
            playSound('doropn','door:'+l.doorSector);
          }else{
            s.ch=Math.max(s.doorTargetCh,s.ch-speed);
            l.passable=false; l.playerPassable=false; l.monsterPassable=false;
            if(s.ch<=s.doorTargetCh){
              s.ch=s.doorTargetCh;
              s.doorDir=0;
              l.open=false;
              l.closeAt=0;
            }
            changed=true;
          }
        }
      }else if(s&&l.open&&l.closeAt&&!stepped){
        steppedDoorSectors.add(l.doorSector);
        if(s.doorWait>0){
          s.doorWait--;
          if(s.doorWait===0){
            s.doorDir=-1;
            playSound('dorcls','door:'+l.doorSector);
          }
        }else if(now>=l.closeAt){
          s.doorDir=-1;
          playSound('dorcls','door:'+l.doorSector);
        }
      }
      if(s){
        if(s.ch-s.fh>=56&&s.doorDir>=0){
          l.passable=true; l.playerPassable=true; l.monsterPassable=true;
        }else if(s.doorDir<0){
          l.passable=false; l.playerPassable=false; l.monsterPassable=false;
        }
        if(s.doorDir===0&&s.ch<=s.doorTargetCh&&s.doorTargetCh<=s.fh){
          l.open=false;
          l.closeAt=0;
        }
        refreshLineOpening(l);
        syncRenderLineState(l);
      }
      continue;
    }
    if(!l.open||!l.closeAt||now<l.closeAt) continue;
    const a=vertices[l.v1], b=vertices[l.v2];
    if(pointLineDistance(px,py,a[0],a[1],b[0],b[1])<28){
      l.closeAt=now+700;
      continue;
    }
    closeDoorLine(l);
  }
  if(changed) syncLineSectorHeights();
}
function applySectorHeightChange(sectorIndex,crush=false){
  const s=sectors[sectorIndex];
  if(!s) return;
  const open=(s.ch===undefined?128:s.ch)-(s.fh||0);
  const floor=s.fh||0, ceil=s.ch===undefined?128:s.ch;
  if(currentSector===sectorIndex){
    playerFloorZ=floor;
    playerCeilingZ=ceil;
    if(hud.health>0&&open<56&&crush&&(manualGametic&3)===0) damagePlayer(10);
  }
  for(const a of actors){
    if(a.dead) continue;
    if(actorSector(a)!==sectorIndex) continue;
    const oldFloor=a.floorz===undefined ? (a.z||0) : a.floorz;
    const onFloor=Math.abs((a.z||0)-oldFloor)<.01;
    a.floorz=floor;
    a.ceilingz=ceil;
    if(onFloor) a.z=floor;
    else if((a.z||0)+(a.h||56)>ceil) a.z=Math.max(floor,ceil-(a.h||56));
    const fits=open>=Math.max(1,a.h||56);
    if(!fits&&a.dropped){ a.dead=true; a.special=false; a.solid=false; continue; }
    if(!a.shootable) continue;
    if(!fits&&crush&&(manualGametic&3)===0){
      damageActor(a,10,{x:a.x,y:a.y,z:(s.fh||0),crush:true});
    }
  }
}
function updateFloorThinkers(){
  if(!floorThinkers.length) return;
  let changed=false;
  for(let i=floorThinkers.length-1;i>=0;i--){
    const f=floorThinkers[i], s=sectors[f.sector];
    if(!s){ floorThinkers.splice(i,1); continue; }
    const speed=f.speed||1;
    if(f.dir>0){
      s.fh=Math.min(f.dest,s.fh+speed);
      if(s.fh>=f.dest) floorThinkers.splice(i,1);
    }else{
      s.fh=Math.max(f.dest,s.fh-speed);
      if(s.fh<=f.dest) floorThinkers.splice(i,1);
    }
    applySectorHeightChange(f.sector,!!f.crush);
    changed=true;
  }
  if(changed) syncLineSectorHeights();
}
function updateCeilingThinkers(){
  if(!ceilingThinkers.length) return;
  let changed=false;
  for(let i=ceilingThinkers.length-1;i>=0;i--){
    const c=ceilingThinkers[i], s=sectors[c.sector];
    if(!s){ ceilingThinkers.splice(i,1); continue; }
    const speed=c.speed||1;
    if(c.dir>0){
      s.ch=Math.min(c.dest,s.ch+speed);
      if(s.ch>=c.dest) ceilingThinkers.splice(i,1);
    }else{
      s.ch=Math.max(c.dest,s.ch-speed);
      if(s.ch<=c.dest){
        if(c.bounce){
          c.dir=1; c.dest=c.top; c.speed=1;
        }else ceilingThinkers.splice(i,1);
      }
    }
    applySectorHeightChange(c.sector,!!c.crush);
    changed=true;
  }
  if(changed) syncLineSectorHeights();
}
function updatePlatformThinkers(){
  if(!platformThinkers.length) return;
  let changed=false;
  for(let i=platformThinkers.length-1;i>=0;i--){
    const p=platformThinkers[i], s=sectors[p.sector];
    if(!s){ platformThinkers.splice(i,1); continue; }
    if(p.status==='waiting'){
      p.count--;
      if(p.count<=0){
        p.status=(s.fh<=p.low)?'up':'down';
        playSound('pstart','platform:'+s.tag);
      }
      continue;
    }
    if(p.status==='up'){
      s.fh=Math.min(p.high,s.fh+(p.speed||1));
      if(s.fh>=p.high){
        if(p.type==='downWaitUpStay'){ platformThinkers.splice(i,1); playSound('pstop','platform:'+s.tag); }
        else { p.status='waiting'; p.count=p.wait||105; playSound('pstop','platform:'+s.tag); }
      }
      changed=true;
    }else{
      s.fh=Math.max(p.low,s.fh-(p.speed||1));
      if(s.fh<=p.low){ p.status='waiting'; p.count=p.wait||105; playSound('pstop','platform:'+s.tag); }
      changed=true;
    }
    applySectorHeightChange(p.sector,false);
  }
  if(changed) syncLineSectorHeights();
}
function checkCrossedSpecials(ox,oy,nx,ny){
  if(exitState) return;
  for(const l of lines){
    const a=vertices[l.v1], b=vertices[l.v2];
    if(!segmentIntersection(ox,oy,nx,ny,a[0],a[1],b[0],b[1])) continue;
    if(pointOnLineSide(ox,oy,l)===pointOnLineSide(nx,ny,l)) continue;
    if(l.back&&(l.playerPassable||l.open)){
      if(currentSector===l.fs&&l.bs>=0) currentSector=l.bs;
      else if(currentSector===l.bs&&l.fs>=0) currentSector=l.fs;
    }
    if(l.special===52||l.special===124){
      triggerExit(l.special===124);
      return;
    }
    dispatchBrowserLineSpecial(l,l.special,'cross',pointOnLineSide(ox,oy,l));
  }
}
function updateFace(){
  const pain=Math.max(0,Math.min(4,Math.floor((100-Math.max(0,hud.health))/20)));
  hud.face=hud.health<=0?'STFDEAD0':'STFST'+pain+'0';
}
function beginPlayerDeath(){
  deathViewHeight=41;
  deathFlash=32;
  deathWeaponLower=0;
  deathWeaponDropping=!!currentWeapon;
  activeFlash=null;
  mouseFire=false;
  projectiles.length=0;
  delayedAttacks.length=0;
}
function updateDeathThink(){
  if(deathViewHeight>6) deathViewHeight--;
  if(deathViewHeight<6) deathViewHeight=6;
  if(deathWeaponDropping){
    deathWeaponLower+=6;
    if(deathWeaponLower>=128) deathWeaponDropping=false;
  }
  manualBob=0;
  if(deathLookAngle!==null){
    const ANG5=0x02000000;
    const delta=(deathLookAngle-angle)>>>0;
    if(delta<ANG5||delta>((0xffffffff-ANG5)>>>0)){
      angle=deathLookAngle>>>0;
      if(deathFlash>0) deathFlash--;
    }else if(delta<ANG180) angle=(angle+ANG5)>>>0;
    else angle=(angle-ANG5)>>>0;
  }else if(deathFlash>0) deathFlash--;
}
function damagePlayer(amount,source=null){
  if(exitState||hud.health<=0) return;
  let damage=amount;
  const currentSec=sectors[currentSector];
  if(currentSec&&currentSec.special===11&&damage>=hud.health) damage=hud.health-1;
  if(damage<1000&&powers.invuln>0) return;
  if((hud.armortype||0)>0&&hud.armor>0){
    const saved=Math.min(hud.armor,Math.floor(damage/((hud.armortype||0)===1?3:2)));
    hud.armor-=saved;
    if(hud.armor<=0) hud.armortype=0;
    damage-=saved;
  }
  if(damage<=0) return;
  const oldHealth=hud.health;
  hud.health=Math.max(0,hud.health-damage);
  manualDamageCount=Math.min(100,manualDamageCount+damage);
  updateFace();
  flash('damage');
  playSound(hud.health<=0?'pldeth':'plpain','player');
  if(oldHealth>0&&hud.health<=0){
    if(source&&source.x!==undefined&&source.y!==undefined) deathLookAngle=pointToDoomAngleFrom(px,py,source.x,source.y)>>>0;
    else deathLookAngle=null;
    beginPlayerDeath();
  }
}
function applySectorSpecialDamage(){
  const s=sectors[currentSector];
  if(!s||!s.special) return;
  if(manualZOffset!==0) return;
  if(s.special===9){
    hud.secretcount=(hud.secretcount||0)+1;
    s.special=0;
    return;
  }
  if(s.special===11){
    if((manualGametic&31)===0){
      damagePlayer(20);
      if(hud.health<=10) triggerExit(false);
    }
    return;
  }
  if((manualGametic&31)!==0) return;
  if(s.special===5){
    if(powers.ironfeet<=0) damagePlayer(10);
  }else if(s.special===7){
    if(powers.ironfeet<=0) damagePlayer(5);
  }else if(s.special===4||s.special===16){
    if(powers.ironfeet<=0||pRandom()<5) damagePlayer(20);
  }
}
function enemyProximityDamage(now){
  if(now-lastHurt<850||hud.health<=0) return;
  for(const a of actors){
    if(a.dead||a.special||!a.shootable) continue;
    if(!meleeEnemyBase.has(a.base)) continue;
    if(doomApproxDistance(a.x-px,a.y-py)<34&&!traceBlockedBetween(a,{x:px,y:py,z:playerFloorZ,h:56})){
      faceActorToPlayer(a);
      lastHurt=now;
      if(a.base==='SPR_TROO'||a.base==='SPR_BOSS'||a.base==='SPR_BOS2') playSound('claw','actor:'+a.id);
      if(a.base==='SPR_SKEL') playSound('skepch','actor:'+a.id);
      damagePlayer(monsterMeleeDamage(a.base),a);
      return;
    }
  }
}
function painSkullCount(){
  let count=0;
  for(const a of actors) if(a.base==='SPR_SKUL'&&!a.dead) count++;
  for(const p of projectiles) if(p.kind==='lostsoul') count++;
  return count;
}
function spawnPainSkull(source,angleOffset){
  if(painSkullCount()>20) return false;
  const base=(pointToDoomAngleFrom(source.x,source.y,px,py)+playerShadowAimJitter())>>>0;
  const shotAngle=(base+angleOffset)>>>0;
  const v=angleVector(shotAngle);
  const prestep=4+Math.trunc(3*((source.r||20)+16)/2);
  const launchZ=(source.z||source.floorz||0)+8;
  const sx=source.x+v.x*prestep, sy=source.y+v.y*prestep;
  const ghost={id:-1,x:sx,y:sy,z:launchZ,floorz:source.floorz===undefined?(source.z||0):source.floorz,h:56,r:16,solid:true,special:false,base:'SPR_SKUL'};
  if(!actorCanMove(ghost,sx,sy)){
    playSound('firxpl','actor:'+source.id);
    spawnProjectileDeath({kind:'lostsoul',x:sx,y:sy,z:launchZ});
    return false;
  }
  const dz=missileVerticalMomentum(source.x,source.y,px,py,launchZ,playerFloorZ+40,10);
  projectiles.push({owner:'enemy',kind:'lostsoul',sourceId:source.id,sourceBase:source.base,x:sx,y:sy,z:launchZ,dz,dx:v.x,dy:v.y,speed:10,damageBase:3,ttl:110,spr:'SPR_SKUL:0:0',fullbright:true,color:'#d8d0c0',core:'#fff6d0'});
  return true;
}
function faceActorToPlayer(a){
  a.ambush=false;
  a.angle=pointToDoomAngleFrom(a.x,a.y,px,py)>>>0;
}
function vileAttack(source){
  if(traceBlockedBetween(source,{x:px,y:py,z:playerFloorZ,h:56})) return;
  playSound('barexp','actor:'+source.id);
  damagePlayer(20,source);
  manualMomZ=Math.max(manualMomZ,10);
  const base=(pointToDoomAngleFrom(source.x,source.y,px,py)+playerShadowAimJitter())>>>0, v=angleVector(base);
  const fire={x:px-v.x*24,y:py-v.y*24,z:playerFloorZ,radius:70};
  spawnVileFireEffect(fire.x,fire.y,playerFloorZ);
  for(const a of actors){
    if(a===source||a.dead||!a.shootable||radiusDamageImmune(a)) continue;
    const dist=doomRadiusDistance(a.x-fire.x,a.y-fire.y,a.r||20);
    if(dist>=70||shotBlockedByLine(fire.x,fire.y,fire.z,a.x,a.y,(a.z||0)+Math.max(8,(a.h||56)/2))) continue;
    damageActor(a,70-dist,fire);
  }
  const pdist=doomRadiusDistance(px-fire.x,py-fire.y,16);
  if(pdist<70) damagePlayer(70-pdist,fire);
}
function spawnEnemyMissile(source,m,angleOffset=0){
  const base=(pointToDoomAngleFrom(source.x,source.y,px,py)+playerShadowAimJitter())>>>0;
  const shotAngle=(base+angleOffset)>>>0;
  const v=angleVector(shotAngle);
  const sourceZ=(source.z||source.floorz||0)+(m.tracer?16:0);
  const launchZ=sourceZ+32;
  const dz=missileVerticalMomentum(source.x,source.y,px,py,sourceZ,playerFloorZ,m.speed);
  launchProjectile({owner:'enemy',kind:m.kind,sourceId:source.id,sourceBase:source.base,x:source.x+v.x*24,y:source.y+v.y*24,z:launchZ,dz,dx:v.x,dy:v.y,angle:shotAngle,speed:m.speed,damageBase:m.damageBase,radius:m.radius||0,ttl:120,spr:m.spr,fullbright:true,color:m.color,core:m.core,tracer:!!m.tracer});
}
function resetLostSoulProjectile(p){
  const a={
    id:nextActorId++,x:p.x,y:p.y,z:p.z||0,h:56,r:16,sector:sectorFromPoint(p.x,p.y),
    health:100,dead:false,shootable:true,solid:true,special:false,ambush:false,shadow:false,
    noblood:false,fullbright:false,base:'SPR_SKUL',sprite:'SPR_SKUL',frame:0,spr:'SPR_SKUL:0:0',
    angle:(p.angle!==undefined?p.angle:pointToDoomAngleFrom(p.x,p.y,px,py))>>>0,target:'player',alertedUntil:performance.now()+3200
  };
  commitActorMoveHeights(a,a.x,a.y);
  actors.push(a);
}
function sameProjectileSpecies(sourceBase,targetBase){
  if(!sourceBase||!targetBase) return false;
  if(sourceBase===targetBase) return true;
  return (sourceBase==='SPR_BOSS'&&targetBase==='SPR_BOS2')||(sourceBase==='SPR_BOS2'&&targetBase==='SPR_BOSS');
}
function actorProjectileHit(p,pz,ph){
  let hit=null;
  for(const a of actors){
    if(a.dead||!a.shootable||a.id===p.sourceId) continue;
    const radius=Math.max(16,Math.min(48,a.r||20));
    const az=a.z||0, ah=a.h||56;
    if(doomApproxDistance(a.x-p.x,a.y-p.y)<radius&&pz+ph>az&&pz<az+ah){ hit=a; break; }
  }
  return hit;
}
function missileVerticalMomentum(sx,sy,tx,ty,sourceZ,targetZ,speed){
  let dist=doomApproxDistance(tx-sx,ty-sy);
  dist=dist/Math.max(1,speed||1);
  if(dist<1) dist=1;
  return (targetZ-sourceZ)/dist;
}
function queueMissileBurst(source,m,count,interval,now,sound){
  for(let i=0;i<count;i++) delayedAttacks.push({actorId:source.id,missile:m,fireAt:now+(i*interval),sound});
}
function queueHitscanBurst(source,pellets,count,interval,now,sound){
  for(let i=0;i<count;i++) delayedAttacks.push({actorId:source.id,pellets,fireAt:now+(i*interval),sound});
}
function enemyHitscanPelletHits(source,shotAngle){
  const v=angleVector(shotAngle);
  const tx=px-source.x, ty=py-source.y;
  const forward=tx*v.x+ty*v.y;
  if(forward<=0||forward>2048) return false;
  const lateral=Math.abs(tx*v.y-ty*v.x);
  if(lateral>24) return false;
  return !shotBlockedByLine(source.x,source.y,(source.z||0)+32,px,py,playerFloorZ+41);
}
function enemyHitscanAttack(source,pellets){
  const baseAngle=(pointToDoomAngleFrom(source.x,source.y,px,py)+playerShadowAimJitter())>>>0;
  let total=0;
  for(let i=0;i<pellets;i++){
    const shotAngle=(baseAngle+monsterBulletSpread())>>>0;
    const damage=monsterBulletDamage();
    if(enemyHitscanPelletHits(source,shotAngle)) total+=damage;
  }
  if(total>0) damagePlayer(total,source);
}
function spawnTracerSmoke(p){
  effects.push({x:p.x,y:p.y,z:p.z,spr:'SPR_PUFF:0:0',ttl:4,fullbright:false});
  const tics=Math.max(1,4-(pRandom()&3));
  effects.push({x:p.x-(p.dx*p.speed),y:p.y-(p.dy*p.speed),z:p.z,dz:1,spr:'SPR_PUFF:1:0',ttl:tics,fullbright:false});
}
function projectileDeathFrames(kind){
  if(kind==='lostsoul') return ['SPR_SKUL:5:0','SPR_SKUL:6:0','SPR_SKUL:7:0','SPR_SKUL:8:0','SPR_SKUL:9:0','SPR_SKUL:10:0'];
  if(kind==='fireball') return ['SPR_BAL1:2:0','SPR_BAL1:3:0','SPR_BAL1:4:0'];
  if(kind==='headshot') return ['SPR_BAL2:2:0','SPR_BAL2:3:0','SPR_BAL2:4:0'];
  if(kind==='bruisershot') return ['SPR_BAL7:2:0','SPR_BAL7:3:0','SPR_BAL7:4:0'];
  if(kind==='arachplaz') return ['SPR_APBX:0:0','SPR_APBX:1:0','SPR_APBX:2:0','SPR_APBX:3:0','SPR_APBX:4:0'];
  if(kind==='plasma') return ['SPR_PLSE:0:0','SPR_PLSE:1:0','SPR_PLSE:2:0','SPR_PLSE:3:0','SPR_PLSE:4:0'];
  if(kind==='bfg') return ['SPR_BFE1:0:0','SPR_BFE1:1:0','SPR_BFE1:2:0','SPR_BFE1:3:0','SPR_BFE1:4:0','SPR_BFE1:5:0'];
  if(kind==='tracer') return ['SPR_FBXP:0:0','SPR_FBXP:1:0','SPR_FBXP:2:0'];
  if(kind==='rocket'||kind==='fatshot') return ['SPR_MISL:1:0','SPR_MISL:2:0','SPR_MISL:3:0'];
  return null;
}
function spawnProjectileDeath(p){
  const frames=projectileDeathFrames(p.kind);
  if(frames) effects.push({x:p.x,y:p.y,z:p.z,spr:frames[0],frames,age:0,frameTics:4,ttl:frames.length*4,fullbright:true});
}
function checkMissileSpawn(p){
  const ox=p.x, oy=p.y, oz=p.z||0;
  const nx=ox+(p.dx||0)*(p.speed||0)/2;
  const ny=oy+(p.dy||0)*(p.speed||0)/2;
  const nz=oz+(p.dz||0)/2;
  const lineImpact=projectileLineImpact(ox,oy,nx,ny,nz);
  const secIndex=sectorFromPoint(nx,ny);
  const sec=sectors[secIndex]||sectors[currentSector]||{fh:0,ch:128,ceil:''};
  const floorz=sec.fh||0, ceilingz=sec.ch===undefined?128:sec.ch;
  const verticalImpact=nz<=floorz ? 'floor' : (nz+(p.h||8)>ceilingz ? (sec.ceil==='F_SKY1'?'sky':'ceiling') : null);
  p.x=nx; p.y=ny; p.z=nz; p.sector=secIndex; p.floorz=floorz; p.ceilingz=ceilingz; p.ceilingFlat=sec.ceil||'';
  if(!lineImpact&&!verticalImpact) return true;
  if(lineImpact==='sky'||verticalImpact==='sky') return false;
  if(p.radius) explodeProjectile(p);
  if(p.kind==='bfg') scheduleBfgSpray(p,performance.now());
  spawnProjectileDeath(p);
  return false;
}
function launchProjectile(p){
  if(checkMissileSpawn(p)) projectiles.push(p);
}
function spawnHitPuff(x,y,z,melee=false){
  const zz=z+((pRandom()-pRandom())/64);
  const start=melee?2:0;
  const frames=melee?['SPR_PUFF:2:0','SPR_PUFF:3:0']:['SPR_PUFF:0:0','SPR_PUFF:1:0','SPR_PUFF:2:0','SPR_PUFF:3:0'];
  const tics=Math.max(1,4-(pRandom()&3));
  effects.push({x,y,z:zz,dz:1,spr:frames[0],frames,age:start*4,frameTics:4,ttl:tics+frames.length*4,fullbright:false});
}
function spawnBloodEffect(x,y,z,damage){
  const zz=z+((pRandom()-pRandom())/64);
  let frames=['SPR_BLUD:2:0','SPR_BLUD:1:0','SPR_BLUD:0:0'];
  if(damage<=12&&damage>=9) frames=['SPR_BLUD:1:0','SPR_BLUD:0:0'];
  else if(damage<9) frames=['SPR_BLUD:0:0'];
  const tics=Math.max(1,8-(pRandom()&3));
  effects.push({x,y,z:zz,dz:2,spr:frames[0],frames,age:0,frameTics:8,ttl:tics+frames.length*8,fullbright:false});
}
function spawnBfgExtraEffect(target){
  const frames=['SPR_BFE2:0:0','SPR_BFE2:1:0','SPR_BFE2:2:0','SPR_BFE2:3:0'];
  effects.push({x:target.x,y:target.y,z:(target.z||0)+Math.floor((target.h||56)/4),spr:frames[0],frames,age:0,frameTics:8,ttl:frames.length*8,fullbright:true});
}
function spawnVileFireEffect(x,y,z){
  const frames=['SPR_FIRE:0:0','SPR_FIRE:1:0','SPR_FIRE:0:0','SPR_FIRE:1:0','SPR_FIRE:2:0','SPR_FIRE:1:0','SPR_FIRE:2:0','SPR_FIRE:1:0','SPR_FIRE:2:0','SPR_FIRE:3:0','SPR_FIRE:2:0','SPR_FIRE:3:0','SPR_FIRE:2:0','SPR_FIRE:3:0','SPR_FIRE:4:0','SPR_FIRE:3:0','SPR_FIRE:4:0','SPR_FIRE:3:0','SPR_FIRE:4:0','SPR_FIRE:5:0','SPR_FIRE:6:0','SPR_FIRE:5:0','SPR_FIRE:6:0','SPR_FIRE:5:0','SPR_FIRE:6:0','SPR_FIRE:7:0'];
  playSound('flamst','vilefire');
  effects.push({x,y,z,spr:frames[0],frames,age:0,frameTics:2,ttl:frames.length*2,fullbright:true,crackleAt:[10,38]});
}
function spawnBarrelExplosionEffect(source){
  const frames=['SPR_BEXP:0:0','SPR_BEXP:1:0','SPR_BEXP:2:0','SPR_BEXP:3:0','SPR_BEXP:4:0'];
  effects.push({x:source.x,y:source.y,z:source.z||0,spr:frames[0],frames,age:0,frameTics:5,ttl:frames.length*5,fullbright:true});
}
function spawnTeleportFog(x,y,z,ang=angle,offsetForward=true){
  const frames=['SPR_TFOG:0:0','SPR_TFOG:1:0','SPR_TFOG:0:0','SPR_TFOG:1:0','SPR_TFOG:2:0','SPR_TFOG:3:0','SPR_TFOG:4:0','SPR_TFOG:5:0','SPR_TFOG:6:0','SPR_TFOG:7:0','SPR_TFOG:8:0','SPR_TFOG:9:0'];
  const v=angleVector(ang);
  const fx=offsetForward?x+v.x*20:x, fy=offsetForward?y+v.y*20:y;
  effects.push({x:fx,y:fy,z,spr:frames[0],frames,age:0,frameTics:6,ttl:frames.length*6,fullbright:true});
  playSound('telept');
}
function teleportPlayer(tag,repeat){
  const dest=teleportDests.find(d=>d.tag===tag);
  if(!dest) return false;
  const oldX=px, oldY=py, oldZ=playerFloorZ;
  if(!canMove(dest.x,dest.y)) return false;
  spawnTeleportFog(oldX,oldY,oldZ,angle,false);
  px=dest.x; py=dest.y; angle=dest.angle>>>0;
  updateCurrentSectorFromBsp();
  spawnTeleportFog(px,py,playerFloorZ,angle,true);
  manualBob=0; teleportFreezeUntil=performance.now()+515;
  return true;
}
function fatAttack(source,m){
  const FATSPREAD=ANG90/8;
  const step=source.fatStep||0;
  source.fatStep=(step+1)%%3;
  source.angle=pointToDoomAngleFrom(source.x,source.y,px,py);
  if(step===0){
    source.angle=(source.angle+FATSPREAD)>>>0;
    spawnEnemyMissile(source,m,0);
    spawnEnemyMissile(source,m,FATSPREAD);
  }else if(step===1){
    source.angle=(source.angle-FATSPREAD)>>>0;
    spawnEnemyMissile(source,m,0);
    spawnEnemyMissile(source,m,-FATSPREAD*2);
  }else{
    spawnEnemyMissile(source,m,-FATSPREAD/2);
    spawnEnemyMissile(source,m,FATSPREAD/2);
  }
}
function moveEnemies(now){
  if(exitState||hud.health<=0) return;
  const dt=Math.min(80,Math.max(0,now-lastAi));
  lastAi=now;
  if(dt<=0) return;
  const aiTics=Math.max(1,Math.trunc(dt*35/1000));
  for(const a of actors){
    if(a.dead||a.special||!a.shootable||!a.solid) continue;
    if(a.painUntil&&now<a.painUntil) continue;
    if((a.reactiontime||0)>0){
      a.reactiontime=Math.max(0,(a.reactiontime||0)-aiTics);
      continue;
    }
    if((a.threshold||0)>0){
      if(a.target!=='player'||hud.health<=0) a.threshold=0;
      else a.threshold=Math.max(0,(a.threshold||0)-aiTics);
    }
    if(Math.abs(a.mx||0)>.01||Math.abs(a.my||0)>.01){
      const k=Math.min(1,dt/32), nx=a.x+(a.mx||0)*k, ny=a.y+(a.my||0)*k;
      if(actorCanMove(a,nx,ny)){ a.x=nx; a.y=ny; commitActorMoveHeights(a,nx,ny); }
      a.mx=(a.mx||0)*.72; a.my=(a.my||0)*.72;
    }
    const dx=px-a.x, dy=py-a.y, dist=doomApproxDistance(dx,dy);
    const soundWoke=wakeActorFromSoundTarget(a,now);
    const alerted=soundWoke||(a.target==='player')||(a.alertedUntil&&now<a.alertedUntil);
    if(dist<42||dist>(alerted?2048:720)||(!alerted&&traceBlockedBetween(a,{x:px,y:py,z:playerFloorZ,h:56}))) continue;
    a.target='player';
    a.alertedUntil=now+3200;
    faceActorToPlayer(a);
    const norm=Math.max(1,Math.sqrt(dx*dx+dy*dy));
    const step=Math.min(3,Math.max(.6,dt/32));
    const ux=dx/norm, uy=dy/norm;
    let nx=a.x+ux*step, ny=a.y+uy*step;
    if(actorCanMove(a,nx,ny)){ a.x=nx; a.y=ny; commitActorMoveHeights(a,nx,ny); continue; }
    nx=a.x+ux*step; ny=a.y;
    if(actorCanMove(a,nx,ny)){ a.x=nx; commitActorMoveHeights(a,nx,ny); continue; }
    nx=a.x; ny=a.y+uy*step;
    if(actorCanMove(a,nx,ny)){ a.y=ny; commitActorMoveHeights(a,nx,ny); }
  }
}
function enemyRangedAttacks(now){
  if(exitState||hud.health<=0) return;
  for(const a of actors){
    if(a.dead||a.special||!a.shootable) continue;
    if(a.painUntil&&now<a.painUntil) continue;
    const justHit=!!a.justHit;
    if((a.reactiontime||0)>0&&!justHit) continue;
    const atk=rangedEnemy[a.base];
    if(!atk) continue;
    const dist=doomApproxDistance(a.x-px,a.y-py);
    if(dist<48||dist>atk.range||traceBlockedBetween(a,{x:px,y:py,z:playerFloorZ,h:56})) continue;
    if(a.nextAttack===undefined) a.nextAttack=now+350+pRandomDelay(900);
    if(now<a.nextAttack&&!justHit) continue;
    if(justHit) a.justHit=false;
    a.nextAttack=now+atk.delay+pRandomDelay(550);
    faceActorToPlayer(a);
    if(!((atk.burst&&atk.missile)||atk.hitscanBurst)) playSound(atk.sound,'actor:'+a.id);
    if(atk.vile){
      vileAttack(a);
    }else if(atk.pain){
      spawnPainSkull(a,0);
    }else if(atk.missile){
      const m=atk.missile;
      if(atk.fat) fatAttack(a,m);
      else if(atk.burst) queueMissileBurst(a,m,atk.burst,atk.burstInterval||340,now,atk.sound);
      else spawnEnemyMissile(a,m,0);
    }else if(atk.hitscanBurst){
      queueHitscanBurst(a,atk.pellets||1,atk.hitscanBurst,atk.burstInterval||115,now,atk.sound);
    }else{
      enemyHitscanAttack(a,atk.pellets||1);
    }
    return;
  }
}
function processDelayedAttacks(now){
  if(exitState||hud.health<=0){ delayedAttacks.length=0; return; }
  for(let i=delayedAttacks.length-1;i>=0;i--){
    const d=delayedAttacks[i];
    if(now<d.fireAt) continue;
    delayedAttacks.splice(i,1);
    const a=actorById.get(d.actorId);
    if(!a||a.dead||!a.shootable) continue;
    if(traceBlockedBetween(a,{x:px,y:py,z:playerFloorZ,h:56})) continue;
    if(d.sound) playSound(d.sound,'actor:'+a.id);
    if(d.missile) spawnEnemyMissile(a,d.missile,0);
    else if(d.pellets) enemyHitscanAttack(a,d.pellets);
  }
}
function processDelayedExplosions(now){
  if(exitState||hud.health<=0){ delayedExplosions.length=0; return; }
  for(let i=delayedExplosions.length-1;i>=0;i--){
    const d=delayedExplosions[i];
    if(!d.soundPlayed&&now>=d.soundAt){
      d.soundPlayed=true;
      playSound('barexp',d.origin||'explosion');
    }
    if(now<d.fireAt) continue;
    delayedExplosions.splice(i,1);
    for(const a of actors){
      if(a.dead||!a.shootable||radiusDamageImmune(a)) continue;
      const dist=doomRadiusDistance(a.x-d.x,a.y-d.y,a.r||20);
      if(dist>=d.radius||shotBlockedByLine(d.x,d.y,d.z,a.x,a.y,(a.z||0)+Math.max(8,(a.h||56)/2))) continue;
      damageActor(a,d.radius-dist,{x:d.x,y:d.y,z:d.z,radius:d.radius});
    }
    const pdist=doomRadiusDistance(px-d.x,py-d.y,16);
    if(pdist<d.radius&&!shotBlockedByLine(d.x,d.y,d.z,px,py,playerFloorZ+41)) damagePlayer(d.radius-pdist,d);
  }
}
function scheduleBfgSpray(p,now){
  delayedBfgSprays.push({angle:p.angle,z:p.z||0,fireAt:now+457});
}
function processDelayedBfgSprays(now){
  if(exitState||hud.health<=0){ delayedBfgSprays.length=0; return; }
  for(let i=delayedBfgSprays.length-1;i>=0;i--){
    const d=delayedBfgSprays[i];
    if(now<d.fireAt) continue;
    delayedBfgSprays.splice(i,1);
    bfgSpray(d);
  }
}
function currentManualViewZ(){
  const baseViewHeight=hud.health<=0?deathViewHeight:manualViewHeight;
  return Math.min(playerFloorZ+baseViewHeight+manualBob+manualZOffset,playerCeilingZ-4);
}
function triggerWeaponFlash(now){
  flash('weapon',now);
  activeFlash=selectWeaponFlash(currentWeaponId);
  activeFlashLight=activeFlash?(weaponFlashLight[activeFlash]||1):0;
  activeFlashUntil=activeFlash?now+95:0;
  manualExtraLightUntil=activeFlash?now+95:0;
}
function processDelayedPlayerShots(now){
  if(exitState||hud.health<=0){ delayedPlayerShots.length=0; return; }
  for(let i=delayedPlayerShots.length-1;i>=0;i--){
    const d=delayedPlayerShots[i];
    if(!d.flashPlayed&&now>=d.flashAt){
      d.flashPlayed=true;
      triggerWeaponFlash(now);
    }
    if(now<d.fireAt) continue;
    delayedPlayerShots.splice(i,1);
    if(d.kind==='bfg'){
      ammoPool.cell=Math.max(0,ammoPool.cell-40);
      refreshHudAmmo();
      const spawnZ=playerMissileSpawnZ();
      const aim=playerMissileAim(angle>>>0,playerMissileShootZ(),7);
      launchProjectile({owner:'player',kind:'bfg',x:px+aim.dx*18,y:py+aim.dy*18,z:spawnZ,dz:aim.dz,dx:aim.dx,dy:aim.dy,angle:aim.angle,speed:7,damageBase:100,ttl:120,spr:'SPR_BFS1:0:0',fullbright:true,color:'#48ff74',core:'#e6ffe8'});
    }else if(d.kind==='rocket'){
      ammoPool.rocket=Math.max(0,ammoPool.rocket-1);
      refreshHudAmmo();
      const spawnZ=playerMissileSpawnZ();
      const aim=playerMissileAim(angle>>>0,playerMissileShootZ(),8);
      playSound('rlaunc','player');
      launchProjectile({owner:'player',kind:'rocket',x:px+aim.dx*18,y:py+aim.dy*18,z:spawnZ,dz:aim.dz,dx:aim.dx,dy:aim.dy,angle:aim.angle,speed:8,damageBase:20,radius:128,ttl:120,spr:'SPR_MISL:0:0',fullbright:true,color:'#d8d2b0',core:'#ff5a24'});
    }
  }
}
function updateProjectiles(){
  if(exitState||hud.health<=0){ projectiles.length=0; effects.length=0; delayedAttacks.length=0; delayedPlayerShots.length=0; delayedExplosions.length=0; delayedBfgSprays.length=0; return; }
  const now=performance.now();
  processDelayedPlayerShots(now);
  processDelayedExplosions(now);
  processDelayedBfgSprays(now);
  for(let i=effects.length-1;i>=0;i--){
    const e=effects[i];
    if(e.dz) e.z+=e.dz;
    if(e.frames){
      const idx=Math.min(e.frames.length-1,Math.floor((e.age||0)/(e.frameTics||4)));
      e.spr=e.frames[idx];
      e.age=(e.age||0)+1;
      if(e.crackleAt&&e.crackleAt.includes(e.age)) playSound('flame','vilefire');
    }
    e.ttl--;
    if(e.ttl<=0) effects.splice(i,1);
  }
  for(let i=projectiles.length-1;i>=0;i--){
    const p=projectiles[i], ox=p.x, oy=p.y;
    if(p.tracer){
      p.traceTick=((p.traceTick||0)+1)&3;
      if(p.traceTick===0){
        spawnTracerSmoke(p);
        const exact=pointToDoomAngleFrom(p.x,p.y,px,py), TRACEANGLE=0x0c000000;
        if(exact!==p.angle){
          if(((exact-p.angle)>>>0)>ANG180){
            p.angle=(p.angle-TRACEANGLE)>>>0;
            if(((exact-p.angle)>>>0)<ANG180) p.angle=exact;
          }else{
            p.angle=(p.angle+TRACEANGLE)>>>0;
            if(((exact-p.angle)>>>0)>ANG180) p.angle=exact;
          }
          const v=angleVector(p.angle); p.dx=v.x; p.dy=v.y;
        }
        const slope=missileVerticalMomentum(p.x,p.y,px,py,p.z||0,playerFloorZ+40,p.speed);
        if(slope<(p.dz||0)) p.dz=(p.dz||0)-0.125;
        else p.dz=(p.dz||0)+0.125;
      }
    }
    p.x+=p.dx*p.speed; p.y+=p.dy*p.speed; if(p.dz) p.z+=p.dz; p.ttl--;
    projectileMoveHeights(p);
    const lineImpact=projectileLineImpact(ox,oy,p.x,p.y,p.z||0);
    const verticalImpact=(p.z||0)<=p.floorz ? 'floor' : (((p.z||0)+(p.h||8)>p.ceilingz) ? (p.ceilingFlat==='F_SKY1'?'sky':'ceiling') : null);
    if(p.ttl<=0||lineImpact||verticalImpact){
      if(p.kind==='lostsoul'){
        if(verticalImpact&&verticalImpact!=='sky'&&!lineImpact&&p.ttl>0){
          p.z=verticalImpact==='floor'?p.floorz:Math.max(p.floorz,(p.ceilingz||p.z)-(p.h||8));
          p.dz=-(p.dz||0);
          continue;
        }
        resetLostSoulProjectile(p);
        projectiles.splice(i,1);
        continue;
      }
      if(lineImpact==='sky'||verticalImpact==='sky'){
        projectiles.splice(i,1);
        continue;
      }
      if(p.kind==='rocket') explodeProjectile(p);
      else if(p.kind==='bfg') scheduleBfgSpray(p,now);
      spawnProjectileDeath(p);
      projectiles.splice(i,1);
      continue;
    }
    const pz=p.z||0, ph=p.h||8;
    if(p.owner==='enemy'&&doomApproxDistance(px-p.x,py-p.y)<18&&pz+ph>playerFloorZ&&pz<playerFloorZ+56){
      if(p.kind==='lostsoul'){
        damagePlayer(missileDamage(p.damageBase||1),p);
        resetLostSoulProjectile(p);
        projectiles.splice(i,1);
        continue;
      }
      if(p.radius){
        damagePlayer(missileDamage(p.damageBase||1),p);
        explodeProjectile(p);
        spawnProjectileDeath(p);
        projectiles.splice(i,1);
        continue;
      }
      projectiles.splice(i,1);
      damagePlayer(missileDamage(p.damageBase||1),p);
      spawnProjectileDeath(p);
      continue;
    }
    if(p.owner==='enemy'){
      const hit=actorProjectileHit(p,pz,ph);
      if(hit){
        if(p.kind==='lostsoul'){
          damageActor(hit,missileDamage(p.damageBase||1),p);
          resetLostSoulProjectile(p);
          projectiles.splice(i,1);
          continue;
        }
        if(!sameProjectileSpecies(p.sourceBase,hit.base)){
          if(p.radius){
            damageActor(hit,missileDamage(p.damageBase||1),p);
            explodeProjectile(p);
          }else damageActor(hit,missileDamage(p.damageBase||1),p);
        }
        spawnProjectileDeath(p);
        projectiles.splice(i,1);
        continue;
      }
    }
    if(p.owner==='player'){
      let hit=null;
      for(const a of actors){
        if(a.dead||!a.shootable) continue;
        const radius=Math.max(16,Math.min(48,a.r||20));
        const az=a.z||0, ah=a.h||56;
        if(doomApproxDistance(a.x-p.x,a.y-p.y)<radius&&pz+ph>az&&pz<az+ah){ hit=a; break; }
      }
      if(hit){
        if(p.radius){
          damageActor(hit,missileDamage(p.damageBase||1),p);
          explodeProjectile(p);
        }
        else if(p.kind==='bfg'){ damageActor(hit,missileDamage(p.damageBase||100),p); scheduleBfgSpray(p,now); }
        else damageActor(hit,missileDamage(p.damageBase||1),p);
        spawnProjectileDeath(p);
        projectiles.splice(i,1);
      }
    }
  }
}
function addHudKey(card){
  const specs=[
    {card:0,name:'STKEYS0',x:239,y:171},{card:3,name:'STKEYS3',x:239,y:171},
    {card:1,name:'STKEYS1',x:239,y:181},{card:4,name:'STKEYS4',x:239,y:181},
    {card:2,name:'STKEYS2',x:239,y:191},{card:5,name:'STKEYS5',x:239,y:191}
  ];
  const spec=specs.find(k=>k.card===card);
  if(!spec||hud.keys.some(k=>k.name===spec.name)) return false;
  hud.keys.push({name:spec.name,x:spec.x,y:spec.y});
  return true;
}
function refreshHudAmmo(){
  const type=weaponAmmo[currentWeaponId];
  hud.ammo=type?ammoPool[type]:-1;
  ammo=hud.ammo;
}
function pickupMessage(spr){
  switch(spr){
    case 'SPR_ARM1': return 'Picked up the armor.';
    case 'SPR_ARM2': return 'Picked up the MegaArmor!';
    case 'SPR_BON1': return 'Picked up a health bonus.';
    case 'SPR_BON2': return 'Picked up an armor bonus.';
    case 'SPR_SOUL': return 'Supercharge!';
    case 'SPR_MEGA': return 'MegaSphere!';
    case 'SPR_BKEY': return 'Picked up a blue keycard.';
    case 'SPR_YKEY': return 'Picked up a yellow keycard.';
    case 'SPR_RKEY': return 'Picked up a red keycard.';
    case 'SPR_BSKU': return 'Picked up a blue skull key.';
    case 'SPR_YSKU': return 'Picked up a yellow skull key.';
    case 'SPR_RSKU': return 'Picked up a red skull key.';
    case 'SPR_STIM': return 'Picked up a stimpack.';
    case 'SPR_MEDI': return hud.health<25?'Picked up a medikit that you REALLY need!':'Picked up a medikit.';
    case 'SPR_PINV': return 'Invulnerability!';
    case 'SPR_PSTR': return 'Berserk!';
    case 'SPR_PINS': return 'Partial Invisibility';
    case 'SPR_SUIT': return 'Radiation Shielding Suit';
    case 'SPR_PMAP': return 'Computer Area Map';
    case 'SPR_PVIS': return 'Light Amplification Visor';
    case 'SPR_CLIP': return 'Picked up a clip.';
    case 'SPR_AMMO': return 'Picked up a box of bullets.';
    case 'SPR_ROCK': return 'Picked up a rocket.';
    case 'SPR_BROK': return 'Picked up a box of rockets.';
    case 'SPR_CELL': return 'Picked up an energy cell.';
    case 'SPR_CELP': return 'Picked up an energy cell pack.';
    case 'SPR_SHEL': return 'Picked up 4 shotgun shells.';
    case 'SPR_SBOX': return 'Picked up a box of shotgun shells.';
    case 'SPR_BPAK': return 'Picked up a backpack full of ammo!';
    case 'SPR_BFUG': return 'You got the BFG9000!  Oh, yes.';
    case 'SPR_MGUN': return 'You got the chaingun!';
    case 'SPR_CSAW': return 'A chainsaw!  Find some meat!';
    case 'SPR_LAUN': return 'You got the rocket launcher!';
    case 'SPR_PLAS': return 'You got the plasma gun!';
    case 'SPR_SHOT': return 'You got the shotgun!';
    case 'SPR_SGN2': return 'You got the super shotgun!';
    default: return '';
  }
}
function setHudMessage(message,now=performance.now()){
  if(!message) return;
  if(!showMessages) return;
  hud.message=message;
  hudMessageUntil=now+3600;
}
function switchWeapon(id,requireAmmo=false){
  if(!ownedWeapons.has(id)) return false;
  if(sharewareMode&&(id===6||id===7)) return false;
  const type=weaponAmmo[id], cost=weaponCost[id]||0;
  if(requireAmmo&&type&&ammoPool[type]<cost) return false;
  currentWeaponId=id;
  currentWeapon=weaponReady[id]||currentWeapon;
  refreshHudAmmo();
  return true;
}
function selectWeaponFlash(id){
  const flashes=weaponFlashSprite[id]||[];
  if(!flashes.length) return null;
  if(id===6) return flashes[pRandom()&1];
  if(id===4){
    const flash=flashes[chainFlashToggle&1]||flashes[0];
    chainFlashToggle=(chainFlashToggle+1)&1;
    return flash;
  }
  return flashes[0];
}
function switchToBestAvailableWeapon(){
  if(!sharewareMode&&ownedWeapons.has(6)&&ammoPool.cell>0) return switchWeapon(6,true);
  if(commercialMode&&ownedWeapons.has(9)&&ammoPool.shell>2) return switchWeapon(9,true);
  if(ownedWeapons.has(4)&&ammoPool.clip>0) return switchWeapon(4,true);
  if(ownedWeapons.has(3)&&ammoPool.shell>0) return switchWeapon(3,true);
  if(ammoPool.clip>0) return switchWeapon(2,true);
  if(ownedWeapons.has(8)) return switchWeapon(8,true);
  if(ownedWeapons.has(5)&&ammoPool.rocket>0) return switchWeapon(5,true);
  if(!sharewareMode&&ownedWeapons.has(7)&&ammoPool.cell>40) return switchWeapon(7,true);
  return switchWeapon(1);
}
function handleWeaponKey(code){
  const map={
    Digit1:(ownedWeapons.has(8)&&!(currentWeaponId===8&&powers.strength>0)?8:1),
    Digit2:2,
    Digit3:(commercialMode&&ownedWeapons.has(9)&&currentWeaponId!==9?9:3),
    Digit4:4,Digit5:5,Digit6:6,Digit7:7
  };
  if(map[code]) switchWeapon(map[code]);
}
function addAmmo(type, amount){
  const old=ammoPool[type]||0, max=maxAmmo[type]||999;
  if(old>=max) return false;
  ammoPool[type]=Math.min(max,Math.max(0,old)+amount);
  refreshHudAmmo();
  if(old===0&&ammoPool[type]>0){
    if(type==='clip'&&currentWeaponId===1) switchWeapon(ownedWeapons.has(4)?4:2);
    else if(type==='shell'&&(currentWeaponId===1||currentWeaponId===2)&&ownedWeapons.has(3)) switchWeapon(3);
    else if(type==='cell'&&(currentWeaponId===1||currentWeaponId===2)&&ownedWeapons.has(6)) switchWeapon(6);
    else if(type==='rocket'&&currentWeaponId===1&&ownedWeapons.has(5)) switchWeapon(5);
  }
  return ammoPool[type]>old;
}
function giveWeapon(id,type,amount,dropped=false){
  const first=!ownedWeapons.has(id);
  ownedWeapons.add(id);
  const grant=dropped&&type ? Math.max(1,Math.floor(amount/2)) : amount;
  const gaveAmmo=type&&grant>0 ? addAmmo(type,grant) : false;
  if(first) switchWeapon(id);
  return first||gaveAmmo;
}
function pickupActor(a){
  if(!a.special||a.dead) return false;
  const spr=a.base||String(a.spr||'').split(':')[0];
  let picked=false, power=false, weaponPickup=false;
  let bonusFlash=true;
  switch(spr){
    case 'SPR_BON1': hud.health=Math.min(200,hud.health+1); picked=true; break;
    case 'SPR_STIM': if(hud.health<100){ hud.health=Math.min(100,hud.health+10); picked=true; } break;
    case 'SPR_MEDI': if(hud.health<100){ hud.health=Math.min(100,hud.health+25); picked=true; } break;
    case 'SPR_SOUL': hud.health=Math.min(200,hud.health+100); picked=true; power=true; break;
    case 'SPR_BON2': hud.armor=Math.min(200,hud.armor+1); if(!hud.armortype) hud.armortype=1; picked=true; break;
    case 'SPR_ARM1': if(hud.armor<100){ hud.armor=100; hud.armortype=1; picked=true; } break;
    case 'SPR_ARM2': if(hud.armor<200){ hud.armor=200; hud.armortype=2; picked=true; } break;
    case 'SPR_BKEY': if(addHudKey(0)) setHudMessage(pickupMessage(spr)); picked=true; break;
    case 'SPR_YKEY': if(addHudKey(1)) setHudMessage(pickupMessage(spr)); picked=true; break;
    case 'SPR_RKEY': if(addHudKey(2)) setHudMessage(pickupMessage(spr)); picked=true; break;
    case 'SPR_BSKU': if(addHudKey(3)) setHudMessage(pickupMessage(spr)); picked=true; break;
    case 'SPR_YSKU': if(addHudKey(4)) setHudMessage(pickupMessage(spr)); picked=true; break;
    case 'SPR_RSKU': if(addHudKey(5)) setHudMessage(pickupMessage(spr)); picked=true; break;
    case 'SPR_CLIP': picked=addAmmo('clip',a.dropped?5:10); break;
    case 'SPR_AMMO': picked=addAmmo('clip',50); break;
    case 'SPR_ROCK': picked=addAmmo('rocket',1); break;
    case 'SPR_BROK': picked=addAmmo('rocket',5); break;
    case 'SPR_CELL': picked=addAmmo('cell',20); break;
    case 'SPR_CELP': picked=addAmmo('cell',100); break;
    case 'SPR_SHEL': picked=addAmmo('shell',4); break;
    case 'SPR_SBOX': picked=addAmmo('shell',20); break;
    case 'SPR_BPAK': {
      const firstBackpack=!hud.backpack;
      if(firstBackpack){ maxAmmo.clip=400; maxAmmo.shell=100; maxAmmo.rocket=100; maxAmmo.cell=600; hud.backpack=true; }
      addAmmo('clip',10); addAmmo('shell',4); addAmmo('rocket',1); addAmmo('cell',20);
      picked=true;
      break;
    }
    case 'SPR_SHOT': picked=giveWeapon(3,'shell',8,!!a.dropped); weaponPickup=picked; break;
    case 'SPR_SGN2': picked=giveWeapon(9,'shell',8,!!a.dropped); weaponPickup=picked; break;
    case 'SPR_MGUN': picked=giveWeapon(4,'clip',20,!!a.dropped); weaponPickup=picked; break;
    case 'SPR_CSAW': picked=giveWeapon(8,null,0); weaponPickup=picked; break;
    case 'SPR_LAUN': picked=giveWeapon(5,'rocket',2); weaponPickup=picked; break;
    case 'SPR_PLAS': picked=giveWeapon(6,'cell',40); weaponPickup=picked; break;
    case 'SPR_BFUG': picked=giveWeapon(7,'cell',40); weaponPickup=picked; break;
    case 'SPR_MEGA': if(commercialMode){ hud.health=200; hud.armor=200; hud.armortype=2; picked=true; power=true; } break;
    case 'SPR_PMAP': if(!hud.allmap){ hud.allmap=true; picked=true; power=true; } break;
    case 'SPR_PINV': powers.invuln=powerTics(30); picked=true; power=true; break;
    case 'SPR_PSTR':
      if(hud.health<100) hud.health=Math.min(100,hud.health+100);
      powers.strength=1;
      ownedWeapons.add(1);
      if(currentWeaponId!==1) switchWeapon(1);
      picked=true; power=true; break;
    case 'SPR_PINS': powers.invis=powerTics(60); playerShadow=true; picked=true; power=true; break;
    case 'SPR_SUIT': powers.ironfeet=powerTics(60); picked=true; power=true; break;
    case 'SPR_PVIS': powers.infrared=powerTics(120); picked=true; power=true; break;
  }
  if(!picked) return false;
  if(!['SPR_BKEY','SPR_YKEY','SPR_RKEY','SPR_BSKU','SPR_YSKU','SPR_RSKU'].includes(spr)) setHudMessage(pickupMessage(spr));
  a.dead=true;
  a.special=false;
  a.solid=false;
  updateFace();
  if(bonusFlash) flash('bonus');
  playSound(power?'getpow':(weaponPickup?'wpnup':'itemup'),null);
  return true;
}
function touchPickups(){
  if(hud.health<=0) return;
  const playerZ=playerFloorZ, playerH=56, playerR=16;
  for(const a of actors){
    if(!a.special||a.dead) continue;
    const blockdist=(a.r||20)+playerR;
    if(Math.abs(a.x-px)>=blockdist||Math.abs(a.y-py)>=blockdist) continue;
    const delta=(a.z||0)-playerZ;
    if(delta>playerH||delta<-8) continue;
    pickupActor(a);
  }
}
function spawnDrop(source){
  const spr=dropSprite[source.base];
  if(!spr) return;
  const base=spr.split(':')[0];
  const sector=actorSector(source), sec=sectors[sector]||{};
  const z=sec.fh||0;
  actors.push({id:nextActorId++,x:source.x,y:source.y,z,floorz:z,ceilingz:sec.ch===undefined?128:sec.ch,h:16,r:14,sector,health:1,dead:false,shootable:false,solid:false,special:true,dropped:true,base,spr});
}
function killActor(a){
  if(a.dead) return;
  const wasLiveShootable=a.shootable&&!a.special;
  a.dead=true;
  a.solid=false;
  const corpse=xcorpseSprite[a.base]&&a.health<-(spawnHealth[a.base]||0)?xcorpseSprite[a.base]:corpseSprite[a.base];
  if(corpse){ a.corpse=true; a.spr=corpse; }
  if(wasLiveShootable) spawnDrop(a);
  if(a.base==='SPR_PAIN'){
    spawnPainSkull(a,ANG90);
    spawnPainSkull(a,ANG180);
    spawnPainSkull(a,ANG270);
  }
  if(a.base==='SPR_BAR1') scheduleBarrelExplosion(a);
  else { playSound(actorDeathSound(a.base),'actor:'+a.id); applyBossDeath(a); }
}
function applyDamageThrust(a,amount,inflictor){
  if(!inflictor||inflictor.chainsaw||a.special) return;
  const mass=actorMass[a.base]||100;
  let thrust=amount*100/(8*mass);
  let ang=pointToDoomAngleFrom(inflictor.x,inflictor.y,a.x,a.y);
  if(amount<40&&amount>(a.health||1)&&(a.z||0)-(inflictor.z||0)>64&&(pRandom()&1)){ ang=(ang+ANG180)>>>0; thrust*=4; }
  const v=angleVector(ang);
  a.mx=(a.mx||0)+v.x*thrust;
  a.my=(a.my||0)+v.y*thrust;
}
function damageActor(a,amount,inflictor=null){
  if(a.dead||!a.shootable) return;
  applyDamageThrust(a,amount,inflictor);
  a.health=(a.health||1)-amount;
  if(a.health<=0) killActor(a);
  else {
    a.reactiontime=0;
    if(inflictor&&inflictor.owner==='player'&&(!(a.threshold||0)||a.base==='SPR_VILE')){
      a.target='player';
      a.threshold=100;
    }
    if(painSound[a.base]&&pRandom()<(painChance[a.base]||0)){
      a.justHit=true;
      a.painUntil=performance.now()+170;
      a.nextAttack=Math.max(a.nextAttack||0,a.painUntil+220);
      playSound(painSound[a.base],'actor:'+a.id);
    }
  }
}
function explodeBarrel(source){
  playSound('barexp','actor:'+source.id);
  for(const a of actors){
    if(a===source||a.dead||!a.shootable||radiusDamageImmune(a)) continue;
    const dist=doomRadiusDistance(a.x-source.x,a.y-source.y,a.r||20);
    if(dist>=128||shotBlockedByLine(source.x,source.y,source.z||0,a.x,a.y,(a.z||0)+Math.max(8,(a.h||56)/2))) continue;
    damageActor(a,128-dist,source);
  }
  const pdist=doomRadiusDistance(px-source.x,py-source.y,16);
  if(pdist<128&&!shotBlockedByLine(source.x,source.y,source.z||0,px,py,playerFloorZ+41)){
    damagePlayer(128-pdist,source);
  }
}
function scheduleBarrelExplosion(source){
  spawnBarrelExplosionEffect(source);
  const now=performance.now();
  delayedExplosions.push({x:source.x,y:source.y,z:source.z||0,radius:128,soundAt:now+143,fireAt:now+430,origin:'actor:'+source.id,soundPlayed:false});
}
function explodeProjectile(source){
  playSound('barexp','projectile');
  for(const a of actors){
    if(a.dead||!a.shootable||radiusDamageImmune(a)) continue;
    const dist=doomRadiusDistance(a.x-source.x,a.y-source.y,a.r||20);
    if(dist>=source.radius||shotBlockedByLine(source.x,source.y,source.z||0,a.x,a.y,(a.z||0)+Math.max(8,(a.h||56)/2))) continue;
    damageActor(a,source.radius-dist,source);
  }
  const pdist=doomRadiusDistance(px-source.x,py-source.y,16);
  if(pdist<source.radius&&!shotBlockedByLine(source.x,source.y,source.z||0,px,py,playerFloorZ+41)){
    damagePlayer(source.radius-pdist,source);
  }
}
function bfgSpray(source,impact){
  playSound('barexp','projectile');
  const baseAngle=(source.angle===undefined?angle:source.angle)>>>0;
  for(let i=0;i<40;i++){
    const shotAngle=(baseAngle-536870912+Math.trunc(1073741824*i/40))>>>0;
    const shotVec=angleVector(shotAngle);
    let best=null;
    for(const a of actors){
      if(a.dead||!a.shootable) continue;
      const dx=a.x-px,dy=a.y-py,f=dx*shotVec.x+dy*shotVec.y,r=-dx*shotVec.y+dy*shotVec.x;
      const hitWidth=Math.max(12,Math.min(48,a.r||20));
      if(f>0&&f<2048&&Math.abs(r)<hitWidth&&!playerTraceBlockedTo(a)&&(!best||f<best.f)) best={a,f};
    }
    if(!best) continue;
    spawnBfgExtraEffect(best.a);
    let damage=0;
    for(let j=0;j<15;j++) damage+=(pRandom()&7)+1;
    damageActor(best.a,damage,{owner:'player',x:px,y:py,z:source.z||(playerFloorZ+41)});
  }
}
function meleeAttack(id,viewz){
  const range=id===8?65:64;
  const damage=hitscanDamageForWeapon(id);
  const attackAngle=(angle+((pRandom()-pRandom())<<18))>>>0;
  const v=angleVector(attackAngle);
  let best=null;
  for(const a of actors){
    if(a.dead||!a.shootable) continue;
    const dx=a.x-px,dy=a.y-py,f=dx*v.x+dy*v.y,r=-dx*v.y+dy*v.x;
    if(f>0&&f<range&&Math.abs(r)<Math.max(12,Math.min(48,a.r||20))&&!playerTraceBlockedTo(a)&&(!best||f<best.f)) best={a,f};
  }
  const wall=shotWallImpact(v,range,best?best.f:Infinity);
  if(!best){
    if(wall) spawnHitPuff(wall.x,wall.y,wall.z,id===1);
    if(id===8) playSound('sawful','player');
    return;
  }
  const hitDist=Math.max(0,best.f-10);
  const hitX=px+v.x*hitDist, hitY=py+v.y*hitDist, hitZ=(best.a.z||0)+Math.max(8,(best.a.h||56)/2);
  if(best.a.noblood) spawnHitPuff(hitX,hitY,hitZ,id===1);
  else spawnBloodEffect(hitX,hitY,hitZ,damage);
  damageActor(best.a,damage,{owner:'player',x:px,y:py,z:viewz,chainsaw:id===8});
  const exact=pointToDoomAngleFrom(px,py,best.a.x,best.a.y);
  if(id===1){
    playSound('punch','player');
    angle=exact>>>0;
  }else{
    playSound('sawhit','player');
    const delta=(exact-angle)>>>0, step=Math.trunc(ANG90/20), bias=Math.trunc(ANG90/21);
    if(delta>ANG180) angle=(delta<(0x100000000-step) ? (exact+bias) : (angle-step))>>>0;
    else angle=(delta>step ? (exact-bias) : (angle+step))>>>0;
    teleportFreezeUntil=Math.max(teleportFreezeUntil,performance.now()+250);
  }
}
function shootImpactSpecial(shotVec,maxDist,limitDist=Infinity){
  let best=null;
  const ex=px+shotVec.x*maxDist, ey=py+shotVec.y*maxDist;
  for(const l of lines){
    if(!(l.special===24||l.special===46||l.special===47)) continue;
    const a=vertices[l.v1], b=vertices[l.v2], hit=segmentIntersection(px,py,ex,ey,a[0],a[1],b[0],b[1]);
    if(!hit||hit.t<=0.01||hit.t>=0.99) continue;
    const dist=hit.t*maxDist;
    if(dist>=limitDist) continue;
    if(!best||dist<best.dist) best={l,dist};
  }
  return best ? dispatchBrowserLineSpecial(best.l,best.l.special,'impact') : false;
}
function shotWallImpact(shotVec,maxDist,limitDist=Infinity){
  let best=null;
  const ex=px+shotVec.x*maxDist, ey=py+shotVec.y*maxDist;
  for(const l of lines){
    const a=vertices[l.v1], b=vertices[l.v2], hit=segmentIntersection(px,py,ex,ey,a[0],a[1],b[0],b[1]);
    if(!hit||hit.t<=0.01||hit.t>=0.99) continue;
    const dist=hit.t*maxDist;
    if(dist>=limitDist) continue;
    let blocked=!l.back;
    if(l.back){
      const z=viewz;
      const openBottom=Math.max(l.ff,l.bf), openTop=Math.min(l.fc,l.bc);
      blocked=openBottom>=openTop||z<openBottom||z>openTop;
    }
    if(blocked&&(!best||dist<best.dist)) best={dist,x:hit.x,y:hit.y};
  }
  if(!best) return null;
  const dist=Math.max(0,best.dist-4);
  return {x:px+shotVec.x*dist,y:py+shotVec.y*dist,z:viewz,dist};
}
function playerMissileAim(baseAngle,sourceZ,speed){
  const offsets=[0,0x04000000,-0x08000000];
  for(const off of offsets){
    const an=(baseAngle+off)>>>0, v=angleVector(an);
    let best=null;
    for(const a of actors){
      if(a.dead||!a.shootable) continue;
      const dx=a.x-px, dy=a.y-py, f=dx*v.x+dy*v.y, r=-dx*v.y+dy*v.x;
      const hitWidth=Math.max(12,Math.min(48,a.r||20));
      if(f<=0||f>=1024||Math.abs(r)>=hitWidth||playerTraceBlockedTo(a)) continue;
      if(!best||f<best.f) best={a,f};
    }
    if(best){
      const targetZ=(best.a.z||0)+Math.max(8,(best.a.h||56)/2);
      const dz=missileVerticalMomentum(px,py,best.a.x,best.a.y,sourceZ,targetZ,speed);
      return {angle:an,dx:v.x,dy:v.y,dz};
    }
  }
  const v=angleVector(baseAngle>>>0);
  return {angle:baseAngle>>>0,dx:v.x,dy:v.y,dz:0};
}
function playerMissileShootZ(){ return playerFloorZ+36; }
function playerMissileSpawnZ(){ return playerFloorZ+32; }
function fire(ca,sa,now,viewz){
  const type=weaponAmmo[currentWeaponId], cost=weaponCost[currentWeaponId]||0;
  if(manualAttackDown&&(currentWeaponId===5||currentWeaponId===7)) return;
  if(now-lastFire<(weaponRefireDelay[currentWeaponId]||180)) return;
  if(type&&ammoPool[type]<cost){
    switchToBestAvailableWeapon();
    return;
  }
  const refiring=now-lastFire<350;
  manualAttackDown=true;
  lastFire=now;
  if(type&&cost>0&&currentWeaponId!==5&&currentWeaponId!==7){ ammoPool[type]-=cost; refreshHudAmmo(); }
  const chaingunSecondShot=currentWeaponId===4&&ammoPool.clip>0;
  if(chaingunSecondShot){ ammoPool.clip--; refreshHudAmmo(); }
  noiseAlertPlayer();
  if(currentWeaponId!==7) triggerWeaponFlash(now);
  if(weaponSound[currentWeaponId]&&currentWeaponId!==5) playSound(weaponSound[currentWeaponId],'player');
  if(currentWeaponId===5){
    delayedPlayerShots.push({kind:'rocket',fireAt:now+229,flashPlayed:true});
    return;
  }
  if(currentWeaponId===6){
    const spawnZ=playerMissileSpawnZ();
    const aim=playerMissileAim(angle>>>0,playerMissileShootZ(),10);
    launchProjectile({owner:'player',kind:'plasma',x:px+aim.dx*18,y:py+aim.dy*18,z:spawnZ,dz:aim.dz,dx:aim.dx,dy:aim.dy,angle:aim.angle,speed:10,damageBase:5,ttl:90,spr:'SPR_PLSS:0:0',fullbright:true,color:'#4fb8ff',core:'#dff7ff'});
    return;
  }
  if(currentWeaponId===7){
    delayedPlayerShots.push({kind:'bfg',flashAt:now+570,fireAt:now+860,flashPlayed:false});
    return;
  }
  if(currentWeaponId===1||currentWeaponId===8){
    meleeAttack(currentWeaponId,viewz);
    return;
  }
  const accurate=(currentWeaponId===2||currentWeaponId===4)&&!refiring;
  const pellets=hitscanPelletsForWeapon(currentWeaponId,accurate);
  if(chaingunSecondShot) pellets.push(gunshotPellet(accurate,false));
  for(const pellet of pellets){
    const shotVec=angleVector((angle+pellet.angleOffset)>>>0);
    let best=null;
    for(const a of actors){
      if(a.dead||!a.shootable) continue;
      const dx=a.x-px,dy=a.y-py,f=dx*shotVec.x+dy*shotVec.y,r=-dx*shotVec.y+dy*shotVec.x;
      const hitWidth=Math.max(12,Math.min(48,a.r||20));
      if(f>0&&f<2048&&Math.abs(r)<hitWidth&&!playerTraceBlockedTo(a)&&(!best||f<best.f)) best={a,f};
    }
    const wall=shotWallImpact(shotVec,2048,best?best.f:Infinity);
    if(shootImpactSpecial(shotVec,2048,best?best.f:Infinity)){
      if(wall) spawnHitPuff(wall.x,wall.y,wall.z,false);
      continue;
    }
    if(best){
      const hitDist=Math.max(0,best.f-10);
      if(best.a.noblood) spawnHitPuff(px+shotVec.x*hitDist,py+shotVec.y*hitDist,(best.a.z||0)+Math.max(8,(best.a.h||56)/2),false);
      else spawnBloodEffect(px+shotVec.x*hitDist,py+shotVec.y*hitDist,(best.a.z||0)+Math.max(8,(best.a.h||56)/2),pellet.damage);
      damageActor(best.a,pellet.damage,{owner:'player',x:px,y:py,z:viewz});
    }else if(wall) spawnHitPuff(wall.x,wall.y,wall.z,false);
  }
}
function stopSoundChannel(channel){
  if(!channel) return;
  channel.ended=true;
  const idx=activeSoundChannels.indexOf(channel);
  if(idx>=0) activeSoundChannels.splice(idx,1);
  if(channel.origin!==null&&activeSoundOrigins.get(channel.origin)===channel) activeSoundOrigins.delete(channel.origin);
  try{ channel.src.stop(); }catch(_e){}
}
function cleanupSoundChannels(){
  for(let i=activeSoundChannels.length-1;i>=0;i--){
    const ch=activeSoundChannels[i];
    if(ch.ended){
      activeSoundChannels.splice(i,1);
      if(ch.origin!==null&&activeSoundOrigins.get(ch.origin)===ch) activeSoundOrigins.delete(ch.origin);
    }
  }
}
function playSound(name,origin=null){
  const fallback={dshtgn:'shotgn',chgun:'pistol'};
  const s=sounds[name]||sounds[fallback[name]];
  if(!s||sfxVolume<=0) return;
  try{
    audioCtx=audioCtx||new (window.AudioContext||window.webkitAudioContext)();
    cleanupSoundChannels();
    if(origin!==null&&activeSoundOrigins.has(origin)){
      stopSoundChannel(activeSoundOrigins.get(origin));
    }
    const priority=soundPriorityMap[name] ?? soundPriorityMap[fallback[name]] ?? 64;
    if(activeSoundChannels.length>=maxSoundChannels){
      const evictIndex=activeSoundChannels.findIndex(ch=>ch.priority>=priority);
      if(evictIndex<0) return;
      stopSoundChannel(activeSoundChannels[evictIndex]);
    }
    const buf=audioCtx.createBuffer(1,s.data.length,s.rate);
    const out=buf.getChannelData(0);
    for(let i=0;i<s.data.length;i++) out[i]=(s.data[i]-128)/128;
    const src=audioCtx.createBufferSource();
    const gain=audioCtx.createGain();
    gain.gain.value=sfxVolume/15;
    const pitch=soundPitch(name);
    src.buffer=buf; src.playbackRate.value=pitch/128; src.connect(gain); gain.connect(audioCtx.destination);
    const channel={src,gain,origin,priority,ended:false};
    activeSoundChannels.push(channel);
    if(origin!==null){
      activeSoundOrigins.set(origin,channel);
    }
    src.onended=()=>{
      stopSoundChannel(channel);
    };
    src.start();
  }catch(_e){}
}
function soundPitch(name){
  if(name==='itemup'||name==='tink') return 128;
  let pitch=128;
  if(name==='sawup'||name==='sawidl'||name==='sawful'||name==='sawhit') pitch+=8-(mRandom()&15);
  else pitch+=16-(mRandom()&31);
  return Math.max(0,Math.min(255,pitch));
}
function automapPaletteColor(index){
  const p=palette[Math.max(0,Math.min(palette.length-1,index|0))];
  return p?`rgb(${p[0]},${p[1]},${p[2]})`:'#000';
}
function color(line){
  const REDS=176, WALLRANGE=16, BROWNS=64, YELLOWS=231, GRAYS=96;
  if(hud.allmap&&!line.mapped) return automapPaletteColor(GRAYS+3);
  if(!line.back) return automapPaletteColor(REDS);
  if(line.special===39) return automapPaletteColor(REDS+(WALLRANGE>>1));
  if((line.flags&32)!==0) return automapPaletteColor(REDS);
  if(line.bf!==line.ff) return automapPaletteColor(BROWNS);
  if(line.bc!==line.fc) return automapPaletteColor(YELLOWS);
  return automapPaletteColor(GRAYS);
}
function drawAutomapLine(line,full){
  if(!full) return true;
  if((line.flags&128)!==0) return false;
  if(!line.mapped) return !!hud.allmap;
  if(!line.back) return true;
  if(line.special===39) return true;
  if((line.flags&32)!==0) return true;
  if(line.bf!==line.ff) return true;
  if(line.bc!==line.fc) return true;
  return false;
}
function wallColor(line){ return line.back ? (line.special ? [212,150,68] : [96,96,96]) : [184,182,170]; }
function animatedPicName(name,anims){
  for(const seq of anims){
    const index=seq.indexOf(name);
    if(index<0) continue;
    return seq[(Math.floor(manualGametic/8)+index)%%seq.length];
  }
  return name;
}
function sampleTexture(name, tx, ty){
  name=animatedPicName(name,textureAnims);
  const tex=textures[name];
  if(!tex) return null;
  const x=((tx%%tex.w)+tex.w)%%tex.w, y=((ty%%tex.h)+tex.h)%%tex.h;
  const pos=y*tex.w+x, v=tex.p[pos];
  if(v<0) return null;
  const idx=tex.i?tex.i[pos]:-1;
  return [(v>>16)&255,(v>>8)&255,v&255,idx];
}
function sampleFlat(name, tx, ty){
  name=animatedPicName(name,flatAnims);
  const flat=flats[name];
  if(!flat) return null;
  const x=((tx&63)+64)&63, y=((ty&63)+64)&63;
  const pos=y*64+x, v=flat.p[pos], idx=flat.i?flat.i[pos]:-1;
  return [(v>>16)&255,(v>>8)&255,v&255,idx];
}
function colormapForLightDepth(light,depth){
  const lightnum=Math.max(0,Math.min(15,(light||0)>>4));
  const startmap=((15-lightnum)*2)*32/16;
  const scaleIndex=Math.max(0,Math.min(47,Math.trunc(1536/Math.max(1,depth||1))));
  return Math.max(0,Math.min(31,Math.trunc(startmap-(scaleIndex/2))));
}
function colormapForLightScale(light,scaleFixed){
  const lightnum=Math.max(0,Math.min(15,(light||0)>>4));
  const startmap=((15-lightnum)*2)*32/16;
  const index=Math.max(0,Math.min(47,(scaleFixed>>12)));
  const level=startmap-Math.trunc(index*320/Math.max(1,W)/2);
  return Math.max(0,Math.min(31,Math.trunc(level)));
}
function colorCss(c,map,ignoreFixedColormap=false){
  function gamma(v){ return Math.max(0,Math.min(255,Math.round(v*gammaScales[useGamma]))); }
  if(c&&c.length>3&&c[3]>=0&&colormaps.length&&palette.length){
    const useMap=ignoreFixedColormap?map:(renderFixedColormap||map);
    const mapped=colormaps[Math.max(0,Math.min(colormaps.length-1,useMap|0))][c[3]&255];
    const p=palette[mapped&255];
    if(p) return `rgb(${gamma(p[0])},${gamma(p[1])},${gamma(p[2])})`;
  }
  return `rgb(${gamma(c[0])},${gamma(c[1])},${gamma(c[2])})`;
}
function planeSampleAt(x,y,planeZ,viewz){
  const planeViewH=H-64;
  const dy=Math.abs(((y-(planeViewH/2))*65536)+32768);
  if(dy<=0) return null;
  const yslope=fixedDiv((W/2)*65536,dy);
  const planeheight=Math.abs(Math.trunc((planeZ-viewz)*65536));
  const distance=fixedMul(planeheight,yslope);
  const baseAngle=(angle-1073741824)>>>0;
  const basexscale=fixedDiv(fineCosine(baseAngle),(W/2)*65536);
  const baseyscale=-fixedDiv(fineSine(baseAngle),(W/2)*65536);
  const xto=textureMapping.xtoviewangle[Math.max(0,Math.min(W,x|0))];
  const cosadj=Math.abs(fineCosine(xto));
  const distscale=cosadj===0 ? 0 : fixedDiv(65536,cosadj);
  const length=fixedMul(distance,distscale);
  const sampleAngle=(angle+xto)>>>0;
  const xfrac=Math.trunc(px*65536)+fixedMul(fineCosine(sampleAngle),length);
  const yfrac=-Math.trunc(py*65536)-fixedMul(fineSine(sampleAngle),length);
  return {xfrac,yfrac,xstep:fixedMul(distance,basexscale),ystep:fixedMul(distance,baseyscale),wx:xfrac/65536,wy:(-yfrac)/65536,distance:distance/65536};
}
function drawPlanePixel(x,y,ceiling,sectorIndex,viewz){
  const sec=sectors[sectorIndex]||sectors[currentSector]||sectors[0]||{floor:'',ceil:'',light:160,fh:0,ch:128};
  const planeZ=ceiling?sec.ch:sec.fh;
  const flatName=ceiling?sec.ceil:sec.floor;
  if(!ceiling&&planeZ>=viewz) return;
  if(ceiling&&planeZ<=viewz&&flatName!=='F_SKY1') return;
  let shadeMap=0, c=null;
  if(ceiling&&flatName==='F_SKY1'){
    const sky=textures[skyTexture];
    if(sky){
      const viewH=H-64, horizon=viewH/2, skyTextureMid=100;
      const columnAngle=(angle+textureMapping.xtoviewangle[Math.max(0,Math.min(W,x|0))])>>>0;
      const skyX=Math.floor((columnAngle/4294967296)*sky.w*4)%%sky.w;
      const skyY=Math.max(0,Math.min(sky.h-1,Math.floor(skyTextureMid+y-horizon)));
      c=sampleTexture(skyTexture,skyX,skyY);
    }
  }else{
    const sample=planeSampleAt(x,y,planeZ,viewz);
    if(!sample) return;
    shadeMap=colormapForLightDepth((sec.light||160)+32+(renderExtraLight*16),sample.distance);
    c=sampleFlat(flatName,sample.xfrac>>16,sample.yfrac>>16);
  }
  if(!c) c=ceiling?[45,58,76]:[39,34,29];
  ctx.fillStyle=colorCss(c,shadeMap,ceiling&&flatName==='F_SKY1');
  detailRect(x,y,1,1);
}
function drawPlanes(ca,sa,focal,viewz,ceilingClip=null,floorClip=null,planeSpans=null){
  const originSec=sectors[currentSector]||sectors[0]||{floor:'',ceil:'',light:160,fh:0,ch:128};
  const viewH=H-64, horizon=viewH/2;
  const skyTextureMid=100;
  for(let y=0;y<viewH;y++){
    const ceiling=y<horizon;
    const originPlaneZ=ceiling?originSec.ch:originSec.fh;
    const rowSample=planeSampleAt(0,y,originPlaneZ,viewz);
    let rowXfrac=rowSample?rowSample.xfrac:0, rowYfrac=rowSample?rowSample.yfrac:0;
    for(let x=0;x<W;x++){
      let sample=rowSample?{...rowSample,xfrac:rowXfrac,yfrac:rowYfrac,wx:rowXfrac/65536,wy:(-rowYfrac)/65536}:null;
      if(rowSample){ rowXfrac+=rowSample.xstep; rowYfrac+=rowSample.ystep; }
      if(ceiling&&ceilingClip&&ceilingClip[x]>=0&&y>ceilingClip[x]) continue;
      if(!ceiling&&floorClip&&floorClip[x]<viewH&&y<floorClip[x]) continue;
      if(!sample) continue;
      let sampleSec=sectors[sectorFromPoint(sample.wx,sample.wy)]||originSec;
      const samplePlaneZ=ceiling?sampleSec.ch:sampleSec.fh;
      if(samplePlaneZ!==originPlaneZ){
        sample=planeSampleAt(x,y,samplePlaneZ,viewz);
        if(!sample) continue;
        sampleSec=sectors[sectorFromPoint(sample.wx,sample.wy)]||sampleSec;
      }
      const flatName=ceiling?sampleSec.ceil:sampleSec.floor;
      if(!ceiling&&sampleSec.fh>=viewz) continue;
      if(ceiling&&sampleSec.ch<=viewz&&flatName!=='F_SKY1') continue;
      let shadeMap=colormapForLightDepth((sampleSec.light||160)+32+(renderExtraLight*16),sample.distance);
      let c=null;
      if(ceiling&&flatName==='F_SKY1'){
        const sky=textures[skyTexture];
        if(sky){
          const columnAngle=(angle+textureMapping.xtoviewangle[Math.max(0,Math.min(W,x|0))])>>>0;
          const skyX=Math.floor((columnAngle/4294967296)*sky.w*4)%%sky.w;
          const skyY=Math.max(0,Math.min(sky.h-1,Math.floor(skyTextureMid+y-horizon)));
          c=sampleTexture(skyTexture,skyX,skyY);
          shadeMap=0;
        }
      }else{
        c=sampleFlat(flatName,sample.xfrac>>16,sample.yfrac>>16);
      }
      if(!c) c=ceiling?[45,58,76]:[39,34,29];
      ctx.fillStyle=colorCss(c,shadeMap,ceiling&&flatName==='F_SKY1');
      detailRect(x,y,1,1);
    }
  }
  if(planeSpans&&planeSpans.length){
    for(const span of planeSpans){
      const top=Math.max(0,span.top|0), bottom=Math.min(viewH-1,span.bottom|0);
      if(bottom<top) continue;
      for(let y=top;y<=bottom;y++) drawPlanePixel(span.x,y,span.ceiling,span.sector,viewz);
    }
  }
}
function sampleSprite(name, tx, ty){
  const spr=sprites[name];
  if(!spr) return null;
  const x=Math.max(0,Math.min(spr.w-1,tx|0)), y=Math.max(0,Math.min(spr.h-1,ty|0));
  const pos=y*spr.w+x, v=spr.p[pos];
  if(v<0) return null;
  const idx=spr.i?spr.i[pos]:-1;
  return [(v>>16)&255,(v>>8)&255,v&255,idx];
}
const spawnAnimations={
  SPR_ARM1:[[0,6],[1,7]], SPR_ARM2:[[0,6],[1,6]],
  SPR_BON1:[[0,6],[1,6],[2,6],[3,6],[2,6],[1,6]],
  SPR_BON2:[[0,6],[1,6],[2,6],[3,6],[2,6],[1,6]],
  SPR_SOUL:[[0,6],[1,6],[2,6],[3,6],[2,6],[1,6]],
  SPR_PINV:[[0,6],[1,6],[2,6],[3,6]], SPR_PINS:[[0,6],[1,6],[2,6],[3,6]],
  SPR_MEGA:[[0,6],[1,6],[2,6],[3,6]],
  SPR_PMAP:[[0,6],[1,6],[2,6],[3,6],[2,6],[1,6]], SPR_PVIS:[[0,6],[1,6]],
  SPR_FCAN:[[0,4],[1,4],[2,4]],
  SPR_GOR1:[[0,10],[1,15],[2,8],[1,6]], SPR_POL3:[[0,6],[1,6]],
  SPR_TBLU:[[0,4],[1,4],[2,4],[3,4]], SPR_TGRN:[[0,4],[1,4],[2,4],[3,4]],
  SPR_TRED:[[0,4],[1,4],[2,4],[3,4]], SPR_SMBT:[[0,4],[1,4],[2,4],[3,4]]
};
function animatedSpawnSpriteKey(base){
  const anim=spawnAnimations[base];
  if(!anim) return null;
  let total=0;
  for(const f of anim) total+=f[1];
  let tic=manualGametic%%Math.max(1,total);
  for(const f of anim){
    if(tic<f[1]){
      const key=`${base}:${f[0]}:0`;
      return sprites[key]?key:null;
    }
    tic-=f[1];
  }
  return null;
}
function actorSpriteKey(a){
  if(a.painUntil&&performance.now()<a.painUntil&&painSprite[a.base]&&sprites[painSprite[a.base]]) return painSprite[a.base];
  const animated=animatedSpawnSpriteKey(a.base);
  if(animated) return animated;
  if(a.corpse||a.special||!a.sprite) return a.spr;
  const viewAngle=pointToDoomAngleFrom(a.x,a.y,px,py);
  const diff=(((viewAngle>>>0)-(a.angle>>>0))>>>0);
  const rot=(((diff+(0x10000000*9))>>>29)&7)+1;
  const key=`${a.sprite}:${a.frame}:${rot}`;
  return sprites[key]?key:a.spr;
}
function drawPatch(name,x,y,w,h){
  const spr=sprites[name];
  if(!spr) return;
  const left=x-(spr.left||0)*w/spr.w, top=y-(spr.top||0)*h/spr.h;
  for(let yy=0;yy<h;yy++){
    const syy=(yy*spr.h/h)|0, screenY=(top+yy)|0;
    if(screenY<0||screenY>=H) continue;
    for(let xx=0;xx<w;xx++){
      const screenX=(left+xx)|0;
      if(screenX<0||screenX>=W) continue;
      const c=sampleSprite(name,(xx*spr.w/w)|0,syy);
      if(!c) continue;
      ctx.fillStyle=colorCss(c,0);
      detailRect(screenX,screenY,1,1);
    }
  }
}
function drawStatusNumber(x,y,digits,value){
  value=Math.max(0,Math.min(value,Math.pow(10,digits)-1));
  const zero=sprites.STTNUM0, digitW=zero?zero.w:14;
  if(value===0){ drawPatch('STTNUM0',(x-digitW)*2,H-64+(y-168)*2,digitW*2,(zero?zero.h:16)*2); return; }
  let pos=x, rem=digits;
  while(rem>0&&value>0){
    const d=value%%10;
    drawPatch('STTNUM'+d,(pos-digitW)*2,H-64+(y-168)*2,digitW*2,(zero?zero.h:16)*2);
    pos-=digitW; value=Math.floor(value/10); rem--;
  }
}
function drawStatus(){
  const savedFixed=renderFixedColormap;
  renderFixedColormap=0;
  if(sprites.STBAR) drawPatch('STBAR',0,H-64,W,64);
  else { ctx.fillStyle='#242424'; ctx.fillRect(0,H-48,W,48); }
  if(hud.ammo>=0) drawStatusNumber(44,171,3,hud.ammo);
  drawStatusNumber(90,171,3,hud.health);
  drawPatch('STTPRCNT',90*2,H-64+(171-168)*2,16*2,16*2);
  drawStatusNumber(221,171,3,hud.armor);
  drawPatch('STTPRCNT',221*2,H-64+(171-168)*2,16*2,16*2);
  drawPatch(hud.face,143*2,H-64,32*2,32*2);
  for(const k of hud.keys) drawPatch(k.name,k.x*2,H-64+(k.y-168)*2,8*2,5*2);
  if(hud.message&&performance.now()<hudMessageUntil){
    ctx.font='14px system-ui,sans-serif';
    ctx.textAlign='center';
    ctx.fillStyle='#f0e68c';
    ctx.fillText(hud.message,W/2,H-74);
  }
  renderFixedColormap=savedFixed;
}
function drawMenuOverlay(){
  if(!menuActive&&!paused) return;
  ctx.fillStyle='rgba(0,0,0,.55)';
  ctx.fillRect(0,0,W,H-64);
  ctx.textAlign='center';
  ctx.textBaseline='middle';
  ctx.font='28px monospace';
  ctx.fillStyle='#b82222';
  ctx.fillText(paused&&!menuActive?'PAUSED':(soundMenu?'SOUND VOLUME':'DOOM'),W/2,112);
  if(soundMenu){
    function soundSlider(label,value,row){
      const y=184+(row*36);
      ctx.font='18px monospace';
      ctx.fillStyle=soundItem===row?'#f0e68c':'#d8ddd8';
      ctx.fillText((soundItem===row?'> ':'  ')+label,W/2-120,y);
      ctx.strokeStyle='#8a8a8a';
      ctx.strokeRect(W/2-70,y-10,150,20);
      ctx.fillStyle='#f0e68c';
      ctx.fillRect(W/2-68,y-8,Math.round(146*value/15),16);
      ctx.fillStyle='#d8ddd8';
      ctx.fillText(String(value),W/2+112,y);
    }
    ctx.font='18px monospace';
    soundSlider('SFX',sfxVolume,0);
    soundSlider('MUSIC',musicVolume,1);
    return;
  }
  if(menuActive){
    ctx.font='18px monospace';
    for(let i=0;i<menuItems.length;i++){
      const y=176+i*34;
      ctx.fillStyle=i===menuItem?'#f0e68c':'#d8ddd8';
      ctx.fillText((i===menuItem?'> ':'  ')+menuItems[i]+(i===menuItem?' <':''),W/2,y);
    }
  }
}
function detailRect(x,y,w=1,h=1){
  if(detailLevel){
    const xx=x&~1;
    ctx.fillRect(xx,y,Math.max(w,2),h);
  }else ctx.fillRect(x,y,w,h);
}
function drawViewSizeBorder(){
  if(screenSize>=8) return;
  const viewH=H-64;
  const scale=(3+screenSize)/11;
  const viewW=Math.max(96,Math.round(W*scale));
  const viewWindowH=Math.max(48,Math.round(viewH*scale));
  const left=Math.floor((W-viewW)/2), top=Math.floor((viewH-viewWindowH)/2);
  ctx.fillStyle='#050505';
  ctx.fillRect(0,0,W,top);
  ctx.fillRect(0,top,left,viewWindowH);
  ctx.fillRect(left+viewW,top,W-left-viewW,viewWindowH);
  ctx.fillRect(0,top+viewWindowH,W,viewH-top-viewWindowH);
  ctx.strokeStyle='#555';
  ctx.strokeRect(left-.5,top-.5,viewW+1,viewWindowH+1);
}
function drawFlashes(now){
  if(manualDamageCount>0||now<damageFlashUntil){
    const a=Math.max(manualDamageCount/100*.42,(damageFlashUntil-now)/180*.34);
    ctx.fillStyle=`rgba(190,0,0,${a})`;
    ctx.fillRect(0,0,W,H);
  }else if(manualBonusCount>0||now<bonusFlashUntil){
    const a=Math.max(manualBonusCount/100*.28,(bonusFlashUntil-now)/220*.22);
    ctx.fillStyle=`rgba(228,190,64,${a})`;
    ctx.fillRect(0,0,W,H);
  }
  if(now<weaponFlashUntil){
    const a=(weaponFlashUntil-now)/90*.42;
    const g=ctx.createRadialGradient(W/2,H*.62,8,W/2,H*.62,W*.34);
    g.addColorStop(0,`rgba(255,236,154,${a})`);
    g.addColorStop(1,'rgba(255,236,154,0)');
    ctx.fillStyle=g;
    ctx.fillRect(0,0,W,H);
  }
}
function drawMap(full){
  let minx=Infinity,miny=Infinity,maxx=-Infinity,maxy=-Infinity;
  for (const v of vertices){ minx=Math.min(minx,v[0]); miny=Math.min(miny,v[1]); maxx=Math.max(maxx,v[0]); maxy=Math.max(maxy,v[1]); }
  const margin=full?18:24, mapW=full?W:740, mapH=full?(H-64):740;
  const fitScale=Math.min((mapW-margin*2)/(maxx-minx||1),(mapH-margin*2)/(maxy-miny||1));
  const followScale=Math.min(16.0,Math.max(fitScale,Math.min(mapW,mapH)/(640))*mapScale);
  const scale=full?followScale:fitScale;
  const viewW=(mapW-margin*2)/scale, viewH=(mapH-margin*2)/scale;
  const viewMinX=full?px-(viewW/2):minx;
  const viewMinY=full?py-(viewH/2):miny;
  const sx=x=>margin+(x-viewMinX)*scale;
  const sy=y=>mapH-margin-(y-viewMinY)*scale;
  ctx.save();
  if(full){ ctx.fillStyle='#080909'; ctx.fillRect(0,0,W,H-64); }
  else { ctx.globalAlpha=.78; ctx.translate(W-170,H-170); ctx.scale(.23,.23); }
  if(full&&mapGrid){
    const grid=128, orgX=Math.floor(minx/grid)*grid, orgY=Math.floor(miny/grid)*grid;
    const startX=orgX+Math.ceil((viewMinX-orgX)/grid)*grid;
    const endX=viewMinX+viewW;
    const startY=orgY+Math.ceil((viewMinY-orgY)/grid)*grid;
    const endY=viewMinY+viewH;
    ctx.strokeStyle='#484848';
    ctx.lineWidth=1;
    for(let x=startX;x<endX;x+=grid){ ctx.beginPath(); ctx.moveTo(sx(x),sy(viewMinY)); ctx.lineTo(sx(x),sy(endY)); ctx.stroke(); }
    for(let y=startY;y<endY;y+=grid){ ctx.beginPath(); ctx.moveTo(sx(viewMinX),sy(y)); ctx.lineTo(sx(endX),sy(y)); ctx.stroke(); }
  }
  ctx.lineWidth=full?1:3;
  for (const l of lines){
    if(!drawAutomapLine(l,full)) continue;
    const a=vertices[l.v1], b=vertices[l.v2];
    ctx.strokeStyle=color(l);
    ctx.beginPath(); ctx.moveTo(sx(a[0]),sy(a[1])); ctx.lineTo(sx(b[0]),sy(b[1])); ctx.stroke();
  }
  if(!full){
    for(const a of actors){
      if(a.dead&&!a.corpse) continue;
      ctx.fillStyle=a.special?'#f4be50':(a.shootable?'#d05050':'#7d8b9a');
      ctx.fillRect(sx(a.x)-3,sy(a.y)-3,6,6);
    }
    for(const p of projectiles){
      ctx.fillStyle=p.core||p.color||'#ffe06a';
      ctx.fillRect(sx(p.x)-2,sy(p.y)-2,4,4);
    }
  }
  const arrowR=8*16/7;
  const arrow=[
    [[-arrowR+arrowR/8,0],[arrowR,0]],
    [[arrowR,0],[arrowR-arrowR/2,arrowR/4]],
    [[arrowR,0],[arrowR-arrowR/2,-arrowR/4]],
    [[-arrowR+arrowR/8,0],[-arrowR-arrowR/8,arrowR/4]],
    [[-arrowR+arrowR/8,0],[-arrowR-arrowR/8,-arrowR/4]],
    [[-arrowR+3*arrowR/8,0],[-arrowR+arrowR/8,arrowR/4]],
    [[-arrowR+3*arrowR/8,0],[-arrowR+arrowR/8,-arrowR/4]]
  ];
  const vec=angleVector(angle), ca=vec.x, sa=vec.y;
  const mapPoint=pt=>[sx(px+(pt[0]*ca-pt[1]*sa)),sy(py+(pt[0]*sa+pt[1]*ca))];
  ctx.strokeStyle=automapPaletteColor(209);
  ctx.lineWidth=full?2.5:4;
  for(const seg of arrow){
    const a=mapPoint(seg[0]), b=mapPoint(seg[1]);
    ctx.beginPath(); ctx.moveTo(a[0],a[1]); ctx.lineTo(b[0],b[1]); ctx.stroke();
  }
  if(full){
    ctx.fillStyle='#d5d0b8';
    ctx.font='12px monospace';
    ctx.textAlign='left';
    ctx.textBaseline='top';
    for(let i=0;i<markpoints.length;i++){
      const m=markpoints[i];
      if(m.x===-1) continue;
      const mx=sx(m.x), my=sy(m.y);
      if(mx>=0&&mx<=W-5&&my>=0&&my<=H-70) ctx.fillText(String(i),mx,my);
    }
  }
  ctx.restore();
  if(full){
    ctx.fillStyle='#7d8b9a';
    ctx.fillRect((W/2)|0,((H-64)/2)|0,1,1);
  }
}
function draw(){
  const frameNow=performance.now();
  if(exitState){
    ctx.fillStyle='rgba(0,0,0,.72)'; ctx.fillRect(0,0,W,H);
    ctx.fillStyle='#d8ddd8'; ctx.textAlign='center'; ctx.font='28px system-ui,sans-serif';
    ctx.fillText(exitState,W/2,H/2);
    requestAnimationFrame(draw);
    return;
  }
  ctx.fillStyle='#2d3a4c'; ctx.fillRect(0,0,W,H/2);
  ctx.fillStyle='#27221d'; ctx.fillRect(0,H/2,W,H/2);
  if(replayMode){
    const i=Math.min(replay.length-1,Math.floor((frameNow-replayStart)/80));
    const f=replay[i]; px=f.x; py=f.y; angle=f.angle; hud.health=f.health; hud.armor=f.armor; hud.ammo=f.ammo; ammo=f.ammo;
    if(f.gametic!==undefined) manualGametic=f.gametic;
    if(f.message) setHudMessage(f.message,frameNow);
    replayViewZ=f.viewz;
    replayExtraLight=f.extralight||0;
    replayFixedColormap=f.fixedcolormap||0;
    activeFlash=f.flash||null;
    activeFlashUntil=activeFlash?frameNow+95:0;
    updateCurrentSectorFromBsp();
    if(f.actors) for(const s of f.actors){
      const a=actorById.get(s.id);
      if(!a) continue;
      a.x=s.x; a.y=s.y; a.z=s.z; a.h=s.h; a.r=s.r||a.r; a.dead=s.dead; a.health=s.health;
      a.shootable=s.shootable; a.solid=s.solid; a.special=s.special;
      if(s.shadow!==undefined) a.shadow=s.shadow;
      if(s.fullbright!==undefined) a.fullbright=s.fullbright;
      if(s.base) a.base=s.base;
      if(s.angle!==undefined) a.angle=s.angle;
      if(s.sector!==undefined) a.sector=s.sector;
      if(s.sprite) a.sprite=s.sprite;
      if(s.frame!==undefined) a.frame=s.frame;
      if(s.spr) a.spr=s.spr;
    }
    if(i===replay.length-1){ replayMode=false; replayViewZ=null; }
  } else if(paused||menuActive){
    mouseFire=false;
    manualAttackDown=false;
  } else {
    if(hud.health<=0){
      updatePowerTimers(frameNow);
      updateDeathThink();
      updateLightThinkers();
      updateDoors(frameNow);
      updateFloorThinkers();
      updateCeilingThinkers();
      updatePlatformThinkers();
      updateButtonThinkers(frameNow);
      updateProjectiles();
    } else {
    if(keys.has('ArrowLeft')||keys.has('KeyA')) angle+=0x3000000;
    if(keys.has('ArrowRight')||keys.has('KeyD')) angle-=0x3000000;
    const moveVec=angleVector(angle), speed=(keys.has('ShiftLeft')||keys.has('ShiftRight'))?4:2;
    let nx=px,ny=py, ox=px, oy=py;
    if(frameNow>=teleportFreezeUntil){
      if(keys.has('ArrowUp')||keys.has('KeyW')){ nx+=moveVec.x*speed; ny+=moveVec.y*speed; }
      if(keys.has('ArrowDown')||keys.has('KeyS')){ nx-=moveVec.x*speed; ny-=moveVec.y*speed; }
    }
    let moved=false;
    if(canMove(nx,ny)){
      px=nx; py=ny;
      checkCrossedSpecials(ox,oy,px,py);
      commitPlayerMoveHeights(px,py);
      moved=doomApproxDistance(px-ox,py-oy)>.01;
    }else{
      const tryX=canMove(nx,oy), tryY=canMove(ox,ny);
      if(tryX||tryY){
        if(tryX&&tryY){
          const dx=Math.abs(nx-ox), dy=Math.abs(ny-oy);
          if(dx>=dy){ px=nx; py=oy; } else { px=ox; py=ny; }
        }else if(tryX){ px=nx; py=oy; }
        else { px=ox; py=ny; }
        checkCrossedSpecials(ox,oy,px,py);
        commitPlayerMoveHeights(px,py);
        moved=doomApproxDistance(px-ox,py-oy)>.01;
      }
    }
    const now=frameNow;
    updatePowerTimers(now);
    calcViewBob(moved?px-ox:0,moved?py-oy:0);
    touchPickups();
    applySectorSpecialDamage();
    updateLightThinkers();
    updateDoors(now);
    updateFloorThinkers();
    updateCeilingThinkers();
    updatePlatformThinkers();
    updateButtonThinkers(now);
    moveEnemies(now);
    enemyRangedAttacks(now);
    processDelayedAttacks(now);
    updateProjectiles();
    enemyProximityDamage(now);
    }
  }
  if(automap){
    drawMap(true);
    drawStatus();
    drawMenuOverlay();
    drawFlashes(frameNow);
    requestAnimationFrame(draw);
    return;
  }
  const sec=sectors[currentSector]||sectors[0]||{fh:0,ch:128};
  const manualViewZ=currentManualViewZ();
  const viewVec=angleVector(angle), ca=viewVec.x, sa=viewVec.y, viewH=H-64, horizon=viewH/2, focal=W/2, near=3, viewz=replayViewZ!==null?replayViewZ:manualViewZ;
  const attackHeld=!menuActive&&!paused&&(mouseFire||keys.has('ControlLeft')||keys.has('ControlRight')||keys.has('Space'));
  if(!attackHeld) manualAttackDown=false;
  if(hud.health>0&&attackHeld) fire(ca,sa,frameNow,viewz);
  renderExtraLight=replayViewZ!==null?replayExtraLight:(frameNow<manualExtraLightUntil?activeFlashLight:0);
  renderFixedColormap=replayViewZ!==null?replayFixedColormap:manualFixedColormap();
  const visible=[];
  const solidSegs=[{first:-1000000000,last:-1},{first:W,last:1000000000}];
  function clipWallColumns(first,last,solid){
    first=Math.max(0,Math.min(W-1,first|0));
    last=Math.max(0,Math.min(W-1,last|0));
    if(last<first) return [];
    const fragments=[];
    let start=0;
    while(start<solidSegs.length&&solidSegs[start].last<first-1) start++;
    if(start>=solidSegs.length){
      fragments.push({first,last});
      if(solid) solidSegs.push({first,last});
      return fragments;
    }
    if(first<solidSegs[start].first){
      if(last<solidSegs[start].first-1){
        fragments.push({first,last});
        if(solid) solidSegs.splice(start,0,{first,last});
        return fragments;
      }
      fragments.push({first,last:solidSegs[start].first-1});
      if(solid) solidSegs[start].first=first;
    }
    if(last<=solidSegs[start].last) return fragments;
    let next=start;
    while(next+1<solidSegs.length&&last>=solidSegs[next+1].first-1){
      fragments.push({first:solidSegs[next].last+1,last:solidSegs[next+1].first-1});
      next++;
      if(last<=solidSegs[next].last){
        if(solid){
          solidSegs[start].last=solidSegs[next].last;
          if(next!==start) solidSegs.splice(start+1,next-start);
        }
        return fragments;
      }
    }
    fragments.push({first:solidSegs[next].last+1,last});
    if(solid){
      solidSegs[start].last=last;
      if(next!==start) solidSegs.splice(start+1,next-start);
    }
    return fragments;
  }
  function bboxVisibleThroughSolidSegs(_box,sx1,sx2){
    sx1=Math.max(0,Math.min(W-1,sx1|0));
    sx2=Math.max(0,Math.min(W-1,sx2|0));
    if(sx2<sx1) return false;
    let start=0;
    while(start<solidSegs.length&&solidSegs[start].last<sx2) start++;
    return !(start<solidSegs.length&&sx1>=solidSegs[start].first&&sx2<=solidSegs[start].last);
  }
  visitBspRenderLines(l=>{
    const a=vertices[l.v1], b=vertices[l.v2];
    const clipped=doomClipSeg(a[0],a[1],b[0],b[1]);
    if(!clipped) return;
    const sx1=doomScreenXForRelativeAngle(clipped.rel1), sx2=doomScreenXForRelativeAngle(clipped.rel2);
    if(sx1>=sx2) return;
    let dx=a[0]-px, dy=a[1]-py, f1=dx*ca+dy*sa, r1=-dx*sa+dy*ca;
    dx=b[0]-px; dy=b[1]-py; let f2=dx*ca+dy*sa, r2=-dx*sa+dy*ca;
    if(f1<near&&f2<near) return;
    if(f1<near){ const t=(near-f1)/(f2-f1); r1+=t*(r2-r1); f1=near; }
    if(f2<near){ const t=(near-f2)/(f1-f2); r2+=t*(r1-r2); f2=near; }
    const x1=sx1, x2=sx2;
    if(x2<=0||x1>=W) return;
    const dontPegBottom=(l.flags&16)!==0, dontPegTop=(l.flags&8)!==0;
    const frontSec=sectors[l.fs]||null, backSec=sectors[l.bs]||null;
    const bothSky=frontSec&&backSec&&frontSec.ceil==='F_SKY1'&&backSec.ceil==='F_SKY1';
    const spans=[];
    if(!l.back){
      const tex=textures[l.mid||l.tex], texH=(tex&&tex.h)||64;
      const texMid=dontPegBottom ? l.ff+texH : l.fc;
      spans.push({top:l.fc,bottom:l.ff,tex:l.mid||l.tex,texMid,role:'mid'});
    }else if(!l.renderPassable){
      const closedTwoSidedWall=true;
      if(l.bf>=l.fc){
        const texName=l.bot||l.mid||l.top||l.tex, tex=textures[texName], texH=(tex&&tex.h)||64;
        const texMid=dontPegBottom ? l.fc : l.bf;
        spans.push({top:l.fc,bottom:l.ff,tex:texName,texMid,closedTwoSidedWall,role:'mid'});
      }else if(l.bc<=l.ff){
        const texName=l.top||l.mid||l.bot||l.tex, tex=textures[texName], texH=(tex&&tex.h)||64;
        const texMid=dontPegTop ? l.fc : l.bc+texH;
        spans.push({top:l.fc,bottom:l.ff,tex:texName,texMid,closedTwoSidedWall,role:'mid'});
      }else{
        if(l.bf>l.ff){
          const texName=l.bot||l.mid||l.tex;
          const texMid=dontPegBottom ? l.fc : l.bf;
          spans.push({top:l.bf,bottom:l.ff,tex:texName,texMid,closedTwoSidedWall,role:'bottom'});
        }
        if(l.bc<l.fc&&!bothSky){
          const texName=l.top||l.mid||l.tex, tex=textures[texName], texH=(tex&&tex.h)||64;
          const texMid=dontPegTop ? l.fc : l.bc+texH;
          spans.push({top:l.fc,bottom:l.bc,tex:texName,texMid,closedTwoSidedWall,role:'top'});
        }
      }
      if(!spans.length){
        const tex=textures[l.mid||l.tex], texH=(tex&&tex.h)||64;
        const texMid=dontPegBottom ? l.ff+texH : l.fc;
        spans.push({top:l.fc,bottom:l.ff,tex:l.mid||l.tex,texMid,closedTwoSidedWall,role:'mid'});
      }
    }else{
      if(l.bf>l.ff){
        if(l.bot){
          const texMid=dontPegBottom ? l.fc : l.bf;
          spans.push({top:l.bf,bottom:l.ff,tex:l.bot,texMid,role:'bottom'});
        }
      }
      if(l.bc<l.fc&&!bothSky){
        if(l.top){
          const tex=textures[l.top], texH=(tex&&tex.h)||64;
          const texMid=dontPegTop ? l.fc : l.bc+texH;
          spans.push({top:l.fc,bottom:l.bc,tex:l.top,texMid,role:'top'});
        }
      }
      if(l.mid){
        const tex=textures[l.mid], texH=(tex&&tex.h)||64;
        const texMid=dontPegBottom ? Math.max(l.ff,l.bf)+texH : Math.min(l.fc,l.bc);
        const top=texMid+(l.yo||0);
        const clipTop=Math.min(l.fc,l.bc), clipBottom=Math.max(l.ff,l.bf);
        spans.push({top,bottom:top-texH,tex:l.mid,texMid:top,masked:true,clipTop,clipBottom,role:'masked'});
      }
    }
    const needsPassRange=l.back&&l.renderPassable&&frontSec&&backSec&&(
      l.bf!==l.ff||l.bc!==l.fc||backSec.floor!==frontSec.floor||
      backSec.ceil!==frontSec.ceil||backSec.light!==frontSec.light||!!l.mid
    );
    if(spans.length||needsPassRange){
      const first=Math.floor(x1), last=Math.ceil(x2)-1;
      const solid=!l.back||!l.renderPassable;
      for(const frag of clipWallColumns(first,last,solid)){
        if(l.li!==undefined&&lines[l.li]) lines[l.li].mapped=true;
        const visibleSeg={l,x1,x2,f1,f2,d:(f1+f2)/2,spans,ax:a[0],ay:a[1],bx:b[0],by:b[1],first:frag.first,last:frag.last,columnClip:new Map()};
        if(!l.back||!l.renderPassable){
          visibleSeg.silhouette=3;
          visibleSeg.bsilheight=2147483647;
          visibleSeg.tsilheight=-2147483648;
          visibleSeg.solidSpriteClip=true;
        }else{
          let silhouette=0, bsilheight=0, tsilheight=0;
          if(l.ff>l.bf){ silhouette|=1; bsilheight=l.ff; }
          else if(l.bf>viewz){ silhouette|=1; bsilheight=2147483647; }
          if(l.fc<l.bc){ silhouette|=2; tsilheight=l.fc; }
          else if(l.bc<viewz){ silhouette|=2; tsilheight=-2147483648; }
          if(spans.some(s=>s.masked)){
            if(!(silhouette&1)){ silhouette|=1; bsilheight=2147483647; }
            if(!(silhouette&2)){ silhouette|=2; tsilheight=-2147483648; }
          }
          visibleSeg.silhouette=silhouette;
          visibleSeg.bsilheight=bsilheight;
          visibleSeg.tsilheight=tsilheight;
          visibleSeg.solidSpriteClip=false;
        }
        visibleSeg.rwDistance=wallDistance(visibleSeg);
        visible.push(visibleSeg);
      }
    }
  }, bboxVisibleThroughSolidSegs);
  const ceilingClip=new Int32Array(W); ceilingClip.fill(-1);
  const floorClip=new Int32Array(W); floorClip.fill(viewH);
  const planeSpans=[];
  for (const v of visible){
    const left=Math.max(0,v.first), right=Math.min(W-1,v.last);
    const frontSec=sectors[v.l.fs]||null, backSec=sectors[v.l.bs]||null;
    const bothSky=frontSec&&backSec&&frontSec.ceil==='F_SKY1'&&backSec.ceil==='F_SKY1';
    const clipTopZ=bothSky ? v.l.bc : v.l.fc;
    let markFloor=!frontSec||!backSec||v.l.bf!==v.l.ff||backSec.floor!==frontSec.floor||backSec.light!==frontSec.light;
    let markCeiling=!bothSky&&(!frontSec||!backSec||v.l.bc!==v.l.fc||backSec.ceil!==frontSec.ceil||backSec.light!==frontSec.light);
    if(backSec&&(v.l.bc<=v.l.ff||v.l.bf>=v.l.fc)){ markFloor=true; markCeiling=true; }
    if(frontSec&&v.l.ff>=viewz) markFloor=false;
    if(frontSec&&v.l.fc<=viewz&&frontSec.ceil!=='F_SKY1') markCeiling=false;
    for(let x=left;x<=right;x++){
      const screenRatio=(x+0.5-W/2)/focal;
      const rayX=ca-screenRatio*sa, rayY=sa+screenRatio*ca;
      const segX=v.bx-v.ax, segY=v.by-v.ay;
      const den=rayX*segY-rayY*segX;
      let t=v.x2===v.x1?0:(x-v.x1)/(v.x2-v.x1), depth=Math.max(near,v.f1+t*(v.f2-v.f1));
      if(Math.abs(den)>1e-9){
        const qx=v.ax-px, qy=v.ay-py;
        const rayT=(qx*segY-qy*segX)/den;
        const segT=(qx*rayY-qy*rayX)/den;
        if(rayT>near&&segT>=0&&segT<=1){ depth=rayT; t=segT; }
      }
      const scale=wallScale(v,x);
      let rows=doomWallColumnClip(
        wallScreenY(clipTopZ,viewz,scale),
        wallScreenY(v.l.ff,viewz,scale),
        ceilingClip[x],
        floorClip[x],
        markCeiling,
        markFloor
      );
      const yl=rows.yl, yh=rows.yh;
      if(rows.ceilingSpan) planeSpans.push({x,top:rows.ceilingSpan.top,bottom:rows.ceilingSpan.bottom,ceiling:true,sector:v.l.fs});
      if(rows.floorSpan) planeSpans.push({x,top:rows.floorSpan.top,bottom:rows.floorSpan.bottom,ceiling:false,sector:v.l.fs});
      v.columnClip.set(x,{ceiling:ceilingClip[x],floor:floorClip[x],yl,yh});
      if(!v.l.back||!v.l.renderPassable){
        ceilingClip[x]=viewH;
        floorClip[x]=-1;
        continue;
      }
      if(v.l.top&&v.l.bc<v.l.fc){
        rows=doomWallRows(
          wallScreenY(v.l.fc,viewz,scale),
          wallScreenY(v.l.bc,viewz,scale)
        );
        ceilingClip[x]=Math.max(ceilingClip[x],rows.bottom);
      }else if(markCeiling){
        ceilingClip[x]=Math.max(ceilingClip[x],yl-1);
      }
      if(v.l.bot&&v.l.bf>v.l.ff){
        rows=doomWallRows(
          wallScreenY(v.l.bf,viewz,scale),
          wallScreenY(v.l.ff,viewz,scale)
        );
        floorClip[x]=Math.min(floorClip[x],rows.top);
      }else if(markFloor){
        floorClip[x]=Math.min(floorClip[x],yh+1);
      }
    }
  }
  drawPlanes(ca,sa,focal,viewz,ceilingClip,floorClip,planeSpans);
  const zbuf=new Float64Array(W*H); zbuf.fill(Infinity);
  function spriteClipFor(bounds,gz,gzt){
    const topClip=new Int32Array(W), bottomClip=new Int32Array(W);
    topClip.fill(-2); bottomClip.fill(-2);
    const sprScale=bounds.scale||0;
    for(let i=visible.length-1;i>=0;i--){
      const v=visible[i];
      if(v.first>bounds.clippedX2||v.last<bounds.clippedX1||(!(v.silhouette||0)&&!v.spans.some(s=>s.masked))) continue;
      const r1=Math.max(v.first,bounds.clippedX1), r2=Math.min(v.last,bounds.clippedX2);
      const scale1=wallScale(v,r1), scale2=wallScale(v,r2);
      const highScale=Math.max(scale1,scale2), lowScale=Math.min(scale1,scale2);
      if(highScale<sprScale||(lowScale<sprScale&&!pointOnVisibleSegSide(bounds.gx,bounds.gy,v))) continue;
      let silhouette=v.silhouette||0;
      if(gz>=v.bsilheight) silhouette&=~1;
      if(gzt<=v.tsilheight) silhouette&=~2;
      if(!silhouette) continue;
      for(let x=r1;x<=r2;x++){
        if(v.solidSpriteClip){
          if(silhouette&1) bottomClip[x]=-1;
          if(silhouette&2) topClip[x]=viewH;
          continue;
        }
        const clip=v.columnClip.get(x)||{ceiling:-1,floor:viewH};
        if((silhouette&1)&&bottomClip[x]===-2) bottomClip[x]=clip.floor;
        if((silhouette&2)&&topClip[x]===-2) topClip[x]=clip.ceiling;
      }
    }
    return {
      topAt:x=>topClip[x]===-2?-1:topClip[x],
      bottomAt:x=>bottomClip[x]===-2?viewH:bottomClip[x]
    };
  }
  const maskedVisible=[];
  for (const v of visible){
    const left=Math.max(0,v.first), right=Math.min(W-1,v.last);
    const fallback=wallColor(v.l);
    const lightBias=v.ay===v.by ? -16 : (v.ax===v.bx ? 16 : 0);
    for(let x=left;x<=right;x++){
      const screenRatio=(x+0.5-W/2)/focal;
      const rayX=ca-screenRatio*sa, rayY=sa+screenRatio*ca;
      const segX=v.bx-v.ax, segY=v.by-v.ay;
      const den=rayX*segY-rayY*segX;
      let t=v.x2===v.x1?0:(x-v.x1)/(v.x2-v.x1), depth=Math.max(near,v.f1+t*(v.f2-v.f1));
      if(Math.abs(den)>1e-9){
        const qx=v.ax-px, qy=v.ay-py;
        const rayT=(qx*segY-qy*segX)/den;
        const segT=(qx*rayY-qy*rayX)/den;
        if(rayT>near&&segT>=0&&segT<=1){ depth=rayT; t=segT; }
      }
      const scale=wallScale(v,x);
      depth=(W/2)*65536/Math.max(1,scale);
      const shadeMap=colormapForLightScale((v.l.light||160)+lightBias+32+(renderExtraLight*16),scale);
      for(const span of v.spans){
        if(span.masked){
          maskedVisible.push({v,span,x,depth,t,shadeMap});
          continue;
        }
        const texName=span.tex||v.l.tex;
        const tex=textures[texName], texH=(tex&&tex.h)||64;
        const tx=wallTextureColumn(v,x,focal);
        const yTop=wallScreenY(span.top,viewz,scale);
        const yBot=wallScreenY(span.bottom,viewz,scale);
        const rows=doomWallRows(yTop,yBot);
        const clip=v.columnClip.get(x)||{ceiling:-1,floor:viewH,yl:rows.top,yh:rows.bottom};
        let top=rows.top, bottom=rows.bottom;
        if(span.role==='mid'){
          top=Math.max(top,clip.yl);
          bottom=Math.min(bottom,clip.yh);
        }else if(span.role==='top'){
          top=Math.max(top,clip.yl);
          bottom=Math.min(bottom,clip.floor-1);
        }else if(span.role==='bottom'){
          top=Math.max(top,clip.ceiling+1);
          bottom=Math.min(bottom,clip.yh);
        }
        if(bottom<top) continue;
        for(let y=top;y<=bottom;y++){
          const zi=y*W+x;
          if(depth>=zbuf[zi]) continue;
          const ty=(v.l.yo||0)+wallTextureY(span.texMid ?? span.top,viewz,scale,y);
          const c=sampleTexture(texName,tx,ty);
          if(!c){
            ctx.fillStyle=colorCss(fallback,shadeMap);
            detailRect(x,y,1,1);
            zbuf[zi]=depth;
            continue;
          }
          ctx.fillStyle=colorCss(c,shadeMap);
          detailRect(x,y,1,1);
          zbuf[zi]=depth;
        }
      }
    }
  }
  maskedVisible.sort((a,b)=>b.depth-a.depth);
  for(const m of maskedVisible){
    const {v,span,x,depth,t,shadeMap}=m;
    const texName=span.tex||v.l.tex, tex=textures[texName];
    if(!tex) continue;
    const tx=wallTextureColumn(v,x,focal);
    const scale=wallScale(v,x);
    const topscreen=wallScreenY(span.texMid ?? span.top,viewz,scale);
    const clip=v.columnClip.get(x)||{ceiling:ceilingClip[x],floor:floorClip[x]};
    const rows=maskedPostRows(topscreen,scale,tex.h,clip.ceiling,clip.floor);
    if(!rows) continue;
    for(let y=Math.max(0,rows.yl);y<=Math.min(viewH-1,rows.yh);y++){
      const zi=y*W+x;
      if(depth>=zbuf[zi]) continue;
      const ty=wallTextureY(span.texMid ?? span.top,viewz,scale,y);
      const c=sampleTexture(texName,tx,ty);
      if(!c) continue;
      ctx.fillStyle=colorCss(c,shadeMap);
      detailRect(x,y,1,1);
      zbuf[zi]=depth;
    }
  }
  const projectedSprites=[];
  for(const a of actors){
    if(a.dead&&!a.corpse) continue;
    const sprKey=actorSpriteKey(a);
    const spr=sprites[sprKey];
    if(!spr) continue;
    const proj=doomProjectSprite(a.x,a.y,a.z,viewz,spr,false);
    if(!proj) continue;
    projectedSprites.push({sprKey,proj,f:proj.depth,z:a.z||0,h:a.h||56,shadow:!!a.shadow,fullbright:!!a.fullbright,light:(sectors[actorSector(a)]?.light||sectors[currentSector]?.light||160)});
  }
  const projectedProjectiles=[];
  for(const p of projectiles.concat(effects)){
    const spr=p.spr?sprites[p.spr]:null;
    if(spr){
      const proj=doomProjectSprite(p.x,p.y,p.z,viewz,spr,false);
      if(!proj) continue;
      projectedSprites.push({sprKey:p.spr,proj,f:proj.depth,z:p.z||0,h:p.h||8,shadow:false,fullbright:!!p.fullbright,light:thingSectorLight(p)});
    }else{
      const dx=p.x-px, dy=p.y-py, f=dx*ca+dy*sa, lateral=-(dy*ca-dx*sa);
      if(f<=near) continue;
      if(Math.abs(lateral)>f*4) continue;
      const screenX=pointScreenX(p.x,p.y);
      if(screenX<-32||screenX>W+32) continue;
      projectedProjectiles.push({...p,f,screenX});
    }
  }
  projectedSprites.sort((a,b)=>b.f-a.f);
  for(const entry of projectedSprites){
    const spr=sprites[entry.sprKey];
    if(!spr) continue;
    const bounds=entry.proj, scale=bounds.scale;
    if(bounds.clippedX2<bounds.clippedX1||bounds.y2<bounds.y1) continue;
    const shadeMap=entry.fullbright?0:colormapForLightScale((entry.light||160)+32+(renderExtraLight*16),bounds.xscale||Math.trunc(scale*65536));
    const clip=spriteClipFor(bounds,entry.z,entry.z+entry.h);
    for(let screenX=bounds.clippedX1;screenX<=bounds.clippedX2;screenX++){
      const rows=maskedPostRows(bounds.top,scale,spr.h,clip.topAt(screenX),clip.bottomAt(screenX));
      if(!rows) continue;
      const sxx=Math.max(0,Math.min(spr.w-1,((bounds.startfrac+(bounds.xiscale*(screenX-bounds.clippedX1)))>>16)));
      for(let screenY=Math.max(bounds.y1,rows.yl);screenY<=Math.min(bounds.y2,rows.yh);screenY++){
        if(entry.f>=zbuf[screenY*W+screenX]) continue;
        const syy=Math.max(0,Math.min(spr.h-1,((screenY-bounds.top)/scale)|0));
        const c=sampleSprite(entry.sprKey,sxx,syy);
        if(!c) continue;
        ctx.fillStyle=entry.shadow?'rgba(32,32,32,.42)':colorCss(c,shadeMap);
        detailRect(screenX,screenY,1,1);
        zbuf[screenY*W+screenX]=entry.f;
      }
    }
  }
  projectedProjectiles.sort((a,b)=>b.f-a.f);
  for(const p of projectedProjectiles){
      const y=horizon-((p.z-viewz)/p.f)*focal;
      const r=Math.max(3,Math.min(18,140/p.f));
      const xi=p.screenX|0, yi=y|0;
      if(xi>=0&&xi<W&&yi>=0&&yi<viewH){
        const clip=spriteClipFor({clippedX1:xi,clippedX2:xi,scale:(W/2)*65536/Math.max(1,p.f),gx:p.x,gy:p.y},p.z||0,(p.z||0)+(p.h||8));
        if(yi<=clip.topAt(xi)||yi>=clip.bottomAt(xi)||p.f>=zbuf[yi*W+xi]) continue;
      }
      ctx.beginPath();
      ctx.fillStyle=p.color||'#ff8a2a';
      ctx.arc(p.screenX,y,r,0,Math.PI*2);
      ctx.fill();
      ctx.fillStyle=p.core||'#ffe06a';
      ctx.beginPath();
      ctx.arc(p.screenX,y,Math.max(1,r*.45),0,Math.PI*2);
      ctx.fill();
  }
  function drawWeaponSprite(key,left,top,scale,shadeMap=0){
    const spr=sprites[key], dw=spr.w*scale, dh=spr.h*scale;
    const weaponBob=hud.health<=0?0:(replayViewZ!==null?Math.max(-8,Math.min(8,replayViewZ-((sec.fh||0)+41))):manualBob);
    const weaponBobPhase=replayViewZ!==null?frameNow/95:manualBobPhase;
    const weaponBobX=Math.cos(weaponBobPhase)*Math.abs(weaponBob)*.85;
    const weaponBobY=Math.sin(weaponBobPhase)*Math.abs(weaponBob)*.65;
    left+=weaponBobX; top+=weaponBobY;
    for(let yy=0;yy<dh;yy++){
      const syy=(yy/scale)|0, screenY=(top+yy)|0;
      if(screenY<0||screenY>=H) continue;
      for(let xx=0;xx<dw;xx++){
        const screenX=(left+xx)|0;
        if(screenX<0||screenX>=W) continue;
        const c=sampleSprite(key,(xx/scale)|0,syy);
        if(!c) continue;
        ctx.fillStyle=colorCss(c,shadeMap);
        detailRect(screenX,screenY,1,1);
      }
    }
  }
  if((hud.health>0||deathWeaponDropping)&&currentWeapon&&sprites[currentWeapon]){
    const spr=sprites[currentWeapon], scale=3;
    const left=W/2-(spr.left||0)*scale, top=H-((spr.h-(spr.top||0))*scale)-20+(hud.health<=0?deathWeaponLower*scale:0);
    const weaponShade=colormapForLightScale((sec.light||160)+32+(renderExtraLight*16),64*65536);
    drawWeaponSprite(currentWeapon,left,top,scale,weaponShade);
  }
  if(hud.health>0&&activeFlash&&frameNow<activeFlashUntil&&sprites[activeFlash]){
    const spr=sprites[activeFlash], scale=3;
    const left=W/2-(spr.left||0)*scale, top=H-((spr.h-(spr.top||0))*scale)-20;
    drawWeaponSprite(activeFlash,left,top,scale,0);
  }
  drawViewSizeBorder();
  drawStatus();
  drawMenuOverlay();
  drawFlashes(frameNow);
  if(hud.health<=0){
    const a=Math.min(.55,.18+(deathFlash/32)*.34);
    ctx.fillStyle=`rgba(160,0,0,${a})`;
    ctx.fillRect(0,0,W,H-64);
  }
  requestAnimationFrame(draw);
}
draw();
</script>|}
    width height width height (Printf.sprintf "%S" (String.uppercase_ascii map_name))
    vertices lines render_lines sectors bsp_nodes subsectors
    flats textures palette colormaps fine_sines tan_to_angles fine_tangents
    doom_randoms (Printf.sprintf "%S" sky_texture) actors teleport_dests sprites
    weapon hud replay sounds player_x player_y player_angle current_sector shareware_mode

let side_for_line level (line : Doomport.Level.line) =
  let side_index, _ = line.Doomport.Level.sidenum in
  if side_index < 0 || side_index >= Array.length level.Doomport.Level.sides
  then None
  else
    let side = level.sides.(side_index) in
    Some side

let clean_texture_name name =
  let name = String.uppercase_ascii name in
  if name = "" || name = "-" then "" else name

let json_string s = Printf.sprintf "%S" s

let palette_json (palette : Doomport.Gfx.rgb array) =
  palette |> Array.to_list
  |> List.map (fun (c : Doomport.Gfx.rgb) ->
         Printf.sprintf "[%d,%d,%d]" c.r c.g c.b)
  |> String.concat ","

let colormaps_json colormaps =
  colormaps |> Array.to_list
  |> List.map (fun map ->
         map |> Array.to_list |> List.map string_of_int |> String.concat ","
         |> Printf.sprintf "[%s]")
  |> String.concat ","

let int_array_json values =
  values |> Array.to_list |> List.map string_of_int |> String.concat ","
  |> Printf.sprintf "[%s]"

let texture_rgb_json palette (texture : Doomport.Gfx.texture) =
  let pixels =
    Array.to_list texture.indexes
    |> List.map (function
         | None -> "-1"
         | Some index ->
             let c : Doomport.Gfx.rgb = palette.(index land 0xff) in
             string_of_int ((c.r lsl 16) lor (c.g lsl 8) lor c.b))
    |> String.concat ","
  in
  let indexes =
    Array.to_list texture.indexes
    |> List.map (function None -> "-1" | Some index -> string_of_int index)
    |> String.concat ","
  in
  Printf.sprintf "{w:%d,h:%d,p:[%s],i:[%s]}" texture.width texture.height
    pixels indexes

let flat_rgb_json palette (flat : Doomport.Gfx.flat) =
  let pixels =
    Array.init (Bytes.length flat.indexes) (fun i ->
        let c : Doomport.Gfx.rgb =
          palette.(Char.code (Bytes.get flat.indexes i) land 0xff)
        in
        string_of_int ((c.r lsl 16) lor (c.g lsl 8) lor c.b))
    |> Array.to_list |> String.concat ","
  in
  let indexes =
    Array.init (Bytes.length flat.indexes) (fun i ->
        string_of_int (Char.code (Bytes.get flat.indexes i) land 0xff))
    |> Array.to_list |> String.concat ","
  in
  Printf.sprintf "{w:64,h:64,p:[%s],i:[%s]}" pixels indexes

let sprite_rgb_json palette (patch : Doomport.Gfx.rgba_patch) =
  let pixels =
    Array.to_list patch.indexes
    |> List.map (function
         | None -> "-1"
         | Some index ->
             let c : Doomport.Gfx.rgb = palette.(index land 0xff) in
             string_of_int ((c.r lsl 16) lor (c.g lsl 8) lor c.b))
    |> String.concat ","
  in
  let indexes =
    Array.to_list patch.indexes
    |> List.map (function None -> "-1" | Some index -> string_of_int index)
    |> String.concat ","
  in
  Printf.sprintf "{w:%d,h:%d,left:%d,top:%d,p:[%s],i:[%s]}" patch.width
    patch.height patch.leftoffset patch.topoffset pixels indexes

let record_sprite_key used_sprites sprite frame rotation =
  let key = Printf.sprintf "%s:%d:%d" sprite frame rotation in
  Option.iter
    (fun used_sprites -> Hashtbl.replace used_sprites key (sprite, frame, rotation))
    used_sprites;
  key

let actor_state_json ?used_sprites level player_index player_angle =
  let viewer =
    if player_index >= 0 && player_index < Array.length level.Doomport.Level.setup.mobjs
    then Some level.Doomport.Level.setup.mobjs.(player_index)
    else None
  in
  level.Doomport.Level.setup.mobjs
  |> Array.to_list
  |> List.filter_map (fun (thing : Doomport.Level.mobj) ->
         if thing.index = player_index || thing.flags land 8 <> 0 then None
         else
           let rotation =
             match viewer with
             | Some viewer -> sprite_rotation_for_viewer viewer thing
             | None -> sprite_rotation player_angle thing.angle
           in
           let key =
             record_sprite_key used_sprites thing.sprite thing.frame rotation
           in
           Some
             (Printf.sprintf
                "{id:%d,x:%d,y:%d,z:%d,h:%d,r:%d,sector:%d,angle:%d,dead:%s,health:%d,reactiontime:%d,shootable:%s,solid:%s,special:%s,ambush:%s,shadow:%s,noblood:%s,fullbright:%s,base:%s,sprite:%s,frame:%d,spr:%s}"
                thing.index
                (thing.x / Doomport.Fixed.fracunit)
                (thing.y / Doomport.Fixed.fracunit)
                (thing.z / Doomport.Fixed.fracunit)
                (thing.height / Doomport.Fixed.fracunit)
                (thing.info.radius / Doomport.Fixed.fracunit)
                thing.sector
                thing.angle
                (if thing.removed || thing.health <= 0 then "true" else "false")
                thing.health
                thing.info.reactiontime
                (if thing.flags land Doomport.Level.mf_shootable <> 0 then "true"
                 else "false")
                (if thing.flags land Doomport.Level.mf_solid <> 0 then "true"
                 else "false")
                (if thing.flags land Doomport.Mobj_info.mf_special <> 0 then "true"
                 else "false")
                (if thing.flags land Doomport.Level.mf_ambush <> 0 then "true"
                 else "false")
                (if thing.flags land Doomport.Level.mf_shadow <> 0 then "true"
                 else "false")
                (if thing.flags land Doomport.Level.mf_noblood <> 0 then "true"
                 else "false")
                (if thing.frame land 0x8000 <> 0 then "true" else "false")
                (json_string thing.info.spawnstate_sprite)
                (json_string thing.sprite) thing.frame
                (json_string key)))
  |> String.concat ","

let replay_frame_json ?used_sprites level =
  let player =
    match level.Doomport.Level.setup.players.(0) with
    | Some player -> player
    | None -> failwith "missing player state"
  in
  let ammo =
    let ammo_type = Doomport.Level.weapon_ammo.(player.readyweapon) in
    if ammo_type >= Array.length player.ammo then -1 else player.ammo.(ammo_type)
  in
  let mobj = level.setup.mobjs.(player.mobj_index) in
  let flash =
    let psp = player.psprites.(Doomport.Level.ps_flash) in
    if psp.ps_state = 0 || psp.ps_sprite = "SPR_NULL" then ""
    else record_sprite_key used_sprites psp.ps_sprite psp.ps_frame 0
  in
  Printf.sprintf
    "{gametic:%d,x:%d,y:%d,angle:%d,viewz:%d,health:%d,armor:%d,ammo:%d,extralight:%d,fixedcolormap:%d,message:%s,flash:%s,actors:[%s]}"
    level.setup.gametic
    (mobj.x / Doomport.Fixed.fracunit)
    (mobj.y / Doomport.Fixed.fracunit)
    mobj.angle
    (player.viewz / Doomport.Fixed.fracunit)
    player.health player.armorpoints ammo player.extralight player.fixedcolormap
    (json_string (Option.value ~default:"" player.message))
    (json_string flash)
    (actor_state_json ?used_sprites level player.mobj_index mobj.angle)

let replay_json ?used_sprites wad map_name =
  let spawn_options = spawn_options_for_map_name map_name in
  let level = Doomport.Level.load_by_name ~spawn_options wad map_name in
  let frames = ref [] in
  for tic = 0 to 69 do
    (match level.setup.players.(0) with
    | None -> ()
    | Some player ->
        let mask =
          if tic < 28 then Doomport.Input.key_forward lor Doomport.Input.key_run
          else if tic < 44 then Doomport.Input.key_turn_right
          else if tic < 62 then Doomport.Input.key_forward
          else 0
        in
        let command = Doomport.Input.command_from_mask mask in
        player.cmd_forwardmove <- command.forwardmove;
        player.cmd_sidemove <- command.sidemove;
        player.cmd_angleturn <- command.angleturn;
        player.cmd_buttons <- command.buttons);
    Doomport.Level.run_thinkers level;
    frames := replay_frame_json ?used_sprites level :: !frames
  done;
  "[" ^ String.concat "," (List.rev !frames) ^ "]"

let sfx_json wad =
  let one name =
    try
      let sample = Doomport.Sound.load_sfx wad name in
      let data =
        let values = ref [] in
        for i = sample.sample_count - 1 downto 0 do
          values := string_of_int (Char.code (Bytes.get sample.data i)) :: !values
        done;
        String.concat "," !values
      in
      Some (Printf.sprintf "%s:{rate:%d,data:[%s]}" name sample.sample_rate data)
    with Doomport.Doom_error.Doom_error _ -> None
  in
  [
    "pistol";
    "shotgn";
    "dshtgn";
    "rlaunc";
    "plasma";
    "bfg";
    "sawful";
    "firsht";
    "itemup";
    "getpow";
    "wpnup";
    "doropn";
    "dorcls";
    "oof";
    "plpain";
    "pldeth";
    "podth1";
    "bgdth1";
    "sgtdth";
    "barexp";
    "flamst";
    "flame";
    "popain";
    "dmpain";
  ]
  |> List.filter_map one |> String.concat "," |> Printf.sprintf "{%s}"

let sky_texture_for_map_name map_name =
  let name = String.uppercase_ascii map_name in
  let int_of_digit c = Char.code c - Char.code '0' in
  if uppercase_starts_with name "MAP" && String.length name >= 5 then
    let map = (int_of_digit name.[3] * 10) + int_of_digit name.[4] in
    if map < 12 then "SKY1" else if map < 21 then "SKY2" else "SKY3"
  else if String.length name >= 4 && name.[0] = 'E' && name.[2] = 'M' then
    match int_of_digit name.[1] with
    | 1 -> "SKY1"
    | 2 -> "SKY2"
    | 3 -> "SKY3"
    | 4 -> "SKY4"
    | _ -> "SKY1"
  else "SKY1"

let switch_texture_pairs =
  [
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
  ]

let include_switch_counterpart_textures used_textures =
  List.iter
    (fun (a, b) ->
      if Hashtbl.mem used_textures a then Hashtbl.replace used_textures b ();
      if Hashtbl.mem used_textures b then Hashtbl.replace used_textures a ())
    switch_texture_pairs

let flat_animation_sequences =
  [
    [ "NUKAGE1"; "NUKAGE2"; "NUKAGE3" ];
    [ "FWATER1"; "FWATER2"; "FWATER3"; "FWATER4" ];
    [ "SWATER1"; "SWATER2"; "SWATER3"; "SWATER4" ];
    [ "LAVA1"; "LAVA2"; "LAVA3"; "LAVA4" ];
    [ "BLOOD1"; "BLOOD2"; "BLOOD3" ];
    [ "RROCK05"; "RROCK06"; "RROCK07"; "RROCK08" ];
    [ "SLIME01"; "SLIME02"; "SLIME03"; "SLIME04" ];
    [ "SLIME05"; "SLIME06"; "SLIME07"; "SLIME08" ];
    [ "SLIME09"; "SLIME10"; "SLIME11"; "SLIME12" ];
  ]

let texture_animation_sequences =
  [
    [ "BLODGR1"; "BLODGR2"; "BLODGR3"; "BLODGR4" ];
    [ "SLADRIP1"; "SLADRIP2"; "SLADRIP3" ];
    [ "BLODRIP1"; "BLODRIP2"; "BLODRIP3"; "BLODRIP4" ];
    [ "FIREWALA"; "FIREWALB"; "FIREWALL" ];
    [ "GSTFONT1"; "GSTFONT2"; "GSTFONT3" ];
    [ "FIRELAV3"; "FIRELAVA" ];
    [ "FIREMAG1"; "FIREMAG2"; "FIREMAG3" ];
    [ "FIREBLU1"; "FIREBLU2" ];
    [ "ROCKRED1"; "ROCKRED2"; "ROCKRED3" ];
    [ "BFALL1"; "BFALL2"; "BFALL3"; "BFALL4" ];
    [ "SFALL1"; "SFALL2"; "SFALL3"; "SFALL4" ];
    [ "WFALL1"; "WFALL2"; "WFALL3"; "WFALL4" ];
    [ "DBRAIN1"; "DBRAIN2"; "DBRAIN3"; "DBRAIN4" ];
  ]

let include_animation_sequence_names used sequences =
  List.iter
    (fun sequence ->
      if List.exists (Hashtbl.mem used) sequence then
        List.iter (fun name -> Hashtbl.replace used name ()) sequence)
    sequences

let export_html wad_path map_name output =
  let wad = Doomport.Wad.init_file wad_path in
  let assets = create_assets wad in
  let spawn_options = spawn_options_for_map_name map_name in
  let level = Doomport.Level.load_by_name ~spawn_options wad map_name in
  let vertices =
    level.vertexes
    |> Array.to_list
    |> List.map (fun (v : Doomport.Level.vertex) ->
           Printf.sprintf "[%d,%d]" (v.x / Doomport.Fixed.fracunit)
             (v.y / Doomport.Fixed.fracunit))
    |> String.concat ","
  in
  let used_flats = Hashtbl.create 64 in
  let has_sky = ref false in
  let sky_texture = sky_texture_for_map_name map_name in
  let sectors =
    level.sectors
    |> Array.to_list
    |> List.map (fun (s : Doomport.Level.sector) ->
           let floor = clean_texture_name s.floorpic in
           let ceil = clean_texture_name s.ceilingpic in
           if floor <> "" && floor <> "F_SKY1" then Hashtbl.replace used_flats floor ();
           if ceil = "F_SKY1" then has_sky := true;
           if ceil <> "" && ceil <> "F_SKY1" then Hashtbl.replace used_flats ceil ();
           Printf.sprintf
             "{floor:%s,ceil:%s,light:%d,special:%d,tag:%d,fh:%d,ch:%d}"
             (json_string floor) (json_string ceil) s.lightlevel s.special s.tag
             (s.floorheight / Doomport.Fixed.fracunit)
             (s.ceilingheight / Doomport.Fixed.fracunit))
    |> String.concat ","
  in
  let bsp_nodes =
    level.nodes
    |> Array.to_list
    |> List.map (fun (n : Doomport.Level.node) ->
           let child0, child1 = n.children in
           let bbox side index =
             n.bbox.(side).(index) / Doomport.Fixed.fracunit
           in
           Printf.sprintf
             "{x:%d,y:%d,dx:%d,dy:%d,c0:%d,c1:%d,bbox:[[ %d,%d,%d,%d ],[ %d,%d,%d,%d ]]}"
             n.x n.y n.dx n.dy child0 child1 (bbox 0 0) (bbox 0 1)
             (bbox 0 2) (bbox 0 3) (bbox 1 0) (bbox 1 1) (bbox 1 2)
             (bbox 1 3))
    |> String.concat ","
  in
  let subsectors =
    level.subsectors
    |> Array.to_list
    |> List.map (fun (ss : Doomport.Level.subsector) ->
           Printf.sprintf "{sector:%d,first:%d,count:%d}"
             (Option.value ss.sector ~default:(-1))
             ss.firstline ss.numlines)
    |> String.concat ","
  in
  let lines =
    let used_textures = Hashtbl.create 64 in
    level.lines
    |> Array.to_list |> List.mapi (fun line_index (l : Doomport.Level.line) ->
           let mid, top, bot, xo, yo =
             match side_for_line level l with
             | None -> ("", "", "", 0, 0)
             | Some side ->
                 let mid = clean_texture_name side.midtexture in
                 let top = clean_texture_name side.toptexture in
                 let bot = clean_texture_name side.bottomtexture in
                 List.iter
                   (fun name ->
                     if name <> "" then Hashtbl.replace used_textures name ())
                   [ mid; top; bot ];
                 ( mid,
                   top,
                   bot,
                   side.textureoffset / Doomport.Fixed.fracunit,
                   side.rowoffset / Doomport.Fixed.fracunit )
           in
           let opening = Doomport.Level.line_opening level.sectors l in
           let render_passable =
             match l.backsector with
             | None -> false
             | Some _ ->
                 not
                   (opening.opentop <= opening.openbottom)
           in
           let player_passable =
             opening.openrange >= 56 * Doomport.Fixed.fracunit
             && l.flags land Doomport.Map_data.ml_blocking = 0
           in
           let monster_passable =
             player_passable
             && l.flags land Doomport.Map_data.ml_blockmonsters = 0
           in
           let sector_height index get =
             match index with
             | None -> 0
             | Some index -> get level.sectors.(index) / Doomport.Fixed.fracunit
           in
           let ff = sector_height l.frontsector (fun s -> s.floorheight) in
           let fc = sector_height l.frontsector (fun s -> s.ceilingheight) in
           let bf = sector_height l.backsector (fun s -> s.floorheight) in
           let bc = sector_height l.backsector (fun s -> s.ceilingheight) in
           let light =
             match l.frontsector with
             | None -> 160
             | Some index -> level.sectors.(index).lightlevel
           in
           let fs = Option.value l.frontsector ~default:(-1) in
           let bs = Option.value l.backsector ~default:(-1) in
           let len =
             int_of_float
               (sqrt
                  (float_of_int
                     (((l.dx / Doomport.Fixed.fracunit)
                       * (l.dx / Doomport.Fixed.fracunit))
                     + ((l.dy / Doomport.Fixed.fracunit)
                       * (l.dy / Doomport.Fixed.fracunit)))))
           in
           Printf.sprintf
             "{li:%d,v1:%d,v2:%d,back:%s,renderPassable:%s,passable:%s,playerPassable:%s,monsterPassable:%s,open:false,mapped:%s,special:%d,tag:%d,fs:%d,bs:%d,flags:%d,len:%d,tex:%s,mid:%s,top:%s,bot:%s,xo:%d,yo:%d,ff:%d,fc:%d,bf:%d,bc:%d,light:%d}"
             line_index l.v1 l.v2
             (match l.backsector with None -> "false" | Some _ -> "true")
             (if render_passable then "true" else "false")
             (if player_passable then "true" else "false")
             (if player_passable then "true" else "false")
             (if monster_passable then "true" else "false")
             (if l.flags land Doomport.Map_data.ml_mapped <> 0 then "true"
              else "false")
             l.special l.tag fs bs l.flags len
             (json_string
                (if mid <> "" then mid else if bot <> "" then bot else top))
             (json_string mid) (json_string top) (json_string bot) xo yo ff fc
             bf bc light)
    |> String.concat ",",
    used_textures
  in
  let lines, used_textures = lines in
  let render_lines =
    let side_by_index index =
      if index < 0 || index >= Array.length level.Doomport.Level.sides then
        failwith (Printf.sprintf "seg references invalid side %d" index)
      else level.sides.(index)
    in
    let sector_height index get =
      match index with
      | None -> 0
      | Some index -> get level.sectors.(index) / Doomport.Fixed.fracunit
    in
    let seg_opening (seg : Doomport.Level.seg) =
      match seg.backsector with
      | None ->
          { Doomport.Level.opentop = 0; openbottom = 0; openrange = 0; lowfloor = 0 }
      | Some back ->
          let front = level.sectors.(seg.frontsector) in
          let back = level.sectors.(back) in
          let opentop = min front.ceilingheight back.ceilingheight in
          let openbottom, lowfloor =
            if front.floorheight > back.floorheight then
              (front.floorheight, back.floorheight)
            else (back.floorheight, front.floorheight)
          in
          { Doomport.Level.opentop; openbottom; openrange = opentop - openbottom; lowfloor }
    in
    level.segs
    |> Array.to_list
    |> List.map (fun (seg : Doomport.Level.seg) ->
           let line = level.lines.(seg.linedef) in
           let side = side_by_index seg.sidedef in
           let mid = clean_texture_name side.midtexture in
           let top = clean_texture_name side.toptexture in
           let bot = clean_texture_name side.bottomtexture in
           List.iter
             (fun name -> if name <> "" then Hashtbl.replace used_textures name ())
             [ mid; top; bot ];
           let opening = seg_opening seg in
           let render_passable =
             match seg.backsector with
             | None -> false
             | Some _ ->
                 not
                   (opening.opentop <= opening.openbottom)
           in
           let player_passable =
             opening.openrange >= 56 * Doomport.Fixed.fracunit
             && line.flags land Doomport.Map_data.ml_blocking = 0
           in
           let monster_passable =
             player_passable
             && line.flags land Doomport.Map_data.ml_blockmonsters = 0
           in
           let ff = sector_height (Some seg.frontsector) (fun s -> s.floorheight) in
           let fc =
             sector_height (Some seg.frontsector) (fun s -> s.ceilingheight)
           in
           let bf = sector_height seg.backsector (fun s -> s.floorheight) in
           let bc = sector_height seg.backsector (fun s -> s.ceilingheight) in
           let light = level.sectors.(seg.frontsector).lightlevel in
           let fs = seg.frontsector in
           let bs = Option.value seg.backsector ~default:(-1) in
           let v1 = level.vertexes.(seg.v1) in
           let v2 = level.vertexes.(seg.v2) in
           let dx = (v2.x - v1.x) / Doomport.Fixed.fracunit in
           let dy = (v2.y - v1.y) / Doomport.Fixed.fracunit in
           let len =
             int_of_float
               (sqrt (float_of_int ((dx * dx) + (dy * dy))))
           in
           let xo =
             (side.textureoffset + seg.offset) / Doomport.Fixed.fracunit
           in
           let yo = side.rowoffset / Doomport.Fixed.fracunit in
           Printf.sprintf
             "{li:%d,v1:%d,v2:%d,angle:%d,back:%s,renderPassable:%s,passable:%s,playerPassable:%s,monsterPassable:%s,open:false,special:%d,tag:%d,fs:%d,bs:%d,flags:%d,len:%d,tex:%s,mid:%s,top:%s,bot:%s,xo:%d,yo:%d,ff:%d,fc:%d,bf:%d,bc:%d,light:%d}"
             seg.linedef seg.v1 seg.v2
             seg.angle
             (match seg.backsector with None -> "false" | Some _ -> "true")
             (if render_passable then "true" else "false")
             (if player_passable then "true" else "false")
             (if player_passable then "true" else "false")
             (if monster_passable then "true" else "false")
             line.special line.tag fs bs line.flags len
             (json_string
                (if mid <> "" then mid else if bot <> "" then bot else top))
             (json_string mid) (json_string top) (json_string bot) xo yo ff fc
             bf bc light)
    |> String.concat ","
  in
  if !has_sky then Hashtbl.replace used_textures sky_texture ();
  include_switch_counterpart_textures used_textures;
  include_animation_sequence_names used_flats flat_animation_sequences;
  include_animation_sequence_names used_textures texture_animation_sequences;
  let flats =
    Hashtbl.to_seq_keys used_flats
    |> Seq.filter_map (fun name ->
           match Doomport.Gfx.load_flat wad assets.palette name with
           | None -> None
           | Some flat ->
               Some
                 (Printf.sprintf "%s:%s" (json_string name)
                    (flat_rgb_json assets.palette flat)))
    |> List.of_seq |> String.concat ","
  in
  let textures =
    Hashtbl.to_seq_keys used_textures
    |> Seq.filter_map (fun name ->
           match Doomport.Gfx.texture_for_name assets.textures name with
           | None -> None
           | Some texture ->
               Some
                 (Printf.sprintf "%s:%s" (json_string name)
                    (texture_rgb_json assets.palette texture)))
    |> List.of_seq |> String.concat ","
  in
  let player_x, player_y, player_angle, current_sector =
    match level.setup.players.(0) with
    | None -> (0, 0, 0, 0)
    | Some player ->
        let mobj = level.setup.mobjs.(player.mobj_index) in
        let sector =
          let subsector =
            Doomport.Level.point_in_subsector level.nodes level.subsectors mobj.x
              mobj.y
          in
          match level.subsectors.(subsector).sector with
          | Some sector -> sector
          | None -> mobj.sector
        in
        ( mobj.x / Doomport.Fixed.fracunit,
          mobj.y / Doomport.Fixed.fracunit,
          mobj.angle,
          sector )
  in
  let replay_used_sprites = Hashtbl.create 64 in
  let replay = replay_json ~used_sprites:replay_used_sprites wad map_name in
  let teleport_dests =
    level.setup.mobjs
    |> Array.to_list
    |> List.filter_map (fun (thing : Doomport.Level.mobj) ->
           if (not thing.removed) && thing.info.name = "MT_TELEPORTMAN" then
             Some
               (Printf.sprintf "{x:%d,y:%d,angle:%d,sector:%d,tag:%d}"
                  (thing.x / Doomport.Fixed.fracunit)
                  (thing.y / Doomport.Fixed.fracunit)
                  thing.angle thing.sector level.sectors.(thing.sector).tag)
           else None)
    |> String.concat ","
  in
  let actors, sprites, weapon =
    let used_sprites = Hashtbl.create 64 in
    let player_index =
      match level.setup.players.(0) with
      | None -> -1
      | Some player -> player.mobj_index
    in
    let viewer =
      if player_index >= 0 && player_index < Array.length level.setup.mobjs then
        Some level.setup.mobjs.(player_index)
      else None
    in
    let actor_json =
      level.setup.mobjs
      |> Array.to_list
      |> List.filter_map (fun (thing : Doomport.Level.mobj) ->
             if thing.removed || thing.index = player_index || thing.flags land 8 <> 0
             then None
             else
               let rotation =
                 match viewer with
                 | Some viewer -> sprite_rotation_for_viewer viewer thing
                 | None -> sprite_rotation player_angle thing.angle
               in
               let key =
                 record_sprite_key (Some used_sprites) thing.sprite thing.frame
                   rotation
               in
               Some
                 (Printf.sprintf
                    "{id:%d,x:%d,y:%d,z:%d,h:%d,r:%d,sector:%d,angle:%d,health:%d,reactiontime:%d,shootable:%s,solid:%s,special:%s,ambush:%s,shadow:%s,noblood:%s,fullbright:%s,base:%s,sprite:%s,frame:%d,spr:%s}"
                    thing.index
                    (thing.x / Doomport.Fixed.fracunit)
                    (thing.y / Doomport.Fixed.fracunit)
                    (thing.z / Doomport.Fixed.fracunit)
                    (thing.height / Doomport.Fixed.fracunit)
                    (thing.info.radius / Doomport.Fixed.fracunit)
                    thing.sector
                    thing.angle
                    thing.health
                    thing.info.reactiontime
                    (if thing.flags land Doomport.Level.mf_shootable <> 0 then
                       "true"
                     else "false")
                    (if thing.flags land Doomport.Level.mf_solid <> 0 then "true"
                     else "false")
                    (if thing.flags land Doomport.Mobj_info.mf_special <> 0 then
                       "true"
                    else "false")
                    (if thing.flags land Doomport.Level.mf_ambush <> 0 then "true"
                     else "false")
                    (if thing.flags land Doomport.Level.mf_shadow <> 0 then "true"
                     else "false")
                    (if thing.flags land Doomport.Level.mf_noblood <> 0 then "true"
                     else "false")
                    (if thing.frame land 0x8000 <> 0 then "true" else "false")
                    (json_string thing.info.spawnstate_sprite)
                    (json_string thing.sprite) thing.frame
                    (json_string key)))
      |> String.concat ","
    in
    level.setup.mobjs
    |> Array.iter (fun (thing : Doomport.Level.mobj) ->
           if
             (not thing.removed)
             && thing.index <> player_index
             && thing.flags land 8 = 0
             && thing.flags land Doomport.Mobj_info.mf_special = 0
           then
             for rotation = 1 to 8 do
               ignore
                 (record_sprite_key (Some used_sprites) thing.sprite thing.frame
                    rotation)
             done);
    let weapon_key =
      match level.setup.players.(0) with
      | None -> ""
      | Some player ->
          let psp = player.psprites.(Doomport.Level.ps_weapon) in
          if psp.ps_sprite = "SPR_NULL" then ""
          else
            let key =
              record_sprite_key (Some used_sprites) psp.ps_sprite psp.ps_frame 0
            in
            key
    in
    Hashtbl.iter
      (fun key value -> Hashtbl.replace used_sprites key value)
      replay_used_sprites;
    List.iter
      (fun (sprite, frame) ->
        ignore (record_sprite_key (Some used_sprites) sprite frame 0))
      [
        ("SPR_PISG", 0);
        ("SPR_SHTG", 0);
        ("SPR_CHGG", 0);
        ("SPR_MISG", 0);
        ("SPR_PLSG", 0);
        ("SPR_BFGG", 0);
        ("SPR_SAWG", 2);
        ("SPR_PUNG", 0);
        ("SPR_SHT2", 0);
        ("SPR_PISF", 0);
        ("SPR_SHTF", 0);
        ("SPR_SHTF", 1);
        ("SPR_CHGF", 0);
        ("SPR_CHGF", 1);
        ("SPR_MISF", 0);
        ("SPR_MISF", 1);
        ("SPR_MISF", 2);
        ("SPR_MISF", 3);
        ("SPR_PLSF", 0);
        ("SPR_PLSF", 1);
        ("SPR_BFGF", 0);
        ("SPR_BFGF", 1);
        ("SPR_BAL1", 0);
        ("SPR_BAL1", 1);
        ("SPR_BAL1", 2);
        ("SPR_BAL1", 3);
        ("SPR_BAL1", 4);
        ("SPR_BAL2", 0);
        ("SPR_BAL2", 2);
        ("SPR_BAL2", 3);
        ("SPR_BAL2", 4);
        ("SPR_BAL7", 0);
        ("SPR_BAL7", 2);
        ("SPR_BAL7", 3);
        ("SPR_BAL7", 4);
        ("SPR_APLS", 0);
        ("SPR_APBX", 0);
        ("SPR_APBX", 1);
        ("SPR_APBX", 2);
        ("SPR_APBX", 3);
        ("SPR_APBX", 4);
        ("SPR_MANF", 0);
        ("SPR_FATB", 0);
        ("SPR_FBXP", 0);
        ("SPR_FBXP", 1);
        ("SPR_FBXP", 2);
        ("SPR_FIRE", 0);
        ("SPR_FIRE", 1);
        ("SPR_FIRE", 2);
        ("SPR_FIRE", 3);
        ("SPR_FIRE", 4);
        ("SPR_FIRE", 5);
        ("SPR_FIRE", 6);
        ("SPR_FIRE", 7);
        ("SPR_SKUL", 0);
        ("SPR_SKUL", 5);
        ("SPR_SKUL", 6);
        ("SPR_SKUL", 7);
        ("SPR_SKUL", 8);
        ("SPR_SKUL", 9);
        ("SPR_SKUL", 10);
        ("SPR_MISL", 0);
        ("SPR_MISL", 1);
        ("SPR_MISL", 2);
        ("SPR_MISL", 3);
        ("SPR_BLUD", 0);
        ("SPR_BLUD", 1);
        ("SPR_BLUD", 2);
        ("SPR_PLSS", 0);
        ("SPR_PLSS", 1);
        ("SPR_PLSE", 0);
        ("SPR_PLSE", 1);
        ("SPR_PLSE", 2);
        ("SPR_PLSE", 3);
        ("SPR_PLSE", 4);
        ("SPR_BFS1", 0);
        ("SPR_BFS1", 1);
        ("SPR_BFE1", 0);
        ("SPR_BFE1", 1);
        ("SPR_BFE1", 2);
        ("SPR_BFE1", 3);
        ("SPR_BFE1", 4);
        ("SPR_BFE1", 5);
        ("SPR_BFE2", 0);
        ("SPR_BFE2", 1);
        ("SPR_BFE2", 2);
        ("SPR_BFE2", 3);
        ("SPR_BEXP", 0);
        ("SPR_BEXP", 1);
        ("SPR_BEXP", 2);
        ("SPR_BEXP", 3);
        ("SPR_BEXP", 4);
        ("SPR_TFOG", 0);
        ("SPR_TFOG", 1);
        ("SPR_TFOG", 2);
        ("SPR_TFOG", 3);
        ("SPR_TFOG", 4);
        ("SPR_TFOG", 5);
        ("SPR_TFOG", 6);
        ("SPR_TFOG", 7);
        ("SPR_TFOG", 8);
        ("SPR_TFOG", 9);
        ("SPR_FCAN", 0);
        ("SPR_FCAN", 1);
        ("SPR_FCAN", 2);
        ("SPR_ARM1", 0);
        ("SPR_ARM1", 1);
        ("SPR_ARM2", 0);
        ("SPR_ARM2", 1);
        ("SPR_BON1", 0);
        ("SPR_BON1", 1);
        ("SPR_BON1", 2);
        ("SPR_BON1", 3);
        ("SPR_BON2", 0);
        ("SPR_BON2", 1);
        ("SPR_BON2", 2);
        ("SPR_BON2", 3);
        ("SPR_SOUL", 0);
        ("SPR_SOUL", 1);
        ("SPR_SOUL", 2);
        ("SPR_SOUL", 3);
        ("SPR_PINV", 0);
        ("SPR_PINV", 1);
        ("SPR_PINV", 2);
        ("SPR_PINV", 3);
        ("SPR_PINS", 0);
        ("SPR_PINS", 1);
        ("SPR_PINS", 2);
        ("SPR_PINS", 3);
        ("SPR_MEGA", 0);
        ("SPR_MEGA", 1);
        ("SPR_MEGA", 2);
        ("SPR_MEGA", 3);
        ("SPR_PMAP", 0);
        ("SPR_PMAP", 1);
        ("SPR_PMAP", 2);
        ("SPR_PMAP", 3);
        ("SPR_PVIS", 0);
        ("SPR_PVIS", 1);
        ("SPR_GOR1", 0);
        ("SPR_GOR1", 1);
        ("SPR_GOR1", 2);
        ("SPR_POL3", 0);
        ("SPR_POL3", 1);
        ("SPR_TBLU", 0);
        ("SPR_TBLU", 1);
        ("SPR_TBLU", 2);
        ("SPR_TBLU", 3);
        ("SPR_TGRN", 0);
        ("SPR_TGRN", 1);
        ("SPR_TGRN", 2);
        ("SPR_TGRN", 3);
        ("SPR_TRED", 0);
        ("SPR_TRED", 1);
        ("SPR_TRED", 2);
        ("SPR_TRED", 3);
        ("SPR_SMBT", 0);
        ("SPR_SMBT", 1);
        ("SPR_SMBT", 2);
        ("SPR_SMBT", 3);
        ("SPR_PUFF", 0);
        ("SPR_PUFF", 1);
        ("SPR_PUFF", 2);
        ("SPR_PUFF", 3);
        ("SPR_SHT2", 8);
        ("SPR_SHT2", 9);
        ("SPR_POSS", 11);
        ("SPR_SPOS", 11);
        ("SPR_CPOS", 14);
        ("SPR_SSWV", 12);
        ("SPR_TROO", 12);
        ("SPR_SARG", 13);
        ("SPR_HEAD", 11);
        ("SPR_BOSS", 14);
        ("SPR_BOS2", 14);
        ("SPR_SKEL", 16);
        ("SPR_FATT", 19);
        ("SPR_SPID", 18);
        ("SPR_BSPI", 15);
        ("SPR_CYBR", 15);
        ("SPR_PAIN", 10);
        ("SPR_SKUL", 9);
        ("SPR_VILE", 25);
        ("SPR_KEEN", 11);
        ("SPR_POSS", 20);
        ("SPR_SPOS", 20);
        ("SPR_CPOS", 19);
        ("SPR_SSWV", 21);
        ("SPR_TROO", 20);
        ("SPR_POSS", 6);
        ("SPR_SPOS", 6);
        ("SPR_CPOS", 6);
        ("SPR_SSWV", 6);
        ("SPR_TROO", 7);
        ("SPR_SARG", 7);
        ("SPR_HEAD", 4);
        ("SPR_BOSS", 7);
        ("SPR_BOS2", 7);
        ("SPR_SKEL", 11);
        ("SPR_FATT", 9);
        ("SPR_BSPI", 8);
        ("SPR_PAIN", 6);
        ("SPR_VILE", 16);
        ("SPR_KEEN", 5);
        ("SPR_CLIP", 0);
        ("SPR_SHOT", 0);
        ("SPR_MGUN", 0);
      ];
    let sprite_json =
      Hashtbl.to_seq used_sprites
      |> Seq.filter_map (fun (key, (sprite, frame, rotation)) ->
             let patch =
               if rotation = 0 then
                 Doomport.Gfx.load_sprite_patch assets.wad assets.palette sprite frame
               else
                 Doomport.Gfx.load_sprite_patch ~rotation assets.wad assets.palette
                   sprite frame
             in
             match patch with
             | None -> None
             | Some patch ->
                 Some
                   (Printf.sprintf "%s:%s" (json_string key)
                      (sprite_rgb_json assets.palette patch)))
      |> List.of_seq |> String.concat ","
    in
    let status_patch_names =
      [
        "STBAR";
        "STTPRCNT";
        "STFST00";
        "STFST10";
        "STFST20";
        "STFST30";
        "STFST40";
        "STFDEAD0";
        "STKEYS0";
        "STKEYS1";
        "STKEYS2";
        "STKEYS3";
        "STKEYS4";
        "STKEYS5";
      ]
      @ List.init 10 (fun i -> Printf.sprintf "STTNUM%d" i)
    in
    let status_json =
      status_patch_names
      |> List.filter_map (fun name ->
             match load_patch_opt assets name with
             | None -> None
             | Some patch ->
                 Some
                   (Printf.sprintf "%s:%s" (json_string name)
                      (sprite_rgb_json assets.palette patch)))
      |> String.concat ","
    in
    let sprite_json =
      if sprite_json = "" then status_json
      else if status_json = "" then sprite_json
      else sprite_json ^ "," ^ status_json
    in
    ("[" ^ actor_json ^ "]", "{" ^ sprite_json ^ "}", json_string weapon_key)
  in
  let hud =
    let player =
      match level.setup.players.(0) with
      | Some player -> player
      | None -> failwith "missing player state"
    in
    let ammo =
      let ammo_type = Doomport.Level.weapon_ammo.(player.readyweapon) in
      if ammo_type >= Array.length player.ammo then -1 else player.ammo.(ammo_type)
    in
    let ammo_at ammo_type =
      if ammo_type >= 0 && ammo_type < Array.length player.ammo then
        player.ammo.(ammo_type)
      else 0
    in
    let maxammo_at ammo_type =
      if ammo_type >= 0 && ammo_type < Array.length player.maxammo then
        player.maxammo.(ammo_type)
      else 0
    in
    let browser_weapon_id weapon =
      if weapon = Doomport.Level.wp_fist then 1
      else if weapon = Doomport.Level.wp_shotgun then 3
      else if weapon = Doomport.Level.wp_chaingun then 4
      else if weapon = Doomport.Level.wp_missile then 5
      else if weapon = Doomport.Level.wp_plasma then 6
      else if weapon = Doomport.Level.wp_bfg then 7
      else if weapon = Doomport.Level.wp_chainsaw then 8
      else if weapon = Doomport.Level.wp_supershotgun then 9
      else 2
    in
    let owned_weapon_specs =
      [
        (Doomport.Level.wp_fist, 1);
        (Doomport.Level.wp_pistol, 2);
        (Doomport.Level.wp_shotgun, 3);
        (Doomport.Level.wp_chaingun, 4);
        (Doomport.Level.wp_missile, 5);
        (Doomport.Level.wp_plasma, 6);
        (Doomport.Level.wp_bfg, 7);
        (Doomport.Level.wp_chainsaw, 8);
        (Doomport.Level.wp_supershotgun, 9);
      ]
    in
    let owned_weapons =
      owned_weapon_specs
      |> List.filter_map (fun (core_weapon, browser_weapon) ->
             if
               core_weapon >= 0
               && core_weapon < Array.length player.weaponowned
               && player.weaponowned.(core_weapon)
             then Some (string_of_int browser_weapon)
             else None)
      |> function
      | [] -> "2"
      | ids -> String.concat "," ids
    in
    let pain = max 0 (min 4 ((100 - max 0 player.health) / 20)) in
    let face =
      if player.health <= 0 then "STFDEAD0" else Printf.sprintf "STFST%d0" pain
    in
    let key_specs =
      [
        (0, "STKEYS0", 239, 171);
        (3, "STKEYS3", 239, 171);
        (1, "STKEYS1", 239, 181);
        (4, "STKEYS4", 239, 181);
        (2, "STKEYS2", 239, 191);
        (5, "STKEYS5", 239, 191);
      ]
    in
    let keys =
      key_specs
      |> List.filter_map (fun (card, name, x, y) ->
             if player.cards.(card) then
               Some (Printf.sprintf "{name:%s,x:%d,y:%d}" (json_string name) x y)
             else None)
      |> String.concat ","
    in
    let allmap =
      player.powers.(Doomport.Level.pw_allmap) > 0
    in
    Printf.sprintf
      "{health:%d,armor:%d,armortype:%d,ammo:%d,ammoPool:{clip:%d,shell:%d,rocket:%d,cell:%d},maxAmmo:{clip:%d,shell:%d,rocket:%d,cell:%d},backpack:%s,ownedWeapons:[%s],readyWeapon:%d,allmap:%s,face:%s,message:%s,keys:[%s]}"
      player.health player.armorpoints player.armortype ammo
      (ammo_at Doomport.Level.am_clip)
      (ammo_at Doomport.Level.am_shell)
      (ammo_at Doomport.Level.am_misl)
      (ammo_at Doomport.Level.am_cell)
      (maxammo_at Doomport.Level.am_clip)
      (maxammo_at Doomport.Level.am_shell)
      (maxammo_at Doomport.Level.am_misl)
      (maxammo_at Doomport.Level.am_cell)
      (if player.backpack then "true" else "false")
      owned_weapons
      (browser_weapon_id player.readyweapon)
      (if allmap then "true" else "false")
      (json_string face)
      (json_string (Option.value ~default:"" player.message))
      keys
  in
  let sounds = sfx_json wad in
  let palette = "[" ^ palette_json assets.palette ^ "]" in
  let colormaps = "[" ^ colormaps_json (Doomport.Gfx.load_colormaps wad) ^ "]" in
  let fine_sines = int_array_json Doomport.Tables.finesine in
  let tan_to_angles = int_array_json Doomport.Tables.tantoangle in
  let fine_tangents =
    Array.init (Doomport.Tables.fineangles / 2) Doomport.Render_math.fine_tangent
    |> int_array_json
  in
  let doom_randoms = int_array_json Doomport.Random.table in
  let shareware_mode =
    (not (String.starts_with ~prefix:"MAP" (String.uppercase_ascii map_name)))
    && Option.is_none (Doomport.Wad.check_num_for_name wad "E2M1")
  in
  let oc = open_out output in
  output_string oc
    (html map_name ("[" ^ vertices ^ "]") ("[" ^ lines ^ "]")
       ("[" ^ render_lines ^ "]") ("[" ^ sectors ^ "]")
       ("[" ^ bsp_nodes ^ "]") ("[" ^ subsectors ^ "]")
       ("{" ^ flats ^ "}") ("{" ^ textures ^ "}") palette colormaps fine_sines
       tan_to_angles fine_tangents doom_randoms sky_texture actors
       ("[" ^ teleport_dests ^ "]") sprites weapon hud replay sounds player_x
       player_y player_angle current_sector
       (if shareware_mode then "true" else "false"));
  close_out oc;
  Printf.printf "%s: wrote browser GUI %s lines=%d vertexes=%d\n" level.name output
    (Array.length level.lines) (Array.length level.vertexes)

let () =
  match Array.to_list Sys.argv with
  | [ _; "--smoke"; wad; map_name; frames ] -> smoke wad map_name (int_of_string frames)
  | [ _; "--export-html"; wad; map_name; output ] -> export_html wad map_name output
  | _ -> usage ()
