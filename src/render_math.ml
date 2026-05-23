type wall_part = Single_mid | Top | Bottom | Masked_mid

type clipped_seg_angles = { left_angle : int; right_angle : int }

type texture_mapping = {
  viewangletox : int array;
  xtoviewangle : int array;
  clipangle : int;
}

type wall_scale_span = { scale1 : int; scale2 : int; scalestep : int }

type wall_edge_steps = {
  topfrac : int;
  topstep : int;
  bottomfrac : int;
  bottomstep : int;
}

type wall_mid_steps = {
  pixhigh : (int * int) option;
  pixlow : (int * int) option;
}

type wall_screen_rows = { yl : int; yh : int }

type wall_column_clip = {
  rows : wall_screen_rows;
  ceiling_span : wall_screen_rows option;
  floor_span : wall_screen_rows option;
}

type sprite_projection = {
  tx : int;
  tz : int;
  xscale : int;
  x1 : int;
  x2 : int;
  clipped_x1 : int;
  clipped_x2 : int;
  texturemid : int;
  startfrac : int;
  xiscale : int;
}

type plane_sample = {
  xfrac : int;
  yfrac : int;
  xstep : int;
  ystep : int;
  distance : int;
}

let angle_max = 0x100000000
let ang180 = 0x80000000
let clipangle = 0x20000000
let heightbits = 12
let heightunit = 1 lsl heightbits
let sprite_minz = Fixed.fracunit * 4

let uint32 angle = angle land 0xffffffff

let angle_sub a b = uint32 (a - b)

let signed_angle_diff a b =
  let diff = angle_sub a b in
  if diff >= ang180 then diff - angle_max else diff

let doom_clip_seg_angles ~viewangle ~angle1 ~angle2 =
  let span = angle_sub angle1 angle2 in
  if span >= ang180 then None
  else
    let left_angle = ref (signed_angle_diff angle1 viewangle) in
    let right_angle = ref (signed_angle_diff angle2 viewangle) in
    let tspan = !left_angle + clipangle in
    if tspan > 2 * clipangle then (
      let tspan = tspan - (2 * clipangle) in
      if tspan >= span then None
      else (
        left_angle := clipangle;
        let tspan = clipangle - !right_angle in
        if tspan > 2 * clipangle then (
          let tspan = tspan - (2 * clipangle) in
          if tspan >= span then None
          else (
            right_angle := -clipangle;
            Some { left_angle = !left_angle; right_angle = !right_angle }))
        else Some { left_angle = !left_angle; right_angle = !right_angle }))
    else
      let tspan = clipangle - !right_angle in
      if tspan > 2 * clipangle then (
        let tspan = tspan - (2 * clipangle) in
        if tspan >= span then None
        else (
          right_angle := -clipangle;
          Some { left_angle = !left_angle; right_angle = !right_angle }))
      else Some { left_angle = !left_angle; right_angle = !right_angle }

let doom_screen_x_for_relative_angle ~width angle =
  let center = float_of_int width /. 2.0 in
  let radians = float_of_int angle *. 2.0 *. Float.pi /. float_of_int angle_max in
  int_of_float (floor (center +. (tan radians *. center)))

let doom_point_to_dist ~viewx ~viewy x y =
  let dx = ref (abs (x - viewx)) in
  let dy = ref (abs (y - viewy)) in
  if !dy > !dx then (
    let temp = !dx in
    dx := !dy;
    dy := temp);
  if !dx = 0 then 0
  else
    let angle =
      (Tables.tantoangle.(Fixed.div !dy !dx lsr Tables.dbits) + Tables.ang90)
      lsr Tables.angletofine_shift
    in
    Fixed.div !dx Tables.finesine.(angle)

let doom_wall_distance ~viewx ~viewy ~rw_normalangle ~rw_angle1 x y =
  let offsetangle = min Tables.ang90 (abs (rw_normalangle - rw_angle1)) in
  let distangle = Tables.ang90 - offsetangle in
  let hyp = doom_point_to_dist ~viewx ~viewy x y in
  Fixed.mul hyp (Tables.fine_sine distangle)

let doom_wall_offset ~textureoffset ~line_offset ~rw_normalangle ~rw_angle1 hyp =
  let diff = angle_sub rw_normalangle rw_angle1 in
  let offsetangle = min Tables.ang90 (min diff (angle_sub rw_angle1 rw_normalangle)) in
  let sineval = Tables.fine_sine offsetangle in
  let offset = Fixed.mul hyp sineval in
  let offset = if diff < Tables.ang180 then -offset else offset in
  offset + textureoffset + line_offset

let float32 value = Int32.float_of_bits (Int32.bits_of_float value)

let fine_tangent index =
  let index = index land ((Tables.fineangles / 2) - 1) in
  let angle =
    float32
      ((float_of_int (index - (Tables.fineangles / 4)) +. 0.5)
      *. 3.141592657 *. 2.0 /. float_of_int Tables.fineangles)
  in
  int_of_float (float32 (float_of_int Fixed.fracunit *. float32 (tan angle)))

let init_texture_mapping ~viewwidth =
  let centerx = viewwidth / 2 in
  let centerxfrac = centerx lsl Fixed.fracbits in
  let focallength =
    Fixed.div centerxfrac
      (fine_tangent ((Tables.fineangles / 4) + (2048 / 2)))
  in
  let viewangletox =
    Array.init (Tables.fineangles / 2) (fun i ->
        let ft = fine_tangent i in
        if ft > Fixed.fracunit * 2 then -1
        else if ft < -(Fixed.fracunit * 2) then viewwidth + 1
        else
          let t = Fixed.mul ft focallength in
          let t = (centerxfrac - t + Fixed.fracunit - 1) asr Fixed.fracbits in
          max (-1) (min (viewwidth + 1) t))
  in
  let xtoviewangle =
    Array.init (viewwidth + 1) (fun x ->
        let i = ref 0 in
        while !i < Array.length viewangletox && viewangletox.(!i) > x do
          incr i
        done;
        (!i lsl Tables.angletofine_shift) - Tables.ang90)
  in
  Array.iteri
    (fun i x ->
      if x = -1 then viewangletox.(i) <- 0
      else if x = viewwidth + 1 then viewangletox.(i) <- viewwidth)
    viewangletox;
  { viewangletox; xtoviewangle; clipangle = xtoviewangle.(0) }

let doom_texture_column ~rw_centerangle ~xtoviewangle ~rw_offset ~rw_distance =
  let angle = (rw_centerangle + xtoviewangle) lsr Tables.angletofine_shift in
  (rw_offset - Fixed.mul (fine_tangent angle) rw_distance) asr Fixed.fracbits

let doom_wall_scale ~projection ~rw_distance ~viewangle ~visangle ~rw_normalangle
    =
  let anglea = Tables.ang90 + (visangle - viewangle) in
  let angleb = Tables.ang90 + (visangle - rw_normalangle) in
  let sinea = Tables.fine_sine anglea in
  let sineb = Tables.fine_sine angleb in
  let num = Fixed.mul projection sineb in
  let den = Fixed.mul rw_distance sinea in
  if den > num asr 16 then
    let scale = Fixed.div num den in
    max 256 (min (64 * Fixed.fracunit) scale)
  else 64 * Fixed.fracunit

let doom_wall_scale_span ~mapping ~projection ~rw_distance ~viewangle
    ~rw_normalangle ~start ~stop =
  let scale1 =
    doom_wall_scale ~projection ~rw_distance ~viewangle
      ~visangle:(viewangle + mapping.xtoviewangle.(start))
      ~rw_normalangle
  in
  let scale2 =
    if stop > start then
      doom_wall_scale ~projection ~rw_distance ~viewangle
        ~visangle:(viewangle + mapping.xtoviewangle.(stop))
        ~rw_normalangle
    else scale1
  in
  let scalestep = if stop > start then (scale2 - scale1) / (stop - start) else 0 in
  { scale1; scale2; scalestep }

let doom_wall_edge_steps ~centeryfrac ~worldtop ~worldbottom ~scale ~scalestep =
  let worldtop = worldtop asr 4 in
  let worldbottom = worldbottom asr 4 in
  {
    topstep = -Fixed.mul scalestep worldtop;
    topfrac = (centeryfrac asr 4) - Fixed.mul worldtop scale;
    bottomstep = -Fixed.mul scalestep worldbottom;
    bottomfrac = (centeryfrac asr 4) - Fixed.mul worldbottom scale;
  }

let doom_wall_mid_steps ~centeryfrac ~worldtop ~worldbottom ~worldhigh ~worldlow
    ~scale ~scalestep =
  let worldtop = worldtop asr 4 in
  let worldbottom = worldbottom asr 4 in
  let worldhigh = worldhigh asr 4 in
  let worldlow = worldlow asr 4 in
  let project world =
    ((centeryfrac asr 4) - Fixed.mul world scale, -Fixed.mul scalestep world)
  in
  {
    pixhigh = (if worldhigh < worldtop then Some (project worldhigh) else None);
    pixlow = (if worldlow > worldbottom then Some (project worldlow) else None);
  }

let doom_wall_screen_rows ~topfrac ~bottomfrac =
  { yl = (topfrac + heightunit - 1) asr heightbits; yh = bottomfrac asr heightbits }

let doom_wall_texture_y ~texturemid ~centery ~scale y =
  let iscale = Int64.div 0xffffffffL (Int64.of_int (max 1 scale)) in
  let frac =
    Int64.add
      (Int64.shift_left (Int64.of_int texturemid) Fixed.fracbits)
      (Int64.mul (Int64.of_int (y - centery)) iscale)
  in
  Int64.to_int (Int64.shift_right frac Fixed.fracbits)

let doom_plane_sample ~viewx ~viewy ~viewangle ~mapping ~projection ~centery
    ~planeheight ~x ~y =
  let dy = abs (((y - centery) lsl Fixed.fracbits) + (Fixed.fracunit / 2)) in
  if dy = 0 then None
  else
    let yslope = Fixed.div projection dy in
    let distance = Fixed.mul (abs planeheight) yslope in
    let base_angle =
      uint32 (viewangle - Tables.ang90) lsr Tables.angletofine_shift
    in
    let basexscale =
      Fixed.div Tables.finesine.(base_angle + (Tables.fineangles / 4)) projection
    in
    let baseyscale = -Fixed.div Tables.finesine.(base_angle) projection in
    let xtoviewangle =
      mapping.xtoviewangle.(max 0 (min (Array.length mapping.xtoviewangle - 1) x))
    in
    let cosadj = abs (Tables.fine_cosine xtoviewangle) in
    if cosadj = 0 then None
    else
      let distscale = Fixed.div Fixed.fracunit cosadj in
      let length = Fixed.mul distance distscale in
      let angle = uint32 (viewangle + xtoviewangle) lsr Tables.angletofine_shift in
      Some
        {
          xfrac =
            viewx
            + Fixed.mul
                Tables.finesine.(angle + (Tables.fineangles / 4))
                length;
          yfrac = -viewy - Fixed.mul Tables.finesine.(angle) length;
          xstep = Fixed.mul distance basexscale;
          ystep = Fixed.mul distance baseyscale;
          distance;
        }

let doom_wall_column_clip ~topfrac ~bottomfrac ~ceilingclip ~floorclip
    ~markceiling ~markfloor =
  let yl = (topfrac + heightunit - 1) asr heightbits in
  let yl = max yl (ceilingclip + 1) in
  let yh = bottomfrac asr heightbits in
  let yh = if yh >= floorclip then floorclip - 1 else yh in
  let ceiling_span =
    if markceiling then
      let top = ceilingclip + 1 in
      let bottom = min (yl - 1) (floorclip - 1) in
      if top <= bottom then Some { yl = top; yh = bottom } else None
    else None
  in
  let floor_span =
    if markfloor then
      let top = max (yh + 1) (ceilingclip + 1) in
      let bottom = floorclip - 1 in
      if top <= bottom then Some { yl = top; yh = bottom } else None
    else None
  in
  { rows = { yl; yh }; ceiling_span; floor_span }

let doom_upper_texture_mid pixhigh = pixhigh asr heightbits

let doom_lower_texture_mid pixlow = (pixlow + heightunit - 1) asr heightbits

let doom_masked_column_rows ~sprtopscreen ~spryscale ~topdelta ~length
    ~ceilingclip ~floorclip =
  let topscreen = sprtopscreen + (spryscale * topdelta) in
  let bottomscreen = topscreen + (spryscale * length) in
  let yl = (topscreen + Fixed.fracunit - 1) asr Fixed.fracbits in
  let yh = (bottomscreen - 1) asr Fixed.fracbits in
  let yh = if yh >= floorclip then floorclip - 1 else yh in
  let yl = if yl <= ceilingclip then ceilingclip + 1 else yl in
  if yl <= yh then Some { yl; yh } else None

let doom_project_sprite ~viewx ~viewy ~viewcos ~viewsin ~projection
    ~centerxfrac ~viewwidth ~thingx ~thingy ~thingz ~viewz ~spriteoffset
    ~spritewidth ~spritetopoffset ~flip =
  let tr_x = thingx - viewx in
  let tr_y = thingy - viewy in
  let gxt = Fixed.mul tr_x viewcos in
  let gyt = -Fixed.mul tr_y viewsin in
  let tz = gxt - gyt in
  if tz < sprite_minz then None
  else
    let xscale = Fixed.div projection tz in
    let gxt = -Fixed.mul tr_x viewsin in
    let gyt = Fixed.mul tr_y viewcos in
    let tx = -(gyt + gxt) in
    if abs tx > (tz lsl 2) then None
    else
      let tx_left = tx - spriteoffset in
      let x1 =
        (centerxfrac + Fixed.mul tx_left xscale) asr Fixed.fracbits
      in
      if x1 > viewwidth then None
      else
        let tx_right = tx_left + spritewidth in
        let x2 =
          ((centerxfrac + Fixed.mul tx_right xscale) asr Fixed.fracbits) - 1
        in
        if x2 < 0 then None
        else
          let clipped_x1 = max 0 x1 in
          let clipped_x2 = min (viewwidth - 1) x2 in
          let iscale = Fixed.div Fixed.fracunit xscale in
          let startfrac = if flip then spritewidth - 1 else 0 in
          let xiscale = if flip then -iscale else iscale in
          let startfrac =
            if clipped_x1 > x1 then
              startfrac + (xiscale * (clipped_x1 - x1))
            else startfrac
          in
          Some
            {
              tx;
              tz;
              xscale;
              x1;
              x2;
              clipped_x1;
              clipped_x2;
              texturemid = thingz + spritetopoffset - viewz;
              startfrac;
              xiscale;
            }

let wall_texturemid ~flags ~front_floor ~front_ceiling ?back_floor ?back_ceiling
    ~texture_height ~rowoffset ~viewz part =
  let dontpegtop = flags land Map_data.ml_dontpegtop <> 0 in
  let dontpegbottom = flags land Map_data.ml_dontpegbottom <> 0 in
  let back_floor = Option.value back_floor ~default:front_floor in
  let back_ceiling = Option.value back_ceiling ~default:front_ceiling in
  let base =
    match part with
    | Single_mid ->
        if dontpegbottom then front_floor +. texture_height -. viewz
        else front_ceiling -. viewz
    | Top ->
        if dontpegtop then front_ceiling -. viewz
        else back_ceiling +. texture_height -. viewz
    | Bottom ->
        if dontpegbottom then front_ceiling -. viewz else back_floor -. viewz
    | Masked_mid ->
        if dontpegbottom then
          max front_floor back_floor +. texture_height -. viewz
        else min front_ceiling back_ceiling -. viewz
  in
  base +. rowoffset
