type lump_index =
  | ML_LABEL
  | ML_THINGS
  | ML_LINEDEFS
  | ML_SIDEDEFS
  | ML_VERTEXES
  | ML_SEGS
  | ML_SSECTORS
  | ML_NODES
  | ML_SECTORS
  | ML_REJECT
  | ML_BLOCKMAP

let lump_index_to_offset = function
  | ML_LABEL -> 0
  | ML_THINGS -> 1
  | ML_LINEDEFS -> 2
  | ML_SIDEDEFS -> 3
  | ML_VERTEXES -> 4
  | ML_SEGS -> 5
  | ML_SSECTORS -> 6
  | ML_NODES -> 7
  | ML_SECTORS -> 8
  | ML_REJECT -> 9
  | ML_BLOCKMAP -> 10

type vertex = { x : int; y : int }

type sidedef = {
  textureoffset : int;
  rowoffset : int;
  toptexture : string;
  bottomtexture : string;
  midtexture : string;
  sector : int;
}

type linedef = {
  v1 : int;
  v2 : int;
  flags : int;
  special : int;
  tag : int;
  sidenum : int * int;
}

type sector = {
  floorheight : int;
  ceilingheight : int;
  floorpic : string;
  ceilingpic : string;
  lightlevel : int;
  special : int;
  tag : int;
}

type subsector = { numsegs : int; firstseg : int }

type seg = {
  v1 : int;
  v2 : int;
  angle : int;
  linedef : int;
  side : int;
  offset : int;
}

type node = {
  x : int;
  y : int;
  dx : int;
  dy : int;
  bbox : int array array;
  children : int * int;
}

type thing = {
  x : int;
  y : int;
  angle : int;
  type_ : int;
  options : int;
}

let ml_blocking = 1
let ml_blockmonsters = 2
let ml_twosided = 4
let ml_dontpegtop = 8
let ml_dontpegbottom = 16
let ml_secret = 32
let ml_soundblock = 64
let ml_dontdraw = 128
let ml_mapped = 256
let nf_subsector = 0x8000

let require_record_size label size bytes =
  if Bytes.length bytes mod size <> 0 then
    Doom_error.error "%s lump size %d is not a multiple of record size %d" label
      (Bytes.length bytes) size

let parse_array label size parse bytes =
  require_record_size label size bytes;
  Array.init (Bytes.length bytes / size) (fun i -> parse bytes (i * size))

let parse_vertex bytes off =
  { x = Byte_read.int16_le bytes off; y = Byte_read.int16_le bytes (off + 2) }

let parse_vertices = parse_array "VERTEXES" 4 parse_vertex

let parse_sidedef bytes off =
  {
    textureoffset = Byte_read.int16_le bytes off;
    rowoffset = Byte_read.int16_le bytes (off + 2);
    toptexture = Byte_read.fixed_name bytes (off + 4) 8;
    bottomtexture = Byte_read.fixed_name bytes (off + 12) 8;
    midtexture = Byte_read.fixed_name bytes (off + 20) 8;
    sector = Byte_read.int16_le bytes (off + 28);
  }

let parse_sidedefs = parse_array "SIDEDEFS" 30 parse_sidedef

let parse_linedef bytes off =
  {
    v1 = Byte_read.int16_le bytes off;
    v2 = Byte_read.int16_le bytes (off + 2);
    flags = Byte_read.int16_le bytes (off + 4);
    special = Byte_read.int16_le bytes (off + 6);
    tag = Byte_read.int16_le bytes (off + 8);
    sidenum =
      (Byte_read.int16_le bytes (off + 10), Byte_read.int16_le bytes (off + 12));
  }

let parse_linedefs = parse_array "LINEDEFS" 14 parse_linedef

let parse_sector bytes off =
  {
    floorheight = Byte_read.int16_le bytes off;
    ceilingheight = Byte_read.int16_le bytes (off + 2);
    floorpic = Byte_read.fixed_name bytes (off + 4) 8;
    ceilingpic = Byte_read.fixed_name bytes (off + 12) 8;
    lightlevel = Byte_read.int16_le bytes (off + 20);
    special = Byte_read.int16_le bytes (off + 22);
    tag = Byte_read.int16_le bytes (off + 24);
  }

let parse_sectors = parse_array "SECTORS" 26 parse_sector

let parse_subsector bytes off =
  {
    numsegs = Byte_read.int16_le bytes off;
    firstseg = Byte_read.int16_le bytes (off + 2);
  }

let parse_subsectors = parse_array "SSECTORS" 4 parse_subsector

let parse_seg bytes off =
  {
    v1 = Byte_read.int16_le bytes off;
    v2 = Byte_read.int16_le bytes (off + 2);
    angle = Byte_read.int16_le bytes (off + 4);
    linedef = Byte_read.int16_le bytes (off + 6);
    side = Byte_read.int16_le bytes (off + 8);
    offset = Byte_read.int16_le bytes (off + 10);
  }

let parse_segs = parse_array "SEGS" 12 parse_seg

let uint16_le bytes off =
  let b0 = Byte_read.uint8 bytes off in
  let b1 = Byte_read.uint8 bytes (off + 1) in
  b0 lor (b1 lsl 8)

let parse_node bytes off =
  {
    x = Byte_read.int16_le bytes off;
    y = Byte_read.int16_le bytes (off + 2);
    dx = Byte_read.int16_le bytes (off + 4);
    dy = Byte_read.int16_le bytes (off + 6);
    bbox =
      [|
        Array.init 4 (fun i -> Byte_read.int16_le bytes (off + 8 + (i * 2)));
        Array.init 4 (fun i -> Byte_read.int16_le bytes (off + 16 + (i * 2)));
      |];
    children = (uint16_le bytes (off + 24), uint16_le bytes (off + 26));
  }

let parse_nodes = parse_array "NODES" 28 parse_node

let parse_thing bytes off =
  {
    x = Byte_read.int16_le bytes off;
    y = Byte_read.int16_le bytes (off + 2);
    angle = Byte_read.int16_le bytes (off + 4);
    type_ = Byte_read.int16_le bytes (off + 6);
    options = Byte_read.int16_le bytes (off + 8);
  }

let parse_things = parse_array "THINGS" 10 parse_thing
