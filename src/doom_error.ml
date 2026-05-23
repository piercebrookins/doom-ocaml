exception Doom_error of string

let error fmt = Printf.ksprintf (fun message -> raise (Doom_error message)) fmt
