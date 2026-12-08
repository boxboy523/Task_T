external read_beneath : string -> string -> string = "taskt_read_beneath"
external write_beneath : string -> string -> string -> string -> unit = "taskt_write_beneath"

type t = {
  read: string -> (string, string) Lwt_result.t;
  write: path:string -> content:string -> (unit, string) Lwt_result.t;
}

let relative_path path =
  not (String.contains path '\000') &&
  List.for_all (fun part -> part <> "" && part <> "." && part <> "..")
    (String.split_on_char '/' path)

(* Check administrator-managed command paths; this is not process isolation. *)
let checked_path root relative kind =
  let rec check parent = function
    | [] -> false
    | component :: rest ->
        let path = Filename.concat parent component in
        let actual = (Unix.lstat path).Unix.st_kind in
        if rest = [] then actual = kind
        else actual = Unix.S_DIR && check path rest
  in
  try
    (Unix.lstat root).Unix.st_kind = Unix.S_DIR &&
    relative_path relative && check root (String.split_on_char '/' relative)
  with Unix.Unix_error _ -> false

let for_workspace ?writable_directory root =
  { read = (fun path -> Lwt.return (
      if not (relative_path path) then
        Error "Expected a workspace-relative file path without . or .. components"
      else
        try
          let content = read_beneath root path in
          if String.is_valid_utf_8 content then Ok content else Error "File is not UTF-8 text"
        with Failure message -> Error message));
    write = (fun ~path ~content -> Lwt.return (
      match writable_directory, String.rindex_opt path '/' with
      | Some dir, Some slash
        when relative_path path && String.sub path 0 slash = dir ->
          if String.length content > 64 * 1024 then Error "File exceeds the 64 KiB write limit"
          else if not (String.is_valid_utf_8 content) then Error "Content is not UTF-8 text"
          else
            let name = String.sub path (slash + 1) (String.length path - slash - 1) in
            (try Ok (write_beneath root dir name content) with Failure message -> Error message)
      | _ -> Error "File must be directly inside the agent's writable directory"));
  }
