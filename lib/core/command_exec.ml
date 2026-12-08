let output_limit = 16 * 1024

let capture channel =
  let open Lwt.Syntax in
  let output = Buffer.create 256 in
  let rec loop () =
    let* chunk = Lwt_io.read ~count:4096 channel in
    if chunk = "" then Lwt.return (Buffer.contents output)
    else (
      let kept = min (String.length chunk) (output_limit - Buffer.length output) in
      Buffer.add_substring output chunk 0 kept;
      loop ())
  in
  loop ()

let run ?cwd ~program args =
  let open Lwt.Syntax in
  let command = program, Array.of_list (program :: args) in
  Lwt.catch (fun () ->
      let process = Lwt_process.open_process_full ~timeout:5. ?cwd
          ~env:[|"LANG=C.UTF-8"|] command in
      Lwt.finalize (fun () ->
          let* () = Lwt_io.close process#stdin in
          let* stdout, stderr = Lwt.both (capture process#stdout) (capture process#stderr) in
          let* status = process#status in
          match status with
          | Unix.WEXITED code when String.is_valid_utf_8 stdout && String.is_valid_utf_8 stderr ->
              Lwt_result.return (code, stdout, stderr)
          | Unix.WEXITED _ -> Lwt_result.fail "Command output is not valid UTF-8"
          | _ -> Lwt_result.fail "Command was interrupted or timed out")
        (fun () ->
           (match process#state with Lwt_process.Running -> process#terminate | _ -> ());
           let* _ = process#close in Lwt.return_unit))
    (function Lwt.Canceled -> Lwt.fail Lwt.Canceled
      | _ -> Lwt_result.fail "Unable to run command")

let sandbox_config runtime_paths program =
  let store_entry path = Filename.dirname path = "/nix/store" in
  let in_store path = String.starts_with ~prefix:"/nix/store/" path in
  match Sys.getenv_opt "TASKT_BWRAP_PATH", Sys.getenv_opt "TASKT_PRLIMIT_PATH" with
  | Some bwrap, Some prlimit when in_store bwrap && in_store prlimit && in_store program ->
      (try
         let roots = In_channel.with_open_text runtime_paths In_channel.input_all
                     |> String.split_on_char '\n' |> List.filter ((<>) "") in
         if roots = [] || not (List.for_all store_entry roots) then
           Error "Invalid sandbox runtime closure"
         else Ok (bwrap, prlimit, roots)
       with Sys_error _ -> Error "Sandbox runtime closure is unavailable")
  | _ -> Error "Bubblewrap sandbox is not configured"

(* Multiple demo sessions share this budget. *)
let sandbox_slots = Lwt_pool.create 2 (fun () -> Lwt.return_unit)

let run_sandboxed ~runtime_paths ~program ~read_only_files args =
  let safe_name name =
    name <> "" && name <> "." && name <> ".." &&
    String.for_all (function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '.' | '_' | '-' -> true | _ -> false) name
  in
  if Unix.geteuid () = 0 then Lwt_result.fail "The sandbox requires a non-root server user"
  else if not (List.for_all (fun (name, _) -> safe_name name) read_only_files) then
    Lwt_result.fail "Invalid sandbox mount name"
  else
    match sandbox_config runtime_paths program with
    | Error message -> Lwt_result.fail message
    | Ok (bwrap, prlimit, roots) ->
        let snapshots = ref [] in
        let cleanup () =
          List.iter (fun path -> try Sys.remove path with Sys_error _ -> ()) !snapshots;
          Lwt.return_unit
        in
        let bindings paths = List.concat_map (fun (source, destination) ->
            ["--ro-bind"; source; destination]) paths in
        let open Lwt_result.Syntax in
        Lwt_pool.use sandbox_slots (fun () ->
        Lwt.finalize (fun () ->
            try
              let mounts = List.map (fun (name, content) ->
                  let path, output = Filename.open_temp_file ~mode:[Open_binary] ~perms:0o600
                      "taskt-sandbox-" ".input" in
                  snapshots := path :: !snapshots;
                  Fun.protect ~finally:(fun () -> close_out_noerr output) (fun () ->
                      output_string output content; close_out output);
                  path, Filename.concat "/input" name) read_only_files in
              let options = ["--unshare-all"; "--unshare-user"; "--disable-userns";
                             "--die-with-parent"; "--new-session"; "--cap-drop"; "ALL";
                             "--clearenv"; "--setenv"; "LANG"; "C.UTF-8"; "--dir"; "/input"] in
              let limits = ["--as=268435456:268435456"; "--cpu=3:3"; "--nproc=0:0";
                            "--nofile=64:64"; "--fsize=0:0"; "--core=0:0"] in
              let* (code, stdout, stderr) = run ~program:bwrap
                  (options @ bindings (List.map (fun path -> path, path) roots) @ bindings mounts @
                   ["--chdir"; "/input"; "--remount-ro"; "/"; "--"; prlimit] @ limits @ ["--"; program] @ args) in
              if code <> 0 && (String.starts_with ~prefix:"bwrap:" stderr ||
                               String.starts_with ~prefix:"prlimit:" stderr) then
                Lwt_result.fail "Unable to start the sandboxed command"
              else Lwt_result.return (code, stdout, stderr)
            with Sys_error _ -> Lwt_result.fail "Unable to prepare sandbox input") cleanup)
