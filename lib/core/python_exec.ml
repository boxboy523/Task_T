let run ?cwd args = Command_exec.run ?cwd ~program:"python3" args

let version () = run ["--version"]

let within directory path = String.starts_with ~prefix:(directory ^ "/") path
let overlap a b = a = b || within a b || within b a

let script ~root ~directory path =
  if not (Filename.check_suffix path ".py" && within directory path && Read_write.relative_path path) then
    Lwt_result.fail "Script must be a regular .py file inside the executable directory"
  else
    match Sys.getenv_opt "TASKT_PYTHON_PATH", Sys.getenv_opt "TASKT_PYTHON_RUNTIME_PATHS" with
    | Some program, Some runtime_paths ->
        (try
           let script = Read_write.read_beneath root path in
           Command_exec.run_sandboxed ~runtime_paths ~program ~read_only_files:["script.py", script]
             ["-I"; "-B"; "/input/script.py"]
         with Failure _ -> Lwt_result.fail "Cannot read the authorized script for execution")
    | _ -> Lwt_result.fail "Sandboxed Python is not configured"

let test_directory directory = directory ^ "/tests"

let test ~root ~directory () =
  let tests = test_directory directory in
  if Read_write.checked_path root tests Unix.S_DIR then
    run ~cwd:(Filename.concat root directory)
      ["-I"; "-B"; "-m"; "unittest"; "discover"; "-s"; Filename.concat root tests; "-p"; "test_*.py"]
  else
    Lwt_result.fail "Python test directory is unavailable"
