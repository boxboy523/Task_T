let list ~root ~directory path =
  if path <> directory || not (Read_write.checked_path root path Unix.S_DIR) then
    Lwt_result.fail "Directory listing is not allowed for this path"
  else
    let open Lwt_result.Syntax in
    let* (code, stdout, _) = Command_exec.run ~cwd:(Filename.concat root path) ~program:"ls"
        ["-1"; "--color=never"; "--quoting-style=escape"; "--"; "."] in
    if code = 0 then Lwt_result.return stdout else Lwt_result.fail "Directory listing failed"
