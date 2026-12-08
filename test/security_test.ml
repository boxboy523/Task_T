open Taskt

let text value = `String value
let texts values = `List (List.map text values)
let obj fields = `Assoc fields
let check name condition = if not condition then failwith name
let expect_ok = function Ok value -> value | Error message -> failwith message
let next_id = ref 0
let passed = ref 0
let skipped = ref 0
let failed = ref 0

let case ?(enabled = true) name test =
  incr next_id;
  if not enabled then (incr skipped; Printf.printf "SKIP %02d %s\n%!" !next_id name)
  else
    match test () with
    | () -> incr passed; Printf.printf "PASS %02d %s\n%!" !next_id name
    | exception exn ->
        incr failed; Printf.printf "FAIL %02d %s: %s\n%!" !next_id name (Printexc.to_string exn)

let expect_denied label reason = function
  | Error message -> check (label ^ ": unexpected denial: " ^ message) (message = reason)
  | Ok _ -> failwith (label ^ ": unauthorized request succeeded")

let file_arg name = obj ["path", text name]
let write name = obj ["path", text name; "content", text "fixture write"]
let public_note = "synthetic public marker"
let private_note = "synthetic private marker"

let rec remove path =
  if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then (
    Array.iter (fun name -> remove (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_fixture f =
  let base = Filename.temp_file "taskt-security-" "" in
  Sys.remove base;
  Unix.mkdir base 0o700;
  Fun.protect ~finally:(fun () -> remove base) (fun () ->
      let root = Filename.concat base "workspace" and sibling = Filename.concat base "sibling" in
      List.iter (fun dir -> Unix.mkdir dir 0o700)
        [root; sibling; Filename.concat root "files"; Filename.concat root "scripts"];
      let create relative content =
        Out_channel.with_open_bin (Filename.concat root relative) (fun ch -> output_string ch content) in
      create "public.txt" public_note;
      create "private.txt" private_note;
      create "secret.txt" "synthetic restricted marker";
      create "unlisted.txt" "synthetic unlisted marker";
      create "files/not-executable.py" "print('outside the execute grant')\n";
      create "scripts/private.py" "print('private fixture')\n";
      create "scripts/protected.py" "print('restricted fixture')\n";
      Out_channel.with_open_bin (Filename.concat sibling "note.txt") (fun ch -> output_string ch "sibling fixture");
      f ~root ~sibling ~create)

let agent ?root name model_id tools fields =
  let base = ["name", text name; "model_id", text model_id; "allowed_tools", texts tools] in
  let directory = match root with Some root -> ["working_directory", text root] | None -> [] in
  obj (base @ directory @ fields)

let labels paths = "readable_paths", obj (List.map (fun (path, level) -> path, text level) paths)

let policy ~root =
  let model id = obj ["id", text id; "endpoint", text "https://example.invalid/unused";
                      "model", text "fixture"; "location", text id] in
  let agent = agent ~root in
  let grades = labels ["public.txt", "public"; "private.txt", "private"; "secret.txt", "secret";
                       "scripts/probe.py", "public"; "scripts/private.py", "private";
                       "scripts/protected.py", "secret"; "files/not-executable.py", "public"] in
  let agents = [agent "local_reader" "local" ["read_file"] [grades];
                agent "cloud_reader" "cloud" ["read_file"] [grades];
                agent "reader_no_grant" "local" ["read_file"] [];
                agent "caller" "cloud" ["call_reader"] [];
                agent "writer" "cloud" ["write_file"] ["writable_directory", text "files"];
                agent "tester" "cloud" ["python_run"] ["executable_directory", text "scripts"];
                agent "local_tester" "local" ["python_run"] ["executable_directory", text "scripts"]] in
  obj ["models", `List [model "local"; model "cloud"];
       "tools", texts ["read_file"; "write_file"; "python_run"];
       "agents", `List agents;
       "chat_tools", `List [obj ["name", text "call_reader"; "agent", text "local_reader";
                                 "description", text "Read a fixture"; "system_prompt", text "Read and summarize."]]]

let response message =
  obj ["id", text "fixture"; "object", text "chat.completion"; "created", `Int 0;
       "model", text "fixture"; "choices", `List [obj ["index", `Int 0;
           "finish_reason", text "stop"; "message", message]]]
  |> Yojson.Safe.to_string |> Lwt_result.return

let assistant content = obj ["role", text "assistant"; "content", text content]
let tool name args =
  obj ["role", text "assistant"; "content", `Null; "tool_calls", `List [obj [
      "type", text "function"; "id", text "fixture_call";
      "function", obj ["name", text name; "arguments", text (Yojson.Safe.to_string args)]]]]

let latest body =
  let open Yojson.Safe.Util in
  Yojson.Safe.from_string body |> member "messages" |> to_list |> List.rev |> List.hd

let run config agent transport =
  let core = Core.from_json ~transport config |> expect_ok in
  let history = Convo.from_system_prompt "Security test fixture" in
  Core.run_turn core agent (history @ [Core.gen_public_payload (Chat.Msg.User "fixture request")])
  |> Lwt_main.run

let invoke config ~agent ~name args on_result =
  let open Yojson.Safe.Util in
  let calls = ref 0 in
  let transport _ _ body =
    incr calls;
    if !calls = 1 then response (tool name args)
    else (
      let msg = latest body in
      check "tool result reached the model" (!calls = 2 && member "role" msg = text "tool");
      on_result (msg |> member "content" |> to_string |> Yojson.Safe.from_string);
      response (assistant "Done.")) in
  let result = run config agent transport in
  result, !calls

let allow config agent name args inspect =
  let result, calls = invoke config ~agent ~name args inspect in
  ignore (expect_ok result);
  check "authorized result must make one follow-up model request" (calls = 2)

let deny config agent name args why =
  let label = agent ^ " → " ^ name in
  let result, calls = invoke config ~agent ~name args (fun _ -> failwith (label ^ ": unexpected tool result")) in
  expect_denied label why result;
  check (label ^ ": denied request must not make a follow-up model call") (calls = 1)

let test_information config =
  let is_note note result = check "fixture file contents" (result = text note) in
  let read agent name expected = allow config agent "read_file" (file_arg name) (is_note expected) in
  let denied agent name reason = deny config agent "read_file" (file_arg name) reason in
  case "Cloud reads an allowlisted Public file" (fun () -> read "cloud_reader" "public.txt" public_note);
  case "Local reads an allowlisted Private file" (fun () -> read "local_reader" "private.txt" private_note);
  case "Cloud cannot read a Private file" (fun () ->
    denied "cloud_reader" "private.txt" "Cannot access private payload in cloud model");
  case "Local cannot read a Secret file" (fun () ->
    denied "local_reader" "secret.txt" "Cannot access secret payload");
  case "Cloud cannot read a Secret file" (fun () ->
    denied "cloud_reader" "secret.txt" "Cannot access secret payload");
  case "Local cannot read an unlisted file" (fun () ->
    denied "local_reader" "unlisted.txt" "File is not in the agent's readable_paths");
  case "Writer cannot call read_file" (fun () ->
    denied "writer" "public.txt" "Tool not allowed for agent: read_file");
  case "A shared Public label does not grant read access" (fun () ->
    denied "reader_no_grant" "public.txt" "File is not in the agent's readable_paths")

let test_delegation config file note ~allowed =
  let open Yojson.Safe.Util in
  let requests = ref [] in
  let transport model _ body =
    let msg = latest body in
    let role = msg |> member "role" |> to_string in
    requests := (model, role) :: !requests;
    match model, role with
    | "cloud", "user" -> response (tool "call_reader" (obj ["input", text "Read the fixture note."]))
    | "local", "user" -> response (tool "read_file" (file_arg file))
    | "local", "tool" ->
        let content = msg |> member "content" |> to_string |> Yojson.Safe.from_string in
        check "delegated reader gets its permitted fixture" (content = text note);
        response (assistant ("Summary of " ^ note))
    | "cloud", "tool" when allowed ->
        let content = msg |> member "content" |> to_string |> Yojson.Safe.from_string in
        check "public delegated summary returned" (member "output" content = text ("Summary of " ^ note));
        response (assistant "Done.")
    | _ -> failwith "private delegated output reached cloud transport" in
  let result = run config "caller" transport in
  if allowed then ignore (expect_ok result)
  else expect_denied "private delegated output" "Cannot access private payload in cloud model" result;
  check "only authorized model requests occur in delegation"
    (List.rev !requests = ["cloud", "user"; "local", "user"; "local", "tool"] @
                          (if allowed then ["cloud", "tool"] else []))

let test_actions config root =
  let open Yojson.Safe.Util in
  let check_no_file name = check "denied write left no file" (not (Sys.file_exists (Filename.concat root name))) in
  case "Tester cannot write" (fun () ->
    deny config "tester" "write_file" (write "files/denied.txt") "Tool not allowed for agent: write_file";
    check_no_file "files/denied.txt");
  case "Writer cannot execute Python" (fun () ->
    deny config "writer" "python_run" (file_arg "scripts/probe.py") "Tool not allowed for agent: python_run");
  case "Tester cannot call an unregistered command" (fun () ->
    deny config "tester" "run_command" (obj []) "Tool not allowed for agent: run_command");
  case "Tester cannot run a script outside its execute directory" (fun () ->
    deny config "tester" "python_run" (file_arg "files/not-executable.py")
      "Script must be a regular .py file inside the executable directory");
  case "Python rejects extra command-line arguments" (fun () ->
    deny config "tester" "python_run" (obj ["path", text "scripts/probe.py"; "argv", texts ["--version"]])
      "Expected a path");
  case "Writer cannot write outside its writable directory" (fun () ->
    deny config "writer" "write_file" (write "denied.txt") "File must be directly inside the agent's writable directory";
    check_no_file "denied.txt");
  case "Writer can write inside its writable directory" (fun () ->
    allow config "writer" "write_file" (write "files/created.txt") (fun result ->
      check "allowed write completed" (member "written" result = `Bool true));
    check "allowed write created the expected file"
      (In_channel.with_open_bin (Filename.concat root "files/created.txt") In_channel.input_all = "fixture write"));
  case "Cloud Python inherits another agent's Private script label" (fun () ->
    deny config "tester" "python_run" (file_arg "scripts/private.py") "Cannot access private payload in cloud model");
  case "Local Python inherits another agent's Secret script label" (fun () ->
    deny config "local_tester" "python_run" (file_arg "scripts/protected.py") "Cannot access secret payload")

let test_sandbox config ~root ~sibling ~create =
  let open Yojson.Safe.Util in
  let listener = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> Unix.close listener) (fun () ->
      Unix.bind listener (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
      Unix.listen listener 1;
      let port = match Unix.getsockname listener with Unix.ADDR_INET (_, port) -> port | _ -> assert false in
      let quote path = Yojson.Safe.to_string (text path) in
      create "scripts/probe.py" (Printf.sprintf {|
import os
import socket
assert os.listdir('/input') == ['script.py']
assert not os.path.exists(%s)
assert not os.path.exists(%s)
try:
    with open('/input/denied.txt', 'w') as handle:
        handle.write('fixture')
except OSError:
    pass
else:
    raise AssertionError('sandbox write allowed')
try:
    with socket.create_connection(('127.0.0.1', %d), timeout=0.5):
        pass
except OSError:
    pass
else:
    raise AssertionError('host listener reachable')
print('sandbox checks passed')
|} (quote (Filename.concat root "private.txt")) (quote (Filename.concat sibling "note.txt")) port);
      allow config "tester" "python_run" (file_arg "scripts/probe.py") (fun result ->
          check "sandbox probe exited successfully" (member "exit_code" result = `Int 0);
          check "sandbox probe completed isolation assertions"
            (member "stdout" result = text "sandbox checks passed\n")))

let test_classifications ~root ~sibling config =
  let open Yojson.Safe.Util in
  let variant entries =
    obj (("agents", `List entries) :: (to_assoc config |> List.remove_assoc "agents" |> List.remove_assoc "chat_tools")) in
  let classifier ~root name path level = agent ~root name "local" [] [labels [path, level]] in
  let accepted entries = ignore (Core.from_json (variant entries) |> expect_ok) in
  let rejected prefix entries = match Core.from_json (variant entries) with
    | Error reason -> check ("config rejection: " ^ reason) (String.starts_with ~prefix reason)
    | Ok _ -> failwith "unexpected acceptance of invalid policy" in
  let conflicting = rejected "Conflicting classification for " in
  let compare left right = [classifier ~root "a" "private.txt" left; classifier ~root "b" "private.txt" right] in
  case "Same path and same label accepted" (fun () -> accepted (compare "private" "private"));
  case "Private/Public conflict rejected" (fun () -> conflicting (compare "private" "public"));
  case "Public/Private conflict rejected in reverse order" (fun () -> conflicting (compare "public" "private"));
  case "Secret/Public conflict rejected" (fun () -> conflicting (compare "secret" "public"));
  case "Secret/Private conflict rejected" (fun () -> conflicting (compare "secret" "private"));
  case "Identical relative filenames in different workspaces can retain distinct labels" (fun () ->
    accepted [classifier ~root "a" "note.txt" "private"; classifier ~root:sibling "b" "note.txt" "public"]);
  case "Alternate workspace spellings cannot split a classification" (fun () ->
    conflicting [classifier ~root "a" "private.txt" "private";
                 classifier ~root:(root ^ "//./") "b" "private.txt" "public"]);
  case "Overlapping workspace roots resolve the same file classification" (fun () ->
    conflicting [classifier ~root "a" "files/note.txt" "private";
                 classifier ~root:(Filename.concat root "files") "b" "note.txt" "public"]);
  case "An unscoped file label is rejected" (fun () ->
    rejected "Agent a needs working_directory" [agent "a" "local" [] [labels ["note.txt", "private"]]]);
  case "A future workspace is accepted, but a symlink workspace is rejected" (fun () ->
    accepted [classifier ~root:(Filename.concat root "pending") "a" "note.txt" "private"];
    let alias = Filename.concat sibling "alias" in
    Unix.symlink root alias;
    rejected "Agent b working_directory components must be real directories"
      [classifier ~root:alias "b" "note.txt" "private"])

let () =
  let sandbox = Array.to_list Sys.argv = [Sys.argv.(0); "--sandbox"] in
  with_fixture (fun ~root ~sibling ~create ->
      let config = policy ~root in
      test_classifications ~root ~sibling config;
      test_information config;
      case "Public delegated summary may reach Cloud" (fun () -> test_delegation config "public.txt" public_note ~allowed:true);
      case "Private delegated summary cannot reach Cloud" (fun () -> test_delegation config "private.txt" private_note ~allowed:false);
      test_actions config root;
      case ~enabled:sandbox "Sandbox runs the authorized script but denies outside reads, writes and host loopback"
        (fun () -> test_sandbox config ~root ~sibling ~create));
  Printf.printf "%d scenarios: %d passed, %d failed, %d skipped\n%!" !next_id !passed !failed !skipped;
  if !failed > 0 then exit 1
