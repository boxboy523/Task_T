let encode_result (exit_code, stdout, stderr) =
  `Assoc ["exit_code", `Int exit_code; "stdout", `String stdout; "stderr", `String stderr]

let no_args ~name ~description ~permissions ~run =
  { Tool.name;
    description;
    parameters = `Assoc ["type", `String "object"; "properties", `Assoc [];
                         "additionalProperties", `Bool false];
    decode_args = (function `Assoc [] -> Ok () | _ -> Error "Expected no arguments");
    required_permissions = (fun () -> permissions);
    func = run;
    encode_result;
  }

let version ~run =
  no_args ~name:"python_version" ~description:"Report the Python 3 version." ~permissions:[] ~run

let decode_path = function
  | `Assoc ["path", `String path] -> Ok path
  | _ -> Error "Expected a path"

let script ~run =
  { Tool.name = "python_run";
    description = "Run a .py file from the agent's executable directory in a sandbox.";
    parameters = `Assoc ["type", `String "object";
                         "properties", `Assoc ["path", `Assoc ["type", `String "string"]];
                         "required", `List [`String "path"]; "additionalProperties", `Bool false];
    decode_args = decode_path;
    required_permissions = (fun path -> [Tool.Execute, path]);
    func = run;
    encode_result;
  }

let test ~directory ~run =
  no_args ~name:"python_test" ~description:"Run the configured Python unittest suite."
    ~permissions:[Tool.Execute, directory] ~run
