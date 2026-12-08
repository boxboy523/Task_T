type t = { url: string; host: string }

let is_alnum = function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' -> true | _ -> false
let is_letter = function 'a' .. 'z' | 'A' .. 'Z' -> true | _ -> false

let parse url =
  let bad = Error "외부 HTTPS 엔드포인트 전체 URL을 입력하세요. 사설 주소, URL 자격 증명·쿼리, 443 외 포트는 지원하지 않아요." in
  if String.length url > 2048 || not (String.starts_with ~prefix:"https://" url) then bad
  else match String.index_from_opt url 8 '/' with
    | None -> bad
    | Some slash ->
        let authority = String.sub url 8 (slash - 8) in
        let path = String.sub url slash (String.length url - slash) in
        let host = match String.split_on_char ':' authority with
          | [host] | [host; "443"] -> String.lowercase_ascii host
          | _ -> "" in
        let label part =
          let len = String.length part in
          len > 0 && len <= 63 && is_alnum part.[0] && is_alnum part.[len - 1] &&
          String.for_all (fun c -> is_alnum c || c = '-') part in
        let public_name = match List.rev (String.split_on_char '.' host) with
          | top :: (_ :: _ as rest) -> label top && String.exists is_letter top && List.for_all label rest
          | _ -> false in
        let path_char c = is_alnum c || String.contains "/-._~!$&'()*+,;=:@%" c in
        if String.length host > 253 || not public_name || not (String.for_all path_char path) ||
           List.exists (fun suffix -> String.ends_with ~suffix host)
             [".localhost"; ".local"; ".internal"; ".home.arpa"] then bad
        else Ok { host; url = "https://" ^ host ^ path }

let valid_key key =
  String.length key > 0 && String.length key <= 1024 &&
  String.for_all (fun c -> is_alnum c || String.contains "-._~+/=" c) key

let public_ipv4 ip =
  match List.map int_of_string_opt (String.split_on_char '.' ip) with
  | [Some a; Some b; Some c; Some _] ->
      a > 0 && a < 224 && a <> 10 && a <> 127 &&
      not ((a = 100 && b >= 64 && b <= 127) || (a = 169 && b = 254) ||
           (a = 172 && b >= 16 && b <= 31) || (a = 192 && b = 168) ||
           (a = 192 && b = 0 && (c = 0 || c = 2)) || (a = 192 && b = 88 && c = 99) ||
           (a = 198 && (b = 18 || b = 19 || (b = 51 && c = 100))) ||
           (a = 203 && b = 0 && c = 113))
  | _ -> false

let resolve target =
  let open Lwt.Syntax in
  let* addresses = Lwt_unix.getaddrinfo target.host "443"
      [Unix.AI_FAMILY Unix.PF_INET; Unix.AI_SOCKTYPE Unix.SOCK_STREAM] in
  let ip = List.find_map (fun info -> match info.Unix.ai_addr with
      | Unix.ADDR_INET (ip, _) ->
          let address = Unix.string_of_inet_addr ip in
          if public_ipv4 address then Some address else None
      | _ -> None) addresses in
  Lwt.return ip

(* curl receives authorization and JSON over its config stdin, never through argv. *)
let config_line name value =
  let buffer = Buffer.create (String.length value + 16) in
  Buffer.add_string buffer (name ^ " = \"");
  String.iter (function
      | '"' -> Buffer.add_string buffer "\\\""
      | '\\' -> Buffer.add_string buffer "\\\\"
      | '\n' -> Buffer.add_string buffer "\\n"
      | '\r' -> Buffer.add_string buffer "\\r"
      | '\t' -> Buffer.add_string buffer "\\t"
      | c -> Buffer.add_char buffer c) value;
  Buffer.add_string buffer "\"\n";
  Buffer.contents buffer

let failed = "모델 엔드포인트에 연결하지 못했어요. URL과 연결 상태를 확인하세요."
let not_public = "모델 호스트가 공개 IPv4 주소로 확인되지 않아요."
let unauthorized = "모델 엔드포인트가 API 키를 거부했어요."
let rate_limited = "모델의 요청 한도에 도달했어요."
let bad_response = "모델 엔드포인트가 정상 응답을 반환하지 않았어요."
let client_message message =
  if List.mem message [failed; not_public; unauthorized; rate_limited; bad_response] then Some message else None

let response_limit = 1024 * 1024

let read_response input =
  let open Lwt.Syntax in
  let buffer = Buffer.create 4096 in
  let rec loop () =
    let* chunk = Lwt_io.read ~count:4096 input in
    if chunk = "" then Lwt.return (Buffer.contents buffer)
    else if Buffer.length buffer + String.length chunk > response_limit + 4 then
      Lwt.fail (Failure bad_response)
    else (Buffer.add_string buffer chunk; loop ())
  in
  loop ()

let post ~key target body =
  let open Lwt.Syntax in
  Lwt.catch (fun () ->
      let* ip = Lwt_unix.with_timeout 5. (fun () -> resolve target) in
      match ip, Sys.getenv_opt "TASKT_DEMO_CURL", Sys.getenv_opt "TASKT_DEMO_CA_BUNDLE" with
      | None, _, _ -> Lwt_result.fail not_public
      | Some ip, Some curl, Some ca when not (Filename.is_relative curl || Filename.is_relative ca) ->
          let args = [|curl; "--disable"; "--silent"; "--no-location"; "--noproxy"; "*";
                       "--proto"; "=https"; "--ipv4"; "--tlsv1.2"; "--cacert"; ca;
                       "--connect-timeout"; "8"; "--max-time"; "30"; "--max-filesize";
                       string_of_int response_limit; "--resolve"; target.host ^ ":443:" ^ ip;
                       "--write-out"; "\n%{http_code}"; "--config"; "-"; "--url"; target.url|] in
          let process = Lwt_process.open_process ~timeout:32. ~stderr:`Dev_null
              ~env:[|"LANG=C.UTF-8"|] (curl, args) in
          Lwt.finalize (fun () ->
              let config = config_line "header" ("Authorization: Bearer " ^ key) ^
                           config_line "header" "Content-Type: application/json" ^
                           config_line "data-binary" body in
              let write () =
                let* () = Lwt_io.write process#stdin config in
                Lwt_io.close process#stdin in
              let* (), response = Lwt.both (write ()) (read_response process#stdout) in
              let* status = process#status in
              let offset = String.length response - 4 in
              if status <> Unix.WEXITED 0 || offset < 0 || response.[offset] <> '\n' then
                Lwt_result.fail failed
              else match int_of_string_opt (String.sub response (offset + 1) 3) with
                | Some code when code >= 200 && code < 300 -> Lwt_result.return (String.sub response 0 offset)
                | Some (401 | 403) -> Lwt_result.fail unauthorized
                | Some 429 -> Lwt_result.fail rate_limited
                | _ -> Lwt_result.fail bad_response)
            (fun () ->
               (match process#state with Lwt_process.Running -> process#terminate | _ -> ());
               let* _ = process#close in Lwt.return_unit)
      | _ -> Lwt_result.fail failed)
    (function Lwt.Canceled -> Lwt.fail Lwt.Canceled | _ -> Lwt_result.fail failed)
