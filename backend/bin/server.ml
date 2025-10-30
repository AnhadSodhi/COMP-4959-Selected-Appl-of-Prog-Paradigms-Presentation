module DB = struct 
  let db = Sqlite3.db_open "dictionary.db"

  let init () = 
    let sql = 
      "CREATE TABLE IF NOT EXISTS dictionary ( \
        word TEXT PRIMARY KEY NOT NULL, \
        definition TEXT NOT NULL \
      )"
    in 
    match Sqlite3.exec db sql with 
    | Sqlite3.Rc.OK -> () 
    | rc -> 
      failwith (Printf.sprintf "SQLite init error (%s): %s"
      (Sqlite3.Rc.to_string rc) (Sqlite3.errmsg db))
  
  let get_definition word = 
    let stmt = 
      Sqlite3.prepare db (* compile query to bytecode *)
        "SELECT definition FROM dictionary WHERE word = ?"
    in 
    let finalize () = ignore (Sqlite3.finalize stmt) in (* finalize() = free(), ignore is the same as semicolon *)
    Fun.protect (* runs operation with a cleanup function even if it fails, like try/finally *)
      ~finally:finalize
      (fun () ->
        match Sqlite3.bind stmt 1 (Sqlite3.Data.TEXT word) with (* inject the word into the sql query *)
        | rc when rc <> Sqlite3.Rc.OK ->
            failwith
              (Printf.sprintf "SQLite bind error: %s" (Sqlite3.Rc.to_string rc))
        | _ -> (
            match Sqlite3.step stmt with (* iterate through results (rows returned) *)
            | Sqlite3.Rc.ROW -> (
                match Sqlite3.column stmt 0 with (* get value from column *)
                | Sqlite3.Data.TEXT s -> Some s
                | _ -> None)
            | Sqlite3.Rc.DONE -> None (* word not found *)
            | rc ->
                failwith
                  (Printf.sprintf "SQLite step error: %s"
                    (Sqlite3.Rc.to_string rc))))

  let upsert_word word definition = (* insert/update as one function *)
    let stmt = 
      Sqlite3.prepare db 
      "INSERT OR REPLACE INTO dictionary(word, definition) VALUES (?, ?)"
    in 
    let finalize () = ignore (Sqlite3.finalize stmt) in 
    let rc1 = Sqlite3.bind stmt 1 (Sqlite3.Data.TEXT word) in 
    let rc2 = Sqlite3.bind stmt 2 (Sqlite3.Data.TEXT definition) in 
    if rc1 <> Sqlite3.Rc.OK || rc2 <> Sqlite3.Rc.OK then (
      finalize (); Error "SQLite bind error")
  else 
    let rc = Sqlite3.step stmt in 
    finalize();
    match rc with 
    | Sqlite3.Rc.DONE -> Ok () 
    | rc -> 
        Error (Printf.sprintf "SQLite insert error: %s"
        (Sqlite3.Rc.to_string rc))
    end

(* Phantom types! (type annotation) *)
(* status is optional, defaulting to `OK (polymorphic variant, like an Elixir atom)*)
let respond_json ?(status = `OK) (json : Yojson.Basic.t) = 
  Dream.respond ~status
  ~headers:[ ("Content-Type", "application/json") ]
  (Yojson.Basic.to_string json)
  

let handle_get req = 
  match Dream.query req "word" with (* word is a url arg from GET *)
  | None -> 
    respond_json ~status:`Bad_Request 
    (`Assoc (* response body *)
      [ ("error", `String "Missing 'word' query parameter") ]) (* json: {"error": "..."} *)
  | Some word -> (
    match DB.get_definition word with 
    | Some def -> respond_json (`Assoc [ ("message", `String def) ])
    | None -> respond_json ~status:`Not_Found 
      (`Assoc [ ("error", `String "Word not found") ])
  )

let handle_post req = 
  let open Lwt.Infix in (* make some convenient operators *)
  Dream.body req >>= fun body -> (* who remembers monads? this is 'bind' *)
  let parsed =
    try Ok (Yojson.Basic.from_string body) with _ -> Error "Invalid JSON"
  in
  match parsed with
  | Error msg ->
      respond_json ~status:`Bad_Request (`Assoc [ ("error", `String msg) ])
  | Ok (`Assoc props) -> (
      let find k = List.assoc_opt k props in (* helper function for finding values in a JSON obj *)
      match (find "word", find "definition") with
      | Some (`String word), Some (`String def) -> (
          match DB.upsert_word word def with
          | Ok () ->
              respond_json (`Assoc [ ("message", `String "success") ])
          | Error e ->
              respond_json ~status:`Internal_Server_Error
                (`Assoc [ ("error", `String e) ]))
      | _ ->
          respond_json ~status:`Bad_Request
            (`Assoc
               [ ( "error", `String "Expected string fields 'word' and 'definition'" ); ]))
  | Ok _ ->
      respond_json ~status:`Bad_Request
        (`Assoc [ ("error", `String "Expected JSON object") ])

let allowed_origin = "http://localhost:3000" (* CORS *)
let cors_middleware handler request =
  let open Lwt.Infix in
  if Dream.method_ request = `OPTIONS then (* preflight (OPTIONS) request *)
    Dream.respond ~status:`OK
      ~headers:[
        ("Access-Control-Allow-Origin", allowed_origin);
        ("Access-Control-Allow-Methods", "GET, POST, OPTIONS");
        ("Access-Control-Allow-Headers", "Content-Type");
      ]
      ""
  else (* not an OPTIONS request *)
    handler request >>= fun response ->
    Dream.add_header response "Access-Control-Allow-Origin" allowed_origin;
    Dream.add_header response "Access-Control-Allow-Methods" "GET, POST, OPTIONS";
    Dream.add_header response "Access-Control-Allow-Headers" "Content-Type";
    Lwt.return response

let () = 
  DB.init ();
  Dream.run
  @@ Dream.logger 
  @@ cors_middleware
  @@ Dream.router [
    Dream.get "/get" handle_get;
    Dream.post "/post" handle_post
  ]
