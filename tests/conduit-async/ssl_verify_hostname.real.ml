(* A TLS client checks that the certificate of the server was issued for the
   hostname of its configuration. The certificate of the test server is for
   localhost and 127.0.0.1. *)

open Core
open Async
module Config = Conduit_async.V2.Ssl.Config

let server () =
  Conduit_async.V2.serve ~on_handler_error:`Ignore
    (`OpenSSL (`Crt_file_path "localhost.pem", `Key_file_path "localhost.key"))
    Tcp.Where_to_listen.of_port_chosen_by_os
    (fun _address reader writer ->
      Writer.write_line writer "ok";
      Writer.flushed writer >>= fun () ->
      (* The server closes the connection when this returns, and the answer can
         be lost if it is still in the pipes of async_ssl: wait for the client
         to close first. *)
      Clock.with_timeout (sec 5.) (Reader.drain reader) >>| fun _ -> ())
  >>| Tcp.Server.listening_on

let connect port config =
  Monitor.try_with (fun () ->
      Conduit_async.V2.connect
        (`OpenSSL (Ipaddr.V4 Ipaddr.V4.localhost, port, config))
      >>= fun (reader, writer) ->
      Reader.read_line reader >>= fun line ->
      Writer.close writer >>= fun () ->
      Reader.close reader >>| fun () -> line)
  >>| function
  | Ok (`Ok "ok") -> `Accepted
  | Ok (`Ok line) -> `Failed ("unexpected answer: " ^ line)
  | Ok `Eof -> `Failed "no answer"
  | Error exn ->
      let message = Exn.to_string exn in
      if String.is_substring message ~substring:"verification failed" then
        `Rejected
      else `Failed message

let create = Config.create ~ca_file:"localhost.pem"

let cases =
  [
    ("the name of the certificate", create ~hostname:"localhost" (), `Accepted);
    ( "the address of the certificate",
      create ~hostname:"127.0.0.1" (),
      `Accepted );
    ("another name", create ~hostname:"other.example" (), `Rejected);
    ("another address", create ~hostname:"127.0.0.2" (), `Rejected);
    ("no name", create (), `Accepted);
    ( "another name, with verify",
      create ~hostname:"other.example" ~verify:(fun _ -> return true) (),
      `Accepted );
    ( "the name of the certificate, with a verify that refuses",
      create ~hostname:"localhost" ~verify:(fun _ -> return false) (),
      `Rejected );
    ( "another name, without Verify_peer",
      create ~hostname:"other.example"
        ~verify_modes:[ Async_ssl.Verify_mode.Verify_none ]
        (),
      `Accepted );
  ]

let to_string = function
  | `Accepted -> "accepted"
  | `Rejected -> "rejected"
  | `Failed message -> "failed (" ^ message ^ ")"

let () =
  let failures =
    Thread_safe.block_on_async_exn (fun () ->
        server () >>= fun port ->
        Deferred.List.filter ~how:`Sequential cases
          ~f:(fun (name, config, expected) ->
            Clock.with_timeout (sec 10.) (connect port config) >>| fun result ->
            let result =
              match result with
              | `Result result -> result
              | `Timeout -> `Failed "timeout"
            in
            let ok = Poly.equal result expected in
            printf "%s: %s, %s\n" name (to_string result)
              (if ok then "OK" else "FAILED, expected " ^ to_string expected);
            not ok))
  in
  if not (List.is_empty failures) then Stdlib.exit 1
