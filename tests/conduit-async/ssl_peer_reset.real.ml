(* A server that closes a TLS connection while the client sends a large amount
   of data: nothing reaches the monitor of the client, which would end the
   program. *)

(* [Unix] of the unix library, which [Async] hides. *)
module Std_unix = Unix
open Async

(* A TLS server, in a system thread, that reads the start of the input, then
   closes the connection with unread input: the system resets it. Its port. *)
let resetting_server () =
  Ssl.init ();
  let context = Ssl.create_context Ssl.TLSv1_2 Ssl.Server_context in
  Ssl.use_certificate context "server.pem" "server.key";
  let socket = Std_unix.socket PF_INET SOCK_STREAM 0 in
  Std_unix.bind socket (ADDR_INET (Std_unix.inet_addr_loopback, 0));
  Std_unix.listen socket 1;
  let port =
    match Std_unix.getsockname socket with
    | ADDR_INET (_, port) -> port
    | ADDR_UNIX _ -> failwith "resetting_server: unexpected address"
  in
  let (_ : Thread.t) =
    Thread.create
      (fun () ->
        let client, _ = Std_unix.accept socket in
        let ssl = Ssl.embed_socket client context in
        Ssl.accept ssl;
        let (_ : int) = Ssl.read ssl (Bytes.create 1000) 0 1000 in
        Std_unix.close client;
        Std_unix.close socket)
      ()
  in
  port

let () =
  let port = resetting_server () in
  let errors = ref [] in
  Thread_safe.block_on_async_exn (fun () ->
      Clock.with_timeout (Core.Time_float.Span.of_sec 10.)
      @@ Monitor.try_with ~extract_exn:true
           ~rest:(`Call (fun exn -> errors := exn :: !errors))
           (fun () ->
             let config =
               Conduit_async.V2.Ssl.Config.create ~ca_file:"server.pem" ()
             in
             Conduit_async.V2.connect
               (`OpenSSL (Ipaddr.V4 Ipaddr.V4.localhost, port, config))
             >>= fun (reader, writer) ->
             Writer.write writer (String.make 10_000_000 'a');
             Reader.read reader (Bytes.create 1)
             >>| fun (_ : int Reader.Read_result.t) -> ())
      >>= fun result ->
      (match result with
      | `Result (Ok ()) -> ()
      | `Result (Error exn) -> errors := exn :: !errors
      | `Timeout -> errors := Failure "the connection did not end" :: !errors);
      (* An error of the connection may come later. *)
      Clock.after (Core.Time_float.Span.of_sec 0.5));
  match !errors with
  | [] -> ()
  | errors ->
      List.iter
        (fun exn -> Stdlib.print_endline ("FAIL " ^ Printexc.to_string exn))
        errors;
      Stdlib.exit 1
