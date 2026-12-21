(* A TLS server must release the connection of a client that does not cooperate,
   and must not lose data. The client and the server run in the same process,
   and the tests run at the same time. *)

open Lwt.Infix

(* More than the 30 seconds given to close a connection. *)
let delay = 45.

(* Ports that were free a moment ago, all different: [serve] takes no socket in
   TLS mode. *)
let free_ports n =
  let sockets =
    List.init n (fun _ ->
        let s = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
        Unix.bind s (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
        s)
  in
  let port s =
    match Unix.getsockname s with
    | Unix.ADDR_INET (_, port) -> port
    | Unix.ADDR_UNIX _ -> failwith "free_ports: unexpected address"
  in
  let ports = List.map port sockets in
  List.iter Unix.close sockets;
  ports

let address port = Unix.ADDR_INET (Unix.inet_addr_loopback, port)
let client_ctx () = Ssl.create_context Ssl.TLSv1_3 Ssl.Client_context

(* Try again for a while: the server may not be listening yet. *)
let rec retry ?(attempts = 100) connect =
  Lwt.catch connect (function
    | Unix.Unix_error (Unix.ECONNREFUSED, _, _) when attempts > 0 ->
        Lwt_unix.sleep 0.05 >>= fun () -> retry ~attempts:(attempts - 1) connect
    | exn -> Lwt.reraise exn)

let connect port =
  retry (fun () ->
      let fd = Lwt_unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
      Lwt.catch
        (fun () -> Lwt_unix.connect fd (address port) >|= fun () -> fd)
        (fun exn -> Lwt_unix.close fd >>= fun () -> Lwt.reraise exn))

let connect_tls port =
  connect port >>= fun fd -> Lwt_ssl.ssl_connect fd (client_ctx ())

let server_fd = function
  | Conduit_lwt_unix.TCP { fd; _ } -> fd
  | Tunnel _ | Domain_socket _ | Vchan _ -> failwith "unexpected flow"

let rec wait_closed fd =
  match Lwt_unix.state fd with
  | Lwt_unix.Closed -> Lwt.return_unit
  | Opened | Aborted _ -> Lwt_unix.sleep 0.05 >>= fun () -> wait_closed fd

(* Writes to [oc] until it fails. *)
let rec write_forever oc =
  Lwt_io.write oc (String.make 65_536 'x') >>= fun () -> write_forever oc

(* [client accepted] runs against a server with the callback [handler].
   [accepted] is the descriptor of the server once [handler] is called. *)
let with_server ?timeout ?handshake_timeout mode handler client =
  let stop, do_stop = Lwt.wait () in
  let accepted, set_accepted = Lwt.wait () in
  Conduit_lwt_unix.init ~src:"127.0.0.1" () >>= fun ctx ->
  let server =
    Conduit_lwt_unix.serve ?timeout ?handshake_timeout ~stop ~on_exn:ignore ~ctx
      ~mode (fun flow ic oc ->
        Lwt.wakeup_later set_accepted (server_fd flow);
        handler ic oc)
  in
  Lwt.finalize
    (fun () ->
      Lwt_unix.with_timeout delay (fun () ->
          Lwt.pick
            [
              client accepted;
              (server >>= fun () -> Lwt.fail_with "the server stopped");
            ]))
    (fun () ->
      Lwt.wakeup_later do_stop ();
      server)

(* The client reads the answer, then neither answers the close_notify nor closes
   its side: the server does not wait for it, beyond the 5 seconds given to the
   input. *)
let silent_after_answer mode port =
  with_server mode
    (fun _ic oc -> Lwt_io.write oc "foo")
    (fun accepted ->
      connect_tls port >>= fun sock ->
      Lwt_ssl.read sock (Bytes.create 3) 0 3 >>= fun _ ->
      accepted >>= fun fd ->
      Lwt_unix.with_timeout 10. (fun () -> wait_closed fd) >>= fun () ->
      Lwt_ssl.close sock)

(* The handler returns while a write that the client never reads is still
   blocked: the server closes the connection after 30 seconds. *)
let blocked_close mode port =
  with_server mode
    (fun _ic oc ->
      (* The write fails once the connection is closed. *)
      Lwt.async (fun () ->
          Lwt.catch (fun () -> write_forever oc) (fun _ -> Lwt.return_unit));
      Lwt.return_unit)
    (fun accepted ->
      connect_tls port >>= fun sock ->
      accepted >>= wait_closed >>= fun () -> Lwt_ssl.close sock)

(* The client does not read the answer, which fills the buffers. *)
let unread_answer mode port =
  with_server ~timeout:1 mode
    (fun _ic oc -> write_forever oc)
    (fun accepted ->
      connect_tls port >>= fun sock ->
      accepted >>= wait_closed >>= fun () -> Lwt_ssl.close sock)

(* What the client read before the connection ended. *)
let rec read_all sock buffer n =
  Lwt.try_bind
    (fun () -> Lwt_ssl.read sock buffer 0 (Bytes.length buffer))
    (function 0 -> Lwt.return n | k -> read_all sock buffer (n + k))
    (fun _ -> Lwt.return n)

(* The server answers 1 MB and closes the connection, while the client, which
   reads late, has sent something that the server did not read: closing the
   socket at once would reset the connection, and the client would lose the end
   of the answer. *)
let late_reader before mode port =
  let size = 1_000_000 in
  with_server mode
    (fun _ic oc -> Lwt_io.write oc (String.make size 'x'))
    (fun _accepted ->
      connect_tls port >>= fun sock ->
      before sock >>= fun () ->
      Lwt_unix.sleep 1. >>= fun () ->
      read_all sock (Bytes.create 65_536) 0 >>= fun n ->
      Lwt_ssl.close sock >>= fun () ->
      if n = size then Lwt.return_unit
      else Printf.ksprintf Lwt.fail_with "received %d bytes of %d" n size)

let unread_input =
  late_reader (fun sock ->
      Lwt_ssl.write sock (Bytes.of_string "hello") 0 5 >|= fun (_ : int) -> ())

let client_closes_first =
  late_reader (fun sock -> Lwt_ssl.close_notify sock >|= fun (_ : bool) -> ())

(* The client writes and closes before the server reads. With TLS 1.3, the
   client has then not read the session tickets of the server: if it closed its
   socket at once, the end of the data would be lost. *)
let slow_reader mode port =
  let size = 3_000_000 in
  let received, set_received = Lwt.wait () in
  with_server mode
    (fun ic _oc ->
      Lwt_unix.sleep 0.5 >>= fun () ->
      Lwt.try_bind
        (fun () -> Lwt_io.read ic)
        (fun s -> Lwt.return (Lwt.wakeup_later set_received (String.length s)))
        (fun exn -> Lwt.return (Lwt.wakeup_later_exn set_received exn)))
    (fun _accepted ->
      retry (fun () ->
          Conduit_lwt_unix_ssl.Client.connect ~ctx:(client_ctx ())
            ~verify:{ hostname = false; ip = false }
            (address port))
      >>= fun (_fd, ic, oc) ->
      Lwt_io.write oc (String.make size 'x') >>= fun () ->
      Lwt_io.close oc >>= fun () ->
      Lwt_io.close ic >>= fun () ->
      received >>= fun n ->
      if n = size then Lwt.return_unit
      else Printf.ksprintf Lwt.fail_with "received %d bytes of %d" n size)

(* The client connects and sends nothing: the server closes the connection. *)
let no_handshake mode port =
  with_server ~handshake_timeout:1 mode
    (fun _ic _oc -> Lwt.return_unit)
    (fun _accepted ->
      connect port >>= fun fd ->
      Lwt_unix.with_timeout 10. (fun () ->
          Lwt_unix.read fd (Bytes.create 1) 0 1)
      >>= fun n ->
      Lwt_unix.close fd >>= fun () ->
      if n = 0 then Lwt.return_unit else Lwt.fail_with "unexpected data")

(* [handshake_timeout] does not apply once the handshake is done. *)
let slow_answer mode port =
  with_server ~handshake_timeout:1 mode
    (fun _ic oc -> Lwt_unix.sleep 1.5 >>= fun () -> Lwt_io.write oc "foo")
    (fun _accepted ->
      connect_tls port >>= fun sock ->
      Lwt_ssl.read sock (Bytes.create 3) 0 3 >>= fun n ->
      Lwt_ssl.close sock >>= fun () ->
      if n = 3 then Lwt.return_unit else Lwt.fail_with "no answer")

let tests =
  [
    ("no handshake", no_handshake);
    ("slow answer", slow_answer);
    ("blocked close", blocked_close);
    ("unread answer", unread_answer);
    ("slow reader", slow_reader);
    ("unread input", unread_input);
    ("client closes first", client_closes_first);
    ("silent after the answer", silent_after_answer);
  ]

let backends =
  let config port =
    ( `Crt_file_path "tls_server.pem",
      `Key_file_path "tls_server.key",
      `No_password,
      `Port port )
  in
  ("openssl", fun port -> `OpenSSL (config port))
  ::
  (if Conduit_lwt_tls.available then
     [ ("native", fun port -> `TLS_native (config port)) ]
   else [])

let rec run ?(attempts = 5) (((backend, mode), (name, test)) as case) port =
  Lwt.try_bind
    (fun () -> test (mode port) port)
    (fun () ->
      Printf.printf "%s, %s: OK\n%!" backend name;
      Lwt.return_true)
    (function
      | Unix.Unix_error (Unix.EADDRINUSE, _, _) when attempts > 0 ->
          (* Another program took the port in the meantime. *)
          run ~attempts:(attempts - 1) case (List.hd (free_ports 1))
      | exn ->
          Printf.printf "%s, %s: FAILED (%s)\n%!" backend name
            (Printexc.to_string exn);
          Lwt.return_false)

let () =
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  let cases =
    List.concat_map (fun b -> List.map (fun t -> (b, t)) tests) backends
  in
  let results =
    Lwt_main.run
      (Lwt.all
         (List.map2
            (fun case port -> run case port)
            cases
            (free_ports (List.length cases))))
  in
  (* Not [exit], which would wait for the channels that are still open. *)
  Unix._exit (if List.for_all Fun.id results then 0 else 1)
