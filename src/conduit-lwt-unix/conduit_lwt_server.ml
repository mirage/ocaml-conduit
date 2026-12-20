open Lwt.Infix

let src = Logs.Src.create "conduit_lwt_server" ~doc:"Conduit Lwt transport"

module Log = (val Logs.src_log src : Logs.LOG)

let safe_close t =
  Lwt.catch (fun () -> Lwt_io.close t) (fun _ -> Lwt.return_unit)

let close (ic, oc) = safe_close oc >>= fun () -> safe_close ic

let with_socket sockaddr f =
  let fd =
    Lwt_unix.socket (Unix.domain_of_sockaddr sockaddr) Unix.SOCK_STREAM 0
  in
  Lwt.catch
    (fun () -> f fd)
    (fun e ->
      Lwt.catch (fun () -> Lwt_unix.close fd) (fun _ -> Lwt.return_unit)
      >>= fun () -> Lwt.reraise e)

let listen ?(backlog = 128) sa =
  with_socket sa (fun fd ->
      Lwt_unix.(setsockopt fd SO_REUSEADDR true);
      Lwt_unix.bind fd sa >|= fun () ->
      Lwt_unix.listen fd backlog;
      Lwt_unix.set_close_on_exec fd;
      fd)

let handshake ?(handshake_timeout = 30) fd f =
  Lwt.catch
    (fun () -> Lwt_unix.with_timeout (float_of_int handshake_timeout) f)
    (fun exn -> Lwt_unix.close fd >>= fun () -> Lwt.reraise exn)

(* Closing a TLS connection flushes the output and ends the TLS session. This
   needs a limit, as the peer may never read. *)
let close_timeout = 30.

(* Closing a socket with unread input resets the connection, and the client
   loses what it has not read yet. So, as nginx does, the server shuts down its
   side, then reads and drops the input until the client closes its side, or
   sends nothing for [linger_timeout] seconds. *)
let linger_timeout = 5.

let rec drop_input fd buffer =
  Lwt_unix.with_timeout linger_timeout (fun () ->
      Lwt_unix.read fd buffer 0 (Bytes.length buffer))
  >>= function
  | 0 -> Lwt.return_unit
  | _ ->
      (* A client that sends fast enough would never let the read wait. *)
      Lwt.pause () >>= fun () -> drop_input fd buffer

(* [fd] may be closed already: after the time limit, or by tls-lwt when the
   input was closed first or the session failed. *)
let linger fd =
  match Lwt_unix.state fd with
  | Lwt_unix.Closed | Lwt_unix.Aborted _ -> Lwt.return_unit
  | Lwt_unix.Opened ->
      Lwt.catch
        (fun () ->
          Lwt_unix.shutdown fd Unix.SHUTDOWN_SEND;
          drop_input fd (Bytes.create 4096))
        (function
          | Lwt_unix.Timeout -> Lwt.return_unit
          | Unix.Unix_error (error, _, _) ->
              Log.debug (fun m ->
                  m "Error while closing a connection: %s"
                    (Unix.error_message error));
              Lwt.return_unit
          | exn -> Lwt.reraise exn)

let close_tls fd (ic, oc) =
  Lwt.finalize
    (fun () ->
      Lwt.pick
        [
          ( safe_close oc >>= fun () ->
            linger fd >>= fun () -> safe_close ic );
          Lwt_unix.sleep close_timeout;
        ])
    (fun () ->
      (* The cancelled [close] may not close [fd]: with OpenSSL, it tries to
         end the TLS session again, which blocks again. *)
      match Lwt_unix.state fd with
      | Lwt_unix.Closed -> Lwt.return_unit
      | Lwt_unix.Opened | Lwt_unix.Aborted _ -> Lwt_unix.close fd)

let process_accept ?timeout callback (fd, ic, oc) =
  let c = callback fd ic oc in
  let events =
    match timeout with
    | None -> [ c ]
    | Some t -> [ c; Lwt_unix.sleep (float_of_int t) ]
  in
  Lwt.finalize (fun () -> Lwt.pick events) (fun () -> close_tls fd (ic, oc))

(* File descriptors are a global resource so this has to be a global limit too *)
let maxactive = ref None
let active = ref 0
let cond = Lwt_condition.create ()
let connected () = incr active

let disconnected () =
  decr active;
  Lwt_condition.broadcast cond ()

let rec throttle () =
  match !maxactive with
  | Some limit when !active > limit -> Lwt_condition.wait cond >>= throttle
  | _ -> Lwt.return_unit

let set_max_active max_active =
  maxactive := Some max_active;
  Lwt_condition.broadcast cond ()

let run_handler handler v =
  Lwt.async (fun () ->
      Lwt.try_bind
        (fun () -> handler v)
        (fun () ->
          disconnected ();
          Lwt.return_unit)
        (fun x ->
          disconnected ();
          (match x with
          | Lwt.Canceled -> ()
          | ex ->
              Log.warn (fun f ->
                  f "Uncaught exception in handler: %s" (Printexc.to_string ex)));
          Lwt.return_unit))

let init ?(stop = fst (Lwt.wait ())) handler fd =
  let stop = Lwt.map (fun () -> `Stop) stop in
  let rec loop () =
    Lwt.try_bind
      (fun () ->
        connected ();
        throttle () >>= fun () ->
        let accept = Lwt.map (fun v -> `Accept v) (Lwt_unix.accept fd) in
        Lwt.choose [ accept; stop ] >|= function
        | `Stop ->
            Lwt.cancel accept;
            `Stop
        | `Accept _ as x -> x)
      (function
        | `Stop ->
            disconnected ();
            Lwt.return_unit
        | `Accept v ->
            run_handler handler v;
            loop ())
      (fun exn ->
        disconnected ();
        match exn with
        | Lwt.Canceled -> Lwt.return_unit
        | ex ->
            Log.warn (fun f ->
                f "Uncaught exception accepting connection: %s"
                  (Printexc.to_string ex));
            Lwt.pause () >>= loop)
  in
  Lwt.finalize loop (fun () -> Lwt_unix.close fd)
