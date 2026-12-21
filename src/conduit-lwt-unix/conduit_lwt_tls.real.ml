(*
 * Copyright (c) 2014 Hannes Mehnert <hannes@mehnert.org>
 *
 * Permission to use, copy, modify, and distribute this software for any
 * purpose with or without fee is hereby granted, provided that the above
 * copyright notice and this permission notice appear in all copies.
 *
 * THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES
 * WITH REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF
 * MERCHANTABILITY AND FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR
 * ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES
 * WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS, WHETHER IN AN
 * ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION, ARISING OUT OF
 * OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS SOFTWARE.
 *
 *)

open Lwt.Infix

module X509 = struct
  let private_of_pems ~cert ~priv_key = X509_lwt.private_of_pems ~cert ~priv_key

  type authenticator = X509.Authenticator.t

  let default_authenticator =
    lazy
      (match Ca_certs.authenticator () with
      | Ok a -> a
      | Error (`Msg msg) -> failwith msg)
end

module Client = struct
  let config ?certificates authenticator =
    match Tls.Config.client ~authenticator ?certificates () with
    | Error (`Msg msg) -> failwith ("tls configuration problem: " ^ msg)
    | Ok config -> config

  let connect ?src ?certificates ~authenticator host sa =
    Conduit_lwt_server.with_socket sa (fun fd ->
        (match src with
        | None -> Lwt.return_unit
        | Some src_sa -> Lwt_unix.bind fd src_sa)
        >>= fun () ->
        let config = config ?certificates authenticator in
        Lwt_unix.connect fd sa >>= fun () ->
        Tls_lwt.Unix.client_of_fd config ~host fd >|= fun t ->
        let ic, oc = Tls_lwt.of_t t in
        (fd, ic, oc))

  let tunnel ?certificates ~authenticator host channels =
    let config = config ?certificates authenticator in
    Tls_lwt.Unix.client_of_channels config ~host channels >|= fun t ->
    Tls_lwt.of_t t
end

(* As with OpenSSL, closing [oc] ends the TLS session, and closing [ic] closes
   the socket, so that the server can read the input in between. tls-lwt still
   closes the socket with [oc] when the input was closed first, or when the
   session failed. *)
let server_channels t =
  let ic =
    Lwt_io.make ~mode:Lwt_io.input
      ~close:(fun () -> Tls_lwt.Unix.close t)
      (Tls_lwt.Unix.read_bytes t)
  in
  let oc =
    Lwt_io.make ~mode:Lwt_io.output
      ~close:(fun () -> Tls_lwt.Unix.shutdown t `write)
      (fun buffer offset length ->
        Tls_lwt.Unix.write_bytes t buffer offset length >|= fun () -> length)
  in
  (ic, oc)

module Server = struct
  let init' ?backlog ?stop ?timeout ?handshake_timeout tls sa callback =
    sa
    |> Conduit_lwt_server.listen ?backlog
    >>= Conduit_lwt_server.init ?stop (fun (fd, addr) ->
            Conduit_lwt_server.handshake ?handshake_timeout fd (fun () ->
                Tls_lwt.Unix.server_of_fd tls fd >|= fun t ->
                let ic, oc = server_channels t in
                (fd, ic, oc))
            >>= Conduit_lwt_server.process_accept ?timeout (callback addr))

  let init ?backlog ~certfile ~keyfile ?stop ?timeout ?handshake_timeout sa
      callback =
    X509_lwt.private_of_pems ~cert:certfile ~priv_key:keyfile
    >>= fun certificate ->
    match Tls.Config.server ~certificates:(`Single certificate) () with
    | Error (`Msg msg) -> failwith ("tls configuration problem: " ^ msg)
    | Ok config ->
        init' ?backlog ?stop ?timeout ?handshake_timeout config sa callback
end

let available = true
