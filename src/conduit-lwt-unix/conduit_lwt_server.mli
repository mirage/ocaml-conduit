val close : 'a Lwt_io.channel * 'b Lwt_io.channel -> unit Lwt.t
val set_max_active : int -> unit
val listen : ?backlog:int -> Unix.sockaddr -> Lwt_unix.file_descr Lwt.t
val with_socket : Unix.sockaddr -> (Lwt_unix.file_descr -> 'a Lwt.t) -> 'a Lwt.t

val handshake :
  ?handshake_timeout:int ->
  Lwt_unix.file_descr ->
  (unit -> 'a Lwt.t) ->
  'a Lwt.t
(** [handshake ?handshake_timeout fd f] runs the TLS handshake [f] on the
    accepted connection [fd]. If [f] fails, or takes more than
    [handshake_timeout] seconds (30 by default), [fd] is closed and the promise
    is rejected, with {!Lwt_unix.Timeout} in the second case. *)

val process_accept :
  ?timeout:int ->
  (Lwt_unix.file_descr -> 'a Lwt_io.channel -> 'b Lwt_io.channel -> unit Lwt.t) ->
  Lwt_unix.file_descr * 'a Lwt_io.channel * 'b Lwt_io.channel ->
  unit Lwt.t
(** [process_accept ?timeout callback (fd, ic, oc)] runs [callback] on a TLS
    connection, for at most [timeout] seconds (no limit by default), and closes
    the connection. Before closing, it reads and drops what the peer still
    sends, until the peer closes its side or sends nothing for 5 seconds. The
    peer has at most 30 seconds in all to receive the end of the output, then
    [fd] is closed anyway. *)

val init :
  ?stop:unit Lwt.t ->
  (Lwt_unix.file_descr * Lwt_unix.sockaddr -> unit Lwt.t) ->
  Lwt_unix.file_descr ->
  unit Lwt.t
