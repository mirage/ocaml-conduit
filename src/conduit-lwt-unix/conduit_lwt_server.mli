val close : 'a Lwt_io.channel * 'b Lwt_io.channel -> unit Lwt.t
val set_max_active : int -> unit
val listen : ?backlog:int -> Unix.sockaddr -> Lwt_unix.file_descr Lwt.t
val with_socket : Unix.sockaddr -> (Lwt_unix.file_descr -> 'a Lwt.t) -> 'a Lwt.t

val process_accept :
  ?timeout:int ->
  (Lwt_unix.file_descr -> 'a Lwt_io.channel -> 'b Lwt_io.channel -> unit Lwt.t) ->
  Lwt_unix.file_descr * 'a Lwt_io.channel * 'b Lwt_io.channel ->
  unit Lwt.t
(** [process_accept ?timeout callback (fd, ic, oc)] runs [callback] on a TLS
    connection, for at most [timeout] seconds (no limit by default), and closes
    the connection. The peer has 30 seconds to receive the end of the output and
    to end the TLS session, then [fd] is closed anyway. *)

val init :
  ?stop:unit Lwt.t ->
  (Lwt_unix.file_descr * Lwt_unix.sockaddr -> unit Lwt.t) ->
  Lwt_unix.file_descr ->
  unit Lwt.t
