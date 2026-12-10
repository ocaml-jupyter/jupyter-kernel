(** adapted from https://github.com/jupyter/echo_kernel/blob/main/echo_kernel/kernel.py *)
open Jupyter_kernel

let exec ~count s =
  ignore count;
  Lwt.return_ok (Client.Kernel.ok (Some s))

let kernel =
  Client.Kernel.make
    ~banner:"Echo kernel - as useful as a parrot"
    ~file_extension:".txt"
    ~mime_type:"text/plain"
    ~language_version:[0; 1]
    ~language:"echo"
    ~exec
    ()


let () = Lwt_main.run @@
  let usage = "echo" (* FIXME wut? *) in
  let config = Client_main.mk_config ~usage () in
  Client_main.main ~config ~kernel
