val recompile
  :  ?force:bool
  -> [> [> `Generic ] Eio.Process.mgr_ty ] Eio.Process.mgr
  -> fs:[> Eio__.Fs.dir_ty ] Eio.Path.t
  -> bool
