(lang dune 3.23)

(name ghola)

(generate_opam_files true)

(source
 (github ricardomaps/ghola))

(authors "Ricardo Mapurunga Junior <ricardomapurungajunior@proton.me>")

(maintainers "Ricardo Mapurunga Junior <ricardomapurungajunior@proton.me>")

(license MIT)

(package
 (name ghola)
 (synopsis "Xmonad inspired window manager for the River compositor")
 (depends ocaml containers wayland xkbcommon xdg yojson ppx_yojson_conv)
 (tags ()))
