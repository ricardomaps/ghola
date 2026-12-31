{
  ocamlPackages,
  makeWrapper,
  lib,
}:
ocamlPackages.buildDunePackage {
    pname = "ghola";
    version = "0.1.0";

    __structuredAttrs = true;
    strictDeps = true;

    src = ./.;

    nativeBuildInputs = with ocamlPackages; [
      wayland
      makeWrapper
    ];

    propagatedBuildInputs = with ocamlPackages; [
      xkbcommon
      wayland
      xdg
      eio
      eio_main
      containers
      yojson
      ppx_yojson_conv
    ];

    postInstall = ''
      wrapProgram $out/bin/ghola \
        --prefix PATH : ${ with ocamlPackages; lib.makeBinPath [ ocaml findlib ] } \
        --prefix OCAMLPATH : "$out/lib/ocaml/${ocamlPackages.ocaml.version}/site-lib:$OCAMLPATH"
    '';

    passthru.providedSessions = [ "ghola" ];

    meta = {
      mainProgram = "ghola";
      license = lib.licenses.mit;
      homepage = "https://github.com/ricardomaps/ghola";
    };
}

