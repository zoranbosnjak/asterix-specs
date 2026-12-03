{ sources ? import ../nix/sources.nix
, packages ? import sources.nixpkgs {}
, inShell ? null
}:

let
  fontsConf = packages.makeFontsConf {
    fontDirectories = [
      packages.dejavu_fonts
      packages.lora
    ];
  };

  deps = with packages; [
    typst
    pandoc
  ];

  exports = ''
    export FONTCONFIG_FILE="${fontsConf}"
  '';

  drv = packages.stdenv.mkDerivation rec {
    name = "to-pdf";
    src = builtins.filterSource
      (path: type: type != "symlink" || baseNameOf path != "result")
      ./.;
    propagatedBuildInputs = deps;
    nativeBuildInputs = [ packages.makeWrapper ];
    installPhase = exports + ''
      mkdir -p $out/bin
      cp $src/to-pdf $out/bin
      wrapProgram $out/bin/to-pdf --prefix PATH ":" ${packages.pandoc}/bin --prefix PATH ":" ${packages.typst}/bin;
    '';
  } // { inherit env; };

  env = packages.stdenv.mkDerivation rec {
    name = "pandoc-envorinment";
    buildInputs = deps;
    shellHook = exports + ''
    '';
  };

in
  if inShell == false
    then drv
    else if packages.lib.inNixShell then drv.env else drv

