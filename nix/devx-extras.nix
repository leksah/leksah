# What the devx workflows (.github/workflows/devx-*.yml) need beyond the
# haskell.nix devx shells.
#
# gtk: the C libraries of the Linux front end (exe:leksah: GTK4 + WebKitGTK
# 6.0, via haskell-gi); a devx shell only carries openssl, pcre2 and zlib.
# The workflow runs
#
#   nix print-dev-env --json -f nix/devx-extras.nix gtk
#
# and hands the resulting PKG_CONFIG_PATH and XDG_DATA_DIRS (the .gir files
# haskell-gi's Setup reads) to the devx shell, whose own setup hooks append
# to them rather than replace them.
#
# closurecompiler: for docs/website/try/minify-leksah-js.sh (the JS demo).
#
# nixpkgs is the one in flake.lock (haskell.nix's nixpkgs-unstable), read
# here directly so CI fetches nixpkgs only: evaluating the flake would fetch
# and evaluate haskell.nix too, which is what the devx shells avoid.
let
  lock = builtins.fromJSON (builtins.readFile ../flake.lock);
  # root.inputs.nixpkgs is a follows path (["haskellNix" "nixpkgs-unstable"]).
  nodeName =
    let ref = lock.nodes.${lock.root}.inputs.nixpkgs; in
    if builtins.isList ref
    then builtins.foldl' (node: input: lock.nodes.${node}.inputs.${input})
      (builtins.head ref) (builtins.tail ref)
    else ref;
  locked = lock.nodes.${nodeName}.locked;
  nixpkgs = builtins.fetchTree {
    inherit (locked) type owner repo rev narHash;
  };
  pkgs = import nixpkgs { system = builtins.currentSystem; };
in
{
  inherit (pkgs) closurecompiler;
  gtk = pkgs.mkShell {
    name = "leksah-devx-gtk";
    # gobject-introspection's setup hook adds every input's share/ to
    # XDG_DATA_DIRS (where the .gir files are) and its typelibs to
    # GI_TYPELIB_PATH; pkg-config's adds the .pc directories.
    nativeBuildInputs = [ pkgs.pkg-config pkgs.gobject-introspection ];
    buildInputs = with pkgs; [
      gtk4
      webkitgtk_6_0
      libsoup_3
      glib
      gobject-introspection
      graphene
      harfbuzz
      cairo
      pango
      gdk-pixbuf
      # ATK (gi-webkit -> gi-atk); it is part of at-spi2-core now.
      at-spi2-core
      # Only in .pc files' Requires.private, so nixpkgs doesn't propagate
      # them, but cabal also asks pkg-config for the --static flags, which
      # need every one (Ubuntu's -dev packages depend on them).
      libsysprof-capture
      libxdmcp
      libxt
      pcre2
      libuuid
      lzo
      libselinux
      libsepol
      fribidi
      sqlite
      libpsl
      libthai
      libdatrie
      nghttp2
    ];
  };
}
