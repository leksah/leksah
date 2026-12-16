{ pkgs, config, ... }:
(
let
  sources = import ./sources.nix {};
  optionalAttrs = b: a: if b then a else {};
  system = null;
  isGhc914sh = config.compiler-nix-name == "ghc914-sh";
  # GHC 9.14 (stable-haskell fork): C-only "clib" packages have no Haskell
  # deps, so no rts unit lands in their per-component package DB and GHC's
  # mkUnitState check panics ("The RTS for rts:nonthreaded-nodebug is
  # missing").  The fork's -no-rts flag bypasses the check — the same
  # treatment the compiler's own libffi-clib gets during its bootstrap.
  # This must live in the cabal.project text (not nix-module ghcOptions):
  # package ghc-options enter cabal's UnitId hash, so the v2 slice
  # builder's plan-time and build-time views have to agree on them.
  clibNoRts = pkgs.lib.optionalString isGhc914sh ''
    package libyaml-clib
      ghc-options: -no-rts
  '';
  # Hackage packages whose released code doesn't compile against the
  # stable-haskell fork's Cabal 3.17 / ghc-9.14 API.  The fix is applied
  # to the hackage source here and the PATCHED source is handed to the
  # cabal solver as a local `packages:` entry (cabalProjectLocal below),
  # so the plan and the build see the same code — patching behind the
  # solver's back would leave plan-nix computed from the unpatched index.
  patchedHackage = name: version: patch: pkgs.applyPatches {
    name = "${name}-${version}-patched";
    src = pkgs.haskell-nix.hackageTarball { inherit name version; };
    patches = [ patch ];
  };
  # cabal-doctest: custom-setup dep of xml-conduit and haskell-gi; the
  # fork's Cabal 3.17 split Verbosity into VerbosityFlags + handles.
  # Its tarball .cabal caps Cabal <3.16, hence the allow-newer (the
  # patched code is CPP-guarded for both APIs).
  cabalDoctestPatched = pkgs.lib.optionalString isGhc914sh ''
    packages: ${patchedHackage "cabal-doctest" "1.0.12" ./patches/cabal-doctest-cabal-3.17.patch}
    allow-newer: cabal-doctest:Cabal
  '';
  # posix-pty's C shim assumes non-glibc Linux is BSD and includes
  # <libutil.h>; musl is Linux with forkpty in <pty.h>, so the musl cross
  # (leksah-warp static tarball) fails with "libutil.h: No such file or
  # directory".  Patch the include guard to detect __linux__; a no-op on
  # glibc/darwin, and patched here (not packages.posix-pty.patches) so the
  # solver plans against the same source the slice builds.
  posixPtyPatched = pkgs.lib.optionalString pkgs.stdenv.hostPlatform.isMusl ''
    packages: ${patchedHackage "posix-pty" "0.2.2" ./patches/posix-pty-musl.patch}
  '';
  # aarch64-darwin: GHC's in-process runtime linker places each object it
  # loads for Template Haskell somewhere in the address space and fails once
  # a relocation target is more than 4 GB away ("internal error: Relocation
  # target for GOT_LOAD_PAGE21 out of range").  lsp-types' TH splices load
  # enough code (60-odd dependencies) to hit that every time with
  # ghc914-sh; the external interpreter (ghc-iserv, a fresh process that
  # loads only what the splices need) builds it.  In cabal.project text,
  # not nix-module ghcOptions, for the reason given at clibNoRts.
  darwinExternalInterpreter = pkgs.lib.optionalString
      (pkgs.stdenv.hostPlatform.isDarwin && pkgs.stdenv.hostPlatform.isAarch64) ''
    package lsp-types
      ghc-options: -fexternal-interpreter
  '';
  # The same failure in HLS's own TH (hls-semantic-tokens-plugin's splices
  # load ghcide and the ghc library).  Only for the HLS tool's project.
  hlsDarwinExternalInterpreter = pkgs.lib.optionalString
      (pkgs.stdenv.hostPlatform.isDarwin && pkgs.stdenv.hostPlatform.isAarch64) ''
    package haskell-language-server
      ghc-options: -fexternal-interpreter
  '';
  # Under the v2 slice builder a slice builds one component, but cabal's
  # solver still resolves the whole package, executables included.  The
  # stable-haskell mingw compiler preinstalls no boot libraries (they are
  # slices too), so an executable-only dependency that is not in the
  # library's closure is simply absent and the slice fails to solve.
  # aeson-pretty's exe wants cmdargs -> process; build it library-only.
  #
  # jsaddle-webview2's C shim needs WebView2.h (nothing from the SDK is
  # linked).  It goes in cabal.project, not the component's configureFlags:
  # the v2 slice builder ignores configureFlags, and here the plan sees the
  # same include dir the slice builds with.
  windowsProjectLocal = pkgs.lib.optionalString pkgs.stdenv.hostPlatform.isWindows ''
    package aeson-pretty
      flags: +lib-only
    package jsaddle-webview2
      extra-include-dirs: ${webview2-include}
  '';
  webview2-sdk = pkgs.pkgsBuildBuild.callPackage ./webview2-sdk.nix { };
  # The SDK's headers plus one shim.  WebView2.h includes "EventToken.h", but
  # mingw-w64 ships it as eventtoken.h — Windows' case-insensitive filesystem
  # hides the difference, a Linux build host does not.  (The SDK's other
  # mismatches are in the C++-only WebView2EnvironmentOptions.h, which the C
  # shim never includes.)
  webview2-include = pkgs.pkgsBuildBuild.runCommand "webview2-include" { } ''
    mkdir -p $out
    cp ${webview2-sdk}/build/native/include/*.h $out/
    echo '#include <eventtoken.h>' > $out/EventToken.h
  '';
  # hslogger hard-depends on network (for its syslog/growl handlers), and
  # network does not build for the GHC JavaScript backend.  For the JS cross
  # (projectCross re-evaluates this module with the cross pkgs, so
  # hostPlatform is the ghcjs platform here) hand the solver a patched
  # hslogger whose network handlers/deps sit behind `if !os(ghcjs)` —
  # System.Log.Logger et al still build, so the pervasive debugM logging
  # works (console) in the browser.
  hsloggerNoNetworkJs = pkgs.lib.optionalString pkgs.stdenv.hostPlatform.isGhcjs ''
    packages: ${patchedHackage "hslogger" "1.3.2.0" ./patches/hslogger-no-network-js.patch}
  '';
  # Flags for the ghci multi-repl (leksah.sh --ghci).  The ObjC glue is kept OUT
  # of the Haskell archives (`-objc-in-library`) and preloaded as dylibs instead:
  # GHCi's RTS linker loads ObjC .o's but never registers their classes with the
  # ObjC runtime — only dyld does — so archived ObjC would be dead in the repl.
  # `+no-hlint` drops the ghc-lib-parser subtractor the interpreter can't handle.
  # These flags enter cabal's UnitId hash (the reason ghci uses its own builddir,
  # dist-ghci-<ver>), so the store must be seeded from a plan built with the SAME
  # flags — that is what the `ghci914` flake variant below is for.  NB: these are
  # the exact `--constraint`s leksah.sh --ghci passes to `cabal repl`; keep the
  # two in sync.
  ghciModeFlags = ''
    constraints: leksah -objc-in-library
    constraints: leksah +no-hlint
    constraints: jsaddle-wkwebview -objc-in-library
  '';
  # cabal-add (hls-cabal-plugin dep): the fork's Cabal-syntax 3.17
  # runParseResult yields PErrorWithSource, not PError.
  # ghc-exactprint 1.14 targets mainline ghc-9.14's AST; the fork moved
  # the INLINE/RULES phase SourceText from the Activation constructors
  # into ActivationAnn's new aa_phase field.
  # cabal-install-parsers (cabal-add dep): the fork's ParseResult gained a
  # source type parameter (`ParseResult src a`) alongside the same
  # *WithSource error/warning wrappers.
  # hie-bios 0.21 gates the OsPath PkgDbPath on GHC >= 9.15; the fork
  # already has it at 9.14.
  hlsDepsPatched = pkgs.lib.optionalString isGhc914sh ''
    packages: ${patchedHackage "cabal-add" "0.2" ./patches/cabal-add-cabal-syntax-3.17.patch}
    packages: ${patchedHackage "cabal-install-parsers" "0.6.3" ./patches/cabal-install-parsers-cabal-syntax-3.17.patch}
    packages: ${patchedHackage "ghc-exactprint" "1.14.3.0" ./patches/ghc-exactprint-1.14-stable-ghc-9.14.patch}
    packages: ${patchedHackage "hie-bios" "0.21.0" ./patches/hie-bios-stable-ghc-9.14-ospath.patch}
  '';
  # HLS's hls-cabal-plugin supports the Cabal 3.18 API (CondTree without its
  # middle type param, *WithSource warnings/errors, Verbosity split into flags
  # + handles), but the fork already has that API in its 3.17: lower the CPP
  # guards.  Patch the git source and hand the patched tree to the tool as its
  # `src`, so the solver plans against the code the build compiles (same rule
  # as the hackage deps above).
  hlsSrc =
    if isGhc914sh
    then pkgs.applyPatches {
      name = "haskell-language-server-src-patched";
      src = pkgs.hls-github-src;
      patches = [
        ./patches/hls-cabal-plugin-cabal-syntax-3.17.patch
        # ghc914-sh reports the project GHC as "9.14" but HLS is compiled
        # against its library (cProjectVersion "9.14.0"); relax ghcide's exact
        # version-equality guard so it loads ghc914-sh projects.
        ./patches/ghcide-relax-ghc-version-check.patch
        # The fork has backported GHC 9.15 API changes (mkIfaceTc, WholeCoreBindings, …).
        ./patches/ghcide-stable-ghc-9.14-ghc-9.15-api.patch
      ];
    }
    else pkgs.hls-github-src;
in
rec {
    projectFileName = "cabal.project";
    cabalProjectLocal = clibNoRts + cabalDoctestPatched + posixPtyPatched
      + darwinExternalInterpreter
      + windowsProjectLocal
      + hsloggerNoNetworkJs;
    # ghc914-sh: the stable-haskell GHC 9.14 (haskell.nix master) that can
    # cross-compile from darwin to Linux (musl) via hyper-linux.
    compiler-nix-name = "ghc914-sh";
    # v2 slice builds for the native platforms (what leksah's own incremental
    # builds use).  The mingw cross must use the classic builder: v2 compiles
    # custom Setup.hs (entropy, ghc-paths) with the cross GHC, producing a
    # setup.exe the Linux build host can't run; v1's setup-builder uses the
    # build compiler.  projectCross re-evaluates this module with the cross
    # pkgs, so the condition picks the right builder per platform.
    # mkForce: haskell.nix's cabal-project.nix now sets builderVersion
    # itself (=2), so a plain assignment here collides ("conflicting definition
    # values"); the override takes priority for both the native and cross evals.
    builderVersion = pkgs.lib.mkForce 2;
    # GHC-version variants disabled for now (takes too long to plan them all)
    # flake.variants = {
    #   "ghc96".compiler-nix-name = pkgs.lib.mkForce "ghc96";
    #   "ghc98".compiler-nix-name = pkgs.lib.mkForce "ghc98";
    #   "ghc910".compiler-nix-name = pkgs.lib.mkForce "ghc910";
    #   "ghc912".compiler-nix-name = pkgs.lib.mkForce "ghc912";
    #  "ghc914".compiler-nix-name = pkgs.lib.mkForce "ghc914-sh";
    # };
    # The ghci multi-repl's store-seeding variant: the base project plus the
    # ghci-mode cabal flags (see `ghciModeFlags`).  `cabalProjectLocal` has type
    # `lines`, so this concatenates onto the base — no mkForce needed.  Unlike
    # the GHC-version variants above it keeps compiler-nix-name, so it re-uses
    # the default plan for every dependency except the flag-flipped ones
    # (jsaddle-wkwebview mainly) and plans fast.  leksah.sh --ghci runs
    # `haskell-nix-cabal-store-sync` inside this variant's dev shell to populate
    # dist-ghci-<ver>/store with prebuilt slices, so the first `cabal repl` no
    # longer rebuilds every shared dependency from source.
    flake.variants.ghci914.cabalProjectLocal = ghciModeFlags;
    name = "leksah";
    # Cross targets exposed as flake packages (NOT pulled into the dev shell —
    # see `shell.crossPlatforms` below, which forces it empty so the native dev
    # loop never builds a cross GHC):
    #   * x86_64-linux host: ucrt64 (Windows leksah-webview2; TH via wine/iserv)
    #     and musl64, which builds the statically-linked leksah-warp download
    #     (nix/linux-warp-tarball.nix).  Only the warp front end is built for
    #     musl — see the `buildable` gate below.
    #   * aarch64-darwin host: aarch64-linux-musl (verified darwin→linux target
    #     of the -hl branch; TH/tests run under hyper-linux `hl`) AND ucrt64, so
    #     the `leksah-linux` / `leksah-windows` apps have something to run.
    crossPlatforms = p:
      pkgs.lib.optionals (pkgs.stdenv.hostPlatform.system == "x86_64-linux")
        [ p.ucrt64 p.musl64 ]
      ++ pkgs.lib.optionals pkgs.stdenv.hostPlatform.isDarwin
        [ p.aarch64-multiplatform-musl p.ucrt64 ]
      ++ [ p.ghcjs ];
    modules = [({pkgs, lib, config, ...}: let
        inherit (pkgs.stdenv.hostPlatform) isWindows isMusl;
        # The GHC JavaScript backend (javascript-unknown-ghcjs).  nixpkgs gives
        # this platform NO C compiler by design (pkgs/stdenv/cross/default.nix:
        # `targetPlatform.isGhcjs` → `cc = throw "no C compiler …"`), because the
        # JS backend's cbits/RTS are handled by emscripten *inside* the GHC
        # toolchain, not via stdenv.cc.  So the JS build must not reference any
        # native C library (gtk3, cairo, …) — doing so forces that throw.  Every
        # native-GUI module attr below is therefore gated `&& !isJS`.
        isJS = pkgs.stdenv.hostPlatform.isGhcjs;
      in {
        packages.reflex.components.tests.hlint.buildable = pkgs.lib.mkForce false;
        packages.reflex.components.tests.RequesterT.buildable = pkgs.lib.mkForce false;
        packages.reflex.components.tests.QueryT.buildable = pkgs.lib.mkForce false;
        packages.reflex.components.tests.EventWriterT.buildable = pkgs.lib.mkForce false;
        packages.reflex.components.tests.DebugCycles.buildable = pkgs.lib.mkForce false;
        # Match the jsaddle project's proven mingw config.  musl gets it too:
        # the whole point of that target here is a leksah-warp binary that runs
        # on any x86_64 Linux without a libc to match (nix/linux-warp-tarball.nix
        # fails the build if the result turns out not to be static).
        enableStatic = lib.mkIf (isWindows || isMusl) true;
        # Under the v2 slice builder, cabal's `executable-static: True`
        # reaches GHC as `-static` (static Haskell libraries) but not
        # `-optl-static` — the final C link stays dynamic (PT_INTERP +
        # NEEDED libc.so) and nix/linux-warp-tarball.nix rejects the
        # binary.  Pass the linker half explicitly for the musl exe.
        packages.leksah.components.exes.leksah-warp.ghcOptions =
          lib.mkIf isMusl [ "-optl-static" ];
        # Only exe:leksah-warp is ever BUILT for musl.  exe:leksah is GTK4 +
        # WebKitGTK (see its `libs` below) and isLinux is true for musl, so its
        # derivation does reference a GTK stack that nixpkgs will not build for
        # musl — but merely evaluating it is harmless, and nothing asks for it.
        # This is not a new situation: the darwin crossPlatforms above has
        # included aarch64-multiplatform-musl all along, with the same unbuilt
        # exe:leksah.  Do NOT try to switch it off with `buildable = false` —
        # that drops the component from the plan and haskell.nix's
        # modules/install-plan/redirect.nix then fails with "attribute 'leksah'
        # missing".
        # bitvec's SIMD cbits use __builtin_cpu_supports, whose __cpu_model
        # (libgcc) symbol the iserv RTS linker can't resolve when loading the
        # unit for TH under wine; the flag drops the cbits.
        packages.bitvec.flags.simd = lib.mkIf isWindows (lib.mkForce false);
        # The native web front end (exe:leksah — WKWebView on macOS,
        # GTK4/WebKitGTK 6.0 on Linux, WebView2 on Windows).  On Linux WebKit
        # needs the gsettings schemas at runtime, so the wrapper extends
        # XDG_DATA_DIRS rather than clearing it (wrapGAppsHook4's setup hook
        # doesn't survive the component builder's phase order, so the wrapper
        # sets the env explicitly).
        # No wrapper on musl.  That target exists to produce a *statically
        # linked* leksah-warp with no runtime closure at all (see
        # nix/linux-warp-tarball.nix), and a wrapper would undo exactly that:
        # it is a shell script that names the nix ghc and cabal by store path,
        # so the "self-contained" binary would drag in a multi-GB closure.
        # It also cannot be evaluated for this cross target — makeWrapper
        # resolves to make-shell-wrapper-hook, which throws
        # "makeWrapper/makeShellWrapper must be in nativeBuildInputs" because
        # targetPackages has no runtimeShell.  Leksah takes ghc/cabal from the
        # user's PATH instead.
        packages.leksah.components.exes.leksah.build-tools =
          lib.optionals (!isWindows && !isJS && !isMusl) [
            pkgs.makeWrapper
          ];
        packages.leksah.components.exes.leksah.libs =
          lib.optionals pkgs.stdenv.hostPlatform.isLinux [
            pkgs.gtk4
            pkgs.webkitgtk_6_0
            pkgs.dconf
            pkgs.adwaita-icon-theme
            pkgs.gsettings-desktop-schemas
          ];
        # (WebView2Loader.dll is staged by nix/windows-installer.nix: the v2
        # slice builder does not run a component's postInstall.)
        packages.leksah.components.exes.leksah.postInstall =
          lib.optionalString (!isWindows && !isJS && !isMusl) ''
          ${pkgs.lib.optionalString pkgs.stdenv.hostPlatform.isLinux ''
            mkdir -p $out/share
            cp -r ${../leksah/linux} $out/share/
          ''}
          wrapProgram $out/bin/leksah \
            --prefix 'PATH' ':' "${pkgs.haskell-nix.tool config.compiler.nix-name "cabal" "latest"}/bin" \
            --suffix 'PATH' ':' "${pkgs.haskell-nix.compiler.${config.compiler.nix-name}}/bin" \
            ${pkgs.lib.optionalString pkgs.stdenv.hostPlatform.isLinux ''
            --prefix 'XDG_DATA_DIRS' ':' "${pkgs.gsettings-desktop-schemas}/share/gsettings-schemas/${pkgs.gsettings-desktop-schemas.name}" \
            --prefix 'XDG_DATA_DIRS' ':' "${pkgs.gtk4}/share/gsettings-schemas/${pkgs.gtk4.name}" \
            --prefix 'XDG_DATA_DIRS' ':' "${pkgs.adwaita-icon-theme}/share" \
            ''} --argv0 leksah
        '';
        # Unwrapped on musl — see the note on exe:leksah.build-tools above.
        packages.leksah.components.exes.leksah-warp.build-tools =
          lib.optionals (!isWindows && !isJS && !isMusl) [
            pkgs.makeWrapper
          ];
        packages.leksah.components.exes.leksah-warp.postInstall =
          lib.optionalString (!isWindows && !isJS && !isMusl) ''
          ${pkgs.lib.optionalString pkgs.stdenv.hostPlatform.isLinux ''
            mkdir -p $out/share
            cp -r ${../leksah/linux} $out/share/
          ''}
          wrapProgram $out/bin/leksah-warp \
            --prefix 'PATH' ':' "${pkgs.haskell-nix.tool config.compiler.nix-name "cabal" "latest"}/bin" \
            --suffix 'PATH' ':' "${pkgs.haskell-nix.compiler.${config.compiler.nix-name}}/bin" \
            --set 'XDG_DATA_DIRS' ""
        '';
      })
    ];
    shell = {
      withHoogle = false;
      # Keep the interactive dev shell NATIVE: the top-level `crossPlatforms`
      # feeds the flake's cross packages, but if the shell inherited it too,
      # `nix develop` (the leksah-nix.sh dev loop) would build a cross GHC just
      # to enter the shell.  Cross builds go through `nix build`/`nix run`.
      crossPlatforms = _: [];
      packages = ps: with ps; [
        leksah
      ];
      tools = {
        # The stable-haskell cabal FORK (Cabal 3.17, distStoreDirLayout →
        # ~/.cabal/store/host/<platform>/package.conf.d) — the SAME cabal the
        # v2 slice builder runs.  Mainline cabal ("latest") reads the old
        # ghc-<ver>/package.db layout, so it can't see the v2 composed store
        # and `cabal build --dry-run` re-plans/rebuilds everything.  Passed as
        # a prebuilt derivation: shell-for-v2.nix puts it straight on PATH
        # (it can't be rebuilt via haskell-nix.tool under ghc914-sh, which has
        # no nixpkgs-prebuilt GHC — v2-cabal-install builds itself with a
        # nixpkgs ghc9141).
        cabal = pkgs.pkgsBuildBuild.haskell-nix.v2-cabal-install;
        # happy, pinned BELOW 2.2.  ghc-lib-parser (pulled in by hlint) declares
        # the legacy `build-tools: happy >=1.20 && <1.21 || ==2.0.2 ||
        # >=2.1.2 && <2.2`, and cabal satisfies a legacy build-tool from the
        # PATH — it never enters the plan, so the `any.happy ==2.1.7` constraint
        # in cabal.project does NOT apply to it.  With the shell's default happy
        # (2.2) every reconfigure of ghc-lib-parser dies at:
        #   The program 'happy' version … is required but the version found … is 2.2
        # so the shell has to put a satisfying happy on PATH itself.
        happy = "2.1.7";
        # Build HLS from its master branch rather than hackage: released HLS
        # can't solve for GHC 9.14 (hie-compat caps base < 4.22), but master's
        # cabal.project uses allow-newer to support it.  Passing `src` overrides
        # the `mkDefault` hackage source in modules/hackage-project.nix, so the
        # tool is built from this tree's own cabal.project.
        haskell-language-server = {
          src = hlsSrc;
          # HLS's hls-cabal-plugin pulls cabal-add, which caps Cabal-syntax <3.17
          # and can't solve against GHC 9.14's boot Cabal-syntax 3.17.  Relax that
          # bound so the plan resolves (cabal-add still targets the 3.17 API).
          # -dynamic: HLS's `dynamic` flag (default True) adds `-dynamic` to the
          # exe's ghc-options, but ghc914-sh is a static GHC and every slice is
          # built static-only (`shared: False`), so there are no dyn libs to
          # link — build the exe the static way like the rest of the project.
          # -ormolu -fourmolu: both FORMATTER plugins are manual flags
          # defaulting True, and both formatters cap Cabal-syntax
          # >=3.16 && <3.17 (they parse .cabal files for default-extensions).
          # GHC 9.14 boots Cabal-syntax 3.17, so with either plugin on there is
          # no solution at all and the shell cannot even be EVALUATED — the
          # failure is an HLS plan-to-nix build error, which reads as "the flake
          # is broken" rather than "a formatter is unsatisfiable".
          #
          # Turning them off (rather than patching, as with the cabal-add /
          # cabal-install-parsers caps above) is the right trade here: those two
          # are load-bearing for hls-cabal-plugin, whereas these are two of
          # several interchangeable formatters that leksah does not use.
          # Relaxing the bound instead would mean porting both to the 3.17
          # ParseResult/PErrorWithSource API for no gain.
          #
          # -tilia: the same for the Tilia formatter (on by default for GHC >=
          # 9.14).  tilia 0.3 has no Cabal-syntax cap, so it plans, but it
          # fails to compile: it uses CondTree with the middle type param that
          # the fork's 3.17 dropped.
          #
          # The other formatters need nothing: HLS already disables
          # stylish-haskell itself for ghc >= 9.14 (its ghc-lib-parser doesn't
          # support it), and the cabal-fmt / cabal-gild plugins shell out to
          # external binaries instead of linking a formatter library.
          # Revisit when ormolu/fourmolu/tilia support Cabal-syntax 3.17.
          cabalProjectLocal =
            "allow-newer: cabal-add:Cabal-syntax, cabal-add:Cabal\n"
            + "constraints: haskell-language-server -dynamic\n"
            + "constraints: haskell-language-server -ormolu -fourmolu -tilia\n"
            + clibNoRts + hlsDepsPatched + darwinExternalInterpreter
            + hlsDarwinExternalInterpreter;
        };
      };
      buildInputs = [
        # (pkgs.vscode-with-extensions.override {
        #   vscodeExtensions = with pkgs.vscode-extensions; [
        #     justusadam.language-haskell
        #     haskell.haskell
        #     github.copilot
        #     github.copilot-chat
        #   ];
        # })
        # pkgs.stack
        # haskell-gi's build needs these for the Linux front end's GTK4 /
        # WebKitGTK 6.0 bindings (gi-gtk4, gi-gdk4, gi-webkit).
        pkgs.gobject-introspection
        pkgs.pkg-config
        # Persistent web-UI terminals: each leksah terminal attaches to a tmux
        # session (on a private socket), so shells survive a leksah restart.
        pkgs.tmux
        # Image tooling for verifying UI changes (crop/convert screenshots).
        pkgs.buildPackages.imagemagick
        # Nix language server (nix-community/nixd) for .nix files (IDE.LSP).
        pkgs.nixd
      ];
    };
})
