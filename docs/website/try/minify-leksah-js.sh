#!/usr/bin/env bash
# minify-leksah-js.sh SITE REPO
#
# Run after assemble-site, on the site root SITE it wrote; REPO is the leksah
# checkout.  Used by nix/website.nix and by the devx JS demo workflow
# (.github/workflows/devx-js-demo.yml); needs closure-compiler on PATH, and a big
# heap (JAVA_TOOL_OPTIONS=-Xmx…).
#
# Shrink leksah.js with Closure Compiler ADVANCED_OPTIMIZATIONS (dead-code
# removal + renaming): ~139 MB -> ~24 MB raw, 8.8 -> 4.4 MB gzipped.  It
# has to: GitHub (leksah.github.io) rejects any file over 100 MB, and
# whitespace/local-name minifiers (esbuild, terser) only reach ~130 MB —
# the bulk is linked-in code nothing calls, which only ADVANCED removes.
#
# ADVANCED renames every global and property it isn't told about, so it
# gets two externs files:
#   * GHC's RTS externs — exactly what GHC's JS linker writes as
#     all.externs.js (rtsExterns in GHC.StgToJS.Linker.Linker; the install
#     keeps only the executable, so it is regenerated here): the closure
#     payload fields d1..d16384, the STG properties, and node/emscripten
#     globals;
#   * docs/website/try/demo.externs.js — names used from outside leksah.js
#     (shims.js, the patched env functions) and ones defined nowhere.
# The input's `#!/usr/bin/env node` line goes first (Closure rejects it).
set -euo pipefail
site=$1 repo=$2
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

{
  printf '/** @externs @suppress {duplicate} */\n'
  printf '// GHCJS RTS externs for closure compiler ADVANCED_OPTIMIZATIONS\n\n'
  for i in $(seq 1 16384); do printf '/** @type {*} */\nObject.d%d;\n' "$i"; done
  for f in m f cc t size i n a r s mv; do printf '/** @type {*} */\nObject.%s;\n' "$f"; done
  cat <<'JS'
/** @type {string} */ var __dirname;
/** @const */ var NodeJS = {};
/** @interface */ NodeJS.Stream = function () {};
/** @template THIS @this {THIS} @return {THIS} */ NodeJS.Stream.prototype.on = function() {};
/** @return {boolean} */ NodeJS.Stream.prototype.write = function() {};
/** @interface */ NodeJS.ProcessVersions = function() {};
/** @type {string} */ NodeJS.ProcessVersions.prototype.node;
/** @interface */ NodeJS.Process = function() {};
/** @type {!NodeJS.Stream} */ NodeJS.Process.prototype.stderr;
/** @type {!NodeJS.Stream} */ NodeJS.Process.prototype.stdin;
/** @type {!NodeJS.Stream} */ NodeJS.Process.prototype.stdout;
/** @type {!NodeJS.ProcessVersions} */ NodeJS.Process.prototype.versions;
/** @return {?} */ NodeJS.Process.prototype.exit = function() {};
/** @type {!Array<string>} */ NodeJS.Process.prototype.argv;
/** @type {!NodeJS.Process} */ var process;
/** @extends {Uint8Array} @constructor */ function Buffer(arg1, encoding) {};
/** @return {!Buffer} */ Buffer.alloc = function() {};
/** @type {*} */ var Module;
/** @type {!Int8Array} */ Module.HEAP8;
/** @type {!Uint8Array} */ Module.HEAPU8;
/** @return {number} */ Module.getEmptyTableSlot = function() {};
/** @return {*} */ Module._free = function() {};
/** @return {*} */ Module._malloc = function() {};
/** @type {*} */ var putstr;
/** @type {*} */ var printErr;
/** @type {*} */ var debug;
JS
} > "$work/rts.externs.js"
chmod u+w "$site/try" "$site/try/leksah.js"
sed '1{/^#!/d}' "$site/try/leksah.js" > "$work/leksah.in.js"
closure-compiler --compilation_level ADVANCED --env BROWSER \
  --language_in ECMASCRIPT_NEXT --language_out ECMASCRIPT_2022 \
  --externs "$work/rts.externs.js" --externs "$repo/docs/website/try/demo.externs.js" \
  --warning_level QUIET \
  --js "$work/leksah.in.js" --js_output_file "$site/try/leksah.js"
echo "leksah.js: $(wc -c < "$work/leksah.in.js") -> $(wc -c < "$site/try/leksah.js") bytes"
