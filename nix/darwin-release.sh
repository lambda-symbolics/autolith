# Run in the Darwin derivation. The flake contains the tracked tree without .git.
set -euo pipefail
export HOME="$TMPDIR/home"
mkdir -p "$HOME/bin" "$out"
ln -s "$(command -v tar)" "$HOME/bin/gtar"
export PATH="$HOME/bin:$PATH"
cp -R "$source" autolith
chmod -R u+w autolith
cd autolith
git init -q -b master
git add -f .
GIT_AUTHOR_DATE='@946684800 +0000' GIT_COMMITTER_DATE='@946684800 +0000' \
  git -c user.name=Autolith -c user.email=release@localhost commit -qm 'Archive the flake source'
git rev-parse HEAD^{tree} > "$out/tree"
snapshot=$(git rev-parse HEAD)
cp -R "$dependencies" .qlot

# Reuse the pinned stage inventory and assets, but save the GUI with the
# portable runtime. The Nix executable has a store-linked runtime and core.
stage="$TMPDIR/stage"
libs="$stage/lib/aui"
mkdir -p "$stage/bin" "$stage/libexec/aui" "$stage/share" "$libs"
cp -R "$bundle/share/aui" "$stage/share/aui"
chmod -R u+w "$stage/share/aui"
sed -i "s/^autolith=.*/autolith=$snapshot/" "$stage/share/aui/BUILD"
cp -R "$notices" "$stage/share/aui/licenses"
chmod u+w "$stage/share/aui/licenses"
cp -R "$bridge/share/licenses/lightfast" "$stage/share/aui/licenses/"
install -m755 "$auiSource/script/aui-release" "$stage/bin/aui"
substituteInPlace "$stage/bin/aui" --replace-fail 'exec "$root/libexec/aui/aui"' \
  'export DYLD_LIBRARY_PATH="$root/lib/aui"
exec "$root/libexec/aui/aui"'

# Install each non-system dylib once. The two headless libraries live one
# directory above the other libraries in the final archive.
declare -A origins
relocate() {
  local original=$1 target=$2 prefix=$3 dependency name identity
  local -a changes=(-id "@loader_path/${target##*/}")
  if [[ -v origins[$target] ]]; then
    test "${origins[$target]}" -ef "$original"
    return
  fi
  origins[$target]=$original
  install -m755 "$original" "$target"
  identity=$(otool -D "$target" | tail -n +2)
  otool -L "$target" > "$target.links"
  while read -r dependency _; do
    case "$dependency" in
      "$target:"|"$identity"|/System/*|/usr/lib/*) continue ;;
      /nix/store/*) ;;
      *) echo "Unresolved dependency of $original: $dependency" >&2; exit 1 ;;
    esac
    name=${dependency##*/}
    relocate "$dependency" "$libs/$name" '@loader_path'
    changes+=(-change "$dependency" "$prefix/$name")
  done < "$target.links"
  rm "$target.links"
  install_name_tool "${changes[@]}" "$target"
  rcodesign sign "$target"
}
export AUI_SSL=libssl.3.dylib AUI_CRYPTO=libcrypto.3.dylib
for name in "$AUI_CRYPTO" "$AUI_SSL"; do
  relocate "$openssl/lib/$name" "$libs/$name" '@loader_path'
done
relocate "$bridge/lib/liblightfast.dylib" "$libs/liblightfast.dylib" '@loader_path'
export AUTOLITH_RELEASE_FFF_LIBRARY="$TMPDIR/libfff_c.dylib"
export AUTOLITH_RELEASE_COLORLISP_LIBRARY="$TMPDIR/libcolorlisp-tree-sitter.dylib"
relocate "$fffLibrary/lib/libfff_c.dylib" "$AUTOLITH_RELEASE_FFF_LIBRARY" '@loader_path/aui'
relocate "$colorlispNativeLibrary/lib/libcolorlisp-tree-sitter.dylib" \
  "$AUTOLITH_RELEASE_COLORLISP_LIBRARY" '@loader_path/aui'
# Verify ad hoc signatures and relative linkage with the native loader.
# rcodesign verify expects a CMS signature even for ad hoc signed libraries.
ln -s "$libs" "$TMPDIR/aui"
"$runtime/bin/sbcl" --noinform --no-userinit --no-sysinit --non-interactive \
  --eval '(mapc (function sb-alien:load-shared-object) (rest sb-ext:*posix-argv*))' \
  --end-toplevel-options "$TMPDIR"/*.dylib "$libs"/*.dylib
(
  cd "$stage"
  echo format=1
  find lib/aui share/aui/licenses -type f ! -path lib/aui/liblightfast.dylib | LC_ALL=C sort
) > "$stage/share/aui/native-manifest"

export AUI_LOCKED_SETUP="$PWD/.qlot/setup.lisp" DYLD_LIBRARY_PATH="$libs"
export COLORLISP_NATIVE_LIBRARY="$AUTOLITH_RELEASE_COLORLISP_LIBRARY"
export AUTOLITH_FFF_LIBRARY="$AUTOLITH_RELEASE_FFF_LIBRARY"
export AUTOLITH_RELEASE_AUI_STAGE="$stage"
export AUTOLITH_RELEASE_PROCESS_GROUP_HELPER="$sandboxHelper/libexec/cl-exec-sandbox-process-group"
export AUTOLITH_RELEASE_RUNTIME="$runtime/" AUTOLITH_RELEASE_SBCL_SOURCE="$runtimeSource/"
sbcl=("$runtime/bin/sbcl" --noinform --no-userinit --no-sysinit)
"${sbcl[@]}" --non-interactive --eval '(require :asdf)' --load script/stage-aui-setup.lisp \
  --eval "(asdf:load-asd #P\"$PWD/autolith.asd\")" \
  --eval "(asdf:load-asd #P\"$lightfastSource/lightfast.asd\")" \
  --eval "(asdf:load-asd #P\"$auiSource/aui.asd\")" \
  --eval '(asdf:load-system :aui)' --eval "(aui::save-image \"$stage/libexec/aui/aui\")"
otool -L "$runtime/bin/sbcl" "$stage/libexec/aui/aui" "$AUTOLITH_RELEASE_PROCESS_GROUP_HELPER" \
  "$libs"/*.dylib "$TMPDIR"/*.dylib > "$TMPDIR/links"
if grep -E '^[[:space:]]+/nix/store/' "$TMPDIR/links"; then exit 1; fi
"${sbcl[@]}" --script script/build-release.lisp "$out/"
(cd "$out" && sha256sum -c *.tar.gz.sha256)
