# The Circus agent invokes this file with the Bash builder and resets PATH.
set -euo pipefail
export PATH=$effectPath GIT_TERMINAL_PROMPT=0 GIT_SSL_CAINFO=$SSL_CERT_FILE
target=$1
commit=$2
[[ $commit =~ ^[0-9a-f]{40}$ ]]
cd "$NIX_BUILD_TOP"

# The qualification scripts require a Git checkout, including the commit object.
git init --quiet source
git -C source fetch --quiet --depth=1 --no-tags https://github.com/lambda-symbolics/autolith.git "$commit"
git -C source checkout --quiet --detach "$commit"
[[ $(git -C source rev-parse HEAD) == "$commit" ]]
pictures=$PWD/pictures
case $target in
  linux-x86_64)
    bash source/script/qualify-linux-aui glibc x86_64 "$commit" "$pictures"
    ;;
  darwin-arm64)
    PATH="$PATH:/opt/homebrew/bin:/usr/bin:/bin:/usr/sbin:/sbin" \
      bash source/script/qualify-darwin-aui arm64 "$commit" "$pictures"
    ;;
  openbsd-x86_64)
    [[ -r /dev/kvm && -w /dev/kvm ]]
    # AnyVM copies the tar volume back after the guest command. Rsync only pushes.
    "$python" "$anyvm" --os openbsd --arch x86_64 --release 7.9 --builder 2.1.1 \
      --mem 8192 --vnc off --data-dir "$PWD/vm" --sync tar -v "$PWD/source:/root/source" -- \
      "cd /root/source && sh script/prepare-openbsd-release --disposable-ci-guest &&
       /usr/local/bin/bash script/qualify-bsd-aui $commit /root/source/pictures"
    pictures=$PWD/source/pictures
    [[ -f $pictures.status && ! -L $pictures.status ]]
    grep -Fx 'openbsd=0' "$pictures.status"
    ;;
  *) exit 64 ;;
esac

shopt -s dotglob nullglob
files=(sources help.txt version.txt demo.png welcome.png client.png)
[[ -d $pictures && ! -L $pictures ]]
entries=("$pictures"/*)
[[ ${#entries[@]} == ${#files[@]} ]]
for name in "${files[@]}"; do
  file=$pictures/$name
  [[ -f $file && ! -L $file && -s $file ]] || { echo "Invalid evidence: $file" >&2; exit 1; }
done
grep -Fx "autolith=$commit" "$pictures/sources"

# Retain the checked files in Circus project state. Read them back before success.
archive=aui-$commit-$target.tar.gz
tar -czf "$archive" -C "$pictures" "${files[@]}"
state() {
  jq -er '."hercules-ci".data.token | select(length > 0) | "Authorization: Bearer \(.)"' \
    "$CIRCUS_SECRETS_JSON" | curl --fail --silent --show-error --proto '=https' --header @- \
    "$@" "${CIRCUS_API_BASE_URL%/}/api/v1/current-task/state/$archive/data"
}
sha256sum "$archive" | tee evidence.sha256
state --upload-file "$archive" --output /dev/null
rm "$archive"
state --output "$archive"
sha256sum --check evidence.sha256
