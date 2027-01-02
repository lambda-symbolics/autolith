#!/usr/bin/env bash

# Capture variables before runtime wrappers add their private paths.
# Nested launchers retain the outer caller's snapshot, including empty values.
autolith_launcher_capture_environment()
{
  local name state value
  for name in "$@"; do
    state=AUTOLITH_CALLER_${name}_STATE
    value=AUTOLITH_CALLER_${name}
    if [[ ! ${!state+x} ]]; then
      if [[ ${!name+x} ]]; then
        printf -v "$state" '%s' set
      else
        printf -v "$state" '%s' absent
      fi
      printf -v "$value" '%s' "${!name-}"
      export "$state" "$value"
    fi
  done
}

autolith_launcher_capture_asdf_environment()
{
  autolith_launcher_capture_environment CL_SOURCE_REGISTRY ASDF_OUTPUT_TRANSLATIONS
}

# Print the name of the product in user-facing text. AUTOLITH_PRODUCT_NAME
# gives the name. The default is Autolith if the variable is unset or empty.
autolith_product_name()
{
  printf '%s\n' "${AUTOLITH_PRODUCT_NAME:-Autolith}"
}

# Print the name of the launcher command in user-facing text.
# AUTOLITH_COMMAND_NAME gives the name. The default is autolith if the
# variable is unset or empty.
autolith_command_name()
{
  printf '%s\n' "${AUTOLITH_COMMAND_NAME:-autolith}"
}

autolith_update_usage()
{
  printf 'Usage: %s update [--help]\n' "$(autolith_command_name)"
}

autolith_update_help()
{
  autolith_update_usage
  printf '\nInstall the latest packaged release and exit without starting a session.\nSource checkouts: update the checkout, then run ./script/bootstrap.\nNix installations: update through your flake or Nix profile.\n'
}

autolith_uninstall_usage()
{
  printf 'Usage: %s uninstall [--yes] [--help]\n' "$(autolith_command_name)"
}

autolith_uninstall_help()
{
  autolith_uninstall_usage
  printf '\nRemove the following without starting a session:\n- The %s installation\n- Managed runtimes\n- Built images\n- Caches\n- The BSD sandbox module installed with this copy\n\nUser data is kept:\n- Conversations\n- Memories\n- Agendas\n- Image commits\n- Settings\n- Credentials\n- Configuration\n\nUse --yes to skip confirmation. Module removal requires administrator access.\n' "$(autolith_product_name)"
}

# The client and daemon can both start directly from a Nix store path.
autolith_launcher_parse_tree()
{
  local source_root=$1
  shift
  case $source_root in
    /nix/store/*) autolith_launcher_parse nix "$@" ;;
    *) autolith_launcher_parse source "$@" ;;
  esac
}

autolith_launcher_parse()
{
  local installation_kind=$1
  shift
  local argument command_seen=false take_value=false options_ended=false
  local -a original_arguments=("$@")

  autolith_installation_kind=$installation_kind
  recovery_requested=false
  from_source_requested=false
  update_requested=false
  uninstall_requested=false
  uninstall_confirmed=false
  data_requested=false
  acp_requested=false
  client_requested=false
  remaining_arguments=()
  for argument in "$@"; do
    if [[ $take_value == true ]]; then
      remaining_arguments+=("$argument")
      take_value=false
      continue
    fi
    if [[ $options_ended == true ]]; then
      remaining_arguments+=("$argument")
      continue
    fi
    case $argument in
      --)
        options_ended=true
        remaining_arguments+=("$argument")
        ;;
      --recovery) recovery_requested=true ;;
      --from-source) from_source_requested=true ;;
      --pristine)
        from_source_requested=true
        remaining_arguments+=("$argument")
        ;;
      --permissions|--world-startup|--site-config-root|--model|--provider|--id|--input|--output|\
      --prompt|--events|\
      --workspace|--token|--days|--examples)
        take_value=true
        remaining_arguments+=("$argument")
        ;;
      -*) remaining_arguments+=("$argument") ;;
      *)
        if [[ $command_seen == false && $argument == update ]]; then
          update_requested=true
        fi
        if [[ $command_seen == false && $argument == uninstall ]]; then
          uninstall_requested=true
        fi
        if [[ $command_seen == false && $argument == data ]]; then
          data_requested=true
        fi
        if [[ $command_seen == false && $argument == acp ]]; then
          acp_requested=true
        fi
        if [[ $command_seen == false && $argument == run-job ]]; then
          client_requested=true
        fi
        if [[ $command_seen == false && $argument == client ]]; then
          client_requested=true
          options_ended=true
        fi
        command_seen=true
        remaining_arguments+=("$argument")
        ;;
    esac
  done

  if [[ $uninstall_requested == true ]]; then
    set -- "${original_arguments[@]}"
    if [[ $# -gt 1 && ${!#} == -- ]]; then
      set -- "${original_arguments[@]:0:$#-1}"
    fi
    if [[ ${1:-} != uninstall ]]; then
      autolith_uninstall_usage >&2
      exit 64
    fi
    shift
    for argument in "$@"; do
      case $argument in
        --yes) uninstall_confirmed=true ;;
        --help|-h)
          autolith_uninstall_help
          exit 0
          ;;
        *)
          autolith_uninstall_usage >&2
          exit 64
          ;;
      esac
    done
  fi

  if [[ $update_requested == true ]]; then
    set -- "${original_arguments[@]}"
    if [[ $# -gt 1 && ${!#} == -- ]]; then
      set -- "${original_arguments[@]:0:$#-1}"
    fi
    if [[ ${1:-} != update || $# -gt 2 ||
          ($# -eq 2 && ${2:-} != --help && ${2:-} != -h) ]]; then
      autolith_update_usage >&2
      exit 64
    fi
    if [[ $# -eq 2 ]]; then
      autolith_update_help
      exit 0
    fi
    case $installation_kind in
      release) ;;
      nix)
        printf 'Update this Nix installation through your flake or Nix profile.\n' >&2
        exit 64
        ;;
      source)
        printf 'Update the source checkout, then run ./script/bootstrap.\n' >&2
        exit 64
        ;;
    esac
  fi
}

# Print the per-user directory name from AUTOLITH_DIRECTORY_NAME.
# Use autolith if the variable is unset or empty.
# Valid names match ^[A-Za-z0-9][A-Za-z0-9._-]*$, as required by
# PLATFORM-APPLICATION-DIRECTORY-NAME.
autolith_directory_name()
{
  local LC_ALL=C
  local name=${AUTOLITH_DIRECTORY_NAME:-autolith}
  if [[ ! $name =~ ^[A-Za-z0-9][A-Za-z0-9._-]*$ ]]; then
    printf 'AUTOLITH_DIRECTORY_NAME "%s" is not a portable directory name.\n' "$name" >&2
    return 1
  fi
  printf '%s\n' "$name"
}

autolith_xdg_directory()
{
  case ${1:-} in
    /*) printf '%s\n' "$1" ;;
    *) printf '%s\n' "$2" ;;
  esac
}

# Print the directory that contains the application data.
autolith_data_root()
{
  local name
  name=$(autolith_directory_name) || return 1
  printf '%s/%s\n' "$(autolith_xdg_directory "${XDG_DATA_HOME:-}" "$HOME/.local/share")" "$name"
}

# Both entry points must probe the image against the same source tree.
autolith_active_image_valid()
{
  local source_root=$1 active_core=$2
  local active_manifest manifest_version=2
  local nix_source_root=${AUTOLITH_NIX_SOURCE_ROOT:-}

  active_manifest=$(dirname -- "$active_core")/manifest.sexp
  if [[ $autolith_installation_kind == nix && ${AUTOLITH_INSTALLATION_KIND:-} == nix &&
        ${nix_source_root%/} == "$source_root" ]]; then
    manifest_version='(2|3)'
  fi
  [[ -n ${AUTOLITH_SBCL:-} && -f "$active_core" && -f "$active_manifest" ]] &&
     grep -Eq "^\(:SBCL-GENERATIONS-IMAGE-MANIFEST :VERSION $manifest_version([[:space:]]|$)" "$active_manifest" &&
     "$AUTOLITH_SBCL" --noinform --core "$active_core" \
       --end-runtime-options "$source_root" \
       --autolith-internal-active-image-probe >/dev/null 2>&1
}

# Print the SHA-256 of a file.
autolith_sha256()
{
  local digest

  if command -v sha256sum >/dev/null 2>&1; then
    digest=$(sha256sum -- "$1") || return 1
  elif command -v shasum >/dev/null 2>&1; then
    digest=$(shasum -a 256 -- "$1") || return 1
  elif command -v sha256 >/dev/null 2>&1; then
    digest=$(sha256 -q "$1") || return 1
  else
    printf 'A SHA-256 check needs sha256sum, shasum or sha256.\n' >&2
    return 1
  fi
  printf '%s\n' "${digest%% *}"
}

# Return success if COMMAND is an SBCL runtime of exactly VERSION.
autolith_runtime_matches()
{
  local command=$1
  local version=$2
  [[ -x $command && $("$command" --version 2>/dev/null) == "SBCL $version" ]]
}

# Export the SBCL runtime for SOURCE_ROOT as AUTOLITH_SBCL, and the SBCL source
# as AUTOLITH_SBCL_SOURCE_ROOT. The version in sbcl.version is required. The
# current values are kept if they match the version. Otherwise, the runtime and
# the source installed by script/bootstrap are used. A variable is unset if
# there is no match.
autolith_select_runtime()
{
  local source_root=$1
  local configured_runtime=${AUTOLITH_SBCL:-}
  local configured_source=${AUTOLITH_SBCL_SOURCE_ROOT:-}
  local version data_root runtime_root candidate

  version=$(< "$source_root/sbcl.version")
  data_root=$(autolith_data_root) || return 1
  runtime_root=$data_root/runtimes/$version
  unset AUTOLITH_SBCL AUTOLITH_SBCL_SOURCE_ROOT

  if [[ -n $configured_runtime ]]; then
    candidate=$(command -v -- "$configured_runtime" 2>/dev/null) || candidate=
    if autolith_runtime_matches "$candidate" "$version"; then
      export AUTOLITH_SBCL=$candidate
    else
      printf 'AUTOLITH_SBCL is set to %s, which is not SBCL %s. The runtime installed by script/bootstrap is used instead.\n' \
        "$configured_runtime" "$version" >&2
    fi
  fi
  candidate=$runtime_root/installation/bin/sbcl
  if [[ -z ${AUTOLITH_SBCL:-} ]] && autolith_runtime_matches "$candidate" "$version"; then
    export AUTOLITH_SBCL=$candidate
  fi

  if [[ $configured_source == /* ]] &&
     grep -Fxq "\"$version\"" "$configured_source/version.lisp-expr" 2>/dev/null; then
    export AUTOLITH_SBCL_SOURCE_ROOT=$configured_source
  elif [[ $(cat "$runtime_root/source.identity" 2>/dev/null) == \
          "$version $(< "$source_root/sbcl-source.sha256")" ]]; then
    export AUTOLITH_SBCL_SOURCE_ROOT=$runtime_root/source
  fi
}

# Fail with a usage status if autolith_select_runtime found no runtime.
autolith_require_runtime()
{
  local source_root=$1
  if [[ -z ${AUTOLITH_SBCL:-} ]]; then
    printf 'SBCL %s is not installed. Run "%s/script/bootstrap" to install it.\n' \
      "$(< "$source_root/sbcl.version")" "$source_root" >&2
    return 64
  fi
}

autolith_resolve_path()
{
  local path=$1
  local directory
  local target

  case "$path" in
    /*) ;;
    *) path=$PWD/$path ;;
  esac
  while [[ -L "$path" ]]; do
    directory=$(CDPATH= cd -P "$(dirname "$path")" && pwd) || return 1
    target=$(readlink "$path") || return 1
    case "$target" in
      /*) path=$target ;;
      *) path=$directory/$target ;;
    esac
  done
  directory=$(CDPATH= cd -P "$(dirname "$path")" && pwd) || return 1
  printf '%s/%s\n' "$directory" "$(basename "$path")"
}

autolith_uninstall_remove()
{
  # Remove one file, link, or tree. Managed runtimes and release trees hold
  # read-only files, so directories are made writable first.
  local path=$1
  if [[ -L $path || ! -d $path ]]; then
    rm -f -- "$path"
  else
    chmod -R u+w -- "$path" 2>/dev/null || true
    rm -rf -- "$path"
  fi
}

autolith_uninstall()
{
  # Remove every installed Autolith artifact and keep user data. KIND is the
  # launcher's installation kind; INSTALL_ROOT is the packaged release root
  # being removed, when the launcher runs from one; SOURCE_ROOT names the
  # checkout or Nix store path only for the closing advice.
  local kind=$1
  local install_root=${2:-}
  local source_root=${3:-}
  local home=${HOME:-}
  local directory_name data_root state_root cache_root config_root bin_directory
  local entry link target candidate status=0
  local installer=${BASH_SOURCE[0]%/*}/install module_root= module_path=
  local desktop_root desktop_path=
  local -a targets=()
  local -a links=()

  if [[ -z $home ]]; then
    printf '%s uninstall failed: HOME is not set.\n' "$(autolith_product_name)" >&2
    return 1
  fi
  directory_name=$(autolith_directory_name) || return 1
  data_root=$(autolith_xdg_directory "${XDG_DATA_HOME:-}" "$home/.local/share")/$directory_name
  state_root=$(autolith_xdg_directory "${XDG_STATE_HOME:-}" "$home/.local/state")/$directory_name
  cache_root=$(autolith_xdg_directory "${XDG_CACHE_HOME:-}" "$home/.cache")/$directory_name
  config_root=$(autolith_xdg_directory "${XDG_CONFIG_HOME:-}" "$home/.config")/$directory_name
  bin_directory=${AUTOLITH_BIN_DIR:-$home/.local/bin}

  # Built images, managed runtimes, legacy generation cores, worker images,
  # Nix image and cache trees, release markers, and the packaged installation.
  for entry in active recovery generations lisp-images runtimes nix native \
               asdf-cache recovery-worktrees release-images images.built-for \
               installation; do
    candidate=$data_root/$entry
    if [[ -e $candidate || -L $candidate ]]; then
      targets+=("$candidate")
    fi
  done
  if [[ -n $install_root && $install_root != "$data_root/installation" &&
        ( -e $install_root || -L $install_root ) ]]; then
    targets+=("$install_root")
  fi
  # Crash capsules, launcher pointers, session sockets and leases, the
  # legacy generation pointer, and provider caches. Credentials, settings,
  # the mutation journal, and the mutation history stay.
  for entry in crashes crash-pointers recovery-session-pointers \
               restart-pointers world/endpoints conversation-leases \
               current-generation.sexp update-state.sexp provider-models.sexp; do
    candidate=$state_root/$entry
    if [[ -e $candidate || -L $candidate ]]; then
      targets+=("$candidate")
    fi
  done
  if [[ -e $cache_root || -L $cache_root ]]; then
    targets+=("$cache_root")
  fi
  # Command links that point into a removed installation.
  for link in "$bin_directory/autolith" "$bin_directory/autolithd" \
              "$(command -v autolith 2>/dev/null || true)" \
              "$(command -v autolithd 2>/dev/null || true)"; do
    [[ -n $link && -L $link ]] || continue
    target=$(autolith_resolve_path "$link" 2>/dev/null) || continue
    case $target in
      "$data_root/installation/"*) links+=("$link") ;;
      *)
        if [[ -n $install_root && $target == "$install_root/"* ]]; then
          links+=("$link")
        fi
        ;;
    esac
  done
  # The installer links AUI directly through current. Compare the link text
  # even if the selected release does not provide the executable.
  for candidate in "$data_root/installation" "$install_root"; do
    [[ -d $candidate && ! -L $candidate ]] || continue
    candidate=$(CDPATH= cd -P -- "$candidate" && pwd) || continue
    for link in "$bin_directory/aui" "$(command -v aui 2>/dev/null || true)"; do
      [[ -L $link ]] || continue
      if [[ $(readlink "$link") == "$candidate/current/bin/aui" ]]; then
        links+=("$link")
      fi
    done
  done
  # The module belongs to the installation that created it, not to a release.
  case $(uname -s) in
    Linux)
      desktop_root=${install_root:-$data_root/installation}
      if [[ -d $desktop_root && -x $installer ]]; then
        desktop_path=$(AUTOLITH_INSTALL_ROOT="$desktop_root" "$installer" --aui-desktop-path) ||
          return 1
      fi
      ;;
    FreeBSD|NetBSD)
      for candidate in "$install_root" "$data_root/installation"; do
        [[ -d $candidate && ! -L $candidate ]] || continue
        module_path=$(AUTOLITH_INSTALL_ROOT="$candidate" "$installer" --sandbox-module-path) ||
          return 1
        if [[ -n $module_path ]]; then
          module_root=$candidate
          break
        fi
      done
      ;;
  esac

  if [[ ${#targets[@]} -eq 0 && ${#links[@]} -eq 0 && -z $desktop_path ]]; then
    printf 'There is nothing to remove for %s.\n' "$(autolith_product_name)" >&2
  else
    printf '%s uninstall removes:\n' "$(autolith_product_name)" >&2
    for entry in ${targets[@]+"${targets[@]}"} ${links[@]+"${links[@]}"}; do
      printf '  %s\n' "$entry" >&2
    done
    if [[ -n $desktop_path ]]; then
      printf '  %s\n' "$desktop_path" >&2
    fi
    if [[ -n $module_path ]]; then
      printf '  System-wide sandbox module, if unchanged:\n  %s\n' "$module_path" >&2
    fi
    printf 'User data stays in %s, %s, and %s.\n' \
      "$data_root" "$state_root" "$config_root" >&2
    if [[ $uninstall_confirmed != true ]]; then
      if [[ ! -t 0 ]]; then
        printf 'Confirm with --yes when no terminal is available.\n' >&2
        return 64
      fi
      printf 'Continue? [y/N] ' >&2
      IFS= read -r entry || entry=
      case $entry in
        y|Y|yes|YES|Yes) ;;
        *)
          printf '%s is not removed.\n' "$(autolith_product_name)" >&2
          return 1
          ;;
      esac
    fi
    # Keep the launcher for a retry if authorization or removal fails.
    if [[ -n $module_path ]]; then
      AUTOLITH_INSTALL_ROOT="$module_root" "$installer" --remove-sandbox-module >&2 || return 1
    fi
    if [[ -n $desktop_path ]]; then
      AUTOLITH_INSTALL_ROOT="$desktop_root" "$installer" --remove-aui-desktop >&2 || return 1
    fi
    for entry in ${links[@]+"${links[@]}"} ${targets[@]+"${targets[@]}"}; do
      if autolith_uninstall_remove "$entry"; then
        printf 'Removed %s\n' "$entry" >&2
      else
        printf 'Could not remove %s\n' "$entry" >&2
        status=1
      fi
    done
  fi
  case $kind in
    release)
      if [[ -z $install_root ]]; then
        printf 'This release runs outside an installation root. Delete its extracted directory yourself.\n' >&2
      fi
      ;;
    nix)
      printf 'Remove the package from your flake or Nix profile to finish.\n' >&2
      ;;
    source)
      printf 'The source checkout%s stays. Delete it yourself to finish.\n' \
        "${source_root:+ at $source_root}" >&2
      ;;
  esac
  return "$status"
}
