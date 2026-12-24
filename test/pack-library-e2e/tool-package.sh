# Which dotcl tool package to install from a directory of `make pack` output, and
# whether the installed tool is the one this tree would build. Sourced by check.sh
# and by test/ci/pack-tool-version.sh; defines functions only.
#
# `make pack` writes dotcl.<version>.nupkg for the version it was asked for and
# leaves every package an earlier pack wrote in the same directory (a CI-style
# PACK_VERSION=0.1.99-nightly pack, a pack of an older release). The old
# `last glob entry` rule installed whichever version sorted last, which is not
# the one just packed, and the check then ran against an old runtime and failed
# for a reason that has nothing to do with the library package.

# tree_version ROOT: the <Version> of runtime/Directory.Build.props, the version
# `make pack` uses when PACK_VERSION is not set.
tool_tree_version() {
  sed -n 's/.*<Version>\([^<]*\)<\/Version>.*/\1/p' "$1/runtime/Directory.Build.props" 2>/dev/null | head -1
}

# tool_pick_version DIR ROOT: print the version of the dotcl.<version>.nupkg to
# install from DIR. The wanted version is $PACK_VERSION, else the tree's. When
# DIR holds it, that is the answer. When DIR holds exactly one other version (a
# CI job that packed under another version name, and nothing else) that one is
# taken. Otherwise return 1 and say what is there.
tool_pick_version() {
  _dir=$1; _root=$2
  _want=${PACK_VERSION:-$(tool_tree_version "$_root")}
  _all=""
  for _p in "$_dir"/dotcl.*.nupkg; do
    [ -e "$_p" ] || continue
    # dotcl.<version>.nupkg is the pointer; dotcl.<rid>.<version>.nupkg starts the
    # middle segment with the rid (the same rule PackRestamp.InferDotclVersion uses).
    _b=${_p##*/}; _b=${_b#dotcl.}; _b=${_b%.nupkg}
    case $_b in [0-9]*) ;; *) continue ;; esac
    _all="$_all $_b"
  done
  [ -n "$_all" ] || return 2
  for _v in $_all; do
    if [ "$_v" = "$_want" ]; then echo "$_v"; return 0; fi
  done
  set -- $_all
  if [ $# -eq 1 ]; then echo "$1"; return 0; fi
  echo "FAIL: $_dir holds dotcl packages for versions:$_all, none for this tree's version ${_want:-?}" >&2
  echo "  They are from earlier packs. Run 'make pack' for this tree (or PACK_VERSION=<v> make pack and the same PACK_VERSION here), or remove the stale packages." >&2
  return 1
}

# tool_identity VERSION_STRING ROOT: succeed when the installed tool's version
# string (what `dotcl --version` prints after the name, e.g. 0.1.38+12.gabc1234.dirty)
# was built from this tree's commit. Prints why not and returns 1 otherwise.
# Returns 0 without a check when ROOT is not a git checkout.
tool_identity() {
  _tv=$1; _root=$2
  _desc=$(git -C "$_root" describe --tags --always 2>/dev/null) || _desc=""
  if [ -z "$_desc" ]; then
    echo "note: $_root is not a git checkout; the tool's version ($_tv) is not compared with the tree" >&2
    return 0
  fi
  case $_tv in
    *+*.g*)
      _tsha=${_tv#*.g}; _tsha=${_tsha%%.*}
      case $_desc in
        *-g*) _rsha=${_desc##*-g} ;;
        *)    _rsha="" ;;
      esac
      _n=${#_tsha}; [ ${#_rsha} -lt "$_n" ] && _n=${#_rsha}
      if [ -n "$_rsha" ] && [ "$_n" -ge 7 ] && [ "$(echo "$_tsha" | cut -c1-"$_n")" = "$(echo "$_rsha" | cut -c1-"$_n")" ]; then
        return 0
      fi
      echo "FAIL: the installed dotcl tool is $_tv (commit $_tsha), this tree is $_desc" >&2
      echo "  The packages were built from another commit. Run 'make pack' for this tree." >&2
      return 1 ;;
    *)
      _bare=${_desc#v}
      if [ "$_bare" = "$_tv" ]; then return 0; fi
      echo "FAIL: the installed dotcl tool is $_tv (a tagged build), this tree is $_desc" >&2
      echo "  The packages were built from another commit. Run 'make pack' for this tree." >&2
      return 1 ;;
  esac
}
