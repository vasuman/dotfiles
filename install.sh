#!/bin/bash
set -e

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"

LOADER_BEGIN="# dotfiles: source ~/.shell"
LOADER_END="# dotfiles: end source ~/.shell"

GIT_BEGIN="# dotfiles: include gitconfig"
GIT_END="# dotfiles: end include gitconfig"

# "<path in repo>:<path under $HOME>"
LINKS=(
  "shell:.shell"
  "ghostty:.config/ghostty"
  "vimrc:.vimrc"
)

# Links older versions created; removed if they still point into this repo.
RETIRED_LINKS=(
  "helix:.config/helix"
  "worktrunk:.config/worktrunk"
  "gitconfig:.gitconfig" # now included from a local ~/.gitconfig
)

usage() {
  cat <<EOF
Usage: $0 [install|force|uninstall]

  install    Link files, add shell loaders and the git include if missing (default)
  force      Reinstall everything, backing up any files in the way
  uninstall  Remove dotfiles-managed links, shell loaders and the git include
EOF
}

link() {
  local src="$SCRIPT_DIR/$1"
  local dest="$2"

  if [[ -L "$dest" ]]; then
    if [[ "$(readlink "$dest")" == "$src" ]]; then
      echo "skip: $dest (already linked)"
    elif [[ "${FORCE:-0}" == 1 ]]; then
      local backup="${dest}.bak.$(date +%Y%m%d%H%M%S)"
      mv "$dest" "$backup"
      mkdir -p "$(dirname "$dest")"
      ln -s "$src" "$dest"
      echo "replaced: $dest (backup: $backup)"
    else
      echo "WARN: $dest is a symlink to something else, skipping"
    fi
  elif [[ -e "$dest" ]]; then
    if [[ "${FORCE:-0}" == 1 ]]; then
      local backup="${dest}.bak.$(date +%Y%m%d%H%M%S)"
      mv "$dest" "$backup"
      mkdir -p "$(dirname "$dest")"
      ln -s "$src" "$dest"
      echo "replaced: $dest (backup: $backup)"
    else
      echo "WARN: $dest exists, skipping (run '$0 force' to replace it with a backup)"
    fi
  else
    mkdir -p "$(dirname "$dest")"
    ln -s "$src" "$dest"
    echo "linked: $dest"
  fi
}

unlink_if_managed() {
  local src="$SCRIPT_DIR/$1"
  local dest="$2"

  if [[ -L "$dest" && "$(readlink "$dest")" == "$src" ]]; then
    rm "$dest"
    echo "removed: $dest"
  else
    echo "skip: $dest (not a dotfiles-managed symlink)"
  fi
}

remove_retired_links() {
  local entry dest
  for entry in "${RETIRED_LINKS[@]}"; do
    dest="${HOME}/${entry#*:}"
    if [[ -L "$dest" && "$(readlink "$dest")" == "$SCRIPT_DIR/${entry%%:*}" ]]; then
      rm "$dest"
      echo "removed: $dest (retired)"
    fi
  done
}

# Remove a marked block, plus the one blank line before it, from a file.
remove_block() {
  local file="$1" begin="$2" end="$3"
  [[ -f "$file" ]] || return 0
  grep -qxF -e "$begin" -e "$end" "$file" || return 0

  # Without a matching end marker we can't tell where the block stops.
  if ! awk -v begin="$begin" -v end="$end" '
    $0 == begin { if (open) bad=1; open=1 }
    $0 == end { if (!open) bad=1; open=0 }
    END { exit (bad || open) }
  ' "$file"; then
    echo "WARN: $file has unmatched dotfiles markers, leaving it alone"
    return 0
  fi

  local tmp
  tmp="$(mktemp)"
  awk -v begin="$begin" -v end="$end" '
    $0 == begin { skip=1; blank=0; next }
    $0 == end { skip=0; next }
    skip { next }
    blank { print ""; blank=0 }
    $0 == "" { blank=1; next }
    { print }
    END { if (blank) print "" }
  ' "$file" >"$tmp"

  # Write in place (not mv) to keep the file's permissions and any symlink.
  cat "$tmp" >"$file"
  rm "$tmp"
  echo "removed: dotfiles block in $file"
}

# Put the include at the top so settings in the local ~/.gitconfig win.
add_git_include() {
  local file="${HOME}/.gitconfig"
  local path_line="	path = \"$SCRIPT_DIR/gitconfig\""

  if grep -qxF "$GIT_BEGIN" "$file" 2>/dev/null; then
    if grep -qxF "$path_line" "$file"; then
      echo "skip: $file (include already installed)"
      return
    fi
    # The repo moved: replace the old block.
    remove_block "$file" "$GIT_BEGIN" "$GIT_END"
    if grep -qxF "$GIT_BEGIN" "$file"; then
      return
    fi
  fi

  local tmp
  tmp="$(mktemp)"
  printf '%s\n' "$GIT_BEGIN" "[include]" "$path_line" "$GIT_END" >"$tmp"
  if [[ -f "$file" ]]; then
    cat "$file" >>"$tmp"
  fi
  cat "$tmp" >"$file"
  rm "$tmp"
  echo "updated: $file"
}

add_bash_loader() {
  local rc_file="${HOME}/.bashrc"
  grep -qF "$LOADER_BEGIN" "$rc_file" 2>/dev/null && {
    echo "skip: $rc_file (loader already installed)"
    return
  }

  cat >>"$rc_file" <<EOF

$LOADER_BEGIN
if [[ -d "\${HOME}/.shell" ]]; then
  for _dotfiles_shell_file in "\${HOME}/.shell"/*.sh; do
    [[ -e "\$_dotfiles_shell_file" ]] || continue
    source "\$_dotfiles_shell_file"
  done
  unset _dotfiles_shell_file
fi
$LOADER_END
EOF
  echo "updated: $rc_file"
}

add_zsh_loader() {
  local rc_file="${HOME}/.zshrc"
  grep -qF "$LOADER_BEGIN" "$rc_file" 2>/dev/null && {
    echo "skip: $rc_file (loader already installed)"
    return
  }

  cat >>"$rc_file" <<EOF

$LOADER_BEGIN
if [[ -d "\${HOME}/.shell" ]]; then
  for _dotfiles_shell_file in "\${HOME}/.shell"/*.sh(N); do
    source "\$_dotfiles_shell_file"
  done

  for _dotfiles_shell_file in "\${HOME}/.shell"/*.zsh(N); do
    source "\$_dotfiles_shell_file"
  done
  unset _dotfiles_shell_file
fi
$LOADER_END
EOF
  echo "updated: $rc_file"
}

install_links() {
  local entry
  for entry in "${LINKS[@]}"; do
    link "${entry%%:*}" "${HOME}/${entry#*:}"
  done
}

uninstall_links() {
  local entry
  for entry in "${LINKS[@]}"; do
    unlink_if_managed "${entry%%:*}" "${HOME}/${entry#*:}"
  done
}

install_shell_loaders() {
  add_zsh_loader
  add_bash_loader
}

uninstall_shell_loaders() {
  remove_block "${HOME}/.zshrc" "$LOADER_BEGIN" "$LOADER_END"
  remove_block "${HOME}/.bashrc" "$LOADER_BEGIN" "$LOADER_END"
}

install_all() {
  remove_retired_links
  install_links
  add_git_include
  install_shell_loaders
}

uninstall_all() {
  remove_retired_links
  uninstall_links
  remove_block "${HOME}/.gitconfig" "$GIT_BEGIN" "$GIT_END"
  uninstall_shell_loaders
}

mode="${1:-install}"

case "$mode" in
  install)
    install_all
    ;;
  force)
    FORCE=1
    uninstall_all
    install_all
    ;;
  uninstall)
    uninstall_all
    ;;
  -h|--help|help)
    usage
    ;;
  *)
    usage >&2
    exit 1
    ;;
esac
