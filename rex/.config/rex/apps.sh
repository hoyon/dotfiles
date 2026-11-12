#!/usr/bin/env bash
# Programs that init.lua's "apps" mode opens in a floating pane. Each runs in
# the focused pane's directory, and the pane closes when the program exits.
set -uo pipefail

# Without -R, git's default LESS=FRX quits as soon as a diff fits on one
# screen, which closes the pane before it can be read.
export LESS=R
export DELTA_PAGER="less -R"

pause() {
  printf '%s\n' "$1"
  read -rsn1
}

# A workspace root holds several repos side by side rather than being one.
enter_repo() {
  git rev-parse --show-toplevel >/dev/null 2>&1 && return
  local repo
  repo=$(fd --hidden --no-ignore --max-depth 2 '^\.git$' --exec dirname | sort |
    fzf --select-1 --exit-0 --prompt 'repo> ') || true
  [[ -n $repo ]] && cd "$repo" && return
  pause "Not in a git repository: $PWD"
  exit 1
}

show_diff() {
  enter_repo
  if git diff --quiet HEAD; then
    pause "No changes in $(basename "$PWD")"
    return
  fi
  "$@"
}

prs() {
  enter_repo
  local repo
  repo=$(basename "$PWD")
  gh pr list --limit 100 |
    fzf --delimiter '\t' --with-nth 1,2,3 --prompt "$repo PRs> " \
      --header 'enter diff · ctrl-v conversation · ctrl-o browser · ctrl-r reload' \
      --preview 'GH_FORCE_TTY=$FZF_PREVIEW_COLUMNS gh pr view {1}' \
      --preview-window 'right,55%,wrap' \
      --bind 'enter:execute(GH_PAGER="delta --side-by-side --navigate" gh pr diff {1})' \
      --bind 'ctrl-v:execute(GH_PAGER="less -R" gh pr view {1} --comments)' \
      --bind 'ctrl-o:execute-silent(gh pr view {1} --web)' \
      --bind 'ctrl-r:reload(gh pr list --limit 100)'
}

case ${1:-} in
  diff) show_diff git -c core.pager="delta --side-by-side --navigate" diff HEAD ;;
  difft) show_diff bash -c 'GIT_EXTERNAL_DIFF="difft --color=always" git diff HEAD | less -R' ;;
  prs) prs ;;
  markdown) glow ;;
  files) yazi ;;
  *) pause "Unknown app: ${1:-}" ;;
esac
