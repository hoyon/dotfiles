function __prompt_git
    set -l lines (command git --no-optional-locks status --porcelain=v2 --branch --show-stash 2>/dev/null)
    set -q lines[1]; or return

    string match -qr '^# branch.head (?<branch>.+)' -- $lines; or return
    if test "$branch" = '(detached)'
        string match -qr '^# branch.oid (?<commit>.{8})' -- $lines
        set branch @$commit
    end

    set_color brgreen
    printf %s (string shorten -m 24 -- "$branch")
    if string match -qr '^# branch.ab \+(?<ahead>\d+) -(?<behind>\d+)' -- $lines
        test $behind -gt 0; and printf ' ⇣%s' $behind
        test $ahead -gt 0; and printf ' ⇡%s' $ahead
    end
    if string match -qr '^# stash (?<stashes>\d+)' -- $lines
        printf ' *%s' $stashes
    end

    set -l conflicts (string match -r '^u ' -- $lines | count)
    set -l staged (string match -r '^[12] [^.]' -- $lines | count)
    set -l dirty (string match -r '^[12] .[^.]' -- $lines | count)
    set -l untracked (string match -r '^\? ' -- $lines | count)
    test $conflicts -gt 0; and printf '%s ~%s' (set_color brred) $conflicts
    test $staged -gt 0; and printf '%s +%s' (set_color bryellow) $staged
    test $dirty -gt 0; and printf '%s !%s' (set_color bryellow) $dirty
    test $untracked -gt 0; and printf '%s ?%s' (set_color brblue) $untracked
    set_color normal
end
