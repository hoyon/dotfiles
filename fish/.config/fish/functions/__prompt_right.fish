function __prompt_right
    set -l items
    if string match -qv 0 -- $argv; and test "$argv" != 1
        set -a items (set_color brred)(string join '|' -- $argv)
    end
    if test "$CMD_DURATION" -ge 3000
        set -l seconds (math -s0 "$CMD_DURATION / 1000")
        set -l duration $seconds"s"
        if test $seconds -ge 60
            set duration (math -s0 "$seconds / 60")m(math "$seconds % 60")s
        end
        set -a items (set_color brblack)$duration
    end
    if set -q SSH_TTY; or test "$EUID" = 0
        set -a items (set_color bryellow)$USER@(prompt_hostname)
    end
    jobs -q; and set -a items (set_color green)'⚙'

    set -l profile "$AWS_DEFAULT_PROFILE"
    set -l region "$AWS_DEFAULT_REGION"
    set -q AWS_PROFILE; and set profile "$AWS_PROFILE"
    set -q AWS_REGION; and set region "$AWS_REGION"
    if test -n "$profile$region"
        set -a items (set_color yellow)(string join -n / -- "$profile" "$region")
    end

    if set -q items[1]
        printf '%s%s' (string join ' ' -- $items) (set_color normal)
    end
end
