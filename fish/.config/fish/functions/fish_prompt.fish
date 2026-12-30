# Each interactive shell owns one mailbox and runs at most one Git scan.
set -l mailbox __prompt_git_$fish_pid

function __prompt_git_ready --on-variable $mailbox --inherit-variable mailbox
    set -l reply $$mailbox
    test "$reply[1]" = "$__prompt_worker_pid"; or return
    set -e __prompt_worker_pid
    if not set -q __prompt_pending
        set -g __prompt_git_text "$reply[2]"
    end
    commandline -f repaint
end

function __prompt_cleanup --on-event fish_exit --inherit-variable mailbox
    set -eU $mailbox
end

function fish_prompt --inherit-variable mailbox
    set -l result $status $pipestatus

    # Repaints (including the worker's own reply) must not start another job.
    if test "$__prompt_generation" != "$status_generation"; or test "$__prompt_dir" != "$PWD"
        if test "$__prompt_dir" != "$PWD"
            set -g __prompt_dir "$PWD"
            set -g __prompt_git_text ''
        end
        set -g __prompt_generation $status_generation
        set -g __prompt_pending
    end

    # Collapse commands issued during a slow scan into one refresh on completion.
    if not set -q __prompt_worker_pid; and set -e __prompt_pending
        set -qU $mailbox; or set -U $mailbox pending
        set -l shell (status fish-path)
        __prompt_worker=1 $shell -c '
            set -l summary (__prompt_git)
            set -qU $argv[1]; and set -U $argv[1] $fish_pid "$summary"
        ' $mailbox &
        set -g __prompt_worker_pid $last_pid
        disown $last_pid
    end

    set -l left (set_color brcyan)(prompt_pwd -D 2)(set_color normal)
    test -n "$__prompt_git_text"; and set left "$left $__prompt_git_text"
    set -l right (__prompt_right $result[2..])
    printf %s "$left"
    if test -n "$right"
        set -l gap (math $COLUMNS - (string length -V -- "$left$right") - 1)
        test $gap -gt 0; and printf '%*s%s' $gap '' "$right"
    end

    set -l color brmagenta
    test $result[1] -eq 0; or set color brred
    printf '\n%s❯%s ' (set_color $color) (set_color normal)
end
