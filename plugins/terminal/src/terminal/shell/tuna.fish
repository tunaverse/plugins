# fish 4 marks prompts and commands itself (OSC 133, its mark-prompt
# feature); only older fish gets the marks here.

status --is-interactive; or return
functions -q __tuna_osc7; and return

function __tuna_osc7 --on-event fish_prompt
    printf '\e]7;file://%s%s\a' "$hostname" (string escape --style=url -- "$PWD")
end

# libghostty drops a mark of more than 2048 bytes whole, so a long command
# is cut.
function __tuna_escaped_command
    set -l kept 2000
    set -l escaped (string escape --style=url -- "$argv")
    while test (string length -- "$escaped") -gt 2000
        set escaped (string escape --style=url -- (string sub --length $kept -- "$argv" | string collect))
        set kept (math --scale=0 $kept / 2)
    end
    echo -- $escaped
end

# The states jobs prints are translated. A job C-z stopped ends with 0, as
# one that ended well, so a stop is marked after it, with the status other
# shells on Linux give one: a job is stopped that was not before, or fg
# worked and every job stopped before still is.
function __tuna_stopped_jobs
    LC_ALL=C jobs | string replace --regex --filter '^\d+\t(\d+)\t(?:[^\t]*\t)?stopped\t.*' '$1'
end

function __tuna_note_stopped --on-event fish_preexec
    set -g __tuna_stopped_before (__tuna_stopped_jobs)
end

function __tuna_job_stopped --argument-names command result
    set -l now (__tuna_stopped_jobs)
    for job in $now
        contains -- $job $__tuna_stopped_before; or return 0
    end
    test (count $now) -gt 0 -a $result -eq 0 -a (count $now) -eq (count $__tuna_stopped_before)
    and string match --quiet --regex '^\s*fg(\s|$)' -- $command
end

if not status test-feature mark-prompt 2>/dev/null
    set -g __tuna_prompt_state ""

    # A command cancelled before fish_postexec still ends.
    function __tuna_mark_prompt_start --on-event fish_prompt --on-event fish_posterror
        if test "$__tuna_prompt_state" = running
            printf '\e]133;D\a'
        end
        set -g __tuna_prompt_state prompt
        printf '\e]133;A\a'
    end

    function __tuna_mark_output_start --on-event fish_preexec
        set -g __tuna_prompt_state running
        printf '\e]133;C;cmdline_url=%s\a' (__tuna_escaped_command "$argv")
    end

    function __tuna_mark_output_end --on-event fish_postexec
        set -l last $status
        set -g __tuna_prompt_state ended
        __tuna_job_stopped "$argv" $last; and set last 148
        printf '\e]133;D;%s\a' $last
    end
else
    function __tuna_mark_stop --on-event fish_postexec
        set -l last $status
        __tuna_job_stopped "$argv" $last; and printf '\e]133;D;148\a'
    end

    function __tuna_mark_long_command --on-event fish_preexec
        if test (string escape --style=url -- "$argv" | string length) -gt 2000
            printf '\e]133;C;cmdline_url=%s\a' (__tuna_escaped_command "$argv")
        end
    end
end
