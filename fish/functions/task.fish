function task --description 'Tasks (task.py): grouped list, show a task, archived tasks; other args go to task.py'
    set -l py ~/grimoire/skills/task/task.py
    set -l dir ~/src/_internal_docs/tasks

    switch "$argv[1]"
        case '' ls
            set -l lines (python3 $py list --grouped)
            or return
            __task_render $lines

        case show view
            set -l file (__task_file $dir $argv[2]); or return 2
            if test "$argv[1]" = view
                mdv $file &
                disown
            else
                bat --style=header,grid $file
            end

        case done
            set -l n 20
            test -n "$argv[2]"; and set n $argv[2]
            set -l rows
            for f in (ls -t $dir/done/T*.md | head -n $n)
                set -l since (string match -rg "^since: '?([0-9-]+)" <$f)
                set -l what (string match -rg "^note: '?(declined: .*?)'?\$" <$f)
                or set what (string match -rg '^# T\d+: (.*?)(?: \(\d{4}-\d\d-\d\d\))?$' <$f)
                set -a rows (string join \t -- (path change-extension '' (path basename $f)) "$since" "$what[1]")
            end
            __task_table done $rows

        case path
            __task_file $dir $argv[2]

        case '*'
            python3 $py $argv
    end
end

# Renders `task.py list --grouped`: one table per `## <group>`, each `hint`
# line under the row of the task it names, then the NEXT id and `next:` line.
function __task_render
    set -g __task_hints (string match -r '^hint\t.*' -- $argv)
    set -l group
    set -l rows
    set -l next_id
    set -l next_step
    for line in $argv
        if string match -qr '^## ' -- $line
            test -n "$group"; and __task_table $group $rows
            set group (string replace '## ' '' -- $line)
            set rows
        else if string match -qr '^NEXT\t' -- $line
            set next_id (string split \t -- $line)[2]
        else if string match -qr '^next: ' -- $line
            set next_step (string replace 'next: ' '' -- $line)
        else if not string match -qr '^hint\t' -- $line
            set -a rows $line
        end
    end
    test -n "$group"; and __task_table $group $rows
    set -e __task_hints

    echo
    set_color brblack
    test -n "$next_id"; and echo "  next id T$next_id"
    test -n "$next_step"; and echo "  items wait on you: $next_step"
    set_color normal
end

# Prints one group as a table. Every column but the last is padded to its
# widest cell (at most 40 wide); the last fills the rest of the terminal and
# wraps under itself.
function __task_table -a group
    set -l rows $argv[2..]
    test (count $rows) -eq 0; and return
    set -l heads
    switch $group
        case decisions
            set heads TASK QUESTION
        case proposed
            set heads TASK KIND TITLE
        case handoff
            set heads TASK TITLE WORKTREES REVIEW
        case filed
            set heads TASK TITLE PRS
        case 'open actions'
            set heads TASK 'RUN BY' CLAIM NEEDS
        case in-progress
            set heads TASK SINCE
        case blocked
            set heads TASK 'BLOCKED ON'
        case done
            set heads TASK CLOSED TITLE
    end
    set -l n (count $heads)

    set -l w (string length --visible -- $heads)
    for r in $rows
        set -l c (string split \t -- $r)
        for i in (seq 1 (math $n - 1))
            set -l len (string length --visible -- "$c[$i]")
            test $len -gt $w[$i]; and set w[$i] (math "min($len, 40)")
        end
    end
    set -l last (math "max(20, $COLUMNS - 2 - ("(string join + -- $w[1..-2] 0)") - 2 * ($n - 1))")
    set -l indent (string repeat -n (math "$COLUMNS - $last") ' ')

    echo
    set_color --bold blue
    printf '%s' (string upper -- $group)
    set_color normal
    set_color brblack
    printf ' · %d\n  ' (count $rows)
    for i in (seq 1 (math $n - 1))
        printf '%s  ' (string pad -r -w $w[$i] -- $heads[$i])
    end
    printf '%s\n' $heads[-1]
    set_color normal

    for r in $rows
        set -l c (string split \t -- $r)
        test $group = blocked; and set c[2] (string replace -r '^blocked \((.*)\)$' '$1' -- "$c[2]")
        printf '  '
        for i in (seq 1 (math $n - 1))
            __task_paint $group $i (string pad -r -w $w[$i] -- (string shorten -m $w[$i] -- "$c[$i]"))
            printf '  '
        end
        set -l wrapped (__task_wrap $last "$c[$n]")
        __task_paint $group $n "$wrapped[1]"
        printf '\n'
        for more in $wrapped[2..]
            printf '%s%s\n' $indent $more
        end

        set -l tid (string sub -l 5 -- "$c[1]")
        for h in $__task_hints
            set -l hc (string split \t -- $h)
            test "$hc[2]" = $tid; or continue
            set_color yellow
            set -l lines (__task_wrap (math "$COLUMNS - 6") "$hc[3]: $hc[4]")
            printf '    ↳ %s\n' $lines[1]
            printf '      %s\n' $lines[2..]
            set_color normal
        end
    end
end

function __task_paint -a group col text
    if test $col = 1
        set_color --bold
        printf '%s' (string sub -l 5 -- $text)
        set_color normal
        printf '%s' (string sub -s 6 -- $text)
        return
    end
    set -l color normal
    switch "$group:$col:"(string trim -- $text)
        case 'open actions:3:ready'
            set color green
        case 'open actions:3:*' 'open actions:2:operator' 'proposed:2:decision'
            set color yellow
        case 'filed:3:*' 'handoff:4:*' 'in-progress:2:*' 'done:2:*'
            set color brblack
        case 'done:3:declined:*'
            set color red
    end
    set_color $color
    printf '%s' $text
    set_color normal
end

# Word-wraps TEXT to WIDTH columns, one output line per wrapped line.
function __task_wrap -a width text
    set -l line ''
    for word in (string split ' ' -- $text)
        if test -z "$line"
            set line $word
        else if test (string length --visible -- "$line $word") -le $width
            set line "$line $word"
        else
            printf '%s\n' $line
            set line $word
        end
    end
    printf '%s\n' $line
end

# Resolves T0012, 0012 or 12 to the task's file, preferring tasks/ over tasks/done/.
function __task_file -a dir id
    if test -z "$id"
        echo "task: give a task id, e.g. T0012" >&2
        return 2
    end
    set -l num (string replace -r '^[Tt]' '' -- $id)
    if not string match -qr '^\d+$' -- $num
        echo "task: not a task id: $id" >&2
        return 2
    end
    set -l files $dir/T(string pad -w 4 -c 0 $num)-*.md $dir/done/T(string pad -w 4 -c 0 $num)-*.md
    if test (count $files) -eq 0
        echo "task: no task $id in $dir" >&2
        return 1
    end
    echo $files[1]
end
