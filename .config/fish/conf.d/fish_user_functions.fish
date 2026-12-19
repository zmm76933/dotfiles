function dired
    emacsclient -e "(dired \"$PWD\")"
end

function cde
    emacsclient -e "(editutil-current-buffer-directory)" | sed 's/^"\(.*\)"$/\1/' | read EMACS_CWD
    echo "chdir to $EMACS_CWD"
    cd "$EMACS_CWD"
end

function cdv
    if test -n "$TMPDIR"
        set -l sockets (find $TMPDIR /tmp -type s -name "nvim*" 2>/dev/null)
        set -l NVIM_CWD (nvim --server "$sockets[1]" --remote-expr "expand('%:p:h')" 2>&1 >/dev/null)
        echo "chdir to $NVIM_CWD"
        cd "$NVIM_CWD"
    end
end

function cdp
    set -l root (git rev-parse --show-toplevel 2>/dev/null)
    if test -z "$root"
        echo "cdp: not inside a git repository" >&2
        return 1
    end
    cd $root
end

function cpwd
    printf '%s' (string replace -r "^$HOME" '~' -- $PWD) | pbcopy
end

function ssh
    if test -n "$TMUX"; and not set -q CLAUDECODE
        set -l pane_id (tmux display -p '#{pane_id}')
        set -lx SSH_PANE_COLOR 1
        command ssh $argv
        tmux select-pane -t $pane_id -P default
    else
        command ssh $argv
    end
end

function envsource
    for line in (cat $argv | grep -v '^#')
        set item (string split -m 1 '=' $line)
        set -gx $item[1] $item[2]
        echo "Exported key $item[1]"
    end
end
