function fish_user_key_bindings
    # default key bindings
    bind \cg cancel

    # prevent iterm2 from closing when typing Ctrl-D (EOF)
    bind \cd delete-char

    # kill the word before the cursor like Neovim insert-mode <C-w> (iskeyword+=-). see functions/backward-kill-vimword.fish
    bind \cw backward-kill-vimword

    # disable alt + v
    bind \ev true

    # zi directory history search
    bind \cs __zoxide_zi
end
