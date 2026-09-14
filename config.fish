if status is-interactive
    tmux
end

function b
    cd ..
end

function h
    cd
end

function lg
    lazygit
end

zoxide init --cmd=cd fish | source
fnox activate fish | source
mise activate fish | source
