# Omarchy's bash setup ($OMARCHY_PATH/default/bash), carried over to fish.
# conf.d runs before config.fish, so anything defined there wins over this file.

status is-interactive; or return

# Environment (Omarchy sets these per shell, not session-wide)
set -q EDITOR; or set -gx EDITOR "omarchy-launch-editor --inline"
set -gx SUDO_EDITOR $EDITOR
set -q BROWSER; or set -gx BROWSER omarchy-launch-browser
set -gx BAT_THEME ansi

# Tool integrations
if command -q mise
    mise activate fish | source
end

if command -q fzf
    # Ctrl-R history, Ctrl-T files, Alt-C directories
    fzf --fish | source
end

if command -q try
    # Loaded on first use, as Omarchy does for bash
    function try
        functions -e try
        SHELL=(command -s fish) command try init ~/Work/tries | source
        try $argv
    end
end

# File helpers
alias lsa 'ls -a'
alias lta 'lt -a'
alias ff "fzf --preview 'bat --style=numbers --color=always {}'"

function eff --description 'Pick a file with fzf and open it in the editor'
    set -l file (ff)
    and eval $EDITOR (string escape -- $file)
end

function open --description 'Open with the default app, detached'
    xdg-open $argv >/dev/null 2>&1 &
    disown
end

function n --description 'Neovim, on the current directory when given no file'
    if test (count $argv) -eq 0
        command nvim .
    else
        command nvim $argv
    end
end

function compress --description 'Make <dir>.tar.gz'
    set -l name (string trim -r -c / -- $argv[1])
    tar -czf $name.tar.gz $name
end
alias decompress 'tar -xzf'

# cd through zoxide: a real directory wins, anything else is a zoxide query.
# zoxide itself is initialized in config.fish.
if command -q zoxide
    function zd
        if test (count $argv) -eq 0
            builtin cd ~
        else if test -d $argv[1]
            builtin cd $argv[1]
        else if z $argv
            printf '\U000F17A9 '
            pwd
        else
            echo 'Error: Directory not found'
            return 1
        end
    end
    function cd --wraps cd
        zd $argv
    end
end

# Tools
alias a 'omarchy-agent --inline'
alias c 'opencode --auto'
alias cx 'printf "\033[2J\033[3J\033[H"; and claude --permission-mode auto'
alias cy 'codex --approve-for-me'
alias d docker
alias r rails
alias t 'tmux attach; or tmux new -s Work'
alias h herdr
alias mup 'MISE_MINIMUM_RELEASE_AGE=0 mise up'

# Git
alias g git
alias gcm 'git commit -m'
alias gcam 'git commit -a -m'
alias gcad 'git commit -a --amend'

# Omarchy's larger helpers stay in bash; these run them there. None of them
# change the calling shell's directory, so a subshell is enough.
#   tdl/tds/tdlm/tsl  tmux dev layouts      hdl/hds/hdlm  herdr dev layouts
#   rsw/lsw/dsw       rsync-on-change       fip/dip/lip   ssh port forwarding
#   iso2sd, format-drive                    drive tools
for name in tdl tds tdlm tsl hdl hds hdlm rsw lsw dsw fip dip lip iso2sd format-drive
    eval "function $name --description 'Omarchy bash helper'; bash -ic '$name \"\$@\"' bash \$argv; end"
end
alias ic 'tdl c'
alias ix 'tdl cx'
alias icx 'tdl c cx'
