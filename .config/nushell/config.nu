# config.nu — ported from fish config.fish

$env.config.show_banner = false
$env.config.buffer_editor = "nvim"
$env.config.history.max_size = 100_000

## Listing (keep nushell's structured `ls`; eza under other names)
alias la = eza -a --color=always --group-directories-first --icons
alias ll = eza -l --color=always --group-directories-first --icons
alias lt = eza -aT --color=always --group-directories-first --icons
def "l." [] { ls -a | where name starts-with "." }

## Packages
def big [] { ^expac -H M '%m\t%n' | ^sort -h | ^nl }          # installed packages by size
def gitpkg [] { pacman -Q | lines | where $it =~ '(?i)-git' | length }
def rip [] { ^expac --timefmt='%Y-%m-%d %T' '%l\t%n %v' | ^sort | ^tail -200 | ^nl }
def cleanup [] { sudo pacman -Rns ...(pacman -Qtdq | lines) }  # remove orphans
alias fixpacman = sudo rm /var/lib/pacman/db.lck
alias mirror = sudo cachyos-rate-mirrors

## Emacs
# Detach from fcitx5 so the Hangul key reaches Emacs (see bspwmrc)
alias emd = ^env XMODIFIERS=@im=none GTK_IM_MODULE= QT_IM_MODULE= emacs --daemon
alias emdk = emacsclient --eval '(kill-emacs)'
alias em = emacsclient -c -a 'emacs'
alias emt = emacsclient -c -a 'emacs -nw'

## Misc
alias vi = nvim
alias vimdiff = nvim -d
alias jctl = journalctl -p 3 -xb
def backup [file: path] { cp $file $"($file).bak" }
