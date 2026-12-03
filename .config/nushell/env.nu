# env.nu — environment, ported from fish config.fish

use std/util "path add"

# PATH (prepended, duplicates removed)
path add ~/.cargo/bin
if ("~/Applications/depot_tools" | path expand | path exists) { path add ~/Applications/depot_tools }
path add ~/.local/bin

$env.EDITOR = "nvim"
$env.VISUAL = "nvim"
$env.PYTHONSTARTUP = "/home/jaeus/scripts/my_imports.py"

# Format man pages
$env.MANROFFOPT = "-c"
$env.MANPAGER = "sh -c 'col -bx | bat -l man -p'"

# Regenerate prompt/zoxide init scripts into the vendor autoload dir,
# which nushell sources automatically after config.nu.
let autoload = ($nu.data-dir | path join "vendor" "autoload")
mkdir $autoload
starship init nu | save -f ($autoload | path join "starship.nu")
zoxide init nushell | save -f ($autoload | path join "zoxide.nu")
