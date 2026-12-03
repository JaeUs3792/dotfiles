# dotfiles .bashrc (omarchy branch)

# distrobox: containers share $HOME but not Omarchy, so load only the
# container-specific bashrc there and stop.
if [ -n "$CONTAINER_ID" ]; then
    [ -f "$HOME/.dotfiles/distrobox/$CONTAINER_ID/.bashrc" ] && . "$HOME/.dotfiles/distrobox/$CONTAINER_ID/.bashrc"
    return
fi

# Omarchy environment (OMARCHY_PATH + PATH), needed even for non-interactive shells
[[ -r /usr/share/omarchy/default/bash/env-bootstrap ]] && source /usr/share/omarchy/default/bash/env-bootstrap

# If not running interactively, don't do anything else (leave this above the rc source)
[[ $- != *i* ]] && return

# All the default Omarchy aliases and functions
# (don't mess with these directly, just overwrite them here!)
source "$OMARCHY_PATH/default/bash/rc"

# Add your own exports, aliases, and functions here.
