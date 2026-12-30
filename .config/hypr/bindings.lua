-- Keep only your personal keybinding overrides here. Add new bindings with
-- o.bind or replace defaults with o.rebind.

-- See current bindings and descriptions:
--   omarchy menu keybindings --print

-- To disable every Omarchy default binding, set this in
-- ~/.config/hypr/hyprland.lua before require("default.hypr.omarchy"), then add
-- only the bindings you want below:
--   omarchy_default_bindings = false

-- To disable all preinstalled app/webapp bindings, set:
--   omarchy_preinstalled_bindings = false

-- Add a new binding.
-- o.bind("SUPER + SHIFT + R", "SSH", "alacritty -e ssh your-server")

-- Change an existing binding. o.rebind takes the same arguments as o.bind.
-- This example replaces the default file manager with Flea.
-- o.rebind("SUPER + SHIFT + F", "File manager", { launch = "flea" })

-- Disable a default binding without replacing it.
-- hl.unbind("SUPER + SHIFT + B")

-- Logitech MX Keys examples:
-- o.bind("SUPER + H", nil, "voxtype record toggle")
-- o.bind("SUPER + PERIOD", nil, { panel = "omarchy.emojis" })

-- Vim-style window keys, carried over from the bspwm/sxhkd setup.
-- Focus: SUPER + H/J/K/L. These replace three Omarchy defaults:
--   SUPER + K (Keybindings)            -> moved to SUPER + F1 below
--   SUPER + J (Toggle window split)    -> unbound
--   SUPER + L (Cycle workspace layout) -> unbound
o.bind("SUPER + H", "Focus on left window", hl.dsp.focus({ direction = "l" }))
o.rebind("SUPER + J", "Focus on below window", hl.dsp.focus({ direction = "d" }))
o.rebind("SUPER + K", "Focus on above window", hl.dsp.focus({ direction = "u" }))
o.rebind("SUPER + L", "Focus on right window", hl.dsp.focus({ direction = "r" }))

-- Swap: SUPER + SHIFT + H/J/K/L.
o.bind("SUPER + SHIFT + H", "Swap window to the left", hl.dsp.window.swap({ direction = "l" }))
o.bind("SUPER + SHIFT + J", "Swap window down", hl.dsp.window.swap({ direction = "d" }))
o.bind("SUPER + SHIFT + K", "Swap window up", hl.dsp.window.swap({ direction = "u" }))
o.bind("SUPER + SHIFT + L", "Swap window to the right", hl.dsp.window.swap({ direction = "r" }))

-- Keybindings viewer, where the bspwm cheatsheet lived.
o.bind("SUPER + F1", "Keybindings", "omarchy-menu-keybindings")

-- On a fullscreen window, focus keys step to the next window and keep it
-- fullscreen, like the bspwm j/k monocle cycling.
hl.config({
  binds = {
    movefocus_cycles_fullscreen = true,
  },
})

-- Organum takes over the notes key from Obsidian.
o.rebind("SUPER + SHIFT + O", "Organum", { launch = "organum", focus = "^organum$" })

-- Jaevil editor.
o.bind("SUPER + SHIFT + V", "Jaevil", { launch = "jaevil", focus = "^jaevil$" })

-- Rotate the focused monitor a quarter turn clockwise each press (0→90→180→270),
-- turning the touchscreen and stylus with it.
o.bind("SUPER + ALT + R", "Rotate monitor", os.getenv("HOME") .. "/.config/hypr/scripts/rotate-screen")
