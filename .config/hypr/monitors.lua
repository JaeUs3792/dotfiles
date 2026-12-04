-- See https://wiki.hypr.land/Configuring/Basics/Monitors/
-- List current monitors and supported resolutions with: hyprctl monitors all

-- Monitor scale is Hyprland's scale for the output. It sizes everything
-- Wayland-native, accepts fractions (1.6, 1.75), and applies immediately.
-- "auto" lets Hyprland pick per display.
local omarchy_monitor_scale = "auto"
hl.monitor({ output = "", mode = "preferred", position = "auto", scale = omarchy_monitor_scale })

-- Triple monitor layout (left to right), vertically centered on the 4K.
-- Left: Philips 275M8 QHD
hl.monitor({ output = "DP-2", mode = "2560x1440@143.91", position = "0x240", scale = 1 })
-- Center: Samsung Odyssey G70NC 43" 4K
hl.monitor({ output = "DP-1", mode = "3840x2160@120", position = "2560x420", scale = 2 })
-- Right: Philips 271E1 FHD, portrait (rotated 90° to the left)
hl.monitor({ output = "HDMI-A-1", mode = "1920x1080@74.97", position = "4480x0", scale = 1, transform = 3 })

-- Configure a specific monitor.
-- hl.monitor({ output = "DP-2", mode = "2560x1440@144", position = "0x0", scale = 1 })

-- Portrait/rotated secondary monitor (transform: 1 = 90°, 3 = 270°).
-- hl.monitor({ output = "DP-2", mode = "preferred", position = "auto", scale = 1, transform = 1 })

-- GDK scale is GDK_SCALE, the factor GTK draws its own UI at. It's what
-- sizes X11/XWayland windows, which Omarchy leaves unscaled so they stay
-- crisp instead of being stretched by the compositor. GTK only honors whole
-- numbers, so use the nearest integer to the monitor scale, and restart an
-- app for a change to reach it.
local omarchy_gdk_scale = 2
hl.env("GDK_SCALE", tostring(omarchy_gdk_scale))
