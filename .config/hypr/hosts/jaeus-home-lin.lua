-- jaeus-home-lin (home desktop): triple monitor layout (left to right),
-- vertically centered on the 4K. Loaded by hypr/monitors.lua by hostname.

-- Left: Philips 275M8 QHD
hl.monitor({ output = "DP-2", mode = "2560x1440@143.91", position = "0x240", scale = 1 })
-- Center: Samsung Odyssey G70NC 43" 4K
hl.monitor({ output = "DP-1", mode = "3840x2160@120", position = "2560x420", scale = 2 })
-- Right: Philips 271E1 FHD, portrait (rotated 90° to the left)
hl.monitor({ output = "HDMI-A-1", mode = "1920x1080@74.97", position = "4480x0", scale = 1, transform = 3 })

-- Organum (the notes app) opens on the right monitor.
o.window("^([oO]rganum|org\\.jaeus\\.organum)$", { monitor = "HDMI-A-1" })
