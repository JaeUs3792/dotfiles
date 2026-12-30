-- HP OmniBook Ultra Flip 14: keep the touchscreen and stylus turned with the
-- built-in panel. The rotation saved by Super+Alt+R (scripts/rotate-screen) is
-- read back here so touch still lines up after a reload or a new login.
local transform = 0
local file = io.open(os.getenv("HOME") .. "/.local/state/omarchy/monitors/settings", "r")
if file then
  for line in file:lines() do
    local t, identity = line:match("^[^\t]*\t[^\t]*\t[^\t]*\t([^\t]*)\t([^\t]+)$")
    if identity and identity:find("Samsung Display Corp. 0x41AA", 1, true) then
      transform = tonumber(t) or 0
    end
  end
  file:close()
end

hl.config({
  input = {
    touchdevice = { output = "eDP-1", transform = transform },
    tablet = { output = "eDP-1", transform = transform },
  },
})
