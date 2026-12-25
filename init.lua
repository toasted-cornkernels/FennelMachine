hs.alert.show("(λ (f) ((λ (x) (f (x x))) (λ (x) (f (x x)))))")

-- Support upcoming 5.4 release and also use luarocks' local path
package.path = package.path .. ";" .. os.getenv("HOME") .. "/.luarocks/share/lua/5.4/?.lua;" .. os.getenv("HOME") .. "/.luarocks/share/lua/5.4/?/init.lua"
package.cpath = package.cpath .. ";" .. os.getenv("HOME") .. "/.luarocks/lib/lua/5.4/?.so"
package.path = package.path .. ";" .. os.getenv("HOME") .. "/.luarocks/share/lua/5.3/?.lua;" .. os.getenv("HOME") .. "/.luarocks/share/lua/5.3/?/init.lua"
package.cpath = package.cpath .. ";" .. os.getenv("HOME") .. "/.luarocks/lib/lua/5.3/?.so"
package.path = package.path .. ";" .. os.getenv("HOME") .. "/.nix-profile/share/lua/5.3/?.lua;" .. os.getenv("HOME") .. "/.nix-profile/share/lua/5.3/?/init.lua"

-- Hammerspoon's require records every loaded module's name for crash reports,
-- sorting them on each call, which is slow; Fennel's metadata calls require
-- each time a function is made. Loaded modules leave the record as it is.
local recordingRequire = require
require = function(name)
  local loaded = package.loaded[name]
  if loaded ~= nil then return loaded end
  return recordingRequire(name)
end

fennel = require("fennel")
-- useMetadata keeps docstrings and arglists around for the describe commands.
table.insert(package.loaders or package.searchers, fennel.makeSearcher({useMetadata = true}))

require "core"
