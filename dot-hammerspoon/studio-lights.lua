-- Studio lights control
-- Toggles the Nanoleaf light strips and the Elgato Key Light, each through
-- its own local REST API, found on the network with Bonjour. No Apple Home,
-- Shortcuts or home hub involved.
--
-- Each Nanoleaf needs a token from its pairing mode (hold its power button
-- 5-7 seconds, then POST http://IP:16021/api/v1/new within 30 seconds),
-- stored with `nh secrets add NANOLEAF_<ID>_TOKEN`. ID is the last word of
-- the light's network name: "Nanoleaf IML 6DD" -> NANOLEAF_6DD_TOKEN.

local M = {}

M.isOn = false
M.keyLightHost = nil
M.keyLightPort = 9123
M.nanoleafs = {} -- ID -> { name, address, port, token }

local function log(...)
  print("[StudioLights]", ...)
end

-- Elgato Key Light discovery via bonjour
local function discoverKeyLight()
  M._browser = hs.bonjour.new()
  M._browser:findServices("_elg._tcp", function(b, msg, state, service)
    if msg == "service" then
      service:resolve(5, function(svc, resolveMsg, err)
        if resolveMsg == "resolved" then
          M.keyLightHost = svc:hostname():gsub("%.$", "") -- trim trailing dot
          M.keyLightPort = svc:port()
          log("Found Key Light:", svc:name(), "at", M.keyLightHost .. ":" .. M.keyLightPort)
          b:stop()
        end
      end)
    end
  end)
end

local function keyLightSet(on)
  if not M.keyLightHost then
    log("Key Light not discovered yet")
    return
  end

  local url = "http://" .. M.keyLightHost .. ":" .. M.keyLightPort .. "/elgato/lights"
  local body = hs.json.encode({numberOfLights = 1, lights = {{on = on}}})

  hs.http.asyncPut(url, body, {["Content-Type"] = "application/json"}, function(status, response)
    if status == 200 then
      log("Key Light", on == 1 and "ON" or "OFF")
    else
      log("Key Light error:", status, response)
    end
  end)
end

-- nh secrets are fish environment variables, and Hammerspoon doesn't run
-- under fish, so a fish reads the token for it. Never log a token: it's in
-- every Nanoleaf URL.
local function nanoleafToken(id)
  local out = hs.execute("/opt/homebrew/bin/fish -c 'printf %s $NANOLEAF_" .. id .. "_TOKEN'")
  if out and out ~= "" then return out end
end

local function ipv4(svc)
  for _, address in ipairs(svc:addresses() or {}) do
    if address:match("^%d+%.%d+%.%d+%.%d+$") then return address end
  end
end

-- Nanoleaf discovery via bonjour. The browser keeps running, so a light
-- that comes back at a new address is picked up again.
local function discoverNanoleafs()
  M._nanoleafBrowser = hs.bonjour.new()
  M._nanoleafBrowser:findServices("_nanoleafapi._tcp", function(b, msg, added, service)
    if msg ~= "service" or not added then return end
    service:resolve(5, function(svc, resolveMsg)
      if resolveMsg ~= "resolved" then return end
      local id = (svc:name():match("(%w+)%s*$") or ""):upper()
      local address = ipv4(svc)
      if id == "" or not address then return end
      local light = M.nanoleafs[id] or {}
      light.name, light.address, light.port = svc:name(), address, svc:port()
      light.token = light.token or nanoleafToken(id)
      light.service = svc -- keep it from being garbage collected mid-resolve
      M.nanoleafs[id] = light
      if light.token then
        log("Found Nanoleaf:", light.name, "at", address .. ":" .. light.port)
      else
        log("Found Nanoleaf:", light.name, "but no token; pair it and run: nh secrets add NANOLEAF_" .. id .. "_TOKEN")
      end
    end)
  end)
end

local function nanoleafURL(light, path)
  return "http://" .. light.address .. ":" .. light.port .. "/api/v1/" .. light.token .. path
end

local function nanoleafSet(on)
  local any = false
  for id, light in pairs(M.nanoleafs) do
    if light.token then
      any = true
      local body = hs.json.encode({on = {value = on}})
      hs.http.asyncPut(nanoleafURL(light, "/state"), body, {["Content-Type"] = "application/json"}, function(status)
        if status == 204 or status == 200 then
          log("Nanoleaf", id, on and "ON" or "OFF")
        else
          log("Nanoleaf", id, "error:", status)
        end
      end)
    end
  end
  if not any then log("No Nanoleaf discovered yet") end
end

-- Calls back with true when any Nanoleaf is on, false when none are, and
-- nil when none could be asked.
local function nanoleafAnyOn(callback)
  local pending, anyOn = 0, false
  for _, light in pairs(M.nanoleafs) do
    if light.token then pending = pending + 1 end
  end
  if pending == 0 then return callback(nil) end
  for _, light in pairs(M.nanoleafs) do
    if light.token then
      hs.http.asyncGet(nanoleafURL(light, "/state/on"), nil, function(status, body)
        if status == 200 then
          -- The API docs show {"value": true}, but these lights (NL72K4,
          -- firmware 5.2.59) answer {"on": {"value": true}}. Take either.
          local ok, state = pcall(hs.json.decode, body)
          if ok and state and (state.value or (state.on and state.on.value)) then anyOn = true end
        end
        pending = pending - 1
        if pending == 0 then callback(anyOn) end
      end)
    end
  end
end

function M.on()
  nanoleafSet(true)
  keyLightSet(1)
  M.isOn = true
  log("All lights ON")
end

function M.off()
  nanoleafSet(false)
  keyLightSet(0)
  M.isOn = false
  log("All lights OFF")
end

function M.toggle()
  nanoleafAnyOn(function(anyOn)
    if anyOn ~= nil then M.isOn = anyOn end
    if M.isOn then
      M.off()
      hs.alert("💡 Studio Lights Off")
    else
      M.on()
      hs.alert("💡 Studio Lights On")
    end
  end)
end

function M.init()
  discoverKeyLight()
  discoverNanoleafs()
end

return M
