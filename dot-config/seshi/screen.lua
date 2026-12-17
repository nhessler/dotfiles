-- Reading a pane's styled screen (escape sequences kept) for what a person
-- typed. Faint and gray text doesn't count: harnesses draw placeholders,
-- suggestions and their own prompt marks that way.
local M = {}

-- Gray: a truecolor gray in the middle of the range, the 256-color grays,
-- and bright black. Black and white aren't gray; typing can be drawn in either.
local function sgr(params, st)
  local p = {}
  for n in (params .. ";"):gmatch("([^;]*);") do p[#p + 1] = tonumber(n) or 0 end
  local i = 1
  while i <= #p do
    local n = p[i]
    if n == 0 then st.faint, st.gray = false, false
    elseif n == 2 then st.faint = true
    elseif n == 22 then st.faint = false
    elseif n == 38 and p[i + 1] == 2 then
      local r, g, b = p[i + 2] or 0, p[i + 3] or 0, p[i + 4] or 0
      st.gray = r == g and g == b and r >= 64 and r <= 200
      i = i + 4
    elseif n == 38 and p[i + 1] == 5 then
      local c = p[i + 2] or 0
      st.gray = c == 8 or (c >= 232 and c <= 252)
      i = i + 2
    elseif n == 90 then st.gray = true
    elseif n == 39 or (n >= 30 and n <= 37) or (n >= 91 and n <= 97) then st.gray = false
    end
    i = i + 1
  end
end

-- One row: all of its text, and its text with faint and gray characters
-- blanked out.
function M.row(line)
  local all, plain, st = {}, {}, { faint = false, gray = false }
  local i, n = 1, #line
  while i <= n do
    local c = line:sub(i, i)
    if c == "\27" then
      local kind = line:sub(i + 1, i + 1)
      if kind == "[" then
        local j = i + 2
        while j <= n and not line:sub(j, j):match("[@-~]") do j = j + 1 end
        local params, final = line:sub(i + 2, j - 1), line:sub(j, j)
        if final == "m" then sgr(params, st)
        elseif final == "C" then
          local pad = string.rep(" ", tonumber(params) or 1)
          all[#all + 1], plain[#plain + 1] = pad, pad
        end
        i = j + 1
      elseif kind == "]" then
        local e = line:find("\7", i, true) or n
        local st_end = line:find("\27\\", i, true)
        if st_end and st_end < e then e = st_end + 1 end
        i = e + 1
      else
        i = i + 2
      end
    elseif c == "\r" then
      i = i + 1
    else
      local b = c:byte()
      local len = b >= 240 and 4 or b >= 224 and 3 or b >= 192 and 2 or 1
      local ch = line:sub(i, i + len - 1)
      all[#all + 1] = ch
      plain[#plain + 1] = (st.faint or st.gray) and " " or ch
      i = i + len
    end
  end
  return table.concat(all), table.concat(plain)
end

local function is_rule(text)
  local t = text:gsub("^%s+", "")
  return t:sub(1, 6) == "──"
end

-- The rows between the last two horizontal rules, as typed text (faint and
-- gray blanked); nil when there aren't two rules. Claude Code draws its
-- input box that way.
function M.between_rules(vt)
  local rows = {}
  for line in (vt .. "\n"):gmatch("([^\n]*)\n") do
    local all, plain = M.row(line)
    rows[#rows + 1] = { all = all, plain = plain }
  end
  local last, before
  for i = #rows, 1, -1 do
    if is_rule(rows[i].all) then
      if last then before = i; break end
      last = i
    end
  end
  if not before then return nil end
  local out = {}
  for i = before + 1, last - 1 do out[#out + 1] = rows[i].plain end
  return out
end

-- The last n rows of plain text, trailing blank rows left out.
function M.tail(text, n)
  local rows = {}
  for line in (text .. "\n"):gmatch("([^\n]*)\n") do rows[#rows + 1] = (line:gsub("%s+$", "")) end
  while #rows > 0 and rows[#rows] == "" do rows[#rows] = nil end
  local out = {}
  for i = math.max(1, #rows - n + 1), #rows do out[#out + 1] = rows[i] end
  return out
end

return M
