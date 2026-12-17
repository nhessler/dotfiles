local mailbox = require("mailbox")
local fake = require("fake")
local T = {}

function T.clean_strips_controls_and_invisibles(t)
  local s = mailbox.clean("a\27[31mb\r\nc\tz\0\226\128\139d\226\128\174e\239\187\191f\194\133g")
  t.eq(s, "a[31mb\nc\tzdefg")
end

function T.fence_bars_every_line(t)
  t.eq(mailbox.fence("one\ntwo"), "│ one\n│ two")
  t.eq(mailbox.fence("one\n"), "│ one")
end

function T.encode_and_decode_round_trip(t)
  local msg = { id = "7f3a", kind = "ask", created = 5, from = "block:x", from_title = "a\nb",
    body = "line one\n\nline three" }
  local back = mailbox.decode(mailbox.encode(msg))
  t.eq(back.id, "7f3a")
  t.eq(back.created, 5)
  t.eq(back.from_title, "a b", "a header value stays on one line")
  t.eq(back.body, "line one\n\nline three")
end

function T.ids_are_four_hex_digits_and_unused(t)
  local f = fake.new()
  f.rand = { 0x7f3b, 0x7f3b, 0x10 }
  local id = mailbox.new_id(f)
  t.eq(id, "7f3a")
  mailbox.put(f, { id = id, created = f.time(), body = "x" })
  t.eq(mailbox.new_id(f), "000f", "skips one in use")
end

function T.get_rejects_odd_ids(t)
  t.eq(mailbox.get(fake.new(), "../etc"), nil)
end

-- Mail id, sent days ago, viewed viewed days ago (nil: never).
local function old(f, id, days, viewed)
  mailbox.put(f, { id = id, created = f.time() - days * 86400, body = "q" })
  if viewed then f.files["/state/seshi/mail/" .. id .. ".seen"] = tostring(f.time() - viewed * 86400) end
end

local function ids(f)
  local out = {}
  for _, m in ipairs(mailbox.all(f)) do out[#out + 1] = m.id end
  return table.concat(out, " ")
end

function T.sweep_deletes_only_mail_viewed_over_a_week_ago(t)
  local f = fake.new()
  old(f, "0001", 9, 8)
  old(f, "0002", 30)        -- never viewed: kept
  old(f, "0003", 9, 1)
  mailbox.put_reply(f, "0001", { body = "r" })
  t.eq(ids(f), "0002 0003")
  t.eq(mailbox.get_reply(f, "0001"), nil, "its reply went too")
  t.eq(mailbox.seen_at(f, "0001"), nil, "and its viewing")
end

function T.sweep_runs_once_a_day(t)
  local f = fake.new()
  mailbox.all(f)
  old(f, "0001", 9, 8)
  t.eq(ids(f), "0001", "swept already today")
  f.now = f.now + 86400
  t.eq(ids(f), "", "the next day's sweep")
end

function T.sweep_clears_locks_left_behind(t)
  local f = fake.new()
  mailbox.lock(f, "block:x-123456")
  mailbox.lock(f, "block:y-654321")
  f.now = f.now + 61
  mailbox.lock(f, "block:y-654321")  -- taken over: fresh again
  mailbox.all(f)
  t.eq(f.dirs["/state/seshi/lock-123456"], nil, "the stale one is gone")
  t.eq(f.files["/state/seshi/lock-123456.at"], nil)
  t.ok(f.dirs["/state/seshi/lock-654321"], "a fresh one stays")
end

function T.seen_keeps_the_first_viewing(t)
  local f = fake.new()
  mailbox.mark_seen(f, "0001")
  local first = mailbox.seen_at(f, "0001")
  f.now = f.now + 100
  mailbox.mark_seen(f, "0001")
  t.eq(mailbox.seen_at(f, "0001"), first)
end

function T.waiting_follows_the_heartbeat(t)
  local f = fake.new()
  mailbox.beat(f, "0001")
  t.ok(mailbox.waiting(f, "0001"))
  f.now = f.now + 11
  t.ok(not mailbox.waiting(f, "0001"), "stale after 10s")
end

function T.lock_is_exclusive_until_stale(t)
  local f = fake.new()
  t.ok(mailbox.lock(f, "block:x-123456"))
  t.ok(not mailbox.lock(f, "block:x-123456"), "held")
  f.now = f.now + 61
  t.ok(mailbox.lock(f, "block:x-123456"), "taken over when stale")
  mailbox.unlock(f, "block:x-123456")
  t.ok(mailbox.lock(f, "block:x-123456"), "free after unlock")
end

return T
