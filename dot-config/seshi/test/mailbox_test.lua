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

function T.all_deletes_old_mail(t)
  local f = fake.new()
  mailbox.put(f, { id = "0001", created = f.time() - 8 * 86400, body = "old" })
  mailbox.put(f, { id = "0002", created = f.time(), body = "new" })
  mailbox.put_reply(f, "0001", { body = "r" })
  local all = mailbox.all(f)
  t.eq(#all, 1)
  t.eq(all[1].id, "0002")
  t.eq(mailbox.get_reply(f, "0001"), nil, "its reply went too")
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
