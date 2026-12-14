local screen = require("screen")
local T = {}

function T.row_keeps_plain_text(t)
  local all, plain = screen.row("\27[0mhello \27[1mworld\27[0m\r")
  t.eq(all, "hello world")
  t.eq(plain, "hello world")
end

function T.row_blanks_faint_and_gray(t)
  local all, plain = screen.row("a\27[2mb\27[22mc\27[38;2;153;153;153md\27[39me\27[90mf\27[0mg")
  t.eq(all, "abcdefg")
  t.eq(plain, "a c e g")
end

function T.row_keeps_white_and_black_text(t)
  local _, plain = screen.row("\27[38;2;255;255;255mw\27[38;2;0;0;0mb\27[38;5;15mx")
  t.eq(plain, "wbx")
end

function T.row_turns_cursor_forward_into_spaces(t)
  local all = screen.row("\27[2Cx")
  t.eq(all, "  x")
end

function T.row_skips_osc(t)
  local all = screen.row("a\27]0;title\7b\27]8;;http://x\27\\c")
  t.eq(all, "abc")
end

function T.between_rules_finds_claudes_box(t)
  local rows = screen.between_rules(t.fixture("claude-empty.vt"))
  t.eq(#rows, 1, "rows in the box")
  t.eq(rows[1]:gsub("\194\160", " "):gsub("%s", ""), "", "the gray ❯ is blanked")
end

function T.between_rules_needs_two_rules(t)
  t.eq(screen.between_rules("just text\nmore"), nil)
end

function T.tail_drops_trailing_blank_rows(t)
  local rows = screen.tail("a\nb\nc\n\n  \n", 2)
  t.eq(#rows, 2)
  t.eq(rows[1], "b")
  t.eq(rows[2], "c")
end

return T
