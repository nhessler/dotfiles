# Wrap `but` (GitButler) to add one subcommand, `but hunk`, which opens a
# `but diff` in hunk:
#
#   but hunk        every uncommitted change
#   but hunk sp     whatever `but diff sp` covers (branch, commit, file ID)
#
# Everything else goes straight to the real `but`.
#
# Why not BUT_PAGER="hunk pager" or a `but alias`: `but diff` prints its own
# boxed layout (not a unified diff) even into a pager, and but's aliases
# can't run shell commands. Its --json output does carry each hunk as real
# unified-diff text, so this adds the per-file headers and feeds the result
# to `hunk patch`. Checked against `git diff` / `git apply` on 2026-10-10.

function but --wraps but --description "GitButler, plus `but hunk [id]` to review a diff in hunk"
    if test "$argv[1]" != hunk
        command but $argv
        return $status
    end

    if not type -q hunk
        echo "but hunk: hunk is not installed" >&2
        return 1
    end

    set -l json (command but diff $argv[2..] --json | string collect)
    or return $status

    if test (printf '%s' $json | jq '.changes | length') -eq 0
        echo "but hunk: no changes"
        return 0
    end

    # GitButler's JSON marks adds and deletes as "modified", so tell them
    # apart by the hunks: an empty old side is a new file, an empty new side
    # a deleted one, and no hunks at all is a binary file.
    printf '%s' $json | jq -r '
      .changes[]
      | .path as $p
      | [.diff.hunks[]?] as $h
      | ($h | length > 0 and all(.oldLines == 0)) as $new
      | ($h | length > 0 and all(.newLines == 0)) as $gone
      | "diff --git a/\($p) b/\($p)",
        (if ($h | length) == 0 then "Binary files a/\($p) and b/\($p) differ"
         elif $new then "new file mode 100644", "--- /dev/null", "+++ b/\($p)"
         elif $gone then "deleted file mode 100644", "--- a/\($p)", "+++ /dev/null"
         else "--- a/\($p)", "+++ b/\($p)"
         end),
        ($h[].diff | rtrimstr("\n")
         | if $new then sub("^@@ -[0-9]+,0 "; "@@ -0,0 ")
           elif $gone then sub(" [+][0-9]+,0 @@"; " +0,0 @@")
           else . end)' | hunk patch
end
