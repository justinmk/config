#!/usr/bin/env bash
# Claude Code status line: Claude's CWD, model, and context-window usage.
# Stdin is the session JSON: https://code.claude.com/docs/en/statusline

# Fields are joined by \x1f (not tab), so an empty field doesn't shift the others.
IFS=$'\x1f' read -r dir model pct < <(jq -r '[
  (.workspace.current_dir // .cwd // ""),
  (.model.display_name // .model.id // ""),
  (.context_window.used_percentage | if . == null then "" else (floor | tostring) end)
] | join("\u001f")')

dir=${dir/#$HOME/\~}

out="$dir  $model"
if [ -n "$pct" ]; then
  out="$out · $pct% ctx" # Null until the first response and after /compact.
fi
printf '%s' "$out"
