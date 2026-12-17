#!/usr/bin/env bash

set -euo pipefail

if ! git show HEAD:flake.lock | jq -e '
  .nodes.root.inputs.superpowers == "superpowers"
  and (.nodes.superpowers.locked.rev | test("^[0-9a-f]{40}$"))
  and ((.nodes.superpowers.original | has("ref")) | not)
' >/dev/null; then
  printf 'committed Superpowers lock is missing its revision or default-HEAD source\n' >&2
  exit 1
fi

config='homeConfigurations.myHomeConfig.config'
session_start_path='home.file.".local/share/superpowers/session-start"'
session_start_command='$HOME/.local/share/superpowers/session-start'

eval_config() {
  nix eval --no-write-lock-file --raw ".#${config}.$1"
}

session_start_script=$(eval_config "${session_start_path}.text")
[[ $(nix eval --no-write-lock-file ".#${config}.${session_start_path}.executable") == 'true' ]]

jq -e --arg command "$session_start_command" '
  any(.hooks.SessionStart[]?;
    .matcher == "startup|clear|compact"
    and any(.hooks[]?;
      .type == "command" and .command == $command))
' home-manager/claude-code/settings.json >/dev/null

codex_hooks=$(eval_config 'home.file.".codex/hooks.json".text')
jq -e --arg command "$session_start_command" '
  any(.hooks.SessionStart[]?;
    .matcher == "startup|resume|clear|compact|fork"
    and any(.hooks[]?;
      .type == "command"
      and .command == $command
      and .additionalContextLimit == 5000))
' <<<"$codex_hooks" >/dev/null

opencode_plugin=$(eval_config 'xdg.configFile."opencode/plugins/superpowers".source')
[[ -r "$opencode_plugin/index.js" ]]
[[ -r "$opencode_plugin/.opencode/plugins/superpowers.js" ]]

hook_output=$(bash -c "$session_start_script")
jq -e '
  .hookSpecificOutput.hookEventName == "SessionStart"
  and (.hookSpecificOutput.additionalContext | contains("You have superpowers."))
  and (.hookSpecificOutput.additionalContext | contains("using-superpowers"))
  and ((.hookSpecificOutput.additionalContext | contains("Error reading using-superpowers skill")) | not)
' <<<"$hook_output" >/dev/null

if [[ $(nix eval --no-write-lock-file ".#${config}.programs.agent-skills.targets.agents.enable") != 'true' ]]; then
  printf 'agent-skills agents target is not enabled\n' >&2
  exit 1
fi
[[ $(eval_config 'programs.agent-skills.targets.agents.dest') == '$HOME/.agents/skills' ]]
[[ $(eval_config 'programs.agent-skills.targetBundlePaths.agents') == $(eval_config 'programs.agent-skills.targetBundlePaths.claude') ]]

printf 'Superpowers runtime checks passed\n'
