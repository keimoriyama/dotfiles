#!/usr/bin/env bash

set -euo pipefail

if ! jq -e '
  .superpowers.src.type == "github"
  and .superpowers.src.owner == "obra"
  and (.superpowers.src.rev | test("^[0-9a-f]{40}$"))
' _sources/generated.json >/dev/null; then
  printf 'nvfetcher source for Superpowers is missing or has no revision\n' >&2
  exit 1
fi
if sed -n '/^\[superpowers\]/,/^\[/p' nvfetcher.toml | grep -q '^src.branch'; then
  printf 'Superpowers should track the upstream default HEAD\n' >&2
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

jq -e '
  .enabledPlugins["superpowers@superpowers-dev"] == true
  and .extraKnownMarketplaces["superpowers-dev"].source.source == "directory"
  and .extraKnownMarketplaces["superpowers-dev"].source.path == "~/.local/share/claude-marketplaces/superpowers"
  and ([.hooks.SessionStart[]?.hooks[]?.command] | index("$HOME/.local/share/superpowers/session-start") | not)
' home-manager/claude-code/settings.json >/dev/null

marketplace=$(eval_config 'home.file.".local/share/claude-marketplaces/superpowers".source')
jq -e 'any(.plugins[]; .name == "superpowers")' "$marketplace/.claude-plugin/marketplace.json" >/dev/null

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

# Claude Code は plugin として読むので、superpowers の skill は共有の置き場にだけある。
agents_bundle=$(eval_config 'programs.agent-skills.targetBundlePaths.agents')
claude_bundle=$(eval_config 'programs.agent-skills.targetBundlePaths.claude')
[[ -r "$agents_bundle/brainstorming/SKILL.md" ]]
[[ ! -e "$claude_bundle/brainstorming" ]]

printf 'Superpowers runtime checks passed\n'
