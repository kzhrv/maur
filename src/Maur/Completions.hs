-- | Shell completion generators (@bash@, @zsh@, @fish@) for @maur@.
--
-- All three shells delegate context-aware subcommand, flag, installed package,
-- tracked package, and multi-forge (official + AUR + Tangled + GitHub) package
-- completions to the fast zero-network @maur __complete@ entrypoint, falling
-- back to native directory\/file completion for local paths.
module Maur.Completions
  ( ShellKind (..)
  , parseShellKind
  , renderCompletions
  ) where

import Data.Text (Text)
import Data.Text qualified as T

data ShellKind = ShellBash | ShellZsh | ShellFish
  deriving (Eq, Show)

parseShellKind :: Text -> Maybe ShellKind
parseShellKind s = case T.toLower (T.strip s) of
  "bash" -> Just ShellBash
  "zsh"  -> Just ShellZsh
  "fish" -> Just ShellFish
  _      -> Nothing

renderCompletions :: ShellKind -> Text
renderCompletions = \case
  ShellBash -> bashComp
  ShellZsh  -> zshComp
  ShellFish -> fishComp

bashComp :: Text
bashComp = T.unlines
  [ "# bash completion for maur"
  , "_maur() {"
  , "  local -a words=()"
  , "  local i w prev_raw=\"\""
  , "  for ((i = 1; i <= COMP_CWORD; i++)); do"
  , "    w=\"${COMP_WORDS[i]}\""
  , "    if [[ \"$w\" == \":\" && ${#words[@]} -gt 0 ]]; then"
  , "      words[-1]=\"${words[-1]}:\""
  , "    elif [[ \"$prev_raw\" == \":\" && ${#words[@]} -gt 0 ]]; then"
  , "      words[-1]=\"${words[-1]}$w\""
  , "    else"
  , "      words+=(\"$w\")"
  , "    fi"
  , "    prev_raw=\"$w\""
  , "  done"
  , "  local cur=\"\""
  , "  if [[ ${#words[@]} -gt 0 ]]; then"
  , "    cur=\"${words[-1]}\""
  , "  else"
  , "    words=(\"\")"
  , "  fi"
  , "  local prev=\"\""
  , "  if [[ ${#words[@]} -ge 2 ]]; then"
  , "    prev=\"${words[-2]}\""
  , "  fi"
  , ""
  , "  # Local filesystem completion for explicit paths or directory-only flags/commands"
  , "  if [[ \"$cur\" == .* || \"$cur\" == /* || \"$cur\" == ~* || \"$prev\" == \"pack\" || \"$prev\" == \"--dir\" || \"$prev\" == \"--sandbox-rx\" || \"$prev\" == \"--sandbox-ro\" ]]; then"
  , "    COMPREPLY=( $(compgen -d -- \"$cur\") )"
  , "    return 0"
  , "  fi"
  , "  if [[ \"$prev\" == \"-U\" || \"$prev\" == \"-Qo\" || \"$prev\" == \"-Qp\" ]]; then"
  , "    COMPREPLY=( $(compgen -f -- \"$cur\") )"
  , "    return 0"
  , "  fi"
  , ""
  , "  local -a raw_replies=()"
  , "  local line"
  , "  while IFS= read -r line; do"
  , "    [[ -n \"$line\" ]] && raw_replies+=(\"$line\")"
  , "  done < <(maur __complete --format=plain -- \"${words[@]}\" 2>/dev/null)"
  , ""
  , "  if [[ ${#raw_replies[@]} -eq 0 ]]; then"
  , "    COMPREPLY=( $(compgen -f -- \"$cur\") )"
  , "    return 0"
  , "  fi"
  , ""
  , "  # Handle bash COMP_WORDBREAKS splitting on ':' (e.g. gh:owner/repo, did:plc:...)"
  , "  if [[ \"$cur\" == *:* ]]; then"
  , "    local colon_prefix=\"${cur%:*}:\""
  , "    COMPREPLY=()"
  , "    for line in \"${raw_replies[@]}\"; do"
  , "      COMPREPLY+=(\"${line#\"$colon_prefix\"}\")"
  , "    done"
  , "  else"
  , "    COMPREPLY=(\"${raw_replies[@]}\")"
  , "  fi"
  , "  return 0"
  , "}"
  , "complete -F _maur maur"
  ]

zshComp :: Text
zshComp = T.unlines
  [ "#compdef maur"
  , ""
  , "_maur() {"
  , "  local cur=\"${words[CURRENT]}\""
  , "  local prev=\"\""
  , "  if (( CURRENT > 2 )); then"
  , "    prev=\"${words[CURRENT-1]}\""
  , "  fi"
  , ""
  , "  if [[ \"$cur\" == .* || \"$cur\" == /* || \"$cur\" == ~* || \"$prev\" == \"pack\" || \"$prev\" == \"--dir\" || \"$prev\" == \"--sandbox-rx\" || \"$prev\" == \"--sandbox-ro\" ]]; then"
  , "    _files -/"
  , "    return 0"
  , "  fi"
  , "  if [[ \"$prev\" == \"-U\" || \"$prev\" == \"-Qo\" || \"$prev\" == \"-Qp\" ]]; then"
  , "    _files"
  , "    return 0"
  , "  fi"
  , ""
  , "  local -a args"
  , "  args=(\"${(@)words[2,CURRENT]}\")"
  , "  local -a replies"
  , "  replies=(\"${(@f)$(maur __complete --format=zsh -- \"${args[@]}\" 2>/dev/null)}\")"
  , "  replies=(${replies:#})"
  , ""
  , "  if (( ${#replies[@]} > 0 )); then"
  , "    _describe -V 'maur' replies"
  , "  else"
  , "    _files"
  , "  fi"
  , "}"
  , ""
  , "_maur \"$@\""
  ]

fishComp :: Text
fishComp = T.unlines
  [ "# fish completion for maur"
  , "function __maur_is_local_path"
  , "  set -l cur (commandline -ct)"
  , "  if string match -qr '^(\\.|/|~)' -- \"$cur\""
  , "    return 0"
  , "  end"
  , "  set -l tokens (commandline -opc)"
  , "  if test (count $tokens) -ge 2"
  , "    switch $tokens[-1]"
  , "      case pack -U -Qo -Qp --dir --sandbox-rx --sandbox-ro"
  , "        return 0"
  , "    end"
  , "  end"
  , "  return 1"
  , "end"
  , ""
  , "function __maur_complete"
  , "  set -l tokens (commandline -opc)"
  , "  if test (count $tokens) -ge 1"
  , "    set -e tokens[1]"
  , "  end"
  , "  set -l cur (commandline -ct)"
  , "  maur __complete --format=fish -- $tokens $cur 2>/dev/null"
  , "end"
  , ""
  , "# Disable default file completion except when completing explicit local paths"
  , "complete -c maur -e"
  , "complete -c maur -n 'not __maur_is_local_path' -f -a '(__maur_complete)'"
  , "complete -c maur -n '__maur_is_local_path' -F"
  ]
