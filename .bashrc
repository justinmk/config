# Darwin/Debian/Cygwin/MSYS have different behavior:
#   - Darwin (and MacVim) runs a login shell every time (sources .bash_profile)
#   - MSYSGIT sources .bashrc _then_ .bash_profile (wtf?)
#   - Cygwin runs a login shell every time (sources .bash_profile)
#   - Debian/Ubuntu sources .bash_profile on login; thereafter only .bashrc
#   - GFW/MSYS2: .bash_profile > .profile > .bashrc

# Environment variables (non-bash-specific)
# =============================================================================

# TODO: Nice for performance/explicitness, but doesn't play well with fugitive.
#export GIT_CEILING_DIRECTORIES=~

# If the env (e.g. containers) has no webbrowser, make `gh … --web` just print the URL.
if [ "$(uname)" != Darwin ] && ! command -v xdg-open >/dev/null; then
  export GH_BROWSER=echo
fi

# do not continue if we are not in a bash shell
[ -z "$BASH_VERSION" ] && return
# do not continue if we are not running interactively
[ -z "$PS1" ] && return

GPG_TTY=$(tty)
export GPG_TTY

# Non-default history file, to avoid accidental truncation.
[ -f "$HOME/.bash_history_x" ] || { [ -f "$HOME/.bash_history" ] && cp "$HOME/.bash_history" "$HOME/.bash_history_x" ; }
HISTFILE="$HOME/.bash_history_x"
HISTCONTROL=erasedups:ignoreboth
HISTSIZE=99999
HISTFILESIZE=99999
HISTIGNORE='exit:cd:ls:bg:fg:history:f:fd'
HISTTIMEFORMAT='%F %T '
# append to the history file, don't overwrite it
shopt -s histappend
# Before each command:
# - announce current directory (OSC 7)
# - mark start of prompt (OSC 133)
# - set term title to [SSH]$_MY_TITLE or [SSH]cwd
# - append to history file
function print_osc7() {
  printf '\033]7;file://%s%s\033\\' "$HOSTNAME" "$PWD"
}
PROMPT_COMMAND='print_osc7; printf "\033]0;${SSH_TTY:+SSH }${_MY_TITLE:-${PWD##*/}}\007" ; history -a'
# truncate long paths to ".../foo/bar/baz"
PROMPT_DIRTRIM=4

# update $LINES and $COLUMNS after each command.
shopt -s checkwinsize
# (bash 4+) enable recursive glob for grep, rsync, ls, ...
shopt -s globstar &> /dev/null

# Display matches for ambiguous patterns at first tab press
bind "set show-all-if-ambiguous on"

SSHAGENT=/usr/bin/ssh-agent
if [ -z "$SSH_AUTH_SOCK" -a -x "$SSHAGENT" ]; then
  eval $($SSHAGENT -s)
  trap "kill $SSH_AGENT_PID" 0
fi

path_prepend() {
  [ -z "$1" ] && { echo 'path_prepend: missing/empty arg' ; exit 1 ; }
  # Remove existing match, if any.
  local path=''$(echo $PATH | sed 's:\:'$1'$::' | sed 's:\:'$1'\::\::' | sed 's:^'$1'\:::')
  PATH="${1}:${path}"
}

# Add these dirs to $PATH.
path_prepend "${HOME}/bin"
# For uv/pip
path_prepend "${HOME}/.local/bin"
path_prepend "/opt/homebrew/bin"
path_prepend "/opt/homebrew/opt/curl/bin"
path_prepend "/opt/homebrew/opt/llvm/bin"
# path_prepend "${HOME}/dasht/bin"
# path_prepend "${HOME}/ctags/"

if [ -f /opt/homebrew/bin/brew ]; then
  eval "$(/opt/homebrew/bin/brew shellenv)"
elif [ -f /home/linuxbrew/.linuxbrew/bin/brew ]; then
  eval "$(/home/linuxbrew/.linuxbrew/bin/brew shellenv)"
fi

# Add these dirs to $MANPATH.
[ -d "${HOME}/dasht/man" ] && MANPATH="${HOME}/dasht/man:$MANPATH"

# bash completion (also provides __git_ps1 on some systems). Slow as dirt.
# `brew --prefix` is also slow, avoid it.
# brew install bash-completion@2
# https://github.com/homebrew/brew/blob/89b8619153ce7f523fcf4d1bb5fa4b3a375c22a4/docs/Shell-Completion.md
if [ -r '/opt/homebrew/etc/profile.d/bash_completion.sh' ]; then
  # homebrew uses /opt/homebrew for ARM packages. https://apple.stackexchange.com/a/410829/36305
  . '/opt/homebrew/etc/profile.d/bash_completion.sh'

  # Requires "brew install git":
  . /opt/homebrew/etc/bash_completion.d/git-completion.bash
  # Requires "brew install node":
  . /opt/homebrew/etc/bash_completion.d/npm
elif [ -r '/usr/local/etc/profile.d/bash_completion.sh' ]; then
  # homebrew uses /usr/local for Intel packages. https://apple.stackexchange.com/a/410829/36305
  . '/usr/local/etc/profile.d/bash_completion.sh'
elif [ -r '/home/linuxbrew/.linuxbrew/etc/profile.d/bash_completion.sh' ]; then
   . '/home/linuxbrew/.linuxbrew/etc/profile.d/bash_completion.sh'
elif [ -d '/usr/local/etc/bash_completion.d' ]; then
  for f in '/usr/local/etc/bash_completion.d/'*; do
    [ -r "$f" ] && source "$f"
  done
elif [ -f /etc/bash_completion ] && ! shopt -oq posix; then
  . /etc/bash_completion
fi

PS1='$([ "$?" = 0 ] || printf "\[\e[1;31m\]")$(date +%m%d.%H%M)\[\e[0m\] \u@\h \w\[\e[0m\]
\[\e]133;A\007\]\$ '
[ -z "$SSH_TTY" ] || PS1='\[\e[0;30m\]\[\e[47m\]SSH\[\e[0m\] '$PS1

if [ -x /usr/bin/dircolors ]; then
    test -r ~/.dircolors && eval "$(dircolors -b ~/.dircolors)" || eval "$(dircolors -b)"
fi

alias ls='ls -C --color=auto'

# change to parent directory matching partial string, eg:
# in directory /home/foo/bar/baz, 'bd f' changes to /home/foo
bd_() {
  local old_dir=`pwd`
  local new_dir=`echo $old_dir | sed 's|\(.*/'$1'[^/]*/\).*|\1|'`
  index=`echo $new_dir | awk '{ print index($1,"/'$1'"); }'`
  if [ $index -eq 0 ] ; then
    echo "No such occurrence."
  else
    echo $new_dir
    cd "$new_dir"
  fi
}

# Some old systems (msysgit) do not support grep --color.
if grep --color "a" <<< "a" &> /dev/null ; then
    alias grep='grep --color=auto'
fi

#MacOS
# http://stackoverflow.com/q/394230/152142
#   also: $OSTYPE
if [ "$(uname)" = Darwin ] ; then
    ulimit -n 4096

    export LSCOLORS=GxFxCxDxBxegedabagaced
    #BSD-style aliases
    alias ls='ls -GC'

    if ! [ '0' = "$(defaults read -g ApplePressAndHoldEnabled)" ] ; then
      printf '\n%s\n\n' 'bashrc: initialize macOS defaults'
      # Display ASCII control characters using caret notation in standard text views
      # Try e.g. `cd /tmp; unidecode "\x{0000}" > cc.txt; open -e cc.txt`
      defaults write -g NSTextShowsControlCharacters -bool true
      defaults write com.apple.finder DisableAllAnimations -bool true
      # Display full POSIX path as Finder window title
      defaults write com.apple.finder _FXShowPosixPathInTitle -bool true
      # Avoid creating .DS_Store files on network volumes
      defaults write com.apple.desktopservices DSDontWriteNetworkStores -bool true
      # Set key-repeat rate. But not too high: on macOS 10.13 KeyRepeat=0 is insane.
      defaults write -g ApplePressAndHoldEnabled -bool false
      defaults write -g KeyRepeat -int 2
      defaults write -g InitialKeyRepeat -int 15

      defaults write com.apple.dock orientation -string left  # Set Dock position (left, bottom, right)
      defaults write com.apple.dock tilesize -int 48          # Set Dock size (range 16-128)
      defaults write com.apple.dock autohide -bool true       # Enable auto-hide
      killall Dock # Restart the Dock to apply changes
    fi
fi

# Bootstrap a new macOS. Idempotent, safe to re-run.
macos_bootstrap() {
  command -v brew >/dev/null || {
    echo 'bootstrap: install Homebrew first (https://brew.sh), then re-run.' >&2
    return 1
  }

  local pkg
  for pkg in \
    openssh \
    age \
    age-plugin-yubikey \
    bash-completion@2 \
    git \
    node \
    curl \
    llvm \
    ;
  do
    brew list "$pkg" &>/dev/null || brew install "$pkg"
  done
}

# Bootstraps a Debian/Ubuntu host (see also `push_config`). Idempotent, safe to re-run.
linux_bootstrap() (
  set -euo pipefail
  if ! command -v apt-get >/dev/null; then
    echo 'linux_bootstrap: no apt-get' >&2
    exit 1
  fi

  echo 'linux_bootstrap: packages'
  local pkg missing=
  for pkg in \
    bash-completion \
    build-essential \
    ca-certificates \
    cmake \
    curl \
    fzf \
    gettext \
    git \
    gnupg \
    htop \
    jq \
    ninja-build \
    ;
  do
    dpkg -s "$pkg" &>/dev/null || missing="$missing $pkg"
  done
  if [ -n "$missing" ]; then
    sudo apt-get update -qq
    # shellcheck disable=SC2086
    sudo DEBIAN_FRONTEND=noninteractive apt-get install -y -qq $missing
  fi

  # Distrust eMudhra (emSign) root CAs.
  if grep -q '^mozilla/emSign_' /etc/ca-certificates.conf; then
    echo 'linux_bootstrap: distrusting emSign CAs'
    sudo sed -i -E 's|^(mozilla/emSign_)|!\1|' /etc/ca-certificates.conf
    sudo update-ca-certificates
  fi

  # Installs package $1 from apt repo $4. Trusts only the key with fingerprint $3, from URL $2.
  apt_install_from() {
    echo "linux_bootstrap: $1"
    if dpkg -s "$1" &>/dev/null; then
      return
    fi
    local keyring="/etc/apt/keyrings/$1.gpg" tmp host=${4#https://}
    tmp=$(mktemp -d)
    curl -fsSL "$2" | gpg --homedir "$tmp" --quiet --import
    sudo install -d -m 0755 /etc/apt/keyrings
    gpg --homedir "$tmp" --export "$3" | sudo tee "$keyring" >/dev/null
    rm -r "$tmp"
    if [ ! -s "$keyring" ]; then
      sudo rm "$keyring"
      echo "linux_bootstrap: key $3 not found in $2" >&2
      exit 1
    fi
    echo "deb [signed-by=$keyring] $4" | sudo tee "/etc/apt/sources.list.d/$1.list" >/dev/null
    # Only from $4, also if another repo has a (newer, or unrelated) package $1.
    printf 'Package: %s\nPin: origin %s\nPin-Priority: 1001\n' "$1" "${host%%/*}" \
      | sudo tee "/etc/apt/preferences.d/$1" >/dev/null
    sudo apt-get update -qq
    sudo DEBIAN_FRONTEND=noninteractive apt-get install -y -qq "$1"
  }

  # https://github.com/cli/cli/blob/trunk/docs/install_linux.md
  apt_install_from gh https://cli.github.com/packages/githubcli-archive-keyring.gpg \
    7F38BBB59D064DBCB3D84D725612B36462313325 'https://cli.github.com/packages stable main'
  # https://www.superlogical.com/rex/docs/linux/installation (not Debian's unrelated `rex`).
  apt_install_from rex https://pkgs.superlogical.com/rex/keys/rex.asc \
    E28636AC71905C6DDE40C1EDFAA6B80F641307A7 'https://pkgs.superlogical.com/rex/apt stable main'
)

# Pushes local config to ssh host $1, then runs `linux_bootstrap` there. Safe to re-run. Overwrites
# the host's dotfiles (~/.git) and ~/.gitconfig.local. One-way: never fetches from the host.
push_config() (
  set -euo pipefail
  if [ $# -ne 1 ]; then
    echo 'usage: push_config {host}' >&2
    exit 2
  fi
  local host=$1 ti

  echo 'push_config: dotfiles'
  # Dotfiles repo in the host's home, with the remotes of ~/.git.
  # shellcheck disable=SC2046
  ssh "$host" sh -s -- $(git -C ~ remote -v | awk '$3 == "(fetch)" { print $1, $2 }') <<'EOF'
    set -eu
    git init --quiet
    while [ $# -ge 2 ]; do
      git remote add "$1" "$2" 2>/dev/null || git remote set-url "$1" "$2"
      shift 2
    done
EOF
  git -C ~ push --quiet --force "$host:." HEAD:refs/host/master
  ssh "$host" 'set -e
    git checkout --quiet --force -B master refs/host/master
    git update-ref -d refs/host/master
    # First fetch of origin: set the upstream of master.
    git rev-parse --verify --quiet origin/master >/dev/null \
      || { git fetch --quiet origin && git branch --quiet --set-upstream-to origin/master; }'

  echo 'push_config: ~/.gitconfig.local'
  ssh "$host" 'cat > ~/.gitconfig.local' < ~/.gitconfig.local

  # Ghostty sets $TERMINFO in its shells. Else falls back to the app bundle.
  if ti=$(TERMINFO=${TERMINFO:-/Applications/Ghostty.app/Contents/Resources/terminfo} \
      infocmp -x xterm-ghostty 2>/dev/null); then
    echo 'push_config: xterm-ghostty terminfo'
    printf '%s\n' "$ti" | ssh "$host" tic -x -
  fi

  # -t: sudo may ask for a password. -i: ~/.bashrc defines `linux_bootstrap` only if interactive.
  ssh -t "$host" bash -ic linux_bootstrap
)

ghpr() {
  local sed_cmd=$( [ "$(uname)" = Darwin ] && echo 'sed -E' || echo 'sed -r' )
  local PR=${1}
  local REPO_SLUG="$(git config --get remote.origin.url \
    | sed 's/^.*github.com[\/:]\(.*\)\.git/\1/')"
  local req_url="https://api.github.com/repos/${REPO_SLUG}/pulls/${PR}"
  local PR_TITLE="$(curl -Ss "$req_url" \
    | grep '"title"' \
    | $sed_cmd 's/.*(\[(RFC|RDY)\]) *(.*)../\3/')"
  #                                         ^ Trailing ", in JSON response.

  [ -z "$PR_TITLE" ] && { printf "error. request: $req_url\n       response: $(curl -Ss $req_url)\n"; return 1; }

  git checkout origin/master \
    && git merge --no-commit --no-ff -m "Merge #${PR} '${PR_TITLE}'" refs/pull/origin/${PR}
}

ghco() {
  git checkout refs/pull/origin/${1}
}

# Run a command for "each git repo" at the same level as the topmost git repo
# found in the current tree.
giteach() {
  local maxdepth=4
  local marker=".git"

  # Find topmost .git directory, breadth-first.
  local topmost_repo=""
  local depth=0
  while depth=$((depth + 1)) ; [ $depth -lt $maxdepth ]; do
    local git_dirs=$(find . -maxdepth $depth -name "$marker" -type d 2>/dev/null | head -1)
    if [ -n "$git_dirs" ]; then
      topmost_repo="$(dirname "$git_dirs")"
      break
    fi
  done

  if [ -z "$topmost_repo" ]; then
    echo "No \"$marker\" repositories found within depth $maxdepth" >&2
    return 1
  fi

  # Run command in each subdir at level.
  for repo in $(find . -maxdepth $depth -name ".git" -type d -exec dirname {} +); do
    (
      cd "$repo" || exit
      echo ""
      echo "Repository: $repo"
      "$@"
    )
  done
}

p() {
  (
    if [ "$(uname)" = Darwin ] ; then
      ps -e -r "$@" -o state,pid,start,%cpu,rss,vsz,command
    else
      ps -e -r "$@" -o state,pidns,pid,start,%cpu,rss,vsz,command
    fi
  ) | grep -v ' grep '
}

_Z_DATA="$HOME/.config/z/z"
. ~/bin/z.sh

[ -f ~/.bashrc.local ] && source ~/.bashrc.local || true

