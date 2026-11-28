path_prepend() {
    case ":$PATH:" in
        *":$1:"*) ;;
        *) PATH="$1:$PATH" ;;
    esac
}

# User's executables
[[ -d ~/bin ]] && path_prepend ~/bin

# Executables installed by user
[[ -d ~/.local/bin ]] && path_prepend ~/.local/bin

# Go
export GOBIN=~/.local/bin
[[ -d ~/.local/go/bin ]] && path_prepend ~/.local/go/bin

# Haskell (GHCup)
[[ -f ~/.ghcup/env ]] && . ~/.ghcup/env

# Python3
[[ -d ~/.local/python/bin ]] && path_prepend ~/.local/python/bin

# Graphviz
export GRAPHVIZ_DOT=$(which dot)

# Dropbox
command -v dropbox.py > /dev/null 2>&1 && dropbox.py status | grep -q "Dropbox isn't running\!" && dropbox.py start > /dev/null 2>&1

# Input Method
export GTK_IM_MODULE=fcitx
export QT_IM_MODULE=fcitx
export XMODIFIERS=@im=fcitx


export PATH
