set -gx EDITOR (which vim)

# GO stuff.
set -gx GOPATH ~/go
set -gx GO11MODULE on

# Fix up git paths
set -gx GIT_EXEC_PATH ~/dotfiles/git/

if type -q home-manager
    babelfish < ~/.nix-profile/etc/profile.d/hm-session-vars.sh | source
    any-nix-shell fish --info-right | source
end

if work-machine-p
    source ~/dotfiles/fish/work.fish
end

# if test -e ~/.ssh/id_ed25519
#     ssh-add ~/.ssh/id_ed25519
# end

# Fix locales because locales always suck
set -gx LC_ALL "en_US.UTF-8"
set -gx LANG "en_US.UTF-8"
set -gx LANGUAGE "en_US.UTF-8"

# Aliases
alias k=kubectl
alias exa=eza # Legacy compat for old scripts.

fish_add_path ~/.cargo/bin
fish_add_path ~/dotfiles/scripts
fish_add_path ~/go/bin/
fish_add_path ~/.local/bin
fish_add_path ~/.local/elixir-ls
fish_add_path /opt/homebrew/bin
fish_add_path ~/projects/local-llm-setup/bin

# bun
set --export BUN_INSTALL "$HOME/.bun"
set --export PATH $BUN_INSTALL/bin $PATH
