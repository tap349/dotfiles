require "socket"

#-------------------------------------------------------------------------------
# Taps
#-------------------------------------------------------------------------------

tap 'argoproj/tap', trusted: true
tap 'aws/tap', trusted: true
tap 'gromgit/homebrew-fuse', trusted: true

#-------------------------------------------------------------------------------
# Homebrew
#-------------------------------------------------------------------------------

# After installation:
# - aws configure
brew 'awscli'
brew 'bat'
brew 'bfg'
brew 'fd'
brew 'ffmpeg'
brew 'fzf'
brew 'gh'
brew 'git'
brew 'gpg'
brew 'htop'
brew 'imagemagick'
brew 'jq'
brew 'macvim'
brew 'mas'
brew 'mc'
# Install via curl - Homebrew's binary can be slower and larger:
# curl https://mise.run | sh
#brew 'mise'
brew 'mkvtoolnix'
brew 'mpv'
brew 'ncdu'
brew 'node'
# https://github.com/osxfuse/osxfuse/issues/818#issuecomment-985739918
brew 'gromgit/homebrew-fuse/ntfs-3g-mac'
brew 'p7zip'
brew 'ripgrep'
brew 'ssh-copy-id'
brew 'tokei'
brew 'tree'
brew 'wget'
brew 'yq'
# zsh is the default login shell since Catalina

cask_args appdir: '/Applications'

cask 'emacs-app@nightly'
cask 'flux-app'
cask 'ghostty@tip'
cask 'google-chrome'
cask 'google-drive'
cask 'macfuse'
cask 'microsoft-edge'
cask 'ngrok'
cask 'obsidian'
cask 'steam'
cask 'telegram-desktop'
cask 'todoist-app'
cask 'whatsapp'
cask 'yaak'
cask 'zoom'

#-------------------------------------------------------------------------------
# AI
#-------------------------------------------------------------------------------

cask 'chatgpt'
cask 'claude'
cask 'claude-code'
cask 'codex'

#-------------------------------------------------------------------------------
# LSP
#-------------------------------------------------------------------------------

brew 'gopls'
# Has built-in LSP server (tsc --lsp --stdio)
brew 'typescript'

#-------------------------------------------------------------------------------
# inDrive
#-------------------------------------------------------------------------------

brew 'argocd'
brew 'argoproj/tap/kubectl-argo-rollouts'
brew 'aws/tap/eks-node-viewer'
brew 'helm'
brew 'k9s'
brew 'kubectx'
# For psql
brew 'libpq'
brew 'mysql-client'
brew 'oras'
# https://github.com/inDriver/dev-platform-docs/blob/main/docs/telepresence-setup.md
# Install v2.25.2 via curl - formula doesn't support versions
# Versions v2.26+ return error during connect:
# service 'traffic-manager' does not have TCP port number '8081'
#brew 'telepresenceio/telepresence/telepresence-oss'
brew 'temporal'

cask '1password'
cask 'cloudflare-warp'
cask 'miro'
cask 'openlens'
cask 'orbstack'
cask 'slack'

#-------------------------------------------------------------------------------
# App Store
#-------------------------------------------------------------------------------

# Work laptop has no access to App Store
if Socket.gethostname == "Alexeys-MacBook-Pro.local"
  cask 'transmission'

  mas 'Cloud Mail.Ru', id: 893068358
  mas 'Dashlane – Password Manager', id: 517914548
  mas 'Microsoft Word', id: 462054704
  mas 'RabbitHole – VPN client', id: 6683309629
end
