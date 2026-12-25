#! /usr/bin/env bash
# Name:    Install Script
# Author:  Ian Kollipara <ian.kollipara@gmail.com>
# Created: 2026-05-09

# Colors
blue_fg=$(tput setaf 4)
green_fg=$(tput setaf 2)
white_fg=$(tput setaf 7)
black_fg=$(tput setaf 0)
blue_bg=$(tput setab 4)
green_bg=$(tput setab 2)
white_bg=$(tput setab 7)
black_bg=$(tput setab 0)
reset_fg=$(tput setaf 7)
reset_bg=$(tput setab 7)
bold=$(tput bold)

# Vars
log() {
    local msg=$1
    local fg=$2
    local bg=$3

    echo -n $bg$fg
    echo -n $msg
    echo $reset_fg
}

fedora_version=$(rpm -E %fedora)

tput smso; echo "Dotfiles Install"; tput rmso; tput sgr0
log "Stage 1: Updating System" $green_fg

sudo dnf update -y

log "- Downloading Dotfiles" $green_fg
git clone https://github.com/ikollipara/dotfiles $HOME/dotfiles

log "Stage 2: Installing RPMs" $green_fg
log "- Installing RPM Fusion" $blue_fg
sudo dnf config-manager setopt fedora-cisco-openh264.enabled=1
sudo dnf install -y "https://mirrors.rpmfusion.org/free/fedora/rpmfusion-free-release-${fedora_version}.noarch.rpm"
sudo dnf install -y "https://mirrors.rpmfusion.org/nonfree/fedora/rpmfusion-nonfree-release-${fedora_version}.noarch.rpm"

log "- Installing Dropbox" $blue_fg
sudo dnf install -y "https://www.dropbox.com/download?dl=packages/fedora/nautilus-dropbox-2026.01.15-1.fc43.x86_64.rpm"

log "- Enabling Terra Repositories" $blue_fg
sudo dnf install -y --nogpgcheck --repofrompath 'terra,https://repos.fyralabs.com/terra$releasever' terra-release

log "Stage 3: Enabling Coprs" $green_fg
log "- Enabling Mise" $blue_fg
sudo dnf copr enable -y jdxcode/mise
log ""
log "- Enabling Ghostty" $blue_fg
sudo dnf copr enable -y scottames/ghostty
log ""
log "- Enabling VSCode" $blue_fg
sudo rpm --import https://packages.microsoft.com/keys/microsoft.asc &&
echo -e "[code]\nname=Visual Studio Code\nbaseurl=https://packages.microsoft.com/yumrepos/vscode\nenabled=1\nautorefresh=1\ntype=rpm-md\ngpgcheck=1\ngpgkey=https://packages.microsoft.com/keys/microsoft.asc" | sudo tee /etc/yum.repos.d/vscode.repo > /dev/null
log ""
log "- Enabling Docker" $blue_fg
sudo dnf config-manager addrepo --from-repofile https://download.docker.com/linux/fedora/docker-ce.repo
log ""
log "- Enabling Tailscale" $blue_fg
sudo dnf config-manager --add-repo https://pkgs.tailscale.com/stable/fedora/tailscale.repo
log ""
log "- Enabling Sesh" $blue_fg
sudo dnf config-manager addrepo --from-repofile=https://joshmedeski.github.io/sesh/rpm/sesh.repo
 
log "Stage 4: Installing Packages" $green_fg
log "- Installing System Packages" $blue_fg
sudo dnf install --refresh -y fd-find ripgrep tmux fish mise gh ghostty helix gnome-tweaks postgresql zoxide lazygit ffmpeg jq fzf wl-clipboard code docker-ce docker-ce-cli containerd.io docker-buildx-plugin docker-compose-plugin tailscale sesh 
flatpak install flathub
flatpak install md.obsidian.Obsidian
flatpak install dev.diegovsky.Riff

log "- Installing Dev Tools" $blue_bg
mise use -g uv@ fnox@ age@ usage@ mkcert@ node@ npm@ yarn@ dotnet@ aspire@ tinymist@ pypi:pgcli pypi:cookiecutter pypi:gnome-extensions-cli pypi:ruff dotnet:fantomas npm:nx npm:@nestjs/cli npm:@angular/cli 
mise exec -- dotnet new install Avalonia.Templates
mise exec -- dotnet new install "Falco.Template::*"
mise exec -- uv python install 3.14
mise exec -- uv python install 3.15

log "- Installing Helium" $blue_bg
wget -o $HOME/.local/bin/helium "https://github.com/imputnet/helium-linux/releases/download/0.23.4.1/helium-0.23.4.1-arm64.AppImage"
chmod +x $HOME/.local/bin/helium
ln -sfn $HOME/dotfiles/applications/helium.desktop $HOME/.local/share/applications/helium.desktop
ln -sfn $HOME/dotfiles/.icons $HOME/.icons

log "- Setting up Dropbox" $blue_fg
log "-- Please start and finish the dropbox app" $blue_fg
read

log "- Setting up Dropbox as Desktop" $blue_fg
rm -rf $HOME/Documents $HOME/Pictures $HOME/Projects $HOME/Music $HOME/Videos
ln -sfn $HOME/Dropbox/Documents $HOME/Documents
ln -sfn $HOME/Dropbox/Pictures $HOME/Pictures
ln -sfn $HOME/Dropbox/Projects $HOME/Projects
ln -sfn $HOME/Dropbox/Music $HOME/Music
ln -sfn $HOME/Dropbox/Videos $HOME/Videos

log "Stage 5: Configuring System" $green_fg
log "- Setting up dev services" $blue_fg
gh auth login
ln -sfn $HOME/dotfiles/helix $HOME/.config/helix
ln -sfn $HOME/dotfiles/tmux $HOME/.config/tmux
ln -sfn $HOME/dotfiles/ghostty $HOME/.config/ghostty
git clone https://github.com/tmux-plugins/tpm $HOME/.config/tmux/plugins/tpm
sudo chsh -s /usr/bin/fish $USER
ln -sfn $HOME/dotfiles/config.fish $HOME/.config/fish/config.fish
./vscode/install-extensions.sh
ln -sfn $HOME/dotfiles/vscode/keybindings.json $HOME/.config/Code/User/keybindings.json
ln -snf $HOME/dotfiles/vscode/settings.json $HOME/.config/Code/User/settings.json
sudo systemctl enable --now docker
sudo usermod -aG docker $USER
sudo systemctl enable --now tailscaled
sudo tailscale up

log "- Setting system wallpaper" $blue_fg
gsettings set org.gnome.desktop.background picture-uri "file:///home/ian/Dropbox/Pictures/Wallpapers/Hudson River Valley.jpg"
gsettings set org.gnome.desktop.background picture-uri-dark "file:///home/ian/Dropbox/Pictures/Wallpapers/Hudson River Valley.jpg"

log "- Setting up keybinds" $blue_fg
gsettings set org.gnome.settings-daemon.plugins.media-keys custom-keybindings "['/org/gnome/settings-daemon/plugins/media-keys/custom-keybindings/custom0/']"
gsettings set org.gnome.settings-daemon.plugins.media-keys.custom-keybinding:/org/gnome/settings-daemon/plugins/media-keys/custom-keybindings/custom0/ name "Open Terminal"
gsettings set org.gnome.settings-daemon.plugins.media-keys.custom-keybinding:/org/gnome/settings-daemon/plugins/media-keys/custom-keybindings/custom0/ command "ghostty"
gsettings set org.gnome.settings-daemon.plugins.media-keys.custom-keybinding:/org/gnome/settings-daemon/plugins/media-keys/custom-keybindings/custom0/ binding "<Super>Return"

gsettings set org.gnome.settings-daemon.plugins.media-keys control-center "['<Super>i']"
gsettings set org.gnome.settings-daemon.plugins.media-keys home "['<Super>e']"
gsettings set org.gnome.desktop.input-sources xkb-options "['ctrl:nocaps']"

log "- Setting Favorite" $blue_fg
gsettings set org.gnome.shell favorite-apps"['helium.desktop', 'com.mitchellh.ghostty.desktop', 'org.gnome.Calendar.desktop']"

log "- Installing Fonts" $blue_fg
curl -fsSL "https://github.com/ryanoasis/nerd-fonts/releases/download/v3.5.1/CascadiaCode.zip" | unzip -q -d "$HOME/.local/share/fonts"
curl -fsSL "https://github.com/ryanoasis/nerd-fonts/releases/download/v3.5.1/FiraCode.zip" | unzip -q -d "$HOME/.local/share/fonts"
fc-cache -fv

