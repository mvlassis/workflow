#! /usr/bin/env bash

BASEDIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

BOLD=$'\e[1m'       # Bold text
YELLOW=$'\e[1;33m'  # Bold yellow color
RESET=$'\e[0m'      # Reset to default terminal color
PROMPT="${YELLOW}[y/n]: ${RESET}"

# If ${AUTOMATE} is true, then return yes, otherwise prompt the user
send_prompt() {
	local prompt_message="$1"
	if [[ "${AUTOMATE}" = "true" ]]; then
		return 0
	else
		read -p "$prompt_message" -n 1 -r; echo
        if [[ "$REPLY" =~ ^[Yy]$ ]]; then
            return 0
        else
            return 1
        fi
	fi
}

# Install all prerequisite packages (requires sudo)
install_prerequisites() {
	if ! [[ $(command -v apt) ]]; then
        echo "apt command not found. Exiting."
        return 1
    fi

	sudo apt update
	if ! command -v pipx &> /dev/null; then
        sudo apt install -y pipx
    fi
	
	while IFS= read -r package
	do
		if dpkg -s "$package" >/dev/null 2>&1; then
            echo "$package is already installed."
        else
            if [[ "$package" = "emacs" || "$package" = "pi-coding-agent" || "$package" = "pyright" || "$package" = "opencode" ]]; then
                sudo snap install "$package" --classic || true
            elif [[ "$package" = "typescript-language-server" ]]; then
                sudo snap install "$package" || true
            elif [[ "$package" = "jupytext" || "$package" = "tox" ]]; then
                pipx install "$package" || true
            else
                sudo apt install -y "$package" 2>/dev/null || true
            fi
        fi
	done < "${BASEDIR}/requirements.txt"
}

# Clone and install ble.sh if it isn't already installed
install_blesh() {
	blesh_folder1="/usr/share/blesh" 
	blesh_folder2="$HOME/.local/share/blesh"
	if [[ ! -d "${blesh_folder1}" && ! -d "${blesh_folder2}" ]]; then
		if send_prompt "ble.sh not detected! Do you want to install ble.sh in $HOME/.local/share/blesh? ${PROMPT}"; then
			echo "Downloading ble.sh..."
			git clone --recursive https://github.com/akinomyoga/ble.sh.git
			cd ble.sh
			make install
			echo "ble.sh successfully installed, cleaning..."
			cd ..
			rm -rf ble.sh
		fi
	else
		echo "ble.sh is already installed! Moving on..."
	fi   
}

install_atuin() {
	atuin_bin1="${HOME}/.atuin/bin"
	atuin_bin2="/usr/bin/atuin/atuin"
	if [[ ! -f "${atuin_bin1}" && ! -d "${atuin_bin2}" ]]; then
		if send_prompt "atuin not detected! Do you want to install atuin in $HOME/.atuin/bin? ${PROMPT}"; then
			curl --proto '=https' --tlsv1.2 -LsSf https://setup.atuin.sh | sh -s -- --non-interactive
			echo "atuin successfully installed!"
		fi
	else
		echo "atuin is already installed! Moving on..."
	fi   

}

# Symlink the bash configuration file
symlink_bash() {
	if send_prompt "Do you want to symlink ${BOLD}.bashrc${RESET}? This may delete your existing .bashrc file ${PROMPT}"; then
		rm -f "${HOME}/.bashrc"
		ln -sv "${BASEDIR}/dotfiles/bashrc" ~/.bashrc
	fi
}

# Symlink the blesh configuration file
symlink_blesh() {
	if send_prompt "Do you want to symlink ${BOLD}.blerc${RESET}? This may delete your existing .blerc file ${PROMPT}"; then
		rm -f "${HOME}/.blerc"
		rm -f "${HOME}/.blerc2"
		ln -sv "${BASEDIR}/dotfiles/blerc" "${HOME}/.blerc"
		ln -sv "${BASEDIR}/dotfiles/blerc2" "${HOME}/.blerc2"
	fi	
}

# Symlink the zsh configuration file
symlink_zsh() {
	if send_prompt "Do you want to symlink ${BOLD}.zshrc${RESET}? This may delete your existing .zshrc file ${PROMPT}"; then
		rm -f "${HOME}/.zshrc"
		ln -sv "${BASEDIR}/dotfiles/zshrc" ~/.zshrc
	fi
}

# Symlink the Emacs configuration file
symlink_emacs() {
	if send_prompt "Do you want to symlink ${BOLD}init.el${RESET} and ${BOLD}early-init.el${RESET}? This may delete your existing files ${PROMPT}"; then
		mkdir -p "${HOME}/.emacs.d"
		# lisp/ modules are found through init.el's real path, no symlink needed
		for file in init.el early-init.el; do
			rm -f "${HOME}/.emacs.d/${file}"
			ln -sv "${BASEDIR}/dotfiles/emacs/${file}" "${HOME}/.emacs.d/${file}"
		done
	fi
}

# Symlink the kitty configuration files
symlink_kitty() {
	if send_prompt "Do you want to symlink ${BOLD}kitty.conf and ssh.conf${RESET}? This may delete your existing kitty configuration files ${PROMPT}"; then
		mkdir -p "${HOME}/.config/kitty"
		for file in kitty.conf ssh.conf; do
			rm -f "${HOME}/.config/kitty/${file}"
			ln -sv "${BASEDIR}/dotfiles/kitty/${file}" "${HOME}/.config/kitty/${file}"
		done
	fi	
}

# Symlink the ghostty configuration file
symlink_ghostty() {
	if send_prompt "Do you want to symlink ${BOLD}config.ghostty${RESET}? This may delete your existing ghostty configuration file ${PROMPT}"; then
		mkdir -p "${HOME}/.config/ghostty"
		rm -f "${HOME}/.config/ghostty/config.ghostty"
		ln -sv "${BASEDIR}/dotfiles/ghostty/config.ghostty" "${HOME}/.config/ghostty/config.ghostty"
	fi
}

# Symlink the hyprland configuration file
symlink_hyprland() {
	if send_prompt "Do you want to symlink ${BOLD}hyprland.lua${RESET}? This may delete your existing hyprland.lua file ${PROMPT}"; then
		rm -f "${HOME}/.config/hypr/hyprland.lua"
		ln -sv "${BASEDIR}/dotfiles/hyprland/"* "${HOME}/.config/hypr/"
	fi

	# Also add all the plugins we use
	hyprpm update
	hyprpm add https://github.com/outfoxxed/hy3
}

# Symlink the Waybar configuration file
symlink_waybar() {
	if send_prompt "Do you want to symlink ${BOLD}Waybar's config${RESET}? This may delete your existing config file ${PROMPT}"; then
		mkdir -p "${HOME}/.config/waybar"
		rm -f "${HOME}/.config/waybar/*"
		ln -sv ${BASEDIR}/dotfiles/waybar/* "${HOME}/.config/waybar/"
	fi	
}

# Symlink the Kanshi configuration file
symlink_kanshi() {
	if send_prompt "Do you want to symlink ${BOLD}kanshi's config${RESET}? This may delete your existing config file ${PROMPT}"; then
		mkdir -p "${HOME}/.config/kanshi"
		rm -f "${HOME}/.config/kanshi/*"
		ln -sv ${BASEDIR}/dotfiles/kanshi/* "${HOME}/.config/kanshi/"
	fi	
}

# Symlink the i3 configuration file
symlink_i3() {
	if send_prompt "Do you want to symlink ${BOLD}i3 config${RESET}? This will delete your existing config file ${PROMPT}"; then
		if [[ ! -d "${HOME}/.config/i3" ]]; then
			mkdir "${HOME}/.config/i3"
		fi
		[[ -e "${HOME}/.config/i3/config" ]] && rm "${HOME}/.config/i3/config"
		ln -sv "${BASEDIR}/i3/config" "${HOME}/.config/i3/config"
		ln -sv "${BASEDIR}/i3/i3format.py" "${HOME}/.config/i3/i3format.py"
		chmod +x "${BASEDIR}/i3/i3format.py"
		cp "${BASEDIR}/i3/i3lock-solarized.sh" "${HOME}/.config/i3/i3lock-solarized.sh"
	fi	
}

# Symlink OpenCode configuration files
symlink_opencode() {
	if send_prompt "Do you want to symlink ${BOLD}OpenCode configuration${RESET}? This may delete your existing configuration files ${PROMPT}"; then
		[[ -d "${HOME}/.config/opencode" ]] || mkdir "${HOME}/.config/opencode"
		rm -f "${HOME}/.config/opencode/AGENTS.md"
		rm -f "${HOME}/.config/opencode/opencode.json"
		rm -f "${HOME}/.config/opencode/tui.json"
		ln -sv "${BASEDIR}/dotfiles/opencode/AGENTS.md" "${HOME}/.config/opencode/AGENTS.md"
		ln -sv "${BASEDIR}/dotfiles/opencode/opencode.json" "${HOME}/.config/opencode/opencode.json"
		ln -sv "${BASEDIR}/dotfiles/opencode/tui.json" "${HOME}/.config/opencode/tui.json"
	fi
}

# Symlink Pi resources, but keep writable settings local.
symlink_pi() {
	if send_prompt "Do you want to install ${BOLD}pi configuration${RESET}? This will overwrite your existing configuration files. ${PROMPT}"; then
		[[ -d "${HOME}/.pi/agent" ]] || mkdir -p "${HOME}/.pi/agent"
		rm -f "${HOME}/.pi/agent/keybindings.json"
		ln -sv "${BASEDIR}/dotfiles/pi/keybindings.json" "${HOME}/.pi/agent/keybindings.json"
		rm -f "${HOME}/.pi/agent/AGENTS.md"
		ln -sv "${BASEDIR}/dotfiles/pi/AGENTS.md" "${HOME}/.pi/agent/AGENTS.md"
		# Copied, not linked: pi rewrites mcp.json when servers are added or changed.
		rm -f "${HOME}/.pi/agent/mcp.json"
		cp "${BASEDIR}/dotfiles/pi/mcp.json" "${HOME}/.pi/agent/mcp.json" || return
		rm -f "${HOME}/.pi/agent/settings.json"
		cp "${BASEDIR}/dotfiles/pi/settings.json" "${HOME}/.pi/agent/settings.json" || return
		[[ -d "${HOME}/.pi/agent/extensions" ]] || mkdir -p "${HOME}/.pi/agent/extensions"
		for ext in "${BASEDIR}"/dotfiles/pi/extensions/*; do
			rm -f "${HOME}/.pi/agent/extensions/$(basename "${ext}")"
			ln -sv "${ext}" "${HOME}/.pi/agent/extensions/$(basename "${ext}")"
		done
	fi
}

# Symlink the polybar configuration file
symlink_polybar() {
	if send_prompt "Do you want to symlink ${BOLD}Polybar's config.ini${RESET}? This may delete your existing config.ini file ${PROMPT}"; then
		if [[ ! -d "${HOME}/.config/polybar" ]]; then
			mkdir "${HOME}/.config/polybar"
		fi	
		ln -sv "${BASEDIR}/dotfiles/polybar/config.ini" "${HOME}/.config/polybar/config.ini"
		cp "${BASEDIR}/dotfiles/polybar/"*.sh "${HOME}/.config/polybar/"
		cp "${BASEDIR}/dotfiles/polybar/rofi-power-menu" "${HOME}/.config/polybar/"		
	fi
}

# Symlink the dunst configuration file
symlink_dunst() {
	if send_prompt "Do you want to symlink ${BOLD}dunstrc${RESET}? This may delete your existing dunstrc file ${PROMPT}"; then
		[[ -d "${HOME}/.config/dunst" ]] || mkdir "${HOME}/.config/dunst"
		rm -f "${HOME}/.config/dunstrc"
		ln -sv "${BASEDIR}/dotfiles/dunstrc" "${HOME}/.config/dunst/dunstrc"
	fi
}

# Symlink the .xprofile file
symlink_xprofile() {
	if send_prompt "Do you want to symlink ${BOLD}.xprofile${RESET}? This may delete your existing .xprofile file ${PROMPT}"; then
		[[ -e "${HOME}/.xprofile" ]] && rm "${HOME}/.xprofile"
		ln -sv "${BASEDIR}/dotfiles/xprofile" "${HOME}/.xprofile"
	fi
}

# Symlink the .Xresources file
symlink_xresources() {
	if send_prompt "Do you want to symlink ${BOLD}.Xresources${RESET}? This may delete your existing .Xresources file ${PROMPT}"; then
		[[ -e "${HOME}/.Xresources" ]] && rm "${HOME}/.Xresources"
		ln -sv "${BASEDIR}/dotfiles/Xresources" "${HOME}/.Xresources"
	fi
}

# Symlink the Firefox userChrome.css into all Firefox profiles
symlink_firefox() {
	if send_prompt "Do you want to symlink ${BOLD}Firefox's userChrome.css${RESET}? This may delete your existing userChrome.css files ${PROMPT}"; then
		# Native and snap installs keep profiles in different places
		local profiles_dir
		for profiles_dir in "${HOME}/.mozilla/firefox" "${HOME}/snap/firefox/common/.mozilla/firefox"; do
			if [[ ! -f "${profiles_dir}/profiles.ini" ]]; then
				echo "No Firefox profiles found in ${profiles_dir}, skipping..."
				continue
			fi
			while IFS='=' read -r _ path; do
				local profile_dir="${profiles_dir}/${path}"
				[[ -d "${profile_dir}" ]] || continue
				mkdir -p "${profile_dir}/chrome"
				rm -f "${profile_dir}/chrome/userChrome.css"
				ln -sv "${BASEDIR}/dotfiles/userChrome.css" "${profile_dir}/chrome/userChrome.css"
				# userChrome.css is ignored unless this pref is enabled
				if ! grep -q "legacyUserProfileCustomizations" "${profile_dir}/user.js" 2>/dev/null; then
					echo 'user_pref("toolkit.legacyUserProfileCustomizations.stylesheets", true);' >> "${profile_dir}/user.js"
				fi
			done < <(grep "^Path=" "${profiles_dir}/profiles.ini")
		done
	fi
}

# Symlink the scripts
symlink_scripts() {
	# Scripts
	# Create directory ~/.bin if it doesn't exit, then place all scripts there
	if [[ ! -d "${HOME}/.bin" ]]; then
		echo "~/.bin directory not found, creating..."
		mkdir "${HOME}/.bin"
	fi
	# Clone and symlink pokecat
	if [[ ! -d "${BASEDIR}/pokecat" ]]; then
		git clone "https://github.com/mvlassis/pokecat.git"
	fi
	if [ ! -L "${HOME}/.bin/pokecat.sh" ]; then
		ln -sv "${BASEDIR}/pokecat/src/pokecat.sh" "${HOME}/.bin/pokecat.sh"
	fi	
	# Move all scripts to ~/.bin
	SCRIPTS="${BASEDIR}/bin/*"
	for file in ${SCRIPTS}
	do
		if [ ! -L "${HOME}/.bin/$(basename ${file})" ]; then
      		ln -sv "${file}" "${HOME}/.bin/$(basename ${file})"
		fi
	done	
}

# Symlink the systemd units
symlink_systemd() {
	if send_prompt "Do you want to symlink the ${BOLD}systemd units${RESET}? ${PROMPT}"; then
		[[ -d "${HOME}/.config" ]] || mkdir "${HOME}/.config"
		[[ -d "${HOME}/.config/systemd" ]] || mkdir "${HOME}/.config/systemd"
		[[ -d "${HOME}/.config/systemd/user" ]] || mkdir "${HOME}/.config/systemd/user"
		SYSTEMD_UNITS="${BASEDIR}/systemd/*"
		for file in ${SYSTEMD_UNITS}
		do
			if [ ! -L "${HOME}/.config/systemd/user/$(basename ${file})" ]; then
      			ln -sv "${file}" "${HOME}/.config/systemd/user/$(basename ${file})"
			fi
		done
		systemctl --user daemon-reload
		# systemctl --user enable --now emacs.service &
	fi
} 

# Starts emacs systemd service starting from the next boot
enable_emacs_service() {
	systemctl --user enable emacs
}

# Install micromamba
install_micromamba() {
	if [[ ! -d "${HOME}/.micromamba" ]]; then
		echo "~/.micromamba directory not found, creating..."
		mkdir "${HOME}/.micromamba"
	fi
}

install_vm_profile() {
	install_prerequisites
	install_blesh
	install_atuin
	symlink_bash
	symlink_blesh
	symlink_emacs
	symlink_opencode
	symlink_pi
	symlink_scripts
	symlink_systemd
	enable_emacs_service
}


install_full_profile() {
	install_prerequisites
	install_blesh
	install_atuin
	symlink_bash
	symlink_blesh
	symlink_zsh
	symlink_opencode
	symlink_pi
	symlink_emacs
	symlink_kitty
	symlink_ghostty
	symlink_hyprland
	symlink_waybar
	symlink_kanshi
	symlink_i3
	symlink_polybar
	symlink_dunst
	symlink_xprofile
	symlink_xresources
	symlink_firefox
	symlink_scripts
	symlink_systemd
	enable_emacs_service
	install_micromamba
}

PROFILE="$1"
AUTOMATE="${AUTOMATE:-false}"
case "$PROFILE" in
    vm)
        AUTOMATE=true
        install_vm_profile
        ;;
	can)
        AUTOMATE=true
        install_vm_profile
		source "canonical/setup.sh"
        ;;
    full)
        AUTOMATE=true
        install_full_profile
        ;;
    fn)
        # Run only the named functions: ./install.sh fn symlink_pi symlink_dunst
        shift
        for func in "$@"; do
            if declare -F "${func}" > /dev/null; then
                echo "Running ${BOLD}${func}${RESET}..."
                "${func}"
            else
                echo "Function '${func}' not found in install.sh." >&2
                exit 1
            fi
        done
        ;;
    *)
        install_full_profile
        ;;
esac
