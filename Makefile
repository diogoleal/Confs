DIR_CONF := $(HOME)/Workspace/Confs
BIN := $(HOME)/bin
LIB := $(HOME)/lib
LITE_XL_PLUGINS_REV := 6e4aa640d679decd67d2c0b677ede52ef70a7bf9
LITE_XL_LANGS := make sh yaml toml json go rust ini env diff kdl tex bib pkgbuild ssh_config ts
LITE_XL_EXTRAS := bracketmatch autoinsert selectionhighlight minimap
# Plugins that live in their own repos: <url> <commit> <path under ~/.config/lite-xl>
LITE_XL_GIT := \
	https://github.com/lite-xl/lite-xl-lsp,122e3f09dbf811fe94618fe5d048950103a19612,plugins/lsp \
	https://github.com/lite-xl/lite-xl-widgets,61789bdc87d52ba7838927af9aa2671efdcea185,libraries/widget \
	https://github.com/vincens2005/lite-xl-gitdiff-highlight,f0e02b6a7299acbeb4a5f137b26830a6cca96cc8,plugins/gitdiff_highlight

all: setup arch fish kubectl k3s emacs latex kitty zellij virt newsboat lite-xl
pacman: all

.PHONY: all setup fish flatpak kubectl k3s go emacs latex kitty zellij virt krew-install pacman ubuntu fedora arch clean borgmatic borgmatic-passphrase newsboat lite-xl

krew-install:
	@set -x; \
	TMP_DIR=$$(mktemp -d); \
	cd $$TMP_DIR && \
	OS=$$(uname | tr '[:upper:]' '[:lower:]') && \
	ARCH=$$(uname -m | sed -e 's/x86_64/amd64/' \
	                        -e 's/\(arm\)\(64\)\?.*/\1\2/' \
	                        -e 's/aarch64$$/arm64/') && \
	KREW="krew-$${OS}_$${ARCH}" && \
	curl -fsSLO "https://github.com/kubernetes-sigs/krew/releases/latest/download/$${KREW}.tar.gz" && \
	tar zxvf "$${KREW}.tar.gz" && \
	./"$${KREW}" install krew

rpm: setup fedora fish flatpak kubectl go emacs kitty
apt: setup ubuntu fish flatpak kubectl go emacs kitty

arch:
	sudo pacman -Syu --needed --noconfirm ttf-cascadia-code-nerd fish \
		kitty direnv fzf btop bat duf ripgrep pyenv \
		yt-dlp niri vivaldi vorta mupdf autossh \
		virt-manager nerdctl rootlesskit packagekit \
		jami-qt discord telegram-desktop fluxcd aws-cli-v2 zellij \
		cups cups-pk-helper kimageformats ddcutil \
		i2c-tools qt6ct qt5ct kustomize nodejs kubectx obsidian newsboat chafa

	yay -S --noconfirm --answerclean \
		xfe cockatrice dsearch-bin

	sudo systemctl enable --now bluetooth

	sudo mkdir -p /etc/pacman.d/hooks && \
		sudo ln -sf $(DIR_CONF)/etc/pacman.d/hooks/clean-cache.hook /etc/pacman.d/hooks/clean-cache.hook
	sudo sed -i 's/^#\?CleanMethod = .*/CleanMethod = KeepCurrent/' /etc/pacman.conf

setup:
	mkdir -p $(BIN) $(LIB) $(HOME)/Workspace
	ln -sf $(DIR_CONF)/.gitconfig $(HOME)/.gitconfig

ubuntu:
	sudo apt remove -y firefox rhythmbox
	sudo apt update && sudo apt upgrade -y
	sudo apt install -y direnv fzf fish ansible curl gnupg \
		bat duf procs ripgrep fd-find btop yt-dlp kitty \
	emacs libtool cmake clang-tools nodejs npm fonts-firacode
	sudo apt install -y flatpak gnome-software-plugin-flatpak
	sudo flatpak remote-add --if-not-exists flathub https://dl.flathub.org/repo/flathub.flatpakrepo

fedora:
	sudo dnf remove -y firefox rhythmbox
	sudo dnf upgrade -y --refresh
	sudo dnf install -y direnv fzf fish ansible opentofu bat duf procs ripgrep \
		fd-find btop yt-dlp+default kitty
	sudo dnf install -y emacs libtool cmake clang-tools-extra nodejs npm fira-code-fonts
	sudo dnf install -y https://cdn.filen.io/@filen/desktop/release/latest/Filen_linux_x86_64.rpm

fish:
	mkdir -p ~/.config/fish/{functions,completions}
	curl -sL https://raw.githubusercontent.com/jorgebucaran/fisher/main/functions/fisher.fish | source && fisher install jorgebucaran/fisher
	ln -sf $(DIR_CONF)/.config/fish/functions/alias.fish ~/.config/fish/functions/alias.fish
	ln -sf $(DIR_CONF)/.config/fish/config.fish ~/.config/fish/config.fish
	ln -sf $(DIR_CONF)/.config/fish/k9s.fish ~/.config/fish/completions/k9s.fish
	sudo chsh -s /usr/bin/fish $$(whoami)

flatpak:
	flatpak remote-add --if-not-exists flathub https://dl.flathub.org/repo/flathub.flatpakrepo
	flatpak install flathub -y io.ente.auth \
	                            dev.geopjr.Tuba \
	                            org.onlyoffice.desktopeditors \
	                            org.gnome.World.PikaBackup \
	                            net.jami.Jami

kubectl:
	curl -LO https://dl.k8s.io/release/v1.32.0/bin/linux/amd64/kubectl
	install -m 755 kubectl $(BIN)/kubectl
	rm -f kubectl

k3s:
	# No boot start (start/stop by hand), no kubectl symlink (keeps /usr/bin/kubectl), no traefik.
	curl -sfL https://get.k3s.io | \
		INSTALL_K3S_SKIP_ENABLE=true INSTALL_K3S_SYMLINK=skip \
		sh -s - --disable traefik
	# Pod and service networks, otherwise ufw drops in-cluster traffic.
	if command -v ufw >/dev/null; then \
		sudo ufw allow 6443/tcp && \
		sudo ufw allow from 10.42.0.0/16 to any && \
		sudo ufw allow from 10.43.0.0/16 to any; \
	fi
	sudo systemctl start k3s
	# Separate kubeconfig with context "k3s"; config.fish adds it to KUBECONFIG.
	mkdir -p $(HOME)/.kube
	for i in $$(seq 1 30); do sudo test -f /etc/rancher/k3s/k3s.yaml && break; sleep 1; done
	sudo cat /etc/rancher/k3s/k3s.yaml | sed 's/\bdefault\b/k3s/g' > $(HOME)/.kube/k3s.yaml
	chmod 600 $(HOME)/.kube/k3s.yaml

go:
	@set -x; \
	TMP_DIR=$$(mktemp -d); \
	cd $$TMP_DIR && \
	VERSION=$$(curl -s https://go.dev/VERSION?m=text | cut -d' ' -f1 | grep -v time) && \
	curl -LO "https://go.dev/dl/$${VERSION}.linux-amd64.tar.gz" && \
	tar -C $(BIN)/ -xzf "$${VERSION}.linux-amd64.tar.gz" && \
	rm -rf $$TMP_DIR

emacs:
	# Wayland build, vterm module deps, and the language servers eglot starts.
	sudo pacman -S --needed --noconfirm emacs-wayland libvterm cmake \
		ripgrep fd git clang python-lsp-server pyright bash-language-server shfmt \
		yaml-language-server vscode-json-languageserver gopls
	mkdir -p ~/.emacs.d/lisp ~/.config/systemd/user/
	mkdir -p ~/.config/omarchy/hooks/theme-set.d ~/.config/omarchy/hooks/font-set.d
	ln -sf $(DIR_CONF)/.emacs.d/init.el $(HOME)/.emacs.d/init.el
	ln -sf $(DIR_CONF)/.emacs.d/early-init.el $(HOME)/.emacs.d/early-init.el
	ln -sf $(DIR_CONF)/.emacs.d/lisp/omarchy.el $(HOME)/.emacs.d/lisp/omarchy.el
	ln -sf $(DIR_CONF)/.config/omarchy/hooks/emacs-sync $(HOME)/.config/omarchy/hooks/theme-set.d/emacs-sync
	ln -sf $(DIR_CONF)/.config/omarchy/hooks/emacs-sync $(HOME)/.config/omarchy/hooks/font-set.d/emacs-sync
	# Copied, not linked: systemctl reenable deletes a unit that is a symlink.
	install -m 644 $(DIR_CONF)/.config/systemd/user/emacs.service $(HOME)/.config/systemd/user/emacs.service
	systemctl --user daemon-reload
	systemctl --user reenable emacs.service
	systemctl --user restart emacs.service

latex:
	# TeX Live with abnTeX2 (texlive-publishers), Portuguese babel, latexmk,
	# the texlab LSP, and pdf-tools build deps.
	sudo pacman -S --needed --noconfirm texlive-basic texlive-latex \
		texlive-latexrecommended texlive-latexextra texlive-fontsrecommended \
		texlive-fontsextra texlive-langportuguese texlive-langenglish \
		texlive-publishers texlive-bibtexextra texlive-binextra \
		texlive-pictures texlive-science biber texlab \
		hunspell poppler-glib base-devel
	yay -S --needed --noconfirm --answerclean None hunspell-pt-br
	mkdir -p ~/.emacs.d/templates
	ln -sf $(DIR_CONF)/.emacs.d/templates/abntex2.tex $(HOME)/.emacs.d/templates/abntex2.tex

kitty:
	ln -sf $(DIR_CONF)/.config/kitty/kitty.conf ~/.config/kitty/kitty.conf

zellij:
	mkdir -p ~/.config/zellij
	ln -sf $(DIR_CONF)/.config/zellij/config.kdl ~/.config/zellij/config.kdl

borgmatic:
	sudo pacman -S --needed --noconfirm borgmatic borg libsecret
	mkdir -p ~/.config/borgmatic ~/.config/systemd/user/
	ln -sf $(DIR_CONF)/.config/borgmatic/config.yaml $(HOME)/.config/borgmatic/config.yaml
	# Dedicated passwordless key for the timer; add the .pub to the BorgBase repo.
	[ -f $(HOME)/.ssh/borgbase_ed25519 ] || ssh-keygen -t ed25519 -N '' -C borgmatic@$$(hostname) -f $(HOME)/.ssh/borgbase_ed25519
	# Copied, not linked: systemctl reenable deletes a unit that is a symlink.
	install -m 644 $(DIR_CONF)/.config/systemd/user/borgmatic.service $(HOME)/.config/systemd/user/borgmatic.service
	install -m 644 $(DIR_CONF)/.config/systemd/user/borgmatic.timer $(HOME)/.config/systemd/user/borgmatic.timer
	systemctl --user daemon-reload
	systemctl --user reenable borgmatic.timer
	systemctl --user restart borgmatic.timer
	borgmatic config validate

# Stores the repo passphrase in the GNOME keyring (prompts for it).
borgmatic-passphrase:
	secret-tool store --label='borgmatic BorgBase he2y3162' service borgmatic repo he2y3162

virt:
	sudo pacman -S --needed --noconfirm qemu-full virt-manager virt-viewer dnsmasq vde2 openbsd-netcat libvirt
	sudo systemctl enable --now libvirtd

clean:
	rm -f $(BIN)/kubectl
	[ -x /usr/local/bin/k3s-uninstall.sh ] && /usr/local/bin/k3s-uninstall.sh || true
	rm -f $(HOME)/.kube/k3s.yaml
	rm -rf $(BIN)/go
	rm -rf ~/.config/fish/{functions/alias.fish,config.fish,completions/k9s.fish}
	rm -f ~/.emacs.d/{init.el,early-init.el,lisp/omarchy.el,templates/abntex2.tex}
	rm -f ~/.config/omarchy/hooks/{theme-set.d,font-set.d}/emacs-sync
	rm -f ~/.config/kitty/kitty.conf
	rm -f ~/.config/zellij/config.kdl
	rm -f ~/.config/systemd/user/emacs.service
	systemctl --user disable --now borgmatic.timer || true
	rm -f ~/.config/borgmatic/config.yaml ~/.config/systemd/user/borgmatic.{service,timer}
	rm -f ~/.config/lite-xl/{init.lua,plugins/omarchy.lua,plugins/claude.lua}
	rm -f ~/.config/lite-xl/plugins/language_*.lua ~/.local/bin/lite-xl-editor
	rm -f ~/.config/lite-xl/plugins/{bracketmatch,autoinsert,selectionhighlight,minimap}.lua
	rm -rf ~/.config/lite-xl/plugins/{lsp,gitdiff_highlight} ~/.config/lite-xl/libraries/widget
	rm -f ~/.config/omarchy/hooks/{theme-set.d,font-set.d}/lite-xl-sync
	sudo rm -f /etc/pacman.d/hooks/clean-cache.hook

newsboat:
	mkdir -p ~/.config/newsboat
	ln -sf $(DIR_CONF)/.config/newsboat/config ~/.config/newsboat/config
	ln -sf $(DIR_CONF)/.config/newsboat/urls ~/.config/newsboat/urls
	ln -sfn $(DIR_CONF)/.config/newsboat/scripts ~/.config/newsboat/scripts

lite-xl:
	# Language servers for the LSP plugin: Python, Bash (+ shellcheck), Markdown.
	sudo pacman -S --needed --noconfirm lite-xl pyright bash-language-server shellcheck marksman
	mkdir -p ~/.config/lite-xl/plugins ~/.config/lite-xl/libraries
	mkdir -p ~/.config/omarchy/hooks/theme-set.d ~/.config/omarchy/hooks/font-set.d
	ln -sf $(DIR_CONF)/.config/lite-xl/init.lua $(HOME)/.config/lite-xl/init.lua
	ln -sf $(DIR_CONF)/.config/lite-xl/plugins/omarchy.lua $(HOME)/.config/lite-xl/plugins/omarchy.lua
	ln -sf $(DIR_CONF)/.config/lite-xl/plugins/claude.lua $(HOME)/.config/lite-xl/plugins/claude.lua
	ln -sf $(DIR_CONF)/.config/lite-xl/plugins/language_hcl.lua $(HOME)/.config/lite-xl/plugins/language_hcl.lua
	ln -sf $(DIR_CONF)/.config/lite-xl/plugins/language_dockerfile.lua $(HOME)/.config/lite-xl/plugins/language_dockerfile.lua
	# Syntax plugins from lite-xl-plugins, pinned to a commit (bump LITE_XL_PLUGINS_REV to update).
	for lang in $(LITE_XL_LANGS); do \
		curl -fsSL -o $(HOME)/.config/lite-xl/plugins/language_$$lang.lua \
			https://raw.githubusercontent.com/lite-xl/lite-xl-plugins/$(LITE_XL_PLUGINS_REV)/plugins/language_$$lang.lua || exit 1; \
	done
	for p in $(LITE_XL_EXTRAS); do \
		curl -fsSL -o $(HOME)/.config/lite-xl/plugins/$$p.lua \
			https://raw.githubusercontent.com/lite-xl/lite-xl-plugins/$(LITE_XL_PLUGINS_REV)/plugins/$$p.lua || exit 1; \
	done
	for entry in $(LITE_XL_GIT); do \
		url=$${entry%%,*}; rest=$${entry#*,}; rev=$${rest%%,*}; path=$${rest#*,}; d=$(HOME)/.config/lite-xl/$$path; \
		[ -d $$d/.git ] || git clone -q $$url $$d || exit 1; \
		git -C $$d fetch -q origin && git -C $$d checkout -q $$rev || exit 1; \
	done
	# Omarchy's default editor; `omarchy default editor` has no Lite XL entry, but
	# omarchy-launch-editor runs whatever command this state file names.
	mkdir -p ~/.local/bin ~/.local/state/omarchy/defaults
	ln -sf $(DIR_CONF)/.local/bin/lite-xl-editor $(HOME)/.local/bin/lite-xl-editor
	printf 'lite-xl-editor\n' > $(HOME)/.local/state/omarchy/defaults/editor
	omarchy-cmd-editor-mimetypes
	ln -sf $(DIR_CONF)/.config/omarchy/hooks/lite-xl-sync $(HOME)/.config/omarchy/hooks/theme-set.d/lite-xl-sync
	ln -sf $(DIR_CONF)/.config/omarchy/hooks/lite-xl-sync $(HOME)/.config/omarchy/hooks/font-set.d/lite-xl-sync
