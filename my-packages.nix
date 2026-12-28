# Author: Viacheslav Lotsmanov
# License: MIT https://raw.githubusercontent.com/unclechu/nixos-config/master/LICENSE
args@{ pkgs, lib, config, systemConfig ? config, ... }:

let
  sources = import nix/sources.nix;
  inherit (import ./constants.nix) wenzelUserName;

  unstable = let
    pkgs-unstable = import <nixos-unstable> {};
  in {
    inherit (pkgs-unstable.python3Packages) yt-dlp;
    inherit (pkgs-unstable) freetube ardour neovim-unwrapped;
  };

  gtk2apps = let
    pkgs-2605 = import sources."nixpkgs-26.05" {};
  in {
    gpaste-gui = pkgs-2605.callPackage sources.gpaste-gui {};
    inherit (pkgs-2605)
      patchage
      eq10q
      hexchat
      calf
      ;
  };

  # *** apps ***

  wenzels-bash = pkgs.callPackage apps/wenzels-bash.nix {};
  tmux-config = pkgs.callPackage sources.tmuxrc {};
  inherit (gtk2apps) gpaste-gui;
  terminal-emulators = import ./terminal-emulators.nix { inherit pkgs lib; };
  invert-window-colors = pkgs.callPackage apps/invert-window-colors {};

  vims =
    let
      patchedPkgs = pkgs.extend (self: super: {
        # Wanna latest Neovim
        # neovim-unwrapped = unstable.neovim-unwrapped;
      });
    in
    import ./vims.nix {
      pkgs = patchedPkgs;
      lib = patchedPkgs.lib;
      bashEnvFile = "${wenzels-bash.dir}/.bash_aliases";
    };

  # *** gui stuff ***

  polybar = pkgs.callPackage gui/polybar/polybar.nix {};
  run-polybar = pkgs.callPackage gui/polybar/run-polybar.nix { inherit polybar; };

  # *** session setup scripts ***

  autostart-setup = pkgs.callPackage scripts/autostart-setup.nix { inherit systemConfig; };
  pointers-setup = pkgs.callPackage scripts/pointers-setup.nix {};
  input-setup = pkgs.callPackage scripts/input-setup.nix {};
  pointers = pkgs.callPackage scripts/pointers.nix {};

  # Home Audio Setup
  home-audio-setup = pkgs.callPackage scripts/home-audio-setup {};
  amp-power-controller = pkgs.callPackage sources.amp-power-controller {};

  # *** misc scripts ***

  cursor-to-display = pkgs.callPackage scripts/cursor-to-display {};
  screen-backlight = pkgs.callPackage scripts/screen-backlight.nix {};
  pamng = pkgs.callPackage scripts/pamng {};
in

{
  my-apps = {
    inherit
      autostart-setup pointers-setup input-setup
      cursor-to-display invert-window-colors gpaste-gui pamng screen-backlight
      ;
    inherit (wenzels-bash) wenzels-bash;
    inherit (terminal-emulators) allTerminalEmulators;
  };

  configuration = {
    imports = [
      vims.configuration
      terminal-emulators.configuration
      (import gui/gtk-filepicker.nix args)
    ];

    environment.shells = [
      pkgs.bash
      pkgs.dash
      pkgs.zsh
      wenzels-bash.wenzels-bash
    ];

    environment.systemPackages = [
      # shell stuff
      pkgs.wget pkgs.curl pkgs.ripgrep pkgs.dash pkgs.newt
      pkgs.killall pkgs.lsof pkgs.inetutils pkgs.acl
      pkgs.inotify-tools
      pkgs.bindfs
      pkgs.skim pkgs.fzf # fuzzy search
      pkgs.eza # “ls” alternative
      pkgs.tree
      pkgs.bat # Command-line file viewer with syntax highlighting
      pkgs.lf # Command-line file manager
      pkgs.silver-searcher-ng
      pkgs.zip pkgs.unzip pkgs.p7zip
      pkgs.parallel
      pkgs.entr
      pkgs.file
      pkgs.socat
      pkgs.pandoc
      pkgs.bc # Arbitrary precision calculator
      pkgs.iperf # Measuring IP bandwidth
      tmux-config.tmuxsh
      tmux-config.tmux-report-current-pane-cwd
      (pkgs.callPackage apps/pspg.nix {})
      # Fix file names extracted from a Windows ZIP archive with cyrillic chars:
      #   unzip archive.zip
      #   convmv --notest -f iso8859-1 -t cp850 *
      #   convmv --notest -f cp866 -t utf8 *
      # TODO: Maybe make a more universal script out of this.
      pkgs.convmv

      # dealing with json/yaml/toml/xml from shell
      pkgs.jq # Command-line JSON manipulation
      pkgs.jo # json creator. see https://github.com/jpmens/jo
      pkgs.gron # json to greppable format converter. see https://github.com/tomnomnom/gron
      pkgs.remarshal # Convert between TOML, YAML and JSON
      (pkgs.callPackage apps/clunky-toml-json-converter {}) # Convert between TOML and JSON
      pkgs.pv # monitoring progress of data transfer through a pipeline
      pkgs.xmlstarlet # XML command-line manipulation

      # nix stuff
      pkgs.nix-index
      pkgs.niv
      pkgs.direnv
      (pkgs.callPackage scripts/print-extra-gc-roots.nix {})

      # system stuff
      pkgs.htop
      pkgs.dbus pkgs.upower
      pkgs.parted pkgs.gparted
      pkgs.pciutils
      pkgs.sshfs
      pkgs.glib # for “gio”
      pkgs.usbutils
      pkgs.dnsutils
      pkgs.lm_sensors
      pkgs.dmidecode

      # programming languages
      ## haskell
      pkgs.haskellPackages.ghc
      pkgs.hlint
      (pkgs.haskell.lib.justStaticExecutables pkgs.haskellPackages.hoogle)
      (pkgs.callPackage apps/hell {})
      ## perls
      pkgs.perl pkgs.rakudo
      ## c
      pkgs.gcc
      ## bash
      pkgs.shellcheck
      ## etc
      pkgs.gnumake

      # file managers
      pkgs.mc
      pkgs.thunar

      # audio
      pkgs.alsa-utils # alsamixer tui
      pkgs.qastools # GUI tools for ALSA configuration
      pkgs.pavucontrol
      pkgs.pulsemixer
      pkgs.jack2
      (pkgs.jack-example-tools.overrideAttrs (old: {
        patches = (old.patches or []) ++ [
          # Big fix for “jack_lsp” “--server” argument buffer overflow.
          # Track the bug fixing progress here:
          # https://github.com/jackaudio/jack-example-tools/issues/88
          (pkgs.fetchpatch {
            name = "jack_lsp-fix-jack-server-argument-buffer-overflow.patch";
            url = "https://github.com/jackaudio/jack-example-tools/pull/89/commits/62aeea4c432c8f91b14888c4dc4c310ef762a865.patch";
            hash = "sha256-TbgJdwsxo9K6wTQ46yHLYDbIJkINNARlb332qC8TWlM=";
          })
        ];
      }))
      pkgs.jack_capture
      pkgs.qjackctl
      gtk2apps.patchage
      pkgs.patchance
      pkgs.audacious
      pkgs.audacity
      # Use newer Ardour 8.11 instead of 8.8 (8.8 is very buggy)
      unstable.ardour
      pkgs.guitarix
      pkgs.normalize
      pkgs.sonic-visualiser
      pkgs.zita-njbridge # JACK in/out bridge over UDP
      pkgs.espeak
      pkgs.flac # FLAC compression/decompression utility
      pkgs.ffmpeg-normalize # audio normalization utility built on top of FFMPEG
      pkgs.lame # MP3 encoder utility

      # lv2 plugins
      gtk2apps.calf
      pkgs.artyFX
      pkgs.drumgizmo
      gtk2apps.eq10q
      # FIXME: Currently broken, see: https://github.com/NixOS/nixpkgs/issues/373829
      # pkgs.fmsynth
      pkgs.fomp
      pkgs.infamousPlugins
      pkgs.mda_lv2
      pkgs.meters-lv2
      pkgs.mod-distortion
      pkgs.noise-repellent
      pkgs.rkrlv2
      pkgs.sorcer
      pkgs.speech-denoiser
      pkgs.swh_lv2
      pkgs.x42-plugins
      pkgs.zam-plugins
      (pkgs.callPackage sources.MIDI-Trigger { src = sources.MIDI-Trigger; })
      pkgs.chow-tape-model
      pkgs.lilv # Provides useful tools like “lv2ls”
      pkgs.jalv
      # Restore old `jalv.gtk` executable by symlinking it to the new `jalv.gtk3`
      (pkgs.symlinkJoin {
        name = "jalv-old-gtk-executable-alias";
        paths = [ pkgs.jalv ];
        postBuild = '' ln -s -- "$out"/bin/jalv.gtk3 "$out"/bin/jalv.gtk '';
      })
      pkgs.lsp-plugins

      # graphics
      pkgs.mesa-demos # e.g. glxinfo for debugging opengl system setup
      pkgs.libva-utils
      pkgs.picom # x11/xorg compositing manager
      pkgs.arandr # simple gui for display/xinerama configuration
      pkgs.autorandr # automatic display configuration based on connected devices
      pkgs.feh # image viewer (for setting desktop background)
      pkgs.gimp # raster graphics editor
      pkgs.inkscape # vector graphics editor
      pkgs.optipng # optimize/compress *.png files
      pkgs.graphviz # draw block-schemes from *.dot files
      pkgs.imagemagick # “convert" for image processing from command-line
      pkgs.ghostscript # converting .pdf into .png using ImageMagick

      # video
      pkgs.vlc
      pkgs.smplayer
      pkgs.mplayer
      (pkgs.mpv.override {
        mpv-unwrapped = pkgs.mpv-unwrapped.override { jackaudioSupport = true; };
      })
      pkgs.mpvc
      pkgs.ffmpeg-full
      unstable.yt-dlp

      # electronics
      pkgs.kicad # schematics designing tool

      # documents
      pkgs.libreoffice

      # desktop environment
      pkgs.tk
      pkgs.xev
      pkgs.gmrun pkgs.dmenu pkgs.dzen2 pkgs.rofi
      pkgs.xsel pkgs.xdotool pkgs.numlockx pkgs.xkb-switch
      pkgs.xbindkeys
      (pkgs.callPackage sources.xlib-keys-hack {})
      pkgs.place-cursor-at
      pkgs.xautolock
      pkgs.networkmanagerapplet
      pkgs.gnome-system-monitor
      pkgs.gnome-power-manager
      pkgs.gnome-calendar
      pkgs.gnome-calculator
      pkgs.file-roller
      pkgs.eog # Image viewer
      pkgs.evince # Document (e.g. PDF) viwer
      pkgs.d-spy # DBus inspector GUI (a C rewrite of “dfeet”)
      pkgs.obs-studio
      pkgs.kitty # TODO: configure
      pkgs.piper # GUI for “ratbagd” service
      pkgs.libnotify
      (pkgs.callPackage scripts/scream.nix {})
      polybar
      run-polybar
      # Useful for testing stuff, like an urgency window marker for example:
      # win="$(xdotool getactivewindow)"; sleep 3s; wmctrl -i -r "$win" -b add,demands_attention
      pkgs.wmctrl
      pkgs.adwaita-icon-theme

      # camera
      pkgs.v4l-utils
      pkgs.cheese

      # instant messaging/communication
      (pkgs.callPackage apps/psi-plus.nix { enablePsiMedia = true; })
      gtk2apps.hexchat
      pkgs.weechat
      pkgs.nheko
      pkgs.dino
      pkgs.thunderbird

      # clipboard management
      pkgs.gpaste
      gpaste-gui
      pkgs.clipmenu

      # screenshots
      (pkgs.callPackage apps/gnome-screenshot.nix {})
      pkgs.scrot # An alternative to "gnome-screenshot" (just in case, usually I don't use it)
      pkgs.shutter # Advanced screenshot taking&editing tool with GUI (written in Perl)

      # web browsers
      (pkgs.callPackage apps/firefox.nix {})
      pkgs.chromium
      unstable.freetube

      # task management
      pkgs.hledger pkgs.hledger-ui pkgs.hledger-web

      # version control
      pkgs.git

      # encryption
      pkgs.gnupg
      pkgs.pass
      pkgs.monkeysphere
      pkgs.keepassxc
      pkgs.libsecret # secret-tool

      # antivirus
      pkgs.clamav
      pkgs.lynis
      pkgs.vulnix

      # extra utils
      pkgs.mat2
      pkgs.tcpdump
    ];

    programs.tmux = {
      enable = true;
      extraConfig = tmux-config.config;
    };

    # Some plugins for Thunar file manager.
    # Thunar itself is added to “environment.systemPackages”.
    programs.thunar.plugins = [
      pkgs.xfce.thunar-archive-plugin
      pkgs.xfce.thunar-volman
    ];

    users.users.${wenzelUserName}.packages = [
      wenzels-bash.wenzels-bash
      (pkgs.callPackage apps/wenzels-xlib-keys-hack {})
      (pkgs.callPackage apps/wenzels-xbindkeys.nix {})
      (pkgs.callPackage scripts/wenzels-keyboard {})
      pointers-setup
      input-setup
      autostart-setup
      (pkgs.callPackage scripts/autolock.nix {})
      cursor-to-display
      invert-window-colors
      (pkgs.callPackage scripts/dzen-box {})
      (pkgs.callPackage scripts/locktop.nix {})
      pamng
      screen-backlight
      (pkgs.callPackage scripts/timer {})
      (pkgs.callPackage scripts/genpass.nix {})
      (pkgs.callPackage scripts/pa-add-mono-sink.nix {})
      (pkgs.callPackage scripts/wenzels-picom { inherit systemConfig; })
      (pkgs.callPackage scripts/pulseaudio-share-server.nix {})
      (pkgs.callPackage scripts/rt-audio {})
      (pkgs.callPackage scripts/screen-saver {})
      (pkgs.callPackage scripts/render-kicad-schematic-pdf-to-png {})
      (pkgs.callPackage scripts/pseudo-primary-display {})

      # Home Audio Setup scripts
      home-audio-setup.home-audio-xover-lh
      home-audio-setup.home-audio-xover-lh-rv
      home-audio-setup.home-audio-xover-lmh
      home-audio-setup.home-audio-xover-lmmh
      home-audio-setup.home-audio-setup
      home-audio-setup.home-audio-mic
      home-audio-setup.home-audio-headphones
      amp-power-controller.amp-power-switch
      amp-power-controller.amp-power-controller-jack-watch
    ] ++ builtins.filter lib.isDerivation (builtins.attrValues pointers);
  };
}
