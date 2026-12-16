let
  sources = import ../nix/sources.nix;
  pkgs2605 = import sources."nixpkgs-26.05" {};

  inherit (pkgs2605)
    gnome-themes-extra
    writeText
    lib
    runCommand
    imagemagick
    ;

  inherit (import ../constants.nix)
    wenzelUserName
    ;

  # Adwaita-dark
  gtk2GnomeThemeWithButtonFocusIndicator = gnomeTheme:
    assert builtins.isString gnomeTheme;
    let srcPath = "${gnome-themes-extra}/share/themes/${gnomeTheme}/gtk-2.0"; in
    ''
      mkdir -p -- "$out"
      cp -rL -- ${lib.escapeShellArg srcPath}/. "$out/"

      # Allow to patch
      chmod u+w -- "$out/main.rc"

      # Remove Adwaita’s pixmap-based focus indicator,
      # allowing GTK2’s default focus renderer to take over.
      substituteInPlace "$out/main.rc" --replace-fail '
          image {
            function = FOCUS
            file     = "assets/focus.png"
            border   = {1, 1, 1, 1}
            stretch  = TRUE
          }' ""

      chmod u-w -- "$out/main.rc"
    '';

  gtk2Adwaita =
    runCommand
      "gtk2-adwaita-theme-with-button-focus-indicator"
      {}
      (gtk2GnomeThemeWithButtonFocusIndicator "Adwaita");

  gtk2AdwaitaDark =
    runCommand
      "gtk2-adwaita-dark-theme-with-button-focus-indicator"
      {}
      (gtk2GnomeThemeWithButtonFocusIndicator "Adwaita-dark");

  gtk2HomeManagerConfiguration = {
    gtk = {
      enable = true;

      gtk2 = {
        enable = true;

        theme = {
          name = "Adwaita-dark";

          # Avoid conflicts between 26.05 and 26.11 versions
          # of `gnome-themes-extra`.
          package = null;
        };
      };
    };

    # Legacy GTK2 theme resources.
    home.file.".themes/Adwaita/gtk-2.0".source = gtk2Adwaita;
    home.file.".themes/Adwaita-dark/gtk-2.0".source = gtk2AdwaitaDark;

    # Legacy GTK2 binary theme engine.
    home.file.".gtk-2.0/2.10.0/engines".source =
      "${gnome-themes-extra}/lib/gtk-2.0/2.10.0/engines";
  };
in

{
  home-manager.users.${wenzelUserName} = gtk2HomeManagerConfiguration;
}
