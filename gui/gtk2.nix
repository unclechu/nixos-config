let
  sources = import ../nix/sources.nix;
  pkgs2605 = import sources."nixpkgs-26.05" {};
  inherit (pkgs2605) gnome-themes-extra;

  inherit (import ../constants.nix)
    wenzelUserName
    ;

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
    home.file.".themes/Adwaita/gtk-2.0".source =
      "${gnome-themes-extra}/share/themes/Adwaita/gtk-2.0";
    home.file.".themes/Adwaita-dark/gtk-2.0".source =
      "${gnome-themes-extra}/share/themes/Adwaita-dark/gtk-2.0";

    # Legacy GTK2 binary theme engine.
    home.file.".gtk-2.0/2.10.0/engines".source =
      "${gnome-themes-extra}/lib/gtk-2.0/2.10.0/engines";
  };
in

{
  home-manager.users.${wenzelUserName} = gtk2HomeManagerConfiguration;
}
