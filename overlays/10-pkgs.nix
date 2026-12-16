self: super:
# NOTICE: export everything with a prefix, making third-party
# dependencies immediately visible
{
  jmpunkt = (super.jmpunkt or { }) // (super.callPackage ../pkgs { });
  # Current issue with the package when running the tests.
  syncthingtray = super.temporaryPatch "ff8c1669a92f2e940794464130164ea73ed8c9a6" (
    super.syncthingtray.overrideAttrs (_: {
      doCheck = false;
    })
  );
  pythonPackagesExtensions = (super.pythonPackagesExtensions or [ ]) ++ [
    (python-final: python-prev: {
      jmpunkt = python-prev.callPackage ../pkgs/python3Packages { };
    })
  ];
  vscode-extensions = (super.vscode-extensions or { }) // {
    jmpunktPkgs = super.callPackage ../pkgs/vscode-extensions { };
  };
  # Current issue with Discord: https://github.com/NixOS/nixpkgs/pull/602224
  discord = super.temporaryPatch "ff8c1669a92f2e940794464130164ea73ed8c9a6" (
    super.callPackage (
      (super.fetchFromGitHub {
        owner = "NixOS";
        repo = "nixpkgs";
        rev = "ff96918d8fbf82391ef1a4e188e4130d408f79a9";
        hash = "sha256-Rtq8PlhMrY+oqzOq38+ViEFhn4XoRJxxGOLSMqovIFg=";
      })
      + "/pkgs/by-name/di/discord/package.nix"
    ) { }
  );
  linuxPackagesFor =
    kernel_:
    (super.linuxPackagesFor kernel_).extend (
      lself: lsuper: {
        jmpunkt = (lself.callPackage ../pkgs/linuxPkgs { });
      }
    );
  emacsPackagesFor =
    emacs:
    ((super.emacsPackagesFor emacs).overrideScope (
      eself: esuper:
      let
        manualPackages = esuper.manualPackages // {
          jmpunktPkgs = eself.callPackage ../pkgs/emacsPackages {
          };
        };
      in
      esuper.override { inherit manualPackages; }
    ));
}
