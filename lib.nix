{
  self,
  # stable version nixpkgs
  stable,
  # unstable version nixpkgs
  home-manager,
  disko,
  flake-registry,
  unstable,
  minimumOverlays,
}:
let
  inherit (stable.lib.trivial) mod;
in
rec {
  usedMinimumOverlays = [
    (super: prev: {
      temporaryPatch =
        expectedRev: value:
        if stable.rev != expectedRev then
          throw "The Nixpkgs revision changed. The fix was only applicable for the revision ${expectedRev}. Please revise the change by either removing it or updating the revision to ${stable.rev}"
        else
          value;
    })
  ]
  ++ minimumOverlays;

  defaultConfig =
    nixpkgs: inputs:
    (
      {
        lib,
        ...
      }:
      {
        # enable flakes
        nix.settings.experimental-features = [
          "nix-command"
          "flakes"
        ];
        # NOTE: Do not unset this due to system or user flakes registry are not
        # being used during lock generation
        # (https://nix.dev/manual/nix/2.29/release-notes/rl-2.26.html#:~:text=Flake%20lock%20file%20generation%20now%20ignores%20local%20registries%20%2312019).
        # pin global registry, to prevent refetching
        nix.settings.flake-registry = "${flake-registry}/flake-registry.json";
        # NOTE: use `<name>.flake` syntax to refer to flake inputs due to
        # https://github.com/NixOS/nixpkgs/pull/388090 ?
        # NOTE: Use `nixpkgs` instead of the `self` to ensure the packages do
        # not contain custom fixes.
        nix.registry.nixpkgs.flake = nixpkgs;
        nix.registry.home-manager.flake = home-manager;
        # Allows commands like `nix shell self#jmpunkt.emacs`
        nix.registry.self.flake = self;

        # NOTE: keep all flake inputs in the system closure to prevent
        # refetching (see https://github.com/NixOS/nix/issues/3995).
        system.extraDependencies = builtins.concatMap collectFlakeInputs (builtins.attrValues inputs);

        nixpkgs.overlays = usedMinimumOverlays ++ [ mkUnstableOverlay ];

        # disable channels, but set nix-path
        nix.channel.enable = lib.mkForce false;
        # NOTE: use references instead of URLs to prevent unnecessary fetching,
        # not sure if that works properly.
        nix.settings.nix-path = lib.mkForce [
          "nixpkgs=flake:nixpkgs"
          "home-manager=flake:home-manager"
        ];
        nix.nixPath = lib.mkForce [
          "nixpkgs=flake:nixpkgs"
          "home-manager=flake:home-manager"
        ];
      }
    );

  collectFlakeInputs =
    input:
    [ input ] ++ builtins.concatMap collectFlakeInputs (builtins.attrValues (input.inputs or { }));

  # provides NixOS system with default settings.
  mkSystem = stable.lib.makeOverridable (
    {
      modules,
      nixpkgs,
      inputs,
    }:
    nixpkgs.lib.nixosSystem {
      specialArgs = { inherit inputs; };
      modules = [
        nixpkgs.nixosModules.notDetected
        (defaultConfig nixpkgs inputs)
        disko.nixosModules.disko
        ./modules/nixos
      ]
      ++ modules;
    }
  );
  mkPkgs =
    system: nixpkgs: additionalOverlays:
    import nixpkgs {
      config.allowUnfreePredicate =
        pkg:
        builtins.elem (nixpkgs.lib.getName pkg) [
          "vscode"
        ];
      inherit system;
      overlays = usedMinimumOverlays ++ additionalOverlays;
    };
  # Creates an overlay for a system which includes an attribute
  # `unstable` of all unstable nixpkgs.
  mkUnstableOverlay = final: prev: {
    unstable = mkPkgs (final.pkgs.stdenv.hostPlatform.system) unstable [ ];
  };
  # Provide the attribute path for building a SD image.
  packageSD = target: target.config.system.build.sdImage;
  # Provide the attribute path for building an ISO.
  packageISO = target: target.config.system.build.isoImage;
  # Provide the attribute path for building a NixOS system derivation.
  packageSystem = target: target.config.system.build.toplevel;
  packageVM = target: target.config.system.build.vm;
  isLeapYear = year: ((mod year 4) == 0) && (((mod year 100) != 0) || ((mod year 400) == 0));
  yearsModUnixEpoch =
    timestamp:
    let
      helper =
        seconds: year:
        let
          daysRequired = if isLeapYear year then 366 else 365;
          secondsRequired = daysRequired * 24 * 60 * 60;
          dayFloat = seconds / 60.0 / 60.0 / 24.0;
        in
        if seconds <= secondsRequired then
          {
            year = year;
            day = (builtins.floor dayFloat) + 1;
            reminder = truncateFloat dayFloat;
          }
        else
          helper (seconds - secondsRequired) (year + 1);
    in
    helper timestamp 1970;
  truncateFloat = float: float - (builtins.floor float);
  # Pads a number with a leading zero if it is less than 10.
  pad2Number = number: if number < 10 then "0${toString number}" else toString number;
  # Converts a Unix timestamp to a date-time string (YYYYMMDD.HHMM).
  unixTimestampToDateTime =
    timestamp:
    let
      dayAndYear = yearsModUnixEpoch timestamp;
      year = dayAndYear.year;
      dayInYear = dayAndYear.day;
      daysInMonth = [
        31
        (if isLeapYear year then 29 else 28)
        31
        30
        31
        30
        31
        31
        30
        31
        30
        31
      ];
      monthAndDay =
        builtins.foldl'
          (
            acc: daysInThisMonth:
            if acc.days <= daysInThisMonth then
              acc
            else
              {
                days = acc.days - daysInThisMonth;
                month = acc.month + 1;
              }
          )
          {
            days = dayInYear;
            month = 1;
          }
          daysInMonth;
      hour = dayAndYear.reminder * 24.0;
      minute = (truncateFloat hour) * 60.0;
    in
    "${toString year}${pad2Number monthAndDay.month}${pad2Number monthAndDay.days}.${pad2Number (builtins.floor hour)}${pad2Number (builtins.floor minute)}";
}
