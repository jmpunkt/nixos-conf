{ emacs-overlay }:
(
  (emacs-overlay.mkEmacsFromRepo {
    name = "emacs-jmpunkt";
    features = with emacs-overlay; [
      enableLTO
      enableWideInt
      enableIgc
    ];
    repository = emacs-overlay.repos.emacs.igc;
  }).override
  {
    withXinput2 = true;
    withWebP = true;
    withSQLite3 = true;
    withTreeSitter = true;
    withPgtk = true;
    withXwidgets = false;
    withNativeCompilation = true;
  }
).overrideAttrs
  (
    old:
    let
            # /nix/store/ljd6q1lgxnwvscf9igbdcvpmm2s35nrv-
      patchesWithoutFix = builtins.filter (
        e:
        (
          !(builtins.isAttrs e)
          || (
            (e.name != "fix-off-by-one-mistake-80851-CVE-2026-6861.patch")
            && (e.name != "CVE-2024-53920.patch")
            && (e.name != "nullify-read-symbol-shorthands-around-risky-intern-calls-80574.patch")
            && (e.name != "01_all_treesit-0.26.patch?id=d0f47979806d9be5a190fdb4ffa1bde439b2d616")
            && (e.name != "02_all_ts-query-pred.patch?id=86190bf195b3e17108372d8ad89eb57037180dd2")
            && (e.name != "CVE-2026-79992.patch")
            && (e.name != "CVE-2026-108976.patch")
            && (e.name != "backport-tramp-get-connection-local-criteria-30.patch")
            && (e.name != "backport-tramp-get-connection-local-criteria-30")
            && (e.name != "fix-arbitrary-code-execution-in-dot-dir-locals-dot-el-handling.patch")
            && (e.name != "fix-regression-after--fix-arbitrary-code-execution-in-dot-dir-locals-dot-el-handling.patch")
          )
        )
        && (e != "/nix/store/jm6hjlhhy87gwyx6dk659qq7krpc3liw-inhibit-lexical-cookie-warning-67916.patch")
        && (e != "/nix/store/fll9x55c8ixljiynbpxnxrnqwncnbpm4-backport-tramp-get-connection-local-criteria-30.patch")
      ) old.patches;
    in
    {
      patches = builtins.trace "hello: ${toString patchesWithoutFix}" (
        patchesWithoutFix
        ++ []
      );
      env = (old.env or { }) // {
        CFLAGS = (
          toString [
            "-flto"
            "-march=x86-64-v3"
            "-fomit-frame-pointer"
            "-funroll-loops"
            "-frename-registers"
            "-fno-signed-zeros"
            "-fno-semantic-interposition"
            "-pipe"
          ]
        );
      };
    }
  )
