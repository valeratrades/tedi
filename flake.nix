{
  inputs = {
    v_flakes.url = "github:valeratrades/v_flakes?ref=v1.6";
  };

  outputs =
    { self, v_flakes }:
    let
      inherit (v_flakes) flake-utils pre-commit-hooks;
      manifest = (v_flakes.nixpkgs.lib.importTOML ./tedi/Cargo.toml).package;
      pname = manifest.name;
    in
    flake-utils.lib.eachDefaultSystem
      (
        system:
        let
          pkgs = import v_flakes.default_nixpkgs { inherit system; };
          rust = v_flakes.rs.default_nightly system;
          pre-commit-check = pre-commit-hooks.lib.${system}.run (v_flakes.files.preCommit { inherit pkgs; });
          workspaceManifest = (pkgs.lib.importTOML ./Cargo.toml).workspace.package;
          stdenv = pkgs.stdenvAdapters.useMoldLinker pkgs.stdenv;

          # Note: openssl.out and openssl.dev are auto-added by v_flakes for jobs
          alwaysPkgNames = [ "mold" "egl-wayland" "wayland" "libGL" "libgbm" ];
          alwaysPkgs = map (name: pkgs.${name}) alwaysPkgNames ++ [ pkgs.openssl.dev ];

          # v_flakes modules {{{1
          rs = v_flakes.rs {
            inherit pkgs rust;
            deny = true;
            tracey = true;
            style = {
              modules = {
                ignored_error = false;
              };
            };
          };
          oldestSupportedVersion = "nightly-${v_flakes.rs.nightly_version}";
          github =
            let
              jobDeps = { packages = alwaysPkgNames ++ [ "fd" "pkg-config" ]; debug = true; };
            in
            v_flakes.github {
              inherit pkgs pname rs;
              inherit oldestSupportedVersion;
              enable = true;
              publishCachix = "valeratrades";
              containerRelease = { };
              jobs.default = true;
              jobs.errors.install = jobDeps;
              jobs.warnings.install = jobDeps;
              release = {
                cargoTomlPath = "tedi/Cargo.toml";
                targets = [ "x86_64-unknown-linux-gnu" "aarch64-unknown-linux-gnu" ]; # `tedi_eval` screenshots over wayland
                aptDeps = [ "libwayland-dev" "libegl-dev" "libgl-dev" "libgbm-dev" ];
              };
              labels.extra = [
                { name = "milestones"; color = "0000ff"; }
                { name = "nuke"; color = "0000ff"; description = "remove something. Basically `chore` but strictly subtractive"; }
                { name = "daily_ev"; color = "0000ff"; description = "everything relevant to the `ev` command"; }
              ];
            };
          readme = v_flakes.readme-fw {
            inherit pkgs pname;
            defaults = true;
            inherit oldestSupportedVersion;
            rootDir = ./.;
            badges = [ "msrv" "crates_io" "docs_rs" "loc" "ci" ];
          };
          combined = v_flakes.utils.combine { inherit rust; modules = [ rs github readme ]; };
          js = v_flakes.js { inherit pkgs; packages = [ ]; };
          # The board's specs (tedi_web/e2e/specs) over the seeded mock store, built by the dev shell.
          e2e = name: run: (js.playwright {
            inherit name;
            run = "js-local >&2\n" + run;
            package = "tedi_web/e2e";
            config = "specs";
            runtimeInputs = with pkgs; [ bash curl jq ] ++ js.enabledPackages; # `nix` is the caller's
          }).program;
          figmaFile = "LKVOrmtWpG3N87rVQyOZoj"; # "tedi — renders", in the Pro team "EV Invest"
          #,}}}1

          build_rust = v_flakes.rs.build_nightly system;
          rustPlatform = pkgs.makeRustPlatform {
            rustc = build_rust;
            cargo = build_rust;
            inherit stdenv;
          };
          src = pkgs.lib.cleanSourceWith {
            src = pkgs.lib.cleanSource ./.;
            filter = path: _type: ! builtins.elem (baseNameOf path) [ "target" ".cargo" ]; # .cargo holds dev-only accelerators the sandbox lacks
          };
          tediBin = rustPlatform.buildRustPackage {
            inherit pname src;
            version = workspaceManifest.version;

            buildInputs = alwaysPkgs;
            nativeBuildInputs = with pkgs; [ pkg-config ];

            cargoLock.lockFile = ./Cargo.lock;

            RUSTC_WRAPPER = "";
            doCheck = false; # snapshot tests are colour-sensitive in the sandbox; CI test jobs run them
          };
          # The board's client, what `tedi web --public` serves; `basePath` is the path it is served under.
          webBundle = basePath: rustPlatform.buildRustPackage {
            pname = "tedi_web-bundle";
            inherit src;
            version = workspaceManifest.version;
            cargoLock.lockFile = ./Cargo.lock;
            nativeBuildInputs = with pkgs; [ dioxus-cli wasm-bindgen-cli_0_2_129 tailwindcss_4 binaryen brotli ];
            RUSTC_WRAPPER = "";
            buildPhase = ''
              runHook preBuild
              export HOME="$TMPDIR"
              dx bundle --web --release -p tedi_web --out-dir "$TMPDIR/bundle"${pkgs.lib.optionalString (basePath != null) " --base-path ${basePath}"}
              runHook postBuild
            '';
            # dx hashes a script before wasm-bindgen names the wasm it loads (a sheet, the fonts it loads), so a new wasm can keep its script's
            # name, and a browser holding that name as immutable asks for a wasm no deploy has any more.
            installPhase = ''
              cp -r "$TMPDIR/bundle/public" "$out"
              cd "$out/assets"
              for js in *-dxh*.js *-dxh*.css; do
                if grep -qE -- '-dxh[0-9a-f]+\.(js|css)' "$js"; then echo "$js names another script or sheet: rename in dependency order" >&2; exit 1; fi
                new="''${js%-dxh*}-dxh$(sha256sum "$js" | cut -c1-16).''${js##*.}"
                mv "$js" "$new"
                for z in br gz; do [ ! -e "$js.$z" ] || mv "$js.$z" "$new.$z"; done
                find "$out" -name '*.html' -exec sed -i "s|$js|$new|g" {} +
              done
              find "$out" -name '*.html' | while read -r f; do
                [ ! -e "$f.br" ] || brotli -f -k "$f"
                [ ! -e "$f.gz" ] || gzip -f -k "$f"
              done
            '';
            doCheck = false;
          };
          # What the team instance and `nix run .#dev` show; `source` is where that file lives, for its history and proposals.
          teamBoard = pkgs.lib.recursiveUpdate (builtins.fromTOML (builtins.readFile ./board.toml)) {
            board.source = { repo = "EV-Main/tedi"; path = "board.toml"; branch = "main"; };
          };
          # The team instance, at evinvest.ltd/team/tasks: its own store on the volume, git-initialized on first boot.
          board = pkgs.writeShellApplication {
            name = "tedi-board";
            runtimeInputs = [ tediBin pkgs.git pkgs.fd pkgs.coreutils ];
            text = ''
              issues="$XDG_DATA_HOME/tedi/issues"
              if [ ! -d "$issues/.git" ]; then
                mkdir -p "$issues"
                git -C "$issues" init -q
                git -C "$issues" config user.name "tedi web"
                git -C "$issues" config user.email "tedi-web@localhost"
              fi
              exec tedi web --addr 0.0.0.0:7341 --public ${webBundle "team/tasks"} --pull-every 10m --viewer-header X-Auth-User
            '';
          };
          containerStd = v_flakes.container.implement {
            inherit pkgs;
            containers.web = {
              secretEnv = {
                GITHUB_APP_ID = "required";
                GITHUB_APP_PRIVATE_KEY = "required";
                RP_CLIENT_SECRET_TEDI = "required";
                GITHUB_WEBHOOK_SECRET = "optional";
              };
              port = 7341;
              healthPath = "/";
              criticality = "normal";
              entrypoint = [ "${board}/bin/tedi-board" ];
              mounts = [ "/data" ];
              sqlite = [ ]; # the store is git and files, recovered from GitHub by the next pull
              workingDir = "/data";
              imageEnv = [ "HOME=/data" "XDG_DATA_HOME=/data" "XDG_STATE_HOME=/data/state" "XDG_CACHE_HOME=/data/cache" ];
              settings = {
                pkg = pname;
                values = teamBoard // {
                  github_app = {
                    id.file = "/secrets/GITHUB_APP_ID";
                    private_key.file = "/secrets/GITHUB_APP_PRIVATE_KEY";
                  };
                  github_webhook_secret.file = "/secrets/GITHUB_WEBHOOK_SECRET";
                  # each viewer's GitHub is their concierge account's connection (concierge docs/CONNECTIONS.md)
                  concierge = {
                    endpoint.env = "CONCIERGE_GRPC_ADDR"; # set by devops, whose network policy admits it from the same declaration
                    client_id = "tedi";
                    client_secret.file = "/secrets/RP_CLIENT_SECRET_TEDI";
                    account_page = "https://evinvest.ltd/account?section=security";
                  };
                };
              };
            };
          };
          # Read by the devops generator beside `implement`'s contract, which refuses keys it does not know.
          deploy.ingress = {
            # GitHub delivers from a few shared IPs, so the generator's default of 10 a minute would throttle it.
            rateLimitPathPrefixes = [ "/webhook" ];
            rateLimit = { average = 300; period = "1m"; burst = 100; };
          };
        in
        {
          packages = { default = tediBin; webBundle = webBundle null; } // containerStd.packages;
          containers = pkgs.lib.mapAttrs (_: c: c // { contract = c.contract // deploy; }) containerStd.containers;

          # The team board over this machine's store, on localhost:$PORT: the client hot-reloads, the server restarts on its sources.
          apps.dev = {
            type = "app";
            program = "${pkgs.writeShellScriptBin "tedi-dev" ''
              set -euo pipefail
              export PORT=59752
              [ -f tedi_web/Dioxus.toml ] || { echo "run from the tedi checkout" >&2; exit 1; }
              exec nix develop -c bash -c '
                trap "kill 0" EXIT
                ${pkgs.watchexec}/bin/watchexec --restart --exts rs,toml --ignore "tedi_web/src/ui/**" -- \
                  cargo run -q --color always -p tedi -- --config ${(pkgs.formats.toml { }).generate "tedi-dev.toml" (teamBoard // { github_token.env = "GITHUB_KEY"; })} \
                  web --addr 127.0.0.1:7341 2>&1 \
                  | (trap "" TERM; exec sed -u "s/$/\r/") & # dx holds the tty raw; sed outlives the server, which would otherwise die on its closed pipe
                cd tedi_web && dx serve --platform web --port "$PORT" --open false
              '
            ''}/bin/tedi-dev";
          };
          # What the address bar can name, into Figma: the loop is the `figma-render` skill.
          apps.figma = {
            type = "app";
            program = pkgs.lib.getExe (e2e "figma" ''exec node_modules/.bin/evinvest-figma-render -c specs/figma.config.ts --file ${figmaFile} "$@"'');
          };
          apps.publish = github.publish;
          apps.e2e = {
            type = "app";
            program = pkgs.lib.getExe (e2e "e2e" ''exec playwright test -c specs "$@"'');
          };
          apps.help = {
            type = "app";
            program = "${pkgs.writeShellScriptBin "help" ''
              cat <<'EOF'
              ${pname} — GitHub issues as local markdown, plus sprints, blockers and daily stats.

              Commands:
                nix develop                    dev shell (rust nightly, pre-commit, generated configs)
                nix run .#dev                  the team board over your store on localhost, reloading as you edit
                nix run .#e2e                  the board's specs, in a headless browser over a seeded store
                nix run .#figma                every page of the board into Figma, at each breakpoint
                nix run .#publish -- patch     tag the next vX.Y.Z and push it: CI releases the binaries and the image
                nix build                      build the `${pname}` binary
                nix run . -- --help            CLI help: open, sprints, manual, clockify, perf-eval, monitors, init
                cargo t                        tests (integration: tedi_task_operations/tests/)

              Outputs:
                homeManagerModules.monitors-watch   systemd user service running `${pname} monitors watch`

              Docs: README.md, docs/ARCHITECTURE.md, docs/spec/
              EOF
            ''}/bin/help";
          };

          devShells.default =
            with pkgs;
            mkShell {
              inherit stdenv;
              shellHook =
                pre-commit-check.shellHook +
                combined.shellHook +
                ''
                  cp -f ${(v_flakes.files.treefmt) { inherit pkgs; }} ./.treefmt.toml
                '';
              packages =
                alwaysPkgs ++
                [
                  rust
                  pkg-config
                  dioxus-cli # `dx serve` / `dx bundle -p tedi_web`: the board's client
                  tailwindcss_4 # tedi_web's build.rs builds its stylesheet with it
                  wasm-bindgen-cli_0_2_129 # dx needs the CLI the crate graph pins (`tedi_web`: `wasm-bindgen = "=0.2.129"`)
                ] ++ pre-commit-check.enabledPackages ++ combined.enabledPackages;

              env.RUST_BACKTRACE = 1;
              env.RUST_LIB_BACKTRACE = 0;
            };
        }
      )
    // {
      homeManagerModules."monitors-watch" = { config, lib, pkgs, ... }:
        let
          inherit (lib) mkEnableOption mkOption mkIf;
          inherit (lib.types) package;
          cfg = config.services.todo-monitors-watch;
        in
        {
          options.services.todo-monitors-watch = {
            enable = mkEnableOption "todo monitors watch daemon";

            package = mkOption {
              type = package;
              default = self.packages.${pkgs.system}.default;
              description = "The todo package to use.";
            };
          };

          config = mkIf cfg.enable {
            systemd.user.services.todo-monitors-watch = {
              Unit = {
                Description = "todo monitors watch daemon - periodic screenshot capture";
                After = [ "graphical-session.target" ];
              };

              Install = {
                WantedBy = [ "graphical-session.target" ];
              };

              Service = {
                Type = "simple";
                ExecStart = "${cfg.package}/bin/${pname} monitors watch";
                Restart = "on-failure";
                RestartSec = "10s";
              };
            };

            home.packages = [ cfg.package ];
          };
        };
    };
}
