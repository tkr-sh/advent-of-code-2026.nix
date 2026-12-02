{
    description = "Advent Of Code 2026 in Pure Nix";

    inputs = {
        nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
        rstd.url = "github:tkr-sh/rstd";
    };

    outputs =
        {
            nixpkgs,
            rstd,
            ...
        }:
        let
            lib = nixpkgs.lib;
            forAllSystems = f: lib.genAttrs lib.systems.flakeExposed (s: f nixpkgs.legacyPackages.${s});

            dayFiles = lib.filter (n: lib.hasSuffix ".nix" n) (builtins.attrNames (builtins.readDir ./days));

            results = lib.listToAttrs (
                lib.concatMap (
                    file:
                    let
                        dayNb = lib.removeSuffix ".nix" file;
                        test = "test${dayNb}";
                        official = "day${dayNb}";
                        basePath = ./inputs/${dayNb};
                    in
                    [
                        {
                            name = official;
                            value = import ./days/${file} {
                                input = builtins.readFile (basePath + "/long.txt") |> rstd.lib.str.trim;
                                rstd = rstd.lib;
                            };
                        }
                        {
                            name = test;
                            value = import ./days/${file} {
                                input = builtins.readFile (basePath + "/short.txt") |> rstd.lib.str.trim;
                                rstd = rstd.lib;
                            };
                        }
                    ]
                ) dayFiles
            );

            watchApp =
                pkgs: file:
                let
                    dayNb = lib.removeSuffix ".nix" file;
                    name = "watch${dayNb}";
                    toml = pkgs.formats.toml { };
                    mkJob = command: {
                        inherit command;
                        watch = [
                            "days/${dayNb}.nix"
                            "inputs/${dayNb}"
                        ];
                        default_watch = false;
                        need_stdout = true;
                        scroll_anchor = "last";
                    };
                    baconConfig = toml.generate "bacon-${name}.toml" {
                        default_job = "test";
                        jobs = {
                            test = mkJob [
                                "nix"
                                "run"
                                ".#test${dayNb}"
                            ];
                            official = mkJob [
                                "nix"
                                "run"
                                ".#day${dayNb}"
                            ];
                        };
                        keybindings = {
                            t = "job:test";
                            o = "job:official";
                        };
                    };
                in
                {
                    name = name;
                    value = {
                        type = "app";
                        program = toString (
                            pkgs.writeShellScript name ''
                                export BACON_CONFIG=${baconConfig}
                                exec ${pkgs.bacon}/bin/bacon
                            ''
                        );
                    };
                };

            genFlags =
                day:
                {
                    s = "/home/dev/.ssh/aoc-cookie";
                    year = 2026;
                    day = day;
                    input-file = "inputs/${lib.fixedWidthNumber 2 day}/long.txt";
                    puzzle-file = "puzzles/${lib.fixedWidthNumber 2 day}.md";
                }
                |> lib.cli.toCommandLineShellGNU { };
        in
        {
            aoc = results;

            packages = forAllSystems (
                pkgs: (lib.mapAttrs (name: result: pkgs.writeText "${name}.json" (builtins.toJSON result)) results)
            );

            apps = forAllSystems (
                pkgs:
                (lib.mapAttrs (name: result: {
                    type = "app";
                    program = toString (
                        pkgs.writeShellScript name ''
                            cat ${pkgs.writeText "${name}.json" (builtins.toJSON result)}
                        ''
                    );
                }) results)
                // lib.listToAttrs (map (watchApp pkgs) dayFiles)
                // {
                    new =
                        let
                            nextDay =
                                lib.toIntBase10 (
                                    lib.removeSuffix ".nix" (
                                        builtins.toString (
                                            lib.last (lib.sort builtins.lessThan (builtins.attrNames (builtins.readDir ./days)))
                                        )
                                    )
                                )
                                + 1;

                            nextDayString = lib.fixedWidthNumber 2 nextDay;
                        in
                        {
                            type = "app";
                            program = "${pkgs.writeShellScript "new" ''
                                cp ${./template.nix} days/${nextDayString}.nix
                                chmod +w days/${nextDayString}.nix
                                mkdir -p inputs/${nextDayString} puzzles
                                aoc download -m ${genFlags nextDay}
                                SHORT="$(sed -n '1,/^```/d;/^```/q;p' puzzles/${nextDayString}.md)"
                                printf '%s\n' "$SHORT" > inputs/${nextDayString}/short.txt
                                touch inputs/${nextDayString}/long.txt
                                echo 'Created ${nextDayString}'
                                git add ./days/${nextDayString}.nix ./inputs/${nextDayString} ./puzzles/${nextDayString}.md
                                nix run .#watch${nextDayString}
                            ''}";
                        };
                }
            );

            devShells = forAllSystems (
                pkgs:
                let
                    completionItems =
                        let
                            directApi = builtins.removeAttrs rstd.lib.api [ "modules" ];
                        in
                        builtins.map (
                            name:
                            let
                                doc = directApi.${name};
                            in
                            {
                                inherit name;
                                insertText = name;
                                filterText = name;
                                detail = doc.signature;
                                labelDetails.description = "rstd";
                                documentation = {
                                    kind = "markdown";
                                    value = ''
                                        ${doc.description}
                                        ```nix
                                        ${doc.example}
                                        ```
                                    '';
                                };
                                data.module = doc.module;
                            }
                        ) (builtins.attrNames directApi);
                    completionManifest = pkgs.writeText "rstd-completions.json" (builtins.toJSON completionItems);
                in
                {
                    default = pkgs.mkShell {
                        packages = with pkgs; [
                            aoc-cli
                            ripgrep
                            fd
                            nixfmt
                            bacon
                        ];

                        env.RSTD_COMPLETION_MANIFEST = "${completionManifest}";
                    };
                }
            );

            formatter = forAllSystems (
                pkgs:
                pkgs.writeShellApplication {
                    name = "nixfmt";
                    runtimeInputs = [ pkgs.nixfmt ];
                    text = "exec nixfmt --indent 4 flake.nix template.nix days/*.nix";
                }
            );
        };
}
