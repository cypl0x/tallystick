# The home-manager module: `imports = [ tallystick.homeManagerModules.default ];`
self:
{ config, lib, pkgs, ... }:
let
  cfg = config.programs.tallystick;
  panelArgs = lib.escapeShellArgs (
    [ "--place" cfg.panel.place "--margin" (toString cfg.panel.margin) "--width" (toString cfg.panel.width) ]
    ++ lib.optional cfg.panel.stay "--stay"
  );
in
{
  options.programs.tallystick = {
    enable = lib.mkEnableOption "tallystick, agent usage at a glance";

    package = lib.mkOption {
      type = lib.types.package;
      default = self.packages.${pkgs.stdenv.hostPlatform.system}.default;
      defaultText = lib.literalExpression "tallystick.packages.\${system}.default";
      description = "The tallystick package.";
    };

    collect = {
      enable = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = ''
          Whether to measure in the background, with a systemd user timer. Without it the
          records are only as fresh as the last time the panel was shown.
        '';
      };
      interval = lib.mkOption {
        type = lib.types.str;
        default = "5min";
        example = "2min";
        description = ''
          The time between two measurements, as systemd writes time spans. The services that
          are asked answer 429 to a client that asks too often; tallystick then keeps the last
          answer and waits as long as it is told to.
        '';
      };
      agents = lib.mkOption {
        type = lib.types.listOf lib.types.str;
        default = [ ];
        example = [ "claude" ];
        description = "The agents to measure; all there is a collector for when empty.";
      };
      path = lib.mkOption {
        type = lib.types.listOf lib.types.package;
        default = [ ];
        example = lib.literalExpression "[ pkgs.codex ]";
        description = ''
          Packages for the collectors' PATH. Codex's limits are asked from `codex` itself; it is
          also looked for in the profile of the user and of the system.
        '';
      };
      claudeDirs = lib.mkOption {
        type = lib.types.listOf lib.types.str;
        default = [ ];
        example = [ "~/.local/share/transcripts/server/claude/projects" ];
        description = ''
          More directories of Claude Code transcripts to count, beside
          {file}`~/.claude/projects`: those of the same account on other machines, copied here.
          A transcript that is in two of them is counted once.
        '';
      };
      codexDirs = lib.mkOption {
        type = lib.types.listOf lib.types.str;
        default = [ ];
        example = [ "~/.local/share/transcripts/server/codex/sessions" ];
        description = "More directories of Codex rollouts to count, beside {file}`~/.codex/sessions`.";
      };
    };

    panel = {
      place = lib.mkOption {
        type = lib.types.enum [ "top-right" "top-left" "bottom-right" "bottom-left" "top" "bottom" ];
        default = "top-right";
        description = "The corner or edge of the screen the panel is pinned to.";
      };
      margin = lib.mkOption {
        type = lib.types.ints.unsigned;
        default = 8;
        description = "The gap between the panel and the screen's edge, in pixels.";
      };
      width = lib.mkOption {
        type = lib.types.ints.positive;
        default = 380;
        description = "The width of the panel, in pixels.";
      };
      stay = lib.mkOption {
        type = lib.types.bool;
        default = false;
        description = "Whether the panel stays when a button is pressed beside it, leaving the keyboard to other windows.";
      };
      service = lib.mkOption {
        type = lib.types.bool;
        default = false;
        description = ''
          Whether to keep the panel running, hidden, from the start of the graphical session.
          Without it the first toggle starts it, a tenth of a second later than the following.
        '';
      };
    };

    style = lib.mkOption {
      type = lib.types.nullOr lib.types.lines;
      default = null;
      example = ''
        :root { --ts-accent: #c678dd; --ts-radius: 6px; }
      '';
      description = ''
        A style sheet laid over the built-in one, written to
        {file}`$XDG_CONFIG_HOME/tallystick/style.css`.
      '';
    };

    toggleCommand = lib.mkOption {
      type = lib.types.str;
      readOnly = true;
      description = ''
        The command that shows or hides the panel, with the options above: for a key binding, or
        the `on-click` of a Waybar module.
      '';
    };
  };

  config = lib.mkIf cfg.enable {
    programs.tallystick.toggleCommand = "${lib.getExe cfg.package} panel --toggle ${panelArgs}";

    home.packages = [ cfg.package ];

    xdg.configFile."tallystick/style.css" = lib.mkIf (cfg.style != null) { text = cfg.style; };

    # Read by every run, whoever starts it: the timer, the panel, a click on the bar.
    xdg.configFile."tallystick/config.json" =
      lib.mkIf (cfg.collect.claudeDirs != [ ] || cfg.collect.codexDirs != [ ])
        { text = builtins.toJSON { inherit (cfg.collect) claudeDirs codexDirs; }; };

    systemd.user.services.tallystick-collect = lib.mkIf cfg.collect.enable {
      Unit.Description = "Measure agent usage for tallystick";
      Service = {
        Type = "oneshot";
        ExecStart = "${lib.getExe cfg.package} collect ${lib.escapeShellArgs cfg.collect.agents}";
        Environment = [
          "PATH=${lib.makeBinPath cfg.collect.path}:%h/.nix-profile/bin:/etc/profiles/per-user/%u/bin:/run/current-system/sw/bin"
        ];
        # A measurement is a favour, not a duty: it never competes with work.
        Nice = 10;
        TimeoutStartSec = 120;
      };
    };

    systemd.user.timers.tallystick-collect = lib.mkIf cfg.collect.enable {
      Unit.Description = "Measure agent usage for tallystick, regularly";
      Timer = {
        OnStartupSec = "20s";
        OnUnitInactiveSec = cfg.collect.interval;
      };
      Install.WantedBy = [ "timers.target" ];
    };

    systemd.user.services.tallystick-panel = lib.mkIf cfg.panel.service {
      Unit = {
        Description = "tallystick panel";
        PartOf = [ "graphical-session.target" ];
        After = [ "graphical-session.target" ];
      };
      Service = {
        ExecStart = "${lib.getExe cfg.package} panel --hidden ${panelArgs}";
        Restart = "on-failure";
      };
      Install.WantedBy = [ "graphical-session.target" ];
    };
  };
}
