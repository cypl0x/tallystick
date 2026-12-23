/-
How the panel looks. Everything is a class and every colour a variable, so a sheet of the
user's own (`~/.config/tallystick/style.css`) can change either without restating the rest.
-/
namespace Panel.Style

/-- The built-in sheet: the colours of doom-one. -/
def default : String := "
:root {
  --ts-bg: #282c34;
  --ts-bg-deep: #1c1f24;
  --ts-border: #3f444a;
  --ts-fg: #bbc2cf;
  --ts-fg-bright: #dfdfdf;
  --ts-dim: #73797e;
  --ts-accent: #51afef;
  --ts-ok: #98be65;
  --ts-warning: #ecbe7b;
  --ts-critical: #ff6c6b;
  --ts-radius: 14px;
}

window.tallystick { background: transparent; }

.tallystick .panel {
  background: var(--ts-bg);
  color: var(--ts-fg);
  border: 1px solid var(--ts-border);
  border-radius: var(--ts-radius);
  padding: 16px 18px 12px 18px;
  font-size: 13px;
  font-feature-settings: 'tnum';
}

.tallystick .title { color: var(--ts-fg-bright); font-size: 17px; font-weight: 700; }

.tallystick .badge {
  background: alpha(var(--ts-accent), 0.14);
  color: var(--ts-accent);
  border-radius: 99px;
  padding: 2px 10px;
  font-size: 11px;
  font-weight: 700;
}

.tallystick button {
  background: none;
  border: none;
  box-shadow: none;
  outline: none;
  min-height: 0;
  min-width: 0;
  color: var(--ts-dim);
  border-radius: 8px;
  padding: 4px 12px;
  font-weight: 600;
}
.tallystick button:hover { color: var(--ts-fg-bright); background: alpha(var(--ts-fg), 0.06); }
.tallystick button.tab.active { color: var(--ts-fg-bright); background: var(--ts-border); }
.tallystick button.tab.warning { box-shadow: inset 0 -2px var(--ts-warning); }
.tallystick button.tab.critical { box-shadow: inset 0 -2px var(--ts-critical); }
.tallystick button.quiet { padding: 2px 6px; font-weight: 400; }

.tallystick .section {
  color: var(--ts-dim);
  font-size: 11px;
  font-weight: 700;
  letter-spacing: 1.5px;
  margin-top: 6px;
}
.tallystick .dim { color: var(--ts-dim); font-size: 12px; }
.tallystick .tiny { color: var(--ts-dim); font-size: 10px; }
.tallystick .name { color: var(--ts-fg-bright); }
.tallystick .amount { color: var(--ts-fg); }

.tallystick .percent { font-weight: 700; color: var(--ts-accent); }
.tallystick .percent.warning { color: var(--ts-warning); }
.tallystick .percent.critical { color: var(--ts-critical); }

.tallystick levelbar trough {
  background: var(--ts-bg-deep);
  border: none;
  border-radius: 99px;
  padding: 0;
  min-height: 7px;
}
.tallystick levelbar block { border: none; border-radius: 99px; min-height: 7px; min-width: 0; }
.tallystick levelbar block.filled { background: var(--ts-accent); }
.tallystick levelbar block.empty { background: transparent; }
.tallystick levelbar.warning block.filled { background: var(--ts-warning); }
.tallystick levelbar.critical block.filled { background: var(--ts-critical); }
.tallystick levelbar.thin trough, .tallystick levelbar.thin block { min-height: 4px; }
.tallystick levelbar.thin block.filled { background: alpha(var(--ts-accent), 0.75); }

.tallystick .day .bar { background: alpha(var(--ts-accent), 0.45); border-radius: 4px; min-width: 18px; }
.tallystick .day .bar.none { background: var(--ts-bg-deep); }
.tallystick .day.today .bar { background: var(--ts-accent); }
.tallystick .day.today .weekday { color: var(--ts-fg-bright); font-weight: 700; }

.tallystick .notice {
  background: alpha(var(--ts-warning), 0.10);
  border-radius: 8px;
  padding: 8px 10px;
}
.tallystick .notice .status { color: var(--ts-warning); font-weight: 700; }

.tallystick separator { background: var(--ts-border); min-height: 1px; margin: 4px 0; }
.tallystick tooltip { background: var(--ts-bg-deep); color: var(--ts-fg); border: 1px solid var(--ts-border); border-radius: 8px; }
.tallystick scrolledwindow undershoot, .tallystick scrolledwindow overshoot { background: none; }
"

end Panel.Style
