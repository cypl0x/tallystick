{
  lib,
  leanPackages,
  pkg-config,
  wrapGAppsHook4,
  gtk4,
  gtk4-layer-shell,
  curl,
}:
(leanPackages.buildLakePackage {
  pname = "tallystick";
  version = "0.1.0";
  src = lib.fileset.toSource {
    root = ../.;
    fileset = lib.fileset.unions [
      ../lakefile.lean
      ../lake-manifest.json
      ../lean-toolchain
      ../c
      ../Tallystick
      ../Tallystick.lean
      ../Gtk.lean
      ../Panel
      ../Panel.lean
      ../Main.lean
      ../Tests.lean
      ../Tasks.lean
      ../test
    ];
  };
  # An application: only the executables are installed.
  isLibrary = false;
  # No Lake dependencies, so the build needs no network.
  lakeHash = null;
  buildTargets = [ "tallystick" "tests" ];
  nativeBuildInputs = [ pkg-config wrapGAppsHook4 ];
  doCheck = true;
  checkPhase = ''
    runHook preCheck
    lake test --no-ansi
    runHook postCheck
  '';
  meta = {
    description = "Agent usage at a glance: Claude Code and Codex limits and tokens in a GTK4 panel";
    homepage = "https://github.com/cypl0x/tallystick";
    license = lib.licenses.mit;
    mainProgram = "tallystick";
    platforms = lib.platforms.linux;
  };
}).overrideAttrs (old: {
  # buildLakePackage sets buildInputs itself, so the C libraries are added afterwards.
  buildInputs = (old.buildInputs or [ ]) ++ [ gtk4 gtk4-layer-shell ];
  # The usage endpoints are asked with curl.
  preFixup = (old.preFixup or "") + ''
    gappsWrapperArgs+=(--prefix PATH : ${lib.makeBinPath [ curl ]})
  '';
  postInstall = (old.postInstall or "") + ''
    rm -f $out/bin/tests
  '';
})
