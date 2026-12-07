{
  lib,
  stdenvNoCC,
  makeWrapper,
  removeReferencesTo,
  installAgentSkills,
  racket,
  racketDependencies,
  bash,
  git,
}:

stdenvNoCC.mkDerivation (finalAttrs: {
  pname = "handoff";
  version = lib.head (
    builtins.match ''.*\(define version "([^"]+)"\).*'' (builtins.readFile ../info.rkt)
  );

  src = lib.fileset.toSource {
    root = ../.;
    fileset = lib.fileset.unions [
      ../handoff
      ../info.rkt
      ../workflows
      ../HANDOFF.md
      ../skills
    ];
  };

  nativeBuildInputs = [
    racket
    makeWrapper
    removeReferencesTo
    installAgentSkills
  ];
  nativeCheckInputs = [
    bash
    git
  ];

  buildPhase = ''
    runHook preBuild
    export HOME=$TMPDIR PLTADDONDIR=${racketDependencies}
    raco make -v handoff/main.rkt
    mkdir build
    raco exe -o build/handoff handoff/main.rkt
    raco distribute dist build/handoff
    runHook postBuild
  '';

  doCheck = true;
  checkPhase = ''
    runHook preCheck
    export LC_ALL=C.UTF-8
    raco test handoff/tests
    runHook postCheck
  '';

  installPhase = ''
    runHook preInstall
    cp -r dist/. $out
    wrapProgram $out/bin/handoff \
      --prefix PATH : ${
        lib.makeBinPath [
          bash
          git
        ]
      }
    runHook postInstall
  '';


  # The `raco distribute` command makes the executable self-contained, but
  # compiled code keeps source paths into Racket and its add-on directory, and
  # the launcher keeps its default collection paths. Nothing reads them at run
  # time, so remove them to avoid including the full distribution, which
  # includes GTK.
  postFixup = ''
    find $out -type f -exec remove-references-to -t ${racket} -t ${racketDependencies} {} +
  '';
  disallowedReferences = [
    racket
    racketDependencies
  ];

  doInstallCheck = true;
  installCheckPhase = ''
    runHook preInstallCheck
    export HOME=$TMPDIR
    git init -q $TMPDIR/project
    repository=$TMPDIR/project/.scratch/handoff
    mkdir -p $repository/arc
    git init -q $repository
    touch $repository/arc/start.toml
    printf '[[check]]\nid = "x"\nclaim = "holds"\ncommand = "true"\n' > $repository/arc/checks.toml
    $out/bin/handoff --repository $repository check
    $out/bin/handoff workflow list | grep -qx 'name: agent-implements'
    cmp "$($out/bin/handoff guide)" HANDOFF.md
    test "$($out/bin/handoff --version)" = "handoff ${finalAttrs.version}"
    test -f $out/share/skills/handoff/handoff-start/SKILL.md
    runHook postInstallCheck
  '';

  passthru.skills = "${finalAttrs.finalPackage}/share/skills/handoff";

  meta = {
    license = lib.licenses.mit;
    mainProgram = "handoff";
  };
})
