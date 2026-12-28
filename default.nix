# A fork of crdt.el which supports offline editing. See README.org.
#
# To build this for a specific Emacs, override emacsPackages.
{ pkgs, lib, ... }:

lib.makeOverridable (
  { emacsPackages }:

  emacsPackages.trivialBuild {
    pname = "crdt";
    version = "0.3.11-durable";

    src = lib.sourceFilesBySuffices ./. [ ".el" ];

    doCheck = true;
    checkPhase = ''
      runHook preCheck
      HOME=$(mktemp -d) emacs -Q --batch -L . -l crdt-durable-test \
        -f ert-run-tests-batch-and-exit
      runHook postCheck
    '';

    meta.license = lib.licenses.gpl3Plus;
  }
) { inherit (pkgs) emacsPackages; }
