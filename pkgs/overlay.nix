inputs:

final: prev:

with final;

{
  # tree-sitter = prev.tree-sitter.override {
  #   extraGrammars = callPackage ./tree-sitter-grammars { } inputs;
  # };

  emacsPackagesFor =
    emacs:
    (inputs.emacs-overlay.lib.${system}.emacsPackagesFor emacs).overrideScope (
      callPackage ./emacs { inherit inputs; }
    );

  sedutil-fork = prev.sedutil.overrideAttrs (attrs: {
    version = "1.15-unstable-2024-12-04";

    src = fetchFromGitHub {
      owner = "ChubbyAnt";
      repo = "sedutil";
      rev = "9bfb5bdb706775b45a71074d5bd2268684b443dc";
      sha256 = "sha256-UJY6GbVT6HhFM5cDKbF84JtT4R7gVwE5A7S0sSLpUMU=";
    };

    meta = attrs.meta // {
      homepage = "https://sedutil.com";
      maintainers = with lib.maintainers; [ tadfisher ];
    };
  });
}
