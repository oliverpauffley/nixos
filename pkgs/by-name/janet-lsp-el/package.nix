{
  emacsPackages,
  fetchFromGitea,
}:
emacsPackages.trivialBuild rec {
  pname = "janet-lsp.el";
  version = "latest";
  src = fetchFromGitea {
    domain = "codeberg.org";
    owner = "rafaelm70";
    repo = "janet-lsp.el";
    rev = "91a73111629f9239373579bd3a62ceb93b124c1f";
    hash = "sha256-YalgYUUiuOiDxyB3RBRgvFH4ltHLXnsIRu+Gvp3IQFI=";
  };
  # upstream defines janet-lsp-mode twice; the second references an undefined
  # janet-lsp-mode-map, which makes loading the file fail with void-variable.
  postPatch = ''
    substituteInPlace janet-lsp.el --replace-fail "  :keymap janet-lsp-mode-map" ""
  '';
  # elisp dependencies
  propagatedUserEnvPkgs = with emacsPackages; [
    lsp-mode
    janet-mode
  ];
  buildInputs = propagatedUserEnvPkgs;
}
