{
  flake.modules.homeManager.dev =
    {
      pkgs,
      config,
      lib,
      sources,
      ...
    }:
    let
      emacs-base =
        # if pkgs.stdenv.hostPlatform.isDarwin then
        #   pkgs.emacs-macport.override {
        #     withNativeCompilation = true;
        #     withTreeSitter = true;
        #     withSQLite3 = true;
        #   }
        # else
        pkgs.emacs-gtk.override {
          withNativeCompilation = true;
          withTreeSitter = true;
          withSQLite3 = true;
        };

      emacsPackages =
        epkgs: with epkgs; [
          # Core framework
          use-package
          minions
          bind-key
          pdf-tools
          envrc
          better-defaults

          # Modern completion framework (Vertico ecosystem)
          vertico
          consult
          consult-gh
          consult-gh-embark
          consult-gh-forge
          consult-gh-with-pr-review
          consult-yasnippet
          embark
          embark-consult
          marginalia
          orderless
          helpful

          # Completion UI (Ultimate Corfu setup)
          corfu
          corfu-terminal # Terminal support for Emacs 30
          popon # Required dependency for corfu-terminal
          cape
          kind-icon # Beautiful completion icons
          wgrep

          # keys
          meow
          repeat-fu
          pkgs.local.meow-treesitter
          which-key

          logview

          # LSP integration (Pure Corfu approach - no LSP-UI)
          lsp-mode
          consult-lsp
          lsp-haskell

          # Programming languages
          ## formatting
          apheleia
          ## elisp
          highlight-quoted
          highlight-defined
          suggest

          # Tree-sitter grammars (from emacs-overlay)
          treesit-auto
          tree-sitter-langs
          (treesit-grammars.with-grammars (p: [
            p.tree-sitter-bash
            p.tree-sitter-dockerfile
            p.tree-sitter-elisp
            p.tree-sitter-markdown
            p.tree-sitter-markdown-inline
            p.tree-sitter-nix
            p.tree-sitter-python
            p.tree-sitter-rust
            p.tree-sitter-toml
            p.tree-sitter-yaml
            p.tree-sitter-go
            p.tree-sitter-gowork
            p.tree-sitter-gomod
            p.tree-sitter-json
            p.tree-sitter-sql
            p.tree-sitter-just
            p.tree-sitter-haskell
            p.tree-sitter-proto
            p.tree-sitter-scheme
            p.tree-sitter-janet-simple
            p.tree-sitter-elm
            p.tree-sitter-tsx
            p.tree-sitter-typescript
            p.tree-sitter-nu
          ]))

          ob-nix
          pkgs.local.ob-janet
          janet-mode
          pkgs.local.janet-lsp-el
          go-mode
          lua-mode
          rust-mode
          rustic
          web-mode
          nix-mode
          yaml-mode
          json-mode
          markdown-mode
          protobuf-ts-mode
          consult-hoogle
          haskell-ts-mode
          haskell-mode
          geiser-chez
          terraform-mode
          wgsl-mode
          elm-mode
          dhall-mode
          fancy-compilation
          nushell-ts-mode

          exercism

          # Git integration
          magit
          pr-review
          magit-section
          git-timemachine
          forge
          git-link
          diff-hl
          pkgs.local.majutsu

          # Project management
          projectile
          consult-projectile
          dashboard
          perspective
          persp-projectile
          pkgs.local.linear-emacs
          pkgs.local.feature-mode
          inheritenv

          # Org mode
          epkgs.org
          ox-hugo
          ox-gfm
          ox-slack
          ob-http
          ob-sql-mode
          org-tree-slide

          org-contrib
          org-contacts
          org-cliplink
          org-modern
          org-remark
          elfeed
          elfeed-org
          elfeed-goodies
          gnuplot
          slack
          oauth2

          # UI enhancements
          modus-themes
          doom-modeline
          all-the-icons
          all-the-icons-dired
          rainbow-mode

          # AI
          agent-shell

          # Terminal integration
          vterm
          clipetty # OSC 52 clipboard support for universal clipboard integration

          # Utilities
          smartparens
          rainbow-delimiters
          ws-butler
          editorconfig
          flycheck
          yasnippet
          yasnippet-snippets
          yatemplate
          smart-jump
          solo-rpg
          pkgs.local.structured-log-mode
          ledger-mode
          flycheck-hledger

          # My packages
          pkgs.local.vaarn
        ];

      packageOverrides = self: super: {
        org = super.elpaPackages.org;
        pr-review = pkgs.local.pr-review;
      };

      # Build final Emacs with all packages
      myEmacs = ((pkgs.emacsPackagesFor emacs-base).overrideScope packageOverrides).emacsWithPackages emacsPackages;

      tex = (
        pkgs.texlive.combined.scheme-full.withPackages (
          ps: with ps; [
            dvisvgm
            dvipng # for preview and export as html
            wrapfig
            amsmath
            ulem
            hyperref
            capt-of
          ]
        )
      );
      # Development tools and LSP servers
      devPackages = with pkgs; [
        # LSP servers and tools
        eslint
        nixd

        # LSP Performance booster (2-10x faster LSP)
        emacs-lsp-booster

        # Formatters
        prettier

        # Essential tools
        silver-searcher-ng

        # latex
        tex
      ];

    in
    {
      home.packages = devPackages ++ [ myEmacs ];

      # Install nix-vanilla configuration files
      home.file.".config/emacs/init.el".source = ./init.el;
      home.file.".config/emacs/config.org" = {
        source = ./config.org;
        force = true;
      };
      home.file.".config/emacs/early-init.el".source = ./early-init.el;
      home.file.".config/emacs/org/autoloads.el".source = ./org/autoloads.el;
      home.file.".config/emacs/templates" = {
        source = ./templates;
        recursive = true;
      };

      launchd.agents."emacs" = lib.mkIf pkgs.stdenv.hostPlatform.isDarwin {
        enable = true;
        config = {
          ProgramArguments = [
            "${myEmacs}/Application/Emacs.app/Contents/MacOS/Emacs"
            "--fg-daemon"
          ];
          KeepAlive = true;
          # launchd's default soft limit is 256 open files, which file
          # watchers (LSP, auto-revert, dired) quickly exhaust.
          SoftResourceLimits.NumberOfFiles = 10240;
          HardResourceLimits.NumberOfFiles = 10240;
        };
      };

    };

  flake.modules.homeManager.linux = {
    xdg.desktopEntries.vanilla-emacs = {
      name = "Vanilla Emacs";
      genericName = "Emacs with nix";
      exec = "emacs --init-directory .config/emacs/";
      terminal = false;
      categories = [ "System" ];
      mimeType = [ "text/org" ];
    };
  };
}
