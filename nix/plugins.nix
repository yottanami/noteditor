# Noteditor's plugins: the one list both Nix and Emacs read (ideas#1150).
#
# Nix builds the Emacs package set (nix/emacs.nix) and the launchers' PATH
# (nix/package.nix) from it, and the package writes it out as plugins.json,
# which lisp/noteditor-config.el reads to decide what to load.  A plain Nix
# file next to package.nix, not something read out of a built `src`, so the
# package evaluates with no import-from-derivation.
#
# Each entry:
#   name           the plugin; its elisp is `file' and it provides
#                  `plugins/<name>/core' with a `<name>/initialize' function
#   category       core (always on) | editor | web | languages | org | wm | theme
#   description    one line
#   emacsPackages  attribute names in emacsPackages (or in nix/emacs.nix's
#                  `extraEmacsPackages', for the ones nixpkgs doesn't have)
#   tools          nixpkgs attribute names put on the launchers' PATH,
#                  { withPackages = "python3"; packages = [ ... ]; } for an
#                  interpreter with its modules, or { firstOf = [ ... ]; } for
#                  the first of several names the nixpkgs in use has
#   env            launcher environment: NAME = { tool = "<attr>"; path = "sub/dir"; }
#   file           the elisp it loads, relative to lisp/
#   default        on unless switched off
#   sessions       which launchers load it: "editor" (noteditor), "wm" (noteditor-wm)
#
# Order is load order.
let
  both = [
    "editor"
    "wm"
  ];
  editorOnly = [ "editor" ];
  plugin =
    {
      name,
      category,
      description,
      emacsPackages ? [ ],
      tools ? [ ],
      env ? { },
      default ? true,
      sessions ? editorOnly,
    }:
    {
      inherit
        name
        category
        description
        emacsPackages
        tools
        env
        default
        sessions
        ;
      file = "plugins/${name}/core.el";
    };
in
[
  (plugin {
    name = "core";
    category = "core";
    description = "The package layer: use-package over the packages Nix provides";
    emacsPackages = [ "use-package" ];
    sessions = both;
  })
  (plugin {
    # Not "editor": no plugin shares a name with a category (ideas#1171).
    name = "basics";
    category = "editor";
    description = "Editing basics: navigation, search, windows, mode line, key hints";
    emacsPackages = [
      "exec-path-from-shell"
      "smart-mode-line"
      "discover"
      "avy"
      "ace-window"
      "ctrlf"
      "treemacs"
      "which-key"
    ];
  })
  (plugin {
    name = "project";
    category = "editor";
    description = "Projects: projectile, file search with ag and ripgrep, the project tree";
    emacsPackages = [
      "projectile"
      "projectile-ripgrep"
      "ag"
      "helm-ag"
      "treemacs-projectile"
    ];
    tools = [
      "fd"
      "silver-searcher-ng"
    ];
  })
  (plugin {
    name = "git";
    category = "editor";
    description = "Git: magit and change markers in the gutter";
    emacsPackages = [
      "magit"
      "diff-hl"
    ];
    tools = [ "openssh" ];
  })
  (plugin {
    name = "ide";
    category = "editor";
    description = "IDE: LSP, debugging, linting, completion, snippets and tree-sitter for the language plugins";
    emacsPackages = [
      "lsp-mode"
      "lsp-ui"
      "helm-lsp"
      "lsp-treemacs"
      "dap-mode"
      "hydra"
      "flycheck"
      "treesit-auto"
      "treesit-grammars.with-all-grammars"
      "company"
      "company-box"
      "yasnippet"
      "yasnippet-snippets"
      "rainbow-delimiters"
      "edbi"
    ];
  })
  (plugin {
    name = "ai";
    category = "editor";
    description = "AI pair programming with aider (aidermacs)";
    emacsPackages = [ "aidermacs" ];
  })
  (plugin {
    name = "web";
    category = "web";
    description = "Web development: HTML templates, Svelte, Haml and YAML";
    emacsPackages = [
      "web-mode"
      "svelte-mode"
      "haml-mode"
      "yaml-mode"
    ];
  })
  (plugin {
    name = "c-cpp";
    category = "languages";
    description = "C and C++: clangd and debugging with lldb";
    tools = [
      "clang-tools"
      "lldb"
    ];
  })
  (plugin {
    name = "python";
    category = "languages";
    description = "Python: pylsp and debugging with debugpy";
    tools = [
      {
        withPackages = "python3";
        packages = [
          "python-lsp-server"
          "debugpy"
        ];
      }
    ];
  })
  (plugin {
    name = "ruby";
    category = "languages";
    description = "Ruby: LSP through ruby-lsp when the project has it";
  })
  (plugin {
    name = "java";
    category = "languages";
    description = "Java: jdtls and debugging, on JDK 21 (jdtls itself runs on JDK 25)";
    emacsPackages = [ "lsp-java" ];
    tools = [
      "jdt-language-server"
      "jdk21"
    ];
    env = {
      NOTEDITOR_JDTLS_HOME = {
        tool = "jdt-language-server";
        path = "share/java/jdtls";
      };
      JAVA_HOME = {
        tool = "jdk21";
      };
      # jdtls needs a newer Java than the projects' JDK 21: since 1.64 its
      # bundles require Java 25 (ideas#1175).  It's the JDK nixpkgs' jdtls
      # depends on anyway.
      NOTEDITOR_JDTLS_JAVA = {
        tool = "jdk25";
        path = "bin/java";
      };
    };
  })
  (plugin {
    name = "typescript";
    category = "languages";
    description = "TypeScript: typescript-language-server and tsc";
    emacsPackages = [ "typescript-mode" ];
    tools = [
      "typescript-language-server"
      # TypeScript 5, not nixpkgs' `typescript' (7.0, the native compiler):
      # 7 has no tsserver, which typescript-language-server runs (ideas#1175).
      # An older nixpkgs has no `typescript_5', and its `typescript' is still
      # 5 (ideas#1184).
      {
        firstOf = [
          "typescript_5"
          "typescript"
        ];
      }
      "nodejs"
    ];
  })
  (plugin {
    name = "javascript";
    category = "languages";
    description = "JavaScript: typescript-language-server";
    tools = [
      "typescript-language-server"
      # Its tsserver, as for the typescript plugin (ideas#1175, ideas#1184).
      {
        firstOf = [
          "typescript_5"
          "typescript"
        ];
      }
      "nodejs"
    ];
  })
  (plugin {
    name = "nix";
    category = "languages";
    description = "Nix: nix-mode and the nixd language server";
    emacsPackages = [ "nix-mode" ];
    tools = [ "nixd" ];
  })
  (plugin {
    name = "wm";
    category = "wm";
    description = "The EXWM window manager: workspaces, displays, tray and launchers";
    emacsPackages = [ "exwm" ];
    tools = [
      "xrandr"
      "flameshot"
      "alacritty"
      "xdg-utils"
      "dunst"
      "xfce4-power-manager"
      "snixembed"
      "networkmanagerapplet"
      "blueman"
      "pasystray"
      "pavucontrol"
    ];
    sessions = [ "wm" ];
  })
  (plugin {
    name = "theme";
    category = "theme";
    description = "Looks: the theme, the mode line and the splash screen";
    emacsPackages = [ "dracula-theme" ];
    sessions = both;
  })
  (plugin {
    name = "org";
    category = "org";
    description = "Org mode notes with org-roam";
    emacsPackages = [ "org-roam" ];
    sessions = both;
  })
]
