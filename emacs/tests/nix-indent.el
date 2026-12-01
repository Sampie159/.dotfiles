;;; nix-indent.el --- Check nixfmt-style nix indentation -*- lexical-binding: t; -*-
;; Run from the dotfiles root:
;; emacs --batch -Q -l emacs/config.el -l emacs/tests/nix-indent.el
;; Types nixfmt-formatted code without indentation, then reindents it, and expects
;; nixfmt's layout both ways.

(require 'nix-ts-mode)

(defconst nix-indent-test--expected
  '("{"
    "  lib,"
    "  pkgs,"
    "  ..."
    "}:"
    "let"
    "  fromInput ="
    "    epkgs: name:"
    "    epkgs.trivialBuild {"
    "      pname = name;"
    "      src = inputs.${name};"
    "    };"
    "in"
    "{"
    "  plugins ="
    "    with pkgs.vimPlugins;"
    "    ["
    "      baleia-nvim"
    "    ]"
    "    ++ fromInputs;"
    ""
    "  xdg.configFile ="
    "    lib.genAttrs"
    "      ["
    "        \"emacs/init.el\""
    "      ]"
    "      (path: {"
    "        source = link path;"
    "      });"
    "  x ="
    "    if a then"
    "      b"
    "    else"
    "      c;"
    "  script = ''"
    "    echo \"{\""
    "  '';"
    "}"))

(defun nix-indent-test--check (name)
  (let ((got (split-string (buffer-string) "\n")))
    (seq-do-indexed
     (lambda (line i)
       (unless (equal (nth i got) line)
         (error "%s line %d: expected %S, got %S" name (1+ i) line (nth i got))))
     nix-indent-test--expected)))

(let ((typed (mapcar #'string-trim nix-indent-test--expected)))
  (with-current-buffer (switch-to-buffer "test.nix")
    (nix-ts-mode)
    (execute-kbd-macro (string-join typed "\r"))
    (nix-indent-test--check "typed")
    (erase-buffer)
    (insert (string-join typed "\n"))
    (indent-region (point-min) (point-max))
    (nix-indent-test--check "reindent")))

(message "nix-indent: ok")
;;; nix-indent.el ends here
