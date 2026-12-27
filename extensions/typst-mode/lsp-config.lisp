(uiop:define-package :lem-typst-mode/lsp-config
  (:use :cl))
(in-package :lem-typst-mode/lsp-config)

(lem-lsp-mode:define-language-spec (typst-spec lem-typst-mode:typst-mode)
  :language-id "typst"
  :root-uri-patterns '("typst.toml" ".git")
  ;; The Unix PTY merges stderr into the JSON-RPC stream.
  :command (lambda ()
             (if (and (uiop:os-unix-p) (lem:exist-program-p "tinymist"))
                 '("sh" "-c" "exec tinymist lsp 2>/dev/null")
                 '("tinymist" "lsp")))
  :install-command "cargo install --git https://github.com/Myriad-Dreamin/tinymist --locked tinymist-cli"
  :readme-url "https://github.com/Myriad-Dreamin/tinymist"
  :connection-mode :stdio)
