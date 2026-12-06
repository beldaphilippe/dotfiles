;; -*- lexical-binding: t; -*-

(use-package yaml-ts-mode
  :defer t
  :mode ("\\.yaml\\'")
  :config
  (ts-add-lang 'yaml "https://github.com/tree-sitter-grammars/tree-sitter-yaml" nil nil nil)
  )
