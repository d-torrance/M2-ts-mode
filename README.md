Tree-sitter Mode for Macaulay2
==============================

`M2-ts-mode` is a major mode for editing Macaulay2 source that uses
[tree-sitter](https://tree-sitter.github.io/) for syntax highlighting,
indentation, Imenu, and defun navigation. It is derived from `M2-mode`, from the
[`M2`](https://github.com/Macaulay2/M2-emacs) package, so the commands for
sending code to a Macaulay2 session, the key bindings, the Macaulay2 menu,
completion, and `M2-mode-hook` all carry over. `M2-ts-mode-hook` runs after
`M2-mode-hook`.

## Requirements

- Emacs 29.1 or later, built with tree-sitter support. `M-: (treesit-available-p)`
  should return `t`.
- The [`M2`](https://github.com/Macaulay2/M2-emacs) package, version 1.26.11 or
  later.
- The [Macaulay2 tree-sitter grammar](https://github.com/AlexanderGolys/tree-sitter-macaulay2)
  by Alexander Golys, which needs libtree-sitter 0.25 or later (see below).

## Installation

### Installing from the Macaulay2 package archive

Macaulay2 hosts a package archive containing `M2-ts-mode`, `M2`, and related
packages. Add it to your Emacs init file:

```elisp
(require 'package)
(add-to-list 'package-archives
             '("M2" . "https://macaulay2.com/Repositories/Emacs/") t)
```

Then run `M-x package-refresh-contents` followed by
`M-x package-install RET M2-ts-mode RET`, which also installs `M2` if needed.

### Installing the grammar

`M2-ts-mode` tells Emacs where to find the grammar, so after loading it, run:

```
M-x treesit-install-language-grammar RET macaulay2 RET
```

This needs Git and a C compiler, and installs the grammar in
`~/.emacs.d/tree-sitter`.

#### Older libtree-sitter versions

The grammar is generated for tree-sitter ABI 15, which libtree-sitter 0.25 and
later can load. If your Emacs is linked against an older libtree-sitter (for
example, Ubuntu 24.04's 0.20.8), the grammar installs but fails to load with
`(treesit-load-language-error version-mismatch 15)`. `M-: (treesit-library-abi-version)`
shows the newest ABI your Emacs can load.

As a workaround, you can regenerate the grammar for ABI 14 with the
[tree-sitter CLI](https://github.com/tree-sitter/tree-sitter/tree/master/crates/cli)
in a clone of the
[grammar's repository](https://github.com/AlexanderGolys/tree-sitter-macaulay2):

```bash
tree-sitter generate --abi 14
tree-sitter build -o ~/.emacs.d/tree-sitter/libtree-sitter-macaulay2.so
```

## Usage

`M2-ts-mode` is opt-in. To use it in place of `M2-mode` for `.m2` files, add this
to your Emacs init file:

```elisp
(add-to-list 'major-mode-remap-alist '(M2-mode . M2-ts-mode))
```

In Emacs 31 and later, you can instead add `M2-ts-mode` to
`treesit-enabled-modes` (`M-x customize-option RET treesit-enabled-modes`), or
set it to `t` to enable all tree-sitter modes.

If the grammar isn't available, `M2-ts-mode` falls back to the syntax
highlighting and indentation of `M2-mode`.

For an overview of what tree-sitter modes offer and how to configure them, see
Mastering Emacs's
[How to Get Started with Tree-Sitter](https://www.masteringemacs.org/article/how-to-get-started-tree-sitter).

### Language server

To use the [Macaulay2 language server](https://github.com/Macaulay2/M2-emacs#language-server-support)
with Eglot, call `M2-register-eglot` as usual; it covers `M2-ts-mode` too. With
lsp-mode, call `M2-ts-mode-register-lsp` instead of `M2-register-lsp`, after
loading lsp-mode:

```elisp
(with-eval-after-load 'lsp-mode
  (M2-ts-mode-register-lsp))
```

## License

`M2-ts-mode` is licensed under the GNU General Public License, version 3 or
later; see [`LICENSE`](LICENSE).

## Contributing

Contributions are welcome! Please submit pull requests.
