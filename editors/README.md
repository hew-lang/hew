# Editor Support

Every editor below except nano and Sublime Text gets diagnostics, completion,
hover, go to definition, rename and formatting from the language server built
into `hew`: it runs `hew lsp` and needs nothing but `hew` on its `PATH`.
[Install Hew](https://github.com/hew-lang/hew/releases) first, then follow
your editor's section. The
[language server guide](../docs/dev/lsp-editor-setup.md) covers its options.

For VS Code, install the
[Hew extension](https://github.com/hew-lang/vscode-hew).

## Neovim

For Neovim 0.11 or newer, add to `~/.config/nvim/init.lua`:

```lua
vim.filetype.add({ extension = { hew = "hew" } })

vim.lsp.config("hew", {
  cmd = { "hew", "lsp" },
  filetypes = { "hew" },
  root_markers = { "hew.toml", ".git" },
})
vim.lsp.enable("hew")

-- Format on save
vim.api.nvim_create_autocmd("BufWritePre", {
  pattern = "*.hew",
  callback = function() vim.lsp.buf.format() end,
})
```

`:checkhealth vim.lsp` shows whether the server started.

For syntax highlighting, install the
[vim-hew](https://github.com/hew-lang/vim-hew) plugin, which Vim uses too:

```lua
-- lazy.nvim
{ "hew-lang/vim-hew" }
```

or the Tree-sitter grammar through the `main` branch of
[nvim-treesitter](https://github.com/nvim-treesitter/nvim-treesitter):

```lua
vim.api.nvim_create_autocmd("User", {
  pattern = "TSUpdate",
  callback = function()
    require("nvim-treesitter.parsers").hew = {
      install_info = {
        url = "https://github.com/hew-lang/tree-sitter-hew",
        queries = "queries",
      },
    }
  end,
})

vim.api.nvim_create_autocmd("FileType", {
  pattern = "hew",
  callback = function() pcall(vim.treesitter.start) end,
})
```

Then run `:TSInstall hew`.

## Helix

Add to `~/.config/helix/languages.toml`:

```toml
[language-server.hew]
command = "hew"
args = ["lsp"]

[[language]]
name = "hew"
scope = "source.hew"
file-types = ["hew"]
roots = ["hew.toml"]
comment-tokens = "//"
block-comment-tokens = { start = "/*", end = "*/" }
indent = { tab-width = 4, unit = "    " }
language-servers = ["hew"]
auto-format = true

[[grammar]]
name = "hew"
source = { git = "https://github.com/hew-lang/tree-sitter-hew", rev = "main" }
```

Build the grammar, then copy its highlighting queries from the sources Helix
fetched:

```sh
hx --grammar fetch
hx --grammar build
mkdir -p ~/.config/helix/runtime/queries/hew
cp ~/.config/helix/runtime/grammars/sources/hew/queries/*.scm \
  ~/.config/helix/runtime/queries/hew/
```

`hx --health hew` shows a tick for the language server and the highlight
queries.

## Emacs

Add to your Emacs configuration (`~/.emacs.d/init.el` or `~/.emacs`), with the
path of a checkout of this repository:

```elisp
(add-to-list 'load-path "/path/to/hew/editors/emacs")
(require 'hew-mode)
(add-hook 'hew-mode-hook #'eglot-ensure)
```

`hew-mode` highlights and indents Hew, and points Eglot, which Emacs 29 and
newer include, at `hew lsp`.

## Vim

Install [vim-hew](https://github.com/hew-lang/vim-hew) with any plugin manager
for highlighting and indentation:

```vim
" vim-plug
Plug 'hew-lang/vim-hew'
```

## nano

Add to your `~/.nanorc`:

```
include "/path/to/hew/editors/nano/hew.nanorc"
```

Or copy it to nano's system syntax directory:

```sh
sudo cp editors/nano/hew.nanorc /usr/share/nano/hew.nanorc
```

## Sublime Text

Copy the files from `editors/sublime/` into a `Hew` package directory:

```sh
# macOS
mkdir -p ~/Library/Application\ Support/Sublime\ Text/Packages/Hew
cp editors/sublime/*.{json,tmPreferences} ~/Library/Application\ Support/Sublime\ Text/Packages/Hew/

# Linux
mkdir -p ~/.config/sublime-text/Packages/Hew
cp editors/sublime/*.{json,tmPreferences} ~/.config/sublime-text/Packages/Hew/
```

## Zed

Tree-sitter support for Zed can be added via a Zed extension. See the [Zed extension docs](https://zed.dev/docs/extensions/languages) for details.
