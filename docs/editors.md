# Editors

`lynh lsp` is a language server for any editor that has a client for one. It reads and writes on stdin and stdout.

- **Errors** as you type: Lyn's own, and those of GHC a moment later. The text in the editor counts, not what is saved.
- **Words** to complete: your functions, components and what they take, fields of records, the functions of Lyn, lines with `@`
- **The type** of the name under the pointer, and what its comment says
- **The definition** of a name, in your files and in Lyn's library
- **An outline** of the components and functions of a file

It doesn't rename or format. It compiles in a temporary folder of its own and doesn't touch the project.

## Neovim

```lua
vim.filetype.add({ extension = { lynh = 'lynh', lhas = 'lynh' } })
vim.api.nvim_create_autocmd('FileType', {
  pattern = 'lynh',
  callback = function(args)
    vim.lsp.start({
      name = 'lynh',
      cmd = { '/path/to/lyn-haskell/bin/lynh', 'lsp' },
      root_dir = vim.fs.root(args.buf, { 'lyn.json', '.git' }),
    })
  end,
})
```

## Helix

```toml
[language-server.lynh]
command = "/path/to/lyn-haskell/bin/lynh"
args = ["lsp"]

[[language]]
name = "lynh"
scope = "source.lynh"
file-types = ["lynh", "lhas"]
language-servers = ["lynh"]
```

These two haven't been tried by a test; the server itself is, by `tests/test_lsp.mjs`. Lyn's extension for VS Code doesn't know `.lynh` yet.
