# Castam for Visual Studio Code

Language support for Castam (`.ctm` files), backed by `castam lsp`.

## Features

- Syntax highlighting for `.ctm`, `.d.ctm`, and `.ffi.ctm` files
- Syntax highlighting for `ctm` / `castam` fenced code blocks in Markdown files and the Markdown preview
- Language configuration for comments, brackets, and auto-closing pairs
- Diagnostics, completion, hover, definition, references, rename, signature help
- Document symbols, workspace symbols, formatting, code actions, inlay hints
- Semantic tokens highlighting

## Server path

The extension launches the executable configured by `castam.server.path` with the `lsp` argument. The default is `castam`, which is resolved via `PATH`.

If your `castam` executable is elsewhere, configure `castam.server.path`, for example:

```json
{
  "castam.server.path": "/Users/me/Code/Castam/impl/cl/dist/castam"
}
```

The setting supports `~` and `${workspaceFolder}` expansion. Use the command **Castam: Restart Language Server** after rebuilding the server binary.

## Development

```bash
cd editors/vscode
npm install
npm run compile
```

To build an installable VSIX:

```bash
npm run package
code --install-extension castam-0.1.1.vsix
```

Open `editors/vscode` in VS Code and press `F5` to launch the Extension Development Host.
