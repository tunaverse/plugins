# markdown

Turns Markdown text into buffer content of node kinds this plugin draws, or into HTML for a kind's draw procedure, through the `(md4c)` library. Raw HTML shows as text, and a link is kept only when `browse-url:openable?` accepts its address. Text still being written can be read with what is open at its end closed.

It is also the major mode for Markdown files, `markdown:mode`, derived from `text:mode`: it colours a file's text from md4c's parse in a highlighting job, and each fenced code block and the front matter as their language, lists its headings as an outline, follows links and toggles task boxes on a click, and keeps a hard break's spaces on `RET`. The parse is the plain library `(markdown highlight)`.

The language server [marksman](https://github.com/artempyanykh/marksman) serves Markdown files once the configuration starts `lsp` in them, `(hooks:add! markdown:mode-hook lsp:ensure)` in this plugin's `config` clause after `lsp`'s line, as `init.example.ss` does, and its program is on the `PATH`, as its installation page says: `brew install marksman` on macOS or Linux, `nix-env -iA nixpkgs.marksman` with Nix, or the binary for your system from its releases page, renamed `marksman`, made executable and put in a folder on the `PATH`, such as `~/.local/bin`.
