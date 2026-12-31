# Tuna plugins

The default plugins for [Tuna](https://github.com/tunaverse/tuna).

```sh
mkdir -p "${XDG_CONFIG_HOME:-$HOME/.config}/tuna"
curl -fsSL https://raw.githubusercontent.com/tunaverse/plugins/main/init.example.ss > "${XDG_CONFIG_HOME:-$HOME/.config}/tuna/init.ss"
tuna --install
```

## Requirements

Some plugins need other programs installed:

| Plugin | Needs |
|---|---|
| ansi-colors, terminal | Zig 0.16.x (macOS 13) |
| brouter, routes | unzip, tar; make, CMake 3.18, a C compiler, pkg-config, OpenSSL, zlib, brotli and zstd development files (macOS: Homebrew's cmake, pkg-config, openssl@3, brotli, zstd; on an Intel Mac, MacPorts' cmake, pkgconfig, openssl, brotli, zstd) |
| calendar | make, CMake 3.18, a C compiler, pkg-config, OpenSSL, zlib, brotli and zstd development files (macOS: Homebrew's cmake, pkg-config, openssl@3, brotli, zstd; on an Intel Mac, MacPorts' cmake, pkgconfig, openssl, brotli, zstd) |
| database | a C compiler, make, pkg-config, OpenSSL development files (macOS: Homebrew's openssl@3; on an Intel Mac, MacPorts' openssl), curl; ssh, and docker or podman, for the connections that go through them |
| denote, grep | rg |
| difftastic | difft 0.68 |
| downloads | sha256sum, tar; CMake 3.18, a C compiler, pkg-config, OpenSSL, zlib, brotli and zstd development files (macOS: Homebrew's cmake, pkg-config, openssl@3, brotli, zstd; on an Intel Mac, MacPorts' cmake, pkgconfig, openssl, brotli, zstd) |
| git | git 2.38 |
| git-forge | gh, signed in with `gh auth login`; make, CMake 3.18, a C compiler, pkg-config, OpenSSL, zlib, brotli and zstd development files (macOS: Homebrew's gh, cmake, pkg-config, openssl@3, brotli, zstd; on an Intel Mac, MacPorts' gh, cmake, pkgconfig, openssl, brotli, zstd) |
| houses | unzip; make, CMake 3.18, a C compiler, pkg-config, OpenSSL, zlib, brotli and zstd development files (macOS: Homebrew's cmake, pkg-config, openssl@3, brotli, zstd; on an Intel Mac, MacPorts' cmake, pkgconfig, openssl, brotli, zstd) |
| ion | `ion` 2026.12.21 |
| mail | notmuch 0.34 built with sexp queries; isync 1.4.4, not 1.5.0; msmtp 1.8; curl; on Debian, Ubuntu and Mint, libsecret-tools for secret-tool, which reads passwords from the keyring for accounts in `init.ss` (macOS: Homebrew's notmuch, isync, msmtp; not on Intel Macs) |
| pi | Pi 1.5.0 |
| processes | Linux 5.4, or macOS 11 |
| remote | ssh, sha256sum; on the other computer, Linux on x86-64 and sha256sum |
| system-processes | Linux 5.4 |
| search | libpcre2-8 built with JIT (macOS: Homebrew's pcre2; on an Intel Mac, MacPorts' pcre2) |
| stardust | a running `stardust run` with its `lsp` plugin |
| test-browser | Chromium, Linux |
| voice | CMake 3.18, a C++17 compiler |
| web | CMake 3.13, a C++ compiler, pkg-config, OpenSSL, zlib, brotli and zstd development files (macOS: Homebrew's cmake, pkg-config, openssl@3, brotli, zstd; on an Intel Mac, MacPorts' cmake, pkgconfig, openssl, brotli, zstd); Chrome 123, Firefox 121 or Safari 17.5 |
| language plugins | the language server each README names |
