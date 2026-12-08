# downloads

Fetches the files plugins need that are not Scheme code, such as Claude's ACP adapter or a speech model, when a plugin first needs one. Each artifact is pinned by version, address, SHA-256 and size; the plugin asks first, checks the hash, and keeps each version in `~/.cache/tuna/downloads/`, shared by every Tuna of the user. A program found on the `PATH` wins over its download. Fetches over HTTP and HTTPS with libcurl, through chez-libcurl, which builds it; needs sha256sum and tar.
