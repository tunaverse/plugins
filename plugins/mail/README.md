# mail

Mail with notmuch, mbsync and msmtp. `M-x mail`, and then `a`, adds an account: it asks for the address, finds the servers, signs in to both and fetches, the inbox first. `M-x mail:accounts` shows the accounts, to change, remove or move them. From then on `M-x mail` lists the threads of every account's inbox; `RET` opens one, `j` goes to another list, `s` searches, `G` fetches. `a` archives, `d` deletes, `!` marks spam, `u` marks read or unread, `*` stars and `+` and `-` tag the thread at point, those the region touches, or the thread shown, and `C-/` takes the last of these back. A message is an ordinary buffer to search and copy from, and shows its HTML as formatted text, with the pictures sent in it; `h` shows it as its sender designed it, still a buffer to search and copy from. Those on the network are loaded only at `i`, and `v` opens an attachment in the browser.

`m`, or `C-x m` anywhere, writes a message, `r` and `R` answer, and `f` passes one on. A draft is a text file, kept on this computer until `C-c C-c` sends it, `C-c C-p` moves it to the account's Drafts folder or `C-c C-k` deletes it, so a crash loses nothing. An `Attach: ~/report.pdf` line among its headers attaches a file; `C-c C-a` or dropping a file adds one. Messages go out while you go on, and one that did not is a line above the inbox.

`(mail store)` reads the mailbox notmuch indexes: accounts, searches, threads, messages, reply headers and addresses, and triage with undo, answering the inbox, trash and spam by folder. `(mail accounts)` keeps the accounts added on the screen, each password in a file only the user can read, and writes the files the three programs read for them; `(mail servers)` finds a domain's servers, and `(mail sign-in)` tries them with curl. `(mail sync)` runs mbsync, then indexes what arrived, on a command or a timer. An account can also be written in `init.ss`, with files of one's own for the programs: `examples/` holds two sets of them. `(mail send)` is the outbox: it hands each message to msmtp once, tells whether the server took it, refused it or may have taken it, files a copy in the sent folder, deletes the draft it came from, and keeps what it has not sent across a restart. Needs notmuch 0.34 or later built with sexp queries, isync 1.4.4 or later but not 1.5.0, msmtp 1.8 and curl.

`M-x mail:show-folders` shows every list with its unread messages counted; for a sidebar:

```scheme
(sidebar:add! "Mail" 'mail mail/folders:buffer)
;; Turning to mail opens the panel.
(hooks:add! mail:entered mail:show-folders)
```

`tests/gmail-account.py` archives, deletes, marks spam, undoes each and syncs on a Gmail account made for that, and reads the server to see that each arrived: `gmail-account.py --help`.
