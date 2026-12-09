# mail

Mail with notmuch and mbsync. `(mail store)` reads the mailbox notmuch indexes: accounts, searches, threads, messages, reply headers and addresses, and triage with undo, answering the inbox, trash and spam by folder. `(mail sync)` runs mbsync, then indexes what arrived, on a command or a timer. Needs notmuch 0.34 or later built with sexp queries, and isync 1.4.4 or later but not 1.5.0.
