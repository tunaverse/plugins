# test-remote

A pretend second computer for tests: `/test:self:/home/me/a.c` is this computer's `/home/me/a.c`, reached as a file on another computer is, so a plugin that takes a file's name there for a path here opens a second file or finds none. Tests import it; no plugin does.
