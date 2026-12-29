# sql

The major mode for SQL, one mode for every dialect, with its own lexer, so dollar quotes, `E''` strings and nested comments read rightly. `C-M-a` and `C-M-e` move by statement, and the outline lists what `CREATE` statements make. No language server is set up for SQL.

For a plugin that runs SQL: `(sql statements)` splits text into statements and finds the one at point, its verb and what cannot be run, `(sql parameters)` turns psql's `:name` into `$n`, and `(sql completion)` offers names for point, and tells what one stands for, from a catalogue given as data.
