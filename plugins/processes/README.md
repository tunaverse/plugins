# processes

Runs programs as child processes without making typing wait. A program started held runs under a holder of its own and outlives Tuna; the next Tuna of the same data folder takes it back. However Tuna ends, every other program it started on pipes ends with it, with the processes that program started in its group. With a folder on another computer, a program runs there, and a held one there also outlives the connection. `processes:stop-held` lists the held programs of this or another computer, whichever Tuna started them, and ends the ones chosen.
