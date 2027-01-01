# on-thread

`(on-thread:call thunk)` calls `thunk` on a thread of its own, so that a slow read or computation does not hold the main thread, pauses the calling task until it ends, and returns its values or raises what it raised.
