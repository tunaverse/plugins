# saved

Values that survive restarts, each written to a file of its own, filed by the source of its module's plugin.

A value whose written form differs from its form in memory takes two procedures after its check: one from the value to what is written, one back. The check is given the value, never the written form. Neither procedure may wait, since a module's body reads saved data and `saved:set!` runs on the caller's thread.
