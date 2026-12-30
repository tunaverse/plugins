# dawarich

A day of your [Dawarich](https://dawarich.app) location history, read only. `M-x dawarich` shows the latest day with a trip: its stops and trips on a map and in a list. `f` and `b` change the day (`C-u 7 f` goes a week on), `.` is today, `j` asks for a date, `n` and `p` move from row to row, `RET` shows one row alone on the map and `0` the whole day, `+` and `-` zoom, and `g` asks Dawarich again.

The first run asks for the address of your Dawarich and its API key, from its account page. The key is kept in `dawarich/account` in Tuna's data folder, readable by you alone, and `M-x dawarich:set-account` changes it. To give them in `init.ss` instead, put the key alone in a file of mode 600 and name it; nothing is asked then:

```scheme
(use-plugin dawarich
  (config
    (options:set! dawarich:address "https://dawarich.example.com"
                  dawarich:key '(file "~/.config/tuna/dawarich-key"))))
```

No location is stored, and only `GET` requests are sent. The map's background comes from OpenFreeMap, which sees what area is looked at.
