# dates

Asking for a date or a time. `dates:date-field` and `dates:time-field` are fields for a row of a `ui/form`: a date with a month under it to pick from, a time with a list of times. `dates:date-in` and `dates:minute-in` read them. Without a form, `dates/words:read-date` and `read-time` read `fri`, `12 jan`, `+3`, `3p` or `15:30`, `dates/words:times` returns the times to offer for what is typed, and `dates/month:draw` draws the month with a keymap of the caller's. Styled by `src/dates/month.css`.
