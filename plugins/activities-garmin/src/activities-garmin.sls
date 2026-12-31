#!tuna
(plugin activities-garmin)
(import (activities-garmin sync) (activities-garmin key) (activities-garmin page)
        (activities) (commands) (ask) (keys) (modes) (views) (plugins) (tables) (hooks) (web))

(define %self (current-owner))

(commands:define-command (show)
  "Shows how the syncing of your Garmin workouts stands, or how to start it."
  (activities-garmin/page:show!)
  (activities-garmin/sync:start!))

(commands:define-command (sync)
  "Reads the whole list of your Garmin workouts and fetches what is missing."
  (activities-garmin/page:check!))

(commands:define-command (paste-key)
  "Asks a Garmin key and keeps it when Garmin accepts it."
  (activities-garmin/page:paste-key!))

(commands:define-command (forget-key)
  "Forgets the Garmin key, which stops the syncing and keeps every workout."
  (activities-garmin/page:forget-key!))

(commands:define-command (toggle-pause)
  "Pauses the syncing with Garmin, or goes on with it."
  (activities-garmin/page:toggle-pause!))

(commands:define-command (retry)
  "Fetches again every workout from Garmin that failed."
  (activities-garmin/page:retry! #f))

(commands:define-command (open-key-page [client (web:current-client)])
  "Opens Garmin Connect's page where a key is made."
  (activities-garmin/page:open-key-page! client))

(commands:define-command (%next [n (commands:prefix-number)])
  "Moves point to the next button or link."
  (activities-garmin/page:step! (views:command-view 'activities-garmin:%next) n))

(commands:define-command (%previous [n (commands:prefix-number)])
  "Moves point to the previous button or link."
  (activities-garmin/page:step! (views:command-view 'activities-garmin:%previous) (- n)))

(for-each (lambda (binding) (keys:bind! activities-garmin/page:keymap (car binding) (cdr binding)))
  (list (cons "g" sync) (cons "p" toggle-pause) (cons "k" paste-key) (cons "D" forget-key) (cons "t" retry)
        (cons "o" open-key-page) (cons "n" %next) (cons "TAB" %next) (cons "<down>" %next)
        (cons "N" %previous) (cons "S-TAB" %previous) (cons "<backtab>" %previous) (cons "<up>" %previous)))

(hooks:add! activities-garmin/sync:refused
  (lambda ()
    (ask:message "Garmin refused your key: make a new one and paste it, with M-x activities-garmin:show")))

;; With no key the plugin does nothing, and opens no database.
(advice-add! plugins:configuration-loaded
  (lambda (next)
    (next)
    (when (activities-garmin/key:kept?)
      (call-as-owner %self
        (lambda ()
          (spawn-task (lambda (restore) (activities-garmin/sync:start!))))))))

(for-each (lambda (command) (tables:set! commands:command-modes command #t))
  (list show sync paste-key forget-key toggle-pause retry open-key-page))
(for-each (lambda (command) (tables:set! commands:command-modes command (list activities-garmin/page:mode)))
  (list %next %previous))
