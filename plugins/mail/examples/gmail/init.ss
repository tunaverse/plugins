;; For init.ss, in place of its line for mail. The maildir is the
;; account's folder under ~/Mail.
(use-plugin mail
  (config
    (tables:set! mail/store:accounts "gmail"
      (mail/store:account
        [maildir "gmail"]
        [addresses "robin.vale@gmail.com"]
        ;; Under each message you write.
        [signature "Robin"]
        [preset gmail]))
    ;; j g goes to this account's inbox alone.
    (tables:set! mail/list:saved-searches "g"
      (mail/list:saved-search "gmail inbox" "folder:gmail/INBOX" #f))
    ;; For the sidebar plugin: a panel of every list, which turning to mail
    ;; opens.
    ;; (sidebar:add! "Mail" 'mail mail/folders:buffer)
    ;; (hooks:add! mail:entered mail:show-folders)
    (options:set! mail/sync:interval 300)))
