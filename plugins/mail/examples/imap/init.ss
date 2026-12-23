;; For init.ss, in place of its line for mail. The maildir is the
;; account's folder under ~/Mail.
(use-plugin mail
  (config
    (tables:set! mail/store:accounts "work"
      (mail/store:account
        [maildir "work"]
        [addresses "robin@work.example"]
        ;; Under each message you write.
        [signature "Robin"]
        ;; Only the folders your provider names otherwise than Sent,
        ;; Drafts, Trash, Junk and Archive.
        ;; [folders [sent "Sent Items"] [trash "Deleted Items"]]
        ))
    ;; j w goes to this account's inbox alone.
    (tables:set! mail/list:saved-searches "w"
      (mail/list:saved-search "work inbox" "folder:work/INBOX" #f))
    ;; For the sidebar plugin: a panel of every list, which turning to mail
    ;; opens.
    ;; (sidebar:add! "Mail" 'mail mail/folders:buffer)
    ;; (hooks:add! mail:entered mail:show-folders)
    (options:set! mail/sync:interval 300)))
