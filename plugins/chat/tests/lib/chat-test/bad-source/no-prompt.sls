#!tuna
(plugin (chat-test bad-source no-prompt))
(import (chat) (chat source))

(chat/source:define-source source
  (session [title "x"] [mode 'm] [conversation? values] [conversations list] [start values] [id values] [folder values] [state values] [close! values])
  (transcript [items values] [item-key values] [draw values]))
