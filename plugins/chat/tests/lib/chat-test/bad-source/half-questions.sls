#!tuna
(plugin (chat-test bad-source half-questions))
(import (chat) (chat source) (chat-test fake-agents))

(chat/source:define-source source
  (session [title "x"] [mode 'm] [conversation? values] [conversations list] [start values] [id values] [folder values] [state values] [close! values])
  (transcript [items values] [item-key values] [draw values])
  (prompt [history chat-test/fake-agents:echo-history] [drafts chat-test/fake-agents:echo-drafts] [send! values] [cancel! values])
  (questions [waiting values]))
