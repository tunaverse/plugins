#!tuna
(plugin (chat-test bad-source title-twice))
(import (chat) (chat source) (chat-test fake-agents))

(chat/source:define-source source
  (session [title "x"] [title "y"])
  (transcript [items values] [item-key values] [draw values])
  (prompt [history chat-test/fake-agents:echo-history] [drafts chat-test/fake-agents:echo-drafts] [send! values] [cancel! values]))
