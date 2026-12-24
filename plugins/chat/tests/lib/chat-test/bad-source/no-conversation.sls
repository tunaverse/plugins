#!tuna
(plugin (chat-test bad-source no-conversation))
(import (chat) (chat source) (chat-test fake-agents))

(chat/source:define-source source
  (session [title "x"])
  (transcript [items values] [item-key values] [draw values])
  (prompt [history chat-test/fake-agents:echo-history] [drafts chat-test/fake-agents:echo-drafts] [send! values] [cancel! values]))
