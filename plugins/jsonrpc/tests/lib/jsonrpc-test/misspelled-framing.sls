#!tuna
(plugin (jsonrpc-test misspelled-framing))
(import (jsonrpc))

(define framing (jsonrpc:framing lienes))
