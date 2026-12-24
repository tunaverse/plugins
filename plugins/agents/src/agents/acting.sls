#!tuna
(plugin (agents acting))
(import (agents) (actions) (completion) (hooks) (tables))

(define (%acted-on) (actions:acted-on completion:agent-category))

(tables:set! completion:action-keymaps completion:agent-category (list agents:action-keymap))
(tables:set! actions:target-finding-categories completion:agent-category #t)
(hooks:add! agents:finders %acted-on -50)
