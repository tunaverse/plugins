#!tuna
(plugin (syntax-test unknown-mark))
(import (syntax))

(define marks (syntax:lexeme-marks open-ended mismatch))
