#lang webracket/base
(require (only-in setup/dirs get-installation-name))
(displayln (procedure? get-installation-name))
