## Available Functions

The `test-*.rkt` files contain webracket programs.
They can only use primitives from webracket.
The compiler registrations are in `pkgs/webracket-lib/compiler/private/primitive-inventory.rkt`.

There is no support for exceptions or exception handlers
in webracket, so do not write tests for failure handling.

