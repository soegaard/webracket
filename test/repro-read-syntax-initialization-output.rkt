;; Enabling the syntax reader initializes its staged performance module.
;; Its void result must not produce an extra line before this program's result.
;; Compile with --no-stdlib --no-io-format-provider --expander-read-syntax-provider.
(format "~s" #t)
