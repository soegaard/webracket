;; The bootstrap default printer must suppress void without writing a newline.
;; Compile with --no-stdlib and all reader/format providers disabled.
;; The only output should be the CLI's final #t result.
(define printed-result ((current-print) (void)))
(format "~s" (void? printed-result))
