from pathlib import Path
import re
t=Path(__file__).parent
for p in (t/'work').glob('*.chez.ss'):
 n=p.name.split('.')[0]
 s=p.read_text()
 if ';; prelude' in s:continue
 prelude=[]
 if n in 'binarytrees bv2string chudnovsky conform heapsort lists partialsums pi pidigits'.split():
  prelude.append("""(define-syntax cond
   (syntax-rules (else =>)
     [(_) (void)]
     [(_ [else form ...]) (let () form ...)]
     [(_ [test => f] tail ...) (let ([v test]) (if v (f v) (cond tail ...)))]
     [(_ [test] tail ...) (or test (cond tail ...))]
     [(_ [test form ...] tail ...) (if test (let () form ...) (cond tail ...))]))""")
 if n in ['pi','chudnovsky']:prelude.append('(define integer-sqrt/remainder exact-integer-sqrt)')
 if n=='tail':prelude.append('(define read-line get-line) (define (write-string s out) (put-string out s))')
 if n in ['bv2string','nsievebits']:prelude+=['(define make-bytes make-bytevector)','(define bytes-set! bytevector-u8-set!)','(define bytes-ref bytevector-u8-ref)','(define bytes->string/utf-8 utf8->string)','(define string->bytes/utf-8 string->utf8)','(define arithmetic-shift bitwise-arithmetic-shift)']
 if n in ['scheme-c','scheme-i','simplex']:prelude.append('(define (error msg) (raise (condition (make-error) (make-message-condition msg))))')
 if prelude:
  p.write_text(s.replace('(write (let () ', '(write (let () ;; prelude\n'+'\n'.join(prelude)+'\n',1))
