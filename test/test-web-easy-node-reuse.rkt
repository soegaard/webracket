#lang webracket/base

;; Browser regression: retained keyed rows keep their native event listeners.
(require web-easy
         (only-in webracket/unsafe/standard js-eval js-truthy?))

;; check : any/c string? -> void?
;;   Fail with the specific DOM lifecycle invariant that was violated.
(define (check condition message)
  (unless condition (error 'web-easy-node-reuse message)))

;; find-widget : view-node? string? -> (or/c view-node? #f)
;;   Find a rendered node by its stable widget attribute.
(define (find-widget node widget)
  (define attr (assq 'data-we-widget (view-node-attrs node)))
  (cond
    [(and attr (equal? (cdr attr) widget)) node]
    [else
     (let loop ([children (view-node-children node)])
       (cond
         [(null? children) #f]
         [else (or (find-widget (car children) widget)
                   (loop (cdr children)))]))]))

(define @entries (obs '(1)))
(define @clicks (obs 0))
(define @draft (obs "draft"))
(define @input-events (obs 0))
(define renderer
  (render
   (window
    (list-view
     @entries
     (lambda (id _entry)
       (define suffix (number->string id))
       (hpanel
        (button "edit" (lambda () (obs-update! @clicks add1))
                #:id (string-append "edit-" suffix))
        (input @draft (lambda (value)
                        (obs-update! @input-events add1)
                        (obs-set! @draft value))
               #:id (string-append "draft-" suffix))))))))
(mount-renderer! renderer)
(js-eval "globalThis.savedEdit = document.getElementById('edit-1');")

;; The todo reproducer adds a row and then clicks the retained row's Edit button.
(obs-set! @entries '(1 2))
(js-eval "savedEdit.click()")
(check (= (obs-peek @clicks) 1) "retained row click after append")
(obs-set! @entries '(3 2 1))
(check (js-truthy? (js-eval "savedEdit === document.getElementById('edit-1')"))
       "reordering preserves native node identity")
(js-eval "savedEdit.click()")
(check (= (obs-peek @clicks) 2) "retained row click after reorder")
(js-eval "const input = document.getElementById('draft-1');
          input.value = 'changed';
          input.dispatchEvent(new Event('input', {bubbles: true}));")
(check (equal? (obs-peek @draft) "changed") "retained input callback")
(check (= (obs-peek @input-events) 1) "input callback runs once")

;; Replacing a single child with itself must preserve its subtree's handlers too.
(obs-set! @entries '(1))
(define list-node (find-widget (renderer-root renderer) "list-view"))
(backend-set-single-child! list-node (car (view-node-children list-node)))
(js-eval "savedEdit.click()")
(check (= (obs-peek @clicks) 3) "single-child reuse preserves handlers")

;; Detached nodes must lose their handlers; newly created replacements get one.
(obs-set! @entries '())
(js-eval "savedEdit.click()")
(check (= (obs-peek @clicks) 3) "removed row callback is detached")
(obs-set! @entries '(1))
(check (js-truthy? (js-eval "savedEdit !== document.getElementById('edit-1')"))
       "removed row is rebuilt")
(js-eval "document.getElementById('edit-1').click()")
(check (= (obs-peek @clicks) 4) "rebuilt row has one active callback")
(renderer-destroy renderer)
(js-eval "delete globalThis.savedEdit;")
(js-log "web-easy-node-reuse-ok")
