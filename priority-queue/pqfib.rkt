#lang r7rs


(define-library (pqfib)
  (export new priority-queue? enqueue! reschedule! peek serve! empty? priority-of)

  (import (scheme base)
          (prefix (a-d priority-queue fibheap) heap:))

  (begin

    (define pq-item-make cons)
    (define pq-item-val car)
    (define pq-item-priority cdr)
    (define pq-item-priority! set-cdr!)

    (define (lift func)
      (lambda (item1 item2)
        (func (pq-item-priority item1)
              (pq-item-priority item2))))

    (define-record-type priority-queue
      (make h)
      priority-queue?
      (h heap))


    (define (new capacity >>?)
      (make (heap:new capacity (lift >>?))))


    (define (empty? pq)
      (heap:empty? (heap pq)))


    (define (peek pq)
      (heap:peek (heap pq)))


    (define (enqueue! pq value priority notify)
      (heap:insert!
       (heap pq)
       value
       priority
       notify)
      pq)


    (define (serve! pq notify)
      (heap:delete!
       (heap pq)
       notify))


    (define (reschedule! pq index new-priority notify)
      (let ((item (heap:peek-at (heap pq) index)))
        (pq-item-priority! item new-priority)
        (heap:touch-at!
         (heap pq)
         index
         notify)))


    (define (priority-of pq index)
      (pq-item-priority
       (heap:peek-at (heap pq) index)))
    ))