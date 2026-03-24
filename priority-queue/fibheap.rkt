#lang r7rs


(define-library (fibheap)
  (export new
          empty?
          insert!
          peek
          delete!
          touch-at!
          peek-at)
  (import (scheme base)
          (scheme write))

  (begin
    
    (define-record-type fibnode
      (make-fibnode key value degree parent child left right marked)
      fibnode?
      (key fibnode-key)
      (value fibnode-value fibnode-value!)
      (degree fibnode-degree fibnode-degree!)
      (parent fibnode-parent fibnode-parent!)
      (child fibnode-child fibnode-child!)
      (left fibnode-left fibnode-left!)
      (right fibnode-right fibnode-right!)
      (marked fibnode-marked fibnode-marked!))


    (define-record-type fibheap
      (make-fibheap min size comp nodes)
      fibheap?
      (min heap-min heap-min!)
      (size heap-size heap-size!)
      (comp heap-comp)
      (nodes heap-nodes))


    (define (new capacity comp)
      (make-fibheap #f 0 comp (make-vector capacity #f)))


    (define (empty? h)
      (= (heap-size h) 0))


    (define (add-root! h node)
      (if (not (heap-min h))
          (begin
            (fibnode-left! node node)
            (fibnode-right! node node)
            (heap-min! h node))
          (let ((min (heap-min h)))
            (let ((r (fibnode-right min)))
              (fibnode-right! min node)
              (fibnode-left! node min)
              (fibnode-right! node r)
              (fibnode-left! r node))))
      (when ((heap-comp h) (fibnode-value node)
                           (fibnode-value (heap-min h)))
        (heap-min! h node)))


    (define (insert! h key value notify)
      (let ((node
             (make-fibnode key value 0 #f #f #f #f #f)))
        (add-root! h node)
        (vector-set! (heap-nodes h) key node)
        (heap-size! h (+ 1 (heap-size h)))
        (notify key node value)))


    (define (peek h)
      (heap-min h))


    (define (peek-at h index)
      (vector-ref (heap-nodes h) index))

    (define (link! h y x)
      (let ((l (fibnode-left y))
            (r (fibnode-right y)))
        (fibnode-right! l r)
        (fibnode-left! r l))
      (fibnode-parent! y x)
      (if (not (fibnode-child x))
          (begin
            (fibnode-child! x y)
            (fibnode-left! y y)
            (fibnode-right! y y))
          (let ((c (fibnode-child x)))
            (let ((r (fibnode-right c)))
              (fibnode-right! c y)
              (fibnode-left! y c)
              (fibnode-right! y r)
              (fibnode-left! r y))))
      (fibnode-degree! x (+ 1 (fibnode-degree x)))
      (fibnode-marked! y #f))


    (define (consolidate! h)
      (let ((A (make-vector 64 #f)))
        (let loop ((w (heap-min h)))
          (when w
            (let ((x w)
                  (d (fibnode-degree w)))
              (let inner ()
                (let ((y (vector-ref A d)))
                  (if (not y)
                      (vector-set! A d x)
                      (begin
                        (when ((heap-comp h)
                               (fibnode-value y)
                               (fibnode-value x))
                          (let ((tmp x))
                            (set! x y)
                            (set! y tmp)))
                        (link! h y x)
                        (vector-set! A d #f)
                        (set! d (+ d 1))
                        (inner))))))
            (set! w
                  (if (eq? (fibnode-right w) (heap-min h))
                      #f
                      (fibnode-right w)))))))



    (define (delete! h notify)
      (let ((z (heap-min h)))
        (when z
          (let ((c (fibnode-child z)))
            (when c
              (let loop ((x c))
                (fibnode-parent! x #f)
                (add-root! h x)
                (set! x (fibnode-right x))
                (unless (eq? x c)
                  (loop x)))))
          (let ((l (fibnode-left z))
                (r (fibnode-right z)))
            (fibnode-right! l r)
            (fibnode-left! r l)
            (if (eq? z r)
                (heap-min! h #f)
                (begin
                  (heap-min! h r)
                  (consolidate! h))))
          (heap-size! h (- (heap-size h) 1))
          (notify (fibnode-key z)
                  z
                  (fibnode-value z)))))


    (define (cut! h x y)
      (when (eq? (fibnode-child y) x)
        (fibnode-child! y (fibnode-right x)))
      (fibnode-degree! y (- (fibnode-degree y) 1))
      (let ((l (fibnode-left x))
            (r (fibnode-right x)))
        (fibnode-right! l r)
        (fibnode-left! r l))
      (add-root! h x)
      (fibnode-parent! x #f)
      (fibnode-marked! x #f))


    (define (touch-at! h index notify)
      (let ((x (peek-at h index)))
        (let ((y (fibnode-parent x)))
          (when (and y
                     ((heap-comp h)
                      (fibnode-value x)
                      (fibnode-value y)))
            (cut! h x y)))
        (when ((heap-comp h)
               (fibnode-value x)
               (fibnode-value (heap-min h)))
          (heap-min! h x))
        (notify index x (fibnode-value x))))

    ))