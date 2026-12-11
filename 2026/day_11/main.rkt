#lang racket

(struct instruction (op n condition threshold))

(define (parse line)
  (define-values (op n rest)
    (match (string-split line)
      [(list* "acc" "=" "acc" "+" n rest)
       (values 'add (string->number n) rest)]

      [(list* "acc" "=" n "-" "acc" rest)
       (values 'reflect (string->number n) rest)]))

  (define-values (condition threshold)
    (match rest
      ['()
       (values 'always 0)]

      [(list "if" "acc" "<" n)
       (values 'lt (string->number n))]

      [(list "if" "acc" ">" n)
       (values 'gt (string->number n))]))

  (instruction op n condition threshold))

(define (parse-input input)
  (for/list ([line input]
             #:unless (string=? (string-trim line) ""))
    (parse line)))

(define (do instructions acc)
  (for/fold ([x acc]) ([i instructions])
    (define n (instruction-n i))
    (define t (instruction-threshold i))

    (define execute?
      (match (instruction-condition i)
        ['always #t]
        ['lt (< x t)]
        ['gt (> x t)]))

    (if execute?
        (match (instruction-op i)
          ['add (+ x n)]
          ['reflect (- n x)])
        x)))

(define (make-range lo hi)
  (and (<= lo hi)
       (cons lo hi)))

(define (clip r i executed?)
  (define lo (car r))
  (define hi (cdr r))
  (define t (instruction-threshold i))

  (match (instruction-condition i)
    ['always
     (and executed? r)]

    ['lt
     (if executed?
         (make-range lo (min hi (sub1 t)))
         (make-range (max lo t) hi))]

    ['gt
     (if executed?
         (make-range (max lo (add1 t)) hi)
         (make-range lo (min hi t)))]))

(define (inverse-range r i)
  (define lo (car r))
  (define hi (cdr r))
  (define n (instruction-n i))

  (match (instruction-op i)
    ['add
     (cons (- lo n) (- hi n))]

    ['reflect
     (cons (- n hi) (- n lo))]))

(define (merge-ranges ranges)
  (reverse
   (for/fold ([merged '()])
             ([r (sort ranges < #:key car)])
     (cond
       [(null? merged)
        (list r)]

       [(<= (car r) (add1 (cdr (car merged))))
        (cons
         (cons (car (car merged))
               (max (cdr r) (cdr (car merged))))
         (cdr merged))]

       [else
        (cons r merged)]))))

(define (undo-one r i)
  (filter values
          (list
           (clip r i #f)
           (clip (inverse-range r i) i #t))))

(define (undo instructions acc)
  (define ranges
    (for/fold ([ranges (list (cons acc acc))])
              ([i (reverse instructions)])
      (merge-ranges
       (append-map (λ (r) (undo-one r i))
                   ranges))))

  (for/sum ([r ranges])
    (add1 (- (cdr r) (car r)))))

(define (task-one input)
  (do (parse-input input) 2026))

(define (task-two input)
  (undo (parse-input input) 2026))

(define (time-task task f arg)
  (define start (current-inexact-monotonic-milliseconds))
  (define result (f arg))
  (define elapsed
    (- (current-inexact-monotonic-milliseconds) start))

  (printf "(~ams)\tTask ~a: ~a\n"
          (inexact->exact (floor elapsed))
          task
          result))

(define (get-input-file)
  (vector-ref (current-command-line-arguments) 0))

(define input (file->lines (get-input-file)))

(time-task 'one task-one input)
(time-task 'two task-two input)
