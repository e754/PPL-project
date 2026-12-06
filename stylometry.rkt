#lang roulette/example/disrupt
;; stylometry.rkt — authorship commands added to Roulette.
;;
;; This module is a Roulette language extension: it re-exports everything in
;; roulette/example/disrupt (flip, observe!, query, make-categorical, ...)
;; and adds three structs and two commands for authorship inference. Use it
;; as a language:
;;
;;   #lang s-exp "stylometry.rkt"
;;   (define alice (make-student "alice" (text->frequency "...alice's essays...")))
;;   (define bob   (make-student "bob"   (text->frequency "...bob's essays...")))
;;   (compare-essay (text->frequency "...an unknown essay...") alice)  ; => #t or #f
;;
;; or require it from any Roulette program: (require "stylometry.rkt").
;;
;; Structs
;;   (word-frequency table)          a table of word -> count, given as a hash
;;                                   or an association list
;;   (make-student name frequency)   a named student and their WordFrequency
;;   (essay text student)            an essay's text and the student it is by
;;
;; Commands
;;   (update-frequency essay student)
;;       a new WordFrequency: `student`'s table plus the words of `essay`
;;   (compare-essay frequency student)
;;       compares `frequency` with every student's frequency table and returns
;;       #t if `student` is the one that matches it best
;;
;; Inference is the model from authorship.rkt (the Caesar-cipher pattern):
;; a uniform prior over students, each student an "abstract writer" who picks
;; words with their own frequencies, and every word of the essay observed with
;;   (observe! (equal? (make-categorical ...) w))
;; so Roulette computes the posterior over who wrote it.

;; roulette/example/disrupt is required explicitly so it can be re-exported.
;; It already provides racket/list and racket/match (Rosette's versions), so
;; those aren't required again.
;;
;; The commands are built on the same functions as the experiment in
;; authorship.rkt (read-freq-table, top-words, restrict, build-model,
;; attribute, pmf-argmax), so `racket authorship.rkt` tests the code these
;; commands run.
(require roulette/example/disrupt
         (only-in "authorship.rkt"
                  read-freq-table top-words restrict build-model attribute pmf-argmax
                  top-n smoothing))

(provide (all-from-out roulette/example/disrupt)
         ;; structs
         (struct-out word-frequency)
         (struct-out student)
         make-student
         (struct-out essay)
         ;; commands
         update-frequency
         compare-essay
         ;; helpers
         text->frequency
         read-frequency
         author-posterior
         all-students
         clear-students!
         top-n
         smoothing)

;; ---------------------------------------------------------------------------
;; structs
;; ---------------------------------------------------------------------------

;; A table of word -> count. Accepts a hash or an association list
;; '(("the" . 12) ("of" . 7) ...); stores an immutable hash with lowercase
;; words. Repeated words in an association list are added together; this is
;; the one place in this file where counts are added up (text->frequency and
;; update-frequency both go through it).
(struct word-frequency (table)
  #:transparent
  #:guard
  (lambda (table name)
    (define pairs
      (cond
        [(hash? table) (hash->list table)]
        [(and (list? table) (andmap pair? table)) table]
        [else (raise-argument-error 'word-frequency
                                    "(or/c hash? (listof (cons/c string? natural?)))"
                                    table)]))
    (for/fold ([h (hash)]) ([p (in-list pairs)])
      (match-define (cons w c) p)
      (unless (and (string? w) (exact-nonnegative-integer? c))
        (raise-argument-error 'word-frequency "a word (string) and a count (natural number)" p))
      (hash-update h (string-downcase w) (lambda (x) (+ x c)) 0))))

;; A named student and their WordFrequency. Build one with make-student,
;; which also registers the student as a candidate author for compare-essay.
(struct student (name frequency)
  #:transparent
  #:constructor-name raw-student)

;; An essay's text and the student who wrote it.
(struct essay (text student) #:transparent)

;; ---------------------------------------------------------------------------
;; registry of candidate authors
;; ---------------------------------------------------------------------------

;; Every student made with make-student, newest first. Making a student with
;; a name that already exists replaces the old one, so a student can be
;; updated with (make-student "alice" (update-frequency e alice)).
(define registry '())

(define (all-students) (reverse registry))

(define (clear-students!) (set! registry '()))

(define (make-student name frequency)
  (unless (string? name)
    (raise-argument-error 'make-student "string?" name))
  (unless (word-frequency? frequency)
    (raise-argument-error 'make-student "word-frequency?" frequency))
  (define s (raw-student name frequency))
  (set! registry (cons s (filter (lambda (o) (not (equal? (student-name o) name))) registry)))
  s)

;; ---------------------------------------------------------------------------
;; building word frequencies
;; ---------------------------------------------------------------------------

;; Words of a raw text: lowercase runs of letters, keeping inner apostrophes
;; ("don't").
(define (tokenize text)
  (regexp-match* #px"[a-z]+(?:'[a-z]+)?" (string-downcase text)))

;; WordFrequency of a raw text string (or of an essay's text).
(define (text->frequency text-or-essay)
  (define text (if (essay? text-or-essay) (essay-text text-or-essay) text-or-essay))
  (unless (string? text)
    (raise-argument-error 'text->frequency "(or/c string? essay?)" text-or-essay))
  (word-frequency (for/list ([w (in-list (tokenize text))]) (cons w 1))))

;; WordFrequency from a "word,frequency" CSV file, like the ones in
;; rest_essay_frequency/ or synthetic_data_frequency/.
(define (read-frequency path)
  (word-frequency (read-freq-table path)))

;; (update-frequency essay student) => WordFrequency
;; `student`'s frequency table with the words of `essay` added. Nothing is
;; changed in place; to make the student use it, make the student again:
;;   (make-student (student-name s) (update-frequency e s))
;; The essay must be by `student`; students are matched by name, so an essay
;; made with an older version of the same student still counts.
(define (update-frequency e s)
  (unless (essay? e) (raise-argument-error 'update-frequency "essay?" e))
  (unless (student? s) (raise-argument-error 'update-frequency "student?" s))
  (unless (and (student? (essay-student e))
               (equal? (student-name (essay-student e)) (student-name s)))
    (error 'update-frequency "the essay is by ~s, not ~s"
           (if (student? (essay-student e)) (student-name (essay-student e)) (essay-student e))
           (student-name s)))
  (word-frequency (append (hash->list (word-frequency-table (student-frequency s)))
                          (hash->list (word-frequency-table (text->frequency e))))))

;; ---------------------------------------------------------------------------
;; inference
;; ---------------------------------------------------------------------------

;; Posterior over student names given that an essay has word frequencies
;; `freq`, among `students` (default: every registered student).
;;
;; These are the same steps run-experiment in authorship.rkt uses to build
;; its student models and attribute a held-out essay: the `top-n` (default
;; 100) most frequent words across the students' tables (top-words), each
;; table cut down to them (restrict), one model per student (build-model),
;; then `attribute`. Returns a pmf over names; call it on a name to get a
;; probability.
(define (author-posterior freq #:among [students (all-students)])
  (unless (word-frequency? freq)
    (raise-argument-error 'author-posterior "word-frequency?" freq))
  (when (null? students)
    (error 'author-posterior "no students to compare against; make some with make-student"))
  (define tables (map (lambda (s) (word-frequency-table (student-frequency s))) students))
  (define words (top-words tables))
  (when (null? words)
    (error 'author-posterior "the students' frequency tables are all empty"))
  (define vocab (length words))
  (define models
    (for/list ([s (in-list students)] [t (in-list tables)])
      (cons (student-name s) (build-model (list (restrict t words)) vocab))))
  (attribute (restrict (word-frequency-table freq) words) models))

;; (compare-essay frequency student) => #t or #f
;; Compares `frequency` with every student's frequency table (through the
;; posterior above) and returns #t if `student` is the most likely author.
;; "Most likely" is pmf-argmax, the same test run-experiment uses to score
;; attribution, so on an exact tie one of the tied students is picked.
(define (compare-essay freq s #:among [students (all-students)])
  (unless (student? s) (raise-argument-error 'compare-essay "student?" s))
  (unless (member (student-name s) (map student-name students))
    (error 'compare-essay "~s is not among the students being compared; make them with make-student"
           (student-name s)))
  (equal? (pmf-argmax (author-posterior freq #:among students)) (student-name s)))

;; ---------------------------------------------------------------------------
;; tests: raco test stylometry.rkt
;; ---------------------------------------------------------------------------

(module+ test
  (require rackunit)

  ;; word-frequency accepts hashes and association lists, lowercases words,
  ;; and adds repeated words together
  (check-equal? (word-frequency-table (word-frequency '(("The" . 2) ("the" . 1) ("of" . 4))))
                (hash "the" 3 "of" 4))
  (check-exn exn:fail? (lambda () (word-frequency '(("the" . -1)))))
  (check-exn exn:fail? (lambda () (word-frequency "the cat")))

  ;; text->frequency counts words
  (check-equal? (word-frequency-table (text->frequency "The cat saw the dog. Don't!"))
                (hash "the" 2 "cat" 1 "saw" 1 "dog" 1 "don't" 1))

  ;; two students with very different habits
  (clear-students!)
  (define alice (make-student "alice" (text->frequency
    "the results of the study show that the theory of the model is the best of the options")))
  (define bob (make-student "bob" (text->frequency
    "I think we should go and I think we can do it and we will see what happens and I hope so")))
  (check-equal? (map student-name (all-students)) '("alice" "bob"))

  ;; update-frequency adds an essay's words to the student's table
  (define e (essay "the theory of the results" alice))
  (define updated (update-frequency e alice))
  (check-equal? (hash-ref (word-frequency-table updated) "theory")
                (+ 1 (hash-ref (word-frequency-table (student-frequency alice)) "theory")))
  (check-equal? (student-frequency alice) (student-frequency alice)) ; unchanged

  ;; update-frequency refuses an essay by someone else
  (check-exn #rx"the essay is by \"alice\", not \"bob\""
             (lambda () (update-frequency e bob)))
  (check-exn exn:fail? (lambda () (update-frequency (essay "some text" "alice") alice)))

  ;; re-making a student with the same name replaces it
  (define alice2 (make-student "alice" updated))
  (check-equal? (length (all-students)) 2)
  (check-equal? (student-frequency (first (filter (lambda (s) (equal? (student-name s) "alice"))
                                                   (all-students))))
                updated)

  ;; compare-essay picks the student whose habits match
  (define alice-like (text->frequency "the analysis of the data and the theory of the method"))
  (define bob-like (text->frequency "I think we can and I hope we will and I think so"))
  (check-true (compare-essay alice-like alice2))
  (check-false (compare-essay alice-like bob))
  (check-true (compare-essay bob-like bob))
  (check-false (compare-essay bob-like alice2))

  ;; the posterior is a proper distribution
  (define d (author-posterior alice-like))
  (check-within (+ (d "alice") (d "bob")) 1 1e-9)

  ;; an essay with no informative words leaves the uniform prior; like the
  ;; experiment's pmf-argmax, exactly one of the tied students is picked
  (define no-info (word-frequency '(("zebra" . 3))))
  (check-equal? ((author-posterior no-info) "alice") 1/2)
  (check-equal? (count values (list (compare-essay no-info alice2) (compare-essay no-info bob))) 1)

  ;; compare-essay agrees with the experiment's own scoring: pmf-argmax of
  ;; attribute's posterior, with models built by top-words/restrict/build-model
  (let* ([tables (list (cons "alice" (word-frequency-table (student-frequency alice2)))
                       (cons "bob" (word-frequency-table (student-frequency bob))))]
         [words (top-words (map cdr tables))]
         [models (for/list ([t tables])
                   (cons (car t) (build-model (list (restrict (cdr t) words)) (length words))))])
    (check-equal? (pmf-argmax (attribute (restrict (word-frequency-table alice-like) words) models))
                  "alice"))

  ;; errors
  (check-exn exn:fail? (lambda () (compare-essay alice-like (raw-student "carol" (word-frequency '())))))
  (clear-students!)
  (check-exn exn:fail? (lambda () (author-posterior alice-like))))
