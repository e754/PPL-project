#lang s-exp "stylometry.rkt"
;; stylometry-demo.rkt — the authorship commands in use.
;; Run from the project folder:  racket stylometry-demo.rkt

;; ---------------------------------------------------------------------------
;; 1. Students from raw text
;; ---------------------------------------------------------------------------

#|
(define alice
  (make-student "alice"
                (text->frequency
                 "The results of the study show that the theory of the model is
                  consistent with the evidence. The analysis of the data suggests
                  that the effect of the policy is significant.")))

(define bob
  (make-student "bob"
                (text->frequency
                 "I think we should look at it and I think we can see what happens.
                  We will try it and I hope it works, so we can go on and do more.")))

;; Alice writes another essay; add it to her frequency table.
(define alice-essay-2
  (essay "The structure of the argument is clear and the role of the state is central."
         alice))
(define alice-updated (make-student "alice" (update-frequency alice-essay-2 alice)))

(define unknown (text->frequency "The impact of the reform on the economy of the region is large."))

(compare-essay unknown alice-updated)   ; #t: alice is the best match
(compare-essay unknown bob)             ; #f
(author-posterior unknown)              ; the full posterior over students

;; ---------------------------------------------------------------------------
;; 2. Students from the BAWE frequency tables
;; ---------------------------------------------------------------------------
;; Each student's frequency is their essays except the first
;; (rest_essay_frequency/); the first essay (first_essay_frequency/) is the
;; unknown essay. Raw text and these lemma tables shouldn't be mixed: the
;; tables count "be" where raw text has "is"/"was".

(clear-students!)

(define ids '("0009" "0024" "0029" "0033" "0034" "0047" "0057" "0064"))

(define students
  (for/list ([id (in-list ids)])
    (make-student id (read-frequency (string-append "rest_essay_frequency/" id ".csv")))))

;; Does each student's held-out essay match them best? (one #t/#f per student)
(for/list ([s (in-list students)])
  (cons (student-name s)
        (compare-essay (read-frequency (string-append "first_essay_frequency/"
                                                      (student-name s) ".csv"))
                       s)))

;; An AI-written essay: is it attributed to student 0009?
(compare-essay (read-frequency "synthetic_data_frequency/claude_01.csv")
               (first students))
|#