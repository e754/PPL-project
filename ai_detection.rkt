#lang roulette/example/disrupt
;; ai_detection.rkt — Binary human-vs-AI classifier.
;;
;; Two experiments:
;;
;;   1. General detector: human model (all students) vs AI model (all 40 essays).
;;      Tests on 100 held-out student essays and all 40 AI essays.
;;
;;   2. Per-model detectors: one per AI model (ChatGPT, Claude, DeepSeek, Gemini).
;;      Human model stays the same; AI model is built from that model's 10 essays.
;;      Tests on same held-out human essays + that model's 10 essays.
;;
;; Reuses shared infrastructure from authorship.rkt.

(require racket/string
         racket/list
         racket/file
         racket/format
         racket/match
         "authorship.rkt")

;; ---------------------------------------------------------------------------
;; setup
;; ---------------------------------------------------------------------------

(temperature 10)
(use-function-words #t)

(define min-essays 5)
(define n-students 100)

;; ---------------------------------------------------------------------------
;; data loading
;; ---------------------------------------------------------------------------

(define (load-data)
  (define ids (take (students-with-essays min-essays) n-students))
  (define words function-words)
  (define vocab (length words))

  ;; Training: all essays except the first per student
  (define human-train
    (for/list ([id (in-list ids)])
      (restrict (read-freq-table (csv-path train-dir id)) words)))

  ;; Held-out: first essay per student
  (define human-test
    (for/list ([id (in-list ids)])
      (cons id (restrict (read-freq-table (csv-path test-dir id)) words))))

  ;; AI essays grouped by model
  (define all-ai
    (for/list ([e (in-list (synthetic-essays))])
      (cons (car e) (restrict (cdr e) words))))

  (define ai-by-model
    (for/hash ([model '("chatgpt" "claude" "deepseek" "gemini")])
      (values model (filter (lambda (e) (string-prefix? (car e) model)) all-ai))))

  (values ids vocab human-train human-test all-ai ai-by-model))

;; ---------------------------------------------------------------------------
;; classifier
;; ---------------------------------------------------------------------------

;; Returns P(human wrote essay) given human-model and ai-model.
(define (human-or-ai? essay human-model ai-model)
  (define models (list (cons 'human human-model) (cons 'ai ai-model)))
  (define d (verify essay human-model ai-model))
  (d #t))

;; ---------------------------------------------------------------------------
;; experiment helpers
;; ---------------------------------------------------------------------------

(define (fmt p) (real->decimal-string p 3))

(define (print-results label human-results ai-results)
  (define human-accepted (count (lambda (p) (> p 0.5)) human-results))
  (define ai-rejected    (count (lambda (p) (<= p 0.5)) ai-results))
  (define n-human (length human-results))
  (define n-ai    (length ai-results))

  (printf "~a\n" label)
  (printf "  Human essays correctly accepted: ~a/~a (~a%)\n"
          human-accepted n-human
          (real->decimal-string (* 100.0 (/ human-accepted n-human)) 1))
  (printf "  AI essays correctly rejected:    ~a/~a (~a%)\n"
          ai-rejected n-ai
          (real->decimal-string (* 100.0 (/ ai-rejected n-ai)) 1))

  ;; Mean confidence split by correct/incorrect
  (define (mean-conf ps pred)
    (define matching (filter pred ps))
    (if (null? matching) "-"
        (real->decimal-string (/ (apply + matching) (length matching)) 3)))

  (define (conf p) (* 2.0 (abs (- p 0.5))))

  (printf "  Mean conf — human correct:  ~a\n"
          (mean-conf (map conf (filter (lambda (p) (> p 0.5)) human-results))
                     (lambda (x) #t)))
  (printf "  Mean conf — human wrong:    ~a\n"
          (mean-conf (map conf (filter (lambda (p) (<= p 0.5)) human-results))
                     (lambda (x) #t)))
  (printf "  Mean conf — AI correct:     ~a\n"
          (mean-conf (map conf (filter (lambda (p) (<= p 0.5)) ai-results))
                     (lambda (x) #t)))
  (printf "  Mean conf — AI wrong:       ~a\n\n"
          (mean-conf (map conf (filter (lambda (p) (> p 0.5)) ai-results))
                     (lambda (x) #t))))

;; ---------------------------------------------------------------------------
;; experiments
;; ---------------------------------------------------------------------------

(define (run-general human-train human-test all-ai ai-by-model vocab)
  (printf "=== Experiment 1: General Human vs AI Detector ===\n\n")
  (define human-model (build-model human-train vocab))
  (define ai-model    (build-model (map cdr all-ai) vocab))

  (define human-results
    (for/list ([e (in-list human-test)])
      (define p ((verify (cdr e) human-model ai-model) #t))
      (flush-output)
      p))

  (define ai-results-by-model
    (for/hash ([model '("chatgpt" "claude" "deepseek" "gemini")])
      (values model
              (for/list ([e (in-list (hash-ref ai-by-model model))])
                (define p ((verify (cdr e) human-model ai-model) #t))
                (printf "  ~a: P(human)=~a\n" (car e) (fmt p))
                (flush-output)
                p))))

  (define all-ai-results (append* (hash-values ai-results-by-model)))

  (printf "\nGeneral detector summary:\n")
  (printf "  Human accepted: ~a/~a  rejected: ~a/~a\n"
          (count (lambda (p) (> p 0.5)) human-results) (length human-results)
          (count (lambda (p) (<= p 0.5)) human-results) (length human-results))
  (for ([model '("chatgpt" "claude" "deepseek" "gemini")])
    (define rs (hash-ref ai-results-by-model model))
    (printf "  ~a — accepted: ~a/~a  rejected: ~a/~a\n"
            (~a model #:min-width 8)
            (count (lambda (p) (> p 0.5)) rs) (length rs)
            (count (lambda (p) (<= p 0.5)) rs) (length rs)))
  (printf "\n"))

(define (run-per-model human-train human-test ai-by-model vocab)
  (printf "=== Experiment 2: Per-Model Detectors ===\n\n")
  (define human-model (build-model human-train vocab))

  (for ([model '("chatgpt" "claude" "deepseek" "gemini")])
    (printf "--- ~a ---\n" model)
    (define model-essays (hash-ref ai-by-model model))
    (define ai-model (build-model (map cdr model-essays) vocab))

    (define human-results
      (for/list ([e (in-list human-test)])
        (define p ((verify (cdr e) human-model ai-model) #t))
        p))

    (define ai-results
      (for/list ([e (in-list model-essays)])
        (define p ((verify (cdr e) human-model ai-model) #t))
        (printf "  ~a: P(human)=~a\n" (car e) (fmt p))
        (flush-output)
        p))

    (printf "\n")
    (print-results (format "~a summary:" model) human-results ai-results)))

;; ---------------------------------------------------------------------------
;; main
;; ---------------------------------------------------------------------------

(module+ main
  (printf "~a students, ~a function words, temperature ~a\n\n"
          n-students (length function-words) (temperature))
  (define-values (ids vocab human-train human-test all-ai ai-by-model) (load-data))
  (run-general   human-train human-test all-ai ai-by-model vocab)
  (run-per-model human-train human-test ai-by-model vocab))
