#lang roulette/example/disrupt
;; authorship.rkt — Bayesian authorship attribution of student essays,
;; done the same way as the Caesar-cipher cryptanalysis example.
;;
;;   cryptanalysis                      authorship
;;   -------------                      ----------
;;   secret key (0..25)                 secret author (one of N students)
;;   uniform prior on keys              uniform prior on students
;;   "abstract Alice" picks letters     "abstract student" picks words with
;;     with English letter freqs          that student's word frequencies
;;   observe each ciphertext letter     observe each word of the essay
;;   posterior: most likely key         posterior: most likely author
;;
;; Data: word -> count tables (lemmas), one CSV per essay or group of essays:
;;   rest_essay_frequency/<id>.csv    a student's essays except the first
;;                                    (used to build their model)
;;   first_essay_frequency/<id>.csv   that student's first essay (held out)
;;   synthetic_data_frequency/*.csv   AI-written essays (chatgpt, claude,
;;                                    deepseek, gemini; 10 each)
;; All three are lemma counts, so student and AI essays are compared like
;; for like.
;;
;; Features: the 100 most frequent words across the students' training essays
;; (`top-n`). Every essay, student or AI, is compared on that same list; all
;; other words are ignored. Only training essays pick the list, so held-out
;; and AI essays don't influence which words are used.
;;
;; Every occurrence of a top-100 word is observed with
;;   (observe! (equal? (make-categorical ...) w))
;; and Roulette does all of the inference. Probabilities are exact fractions,
;; so multiplying thousands of them never underflows.

(require racket/string
         racket/list
         racket/file
         racket/format
         racket/match
         racket/sequence)

(provide students-with-essays
         top-words
         restrict
         read-freq-table
         top-n
         smoothing
         temperature
         count-cap
         use-function-words
         function-words
         held-out-essay
         synthetic-essays
         build-model
         word-prob
         observe-essay!
         verify
         attribute
         run-experiment
         train-dir
         test-dir
         synthetic-dir
         csv-path)

;; ---------------------------------------------------------------------------
;; data
;; ---------------------------------------------------------------------------

(define by-student-dir "BAWE_by_student")
(define train-dir      "rest_essay_frequency")
(define test-dir       "first_essay_frequency")
(define synthetic-dir  "synthetic_data_frequency")

;; The BAWE tables and the synthetic tables were lemmatized slightly
;; differently (BAWE: their -> they, our -> we, his -> he, keeps "its";
;; synthetic: keeps their/our/his, its -> it). Map both to the same form.
(define canonical
  (hash "an" "a"
        "its" "it"
        "their" "they" "them" "they" "theirs" "they"
        "our" "we" "ours" "we"
        "his" "he" "him" "he"
        "her" "she" "hers" "she"))

(define (canonicalize w) (hash-ref canonical w w))

;; Classic stylometry function words (topic-independent style markers).
(define function-words
  '("a" "about" "after" "all" "also" "and" "any" "as" "at" "be" "but" "by"
    "can" "could" "do" "even" "for" "from" "have" "however" "if" "in" "into"
    "it" "may" "more" "must" "no" "not" "of" "on" "one" "only" "or" "other"
    "should" "so" "some" "such" "than" "that" "the" "then" "there"
    "therefore" "these" "they" "this" "those" "thus" "to" "upon" "we" "what"
    "when" "where" "which" "while" "who" "will" "with" "would"))

;; When #t, use the fixed function-words list instead of top-n frequent words.
(define use-function-words (make-parameter #f))

;; Read a "word,frequency" CSV into a hash of word -> count.
(define (read-freq-table path)
  (for*/fold ([h (hash)])
             ([line (in-list (rest (file->lines path)))]
              [m (in-value (regexp-match #px"^(.*),([0-9]+)\\s*$" line))]
              #:when m
              [w (in-value (canonicalize (string-downcase (string-trim (cadr m) "\""))))])
    (hash-update h w (lambda (c) (+ c (string->number (caddr m)))) 0)))

;; How many of the most frequent words to use as features.
(define top-n (make-parameter 100))

;; The `n` most frequent words across `tables` (ties broken alphabetically).
(define (top-words tables [n (top-n)])
  (define totals
    (for*/fold ([h (hash)]) ([t (in-list tables)] [(w c) (in-hash t)])
      (hash-update h w (lambda (x) (+ x c)) 0)))
  (define ranked
    (sort (hash->list totals)
          (lambda (a b) (or (> (cdr a) (cdr b))
                            (and (= (cdr a) (cdr b)) (string<? (car a) (car b)))))))
  (map car (take ranked (min n (length ranked)))))

;; Keep only the words in `words` (a list) from a count table.
(define (restrict table words)
  (for*/hash ([w (in-list words)] [c (in-value (hash-ref table w 0))] #:when (> c 0))
    (values w c)))

(define (csv-path dir id) (build-path dir (string-append id ".csv")))

(define (essay-count id)
  (length (filter (lambda (l) (non-empty-string? (string-trim l)))
                  (file->lines (build-path by-student-dir (string-append id ".txt"))))))

;; Student ids (sorted) that have at least `min-essays` essays.
(define (students-with-essays min-essays)
  (sort (for*/list ([f (in-list (directory-list by-student-dir))]
                    [name (in-value (path->string f))]
                    #:when (regexp-match? #rx"[.]txt$" name)
                    [id (in-value (substring name 0 (- (string-length name) 4)))]
                    #:when (file-exists? (csv-path train-dir id))
                    #:when (>= (essay-count id) min-essays))
          id)
        string<?))

(define (held-out-essay id) (read-freq-table (csv-path test-dir id)))

;; List of (name . counts) for every synthetic essay, e.g. ("claude_01" . #hash(...)).
(define (synthetic-essays)
  (for/list ([f (in-list (sort (map path->string (directory-list synthetic-dir)) string<?))]
             #:when (regexp-match? #rx"[.]csv$" f))
    (cons (substring f 0 (- (string-length f) 4))
          (read-freq-table (build-path synthetic-dir f)))))

;; How many made-up occurrences each word gets before counting (add-alpha
;; smoothing). 1 is "add-one". With only the top 100 words, every student has
;; many real occurrences of each, so add-one barely changes anything.
(define smoothing (make-parameter 1))

;; Temperature for likelihood scaling. T=1 is unscaled (original behaviour).
;; T>1 dampens confidence: each word count n is divided by T before exponentiation,
;; so p(w)^n becomes p(w)^(n/T). Higher T -> flatter posterior -> less overconfidence.
(define temperature (make-parameter 1))

;; Cap on word counts. Each word's count is clamped to this maximum before
;; computing the likelihood, limiting how much any single word can dominate.
;; #f means no cap.
(define count-cap (make-parameter #f))

;; An "abstract writer": exact probability of every word, built from one or
;; more count tables, smoothed over a vocabulary of `vocab` words so unseen
;; words are unlikely but not impossible:
;;   p(w) = (count(w) + alpha) / (total + alpha * vocab)
;; Stored as (counts alpha . denominator) rather than one entry per word.
(define (build-model tables vocab)
  (define counts
    (for*/fold ([h (hash)]) ([t (in-list tables)] [(w c) (in-hash t)])
      (hash-update h w (lambda (x) (+ x c)) 0)))
  (define alpha (smoothing))
  (list* counts alpha (+ (apply + (hash-values counts)) (* alpha vocab))))

(define (word-prob model w)
  (match-define (list* counts alpha denom) model)
  (/ (+ alpha (hash-ref counts w 0)) denom))

;; ---------------------------------------------------------------------------
;; the probabilistic model
;; ---------------------------------------------------------------------------

;; Given a (symbolic) author and a table author -> value, return that author's
;; value. This is the "look up the key" step; Roulette tracks every branch.
(define (lookup author table)
  (let loop ([entries table])
    (match entries
      [(list (cons _ v)) v]
      [(cons (cons a v) rest) (if (equal? author a) v (loop rest))])))

;; Log-likelihood that writer `model` produces `essay` (word -> count).
;; Uses log-space to avoid underflow, especially with temperature scaling.
;; Each word contributes (n/T) * log(p(w)); summing is equivalent to
;; multiplying p(w)^(n/T) in the original space.
(define (essay-log-likelihood model essay)
  (for/sum ([(w n) (in-hash essay)])
    (define capped-n (if (count-cap) (min n (count-cap)) n))
    (* (/ (exact->inexact capped-n) (exact->inexact (temperature)))
       (log (exact->inexact (word-prob model w))))))

;; Observe the whole essay using the log-sum-exp trick:
;; subtract the best log-likelihood before exponentiating so the best
;; author gets exp(0)=1 and all others get values in (0,1]. This avoids
;; underflow regardless of essay length or temperature.
(define (observe-essay! author models essay)
  (define log-liks (for/list ([m (in-list models)])
                     (cons (car m) (essay-log-likelihood (cdr m) essay))))
  (define best-log (apply max (map cdr log-liks)))
  (observe! (flip (lookup author (for/list ([l (in-list log-liks)])
                                   (cons (car l) (exp (- (cdr l) best-log))))))))

;; How many words to observe per query (see `infer-author`).
(define chunk-size (make-parameter 200))

;; Every word occurrence in a count table (word -> count), as a list.
(define (essay-words essay)
  (for*/list ([(w n) (in-hash essay)] [_ (in-range n)]) w))

;; Posterior over authors after reading `essay`, starting from `prior`
;; (a list of (author . probability)). `models` maps each author to a model.
;;
;; Each word is observed exactly like a ciphertext letter:
;;   (observe! (equal? (enc (letter-dist) key) 20))     ; Caesar
;;   (observe! (equal? (word-dist author models w) w))  ; here
;; and Roulette does the inference.
;;
;; Essays are read in chunks of `chunk-size` words: observe a chunk, take the
;; posterior, and use it as the prior for the next chunk (sequential Bayesian
;; updating, the same "learning from data" as the coin example). Observing
;; a whole long essay in one query makes Roulette's exact fractions grow
;; without bound; a 12,000-word essay ran the engine out of memory. Between
;; chunks the posterior is rounded to double precision (~16 digits) and
;; turned back into an exact fraction, so each chunk starts small.
;;
;; With very large fractions the engine's results carry rounding error: on
;; long essays some authors came back with posteriors like -1e-53. Anything
;; that small is noise (at least 1e16 times below the leading author), so
;; authors whose posterior is not positive are dropped and the rest are
;; renormalized to sum to 1.
(define (infer-author prior models essay)
  (define final
    (for/fold ([prior prior]) ([chunk (in-slice (chunk-size) (essay-words essay))])
      (clear-cache!)
      (define d
        (query
         (define author (make-categorical prior))
         (for ([w (in-list chunk)])
           (observe! (equal? (word-dist author models w) w)))
         author))
      (define kept
        (for/list ([(a p) (in-pmf d)] #:when (positive? p))
          (cons a (inexact->exact (exact->inexact p)))))
      (define total (apply + (map cdr kept)))
      (for/list ([a+p (in-list kept)]) (cons (car a+p) (/ (cdr a+p) total)))))
  (pmf (for/hash ([a+p (in-list final)]) (values (car a+p) (cdr a+p)))))

;; ATTRIBUTION: who, among these students, wrote `essay`?
;; `models` is a list of (student-id . model). Starts from a uniform prior,
;; like the uniform prior on Caesar keys. Returns a pmf over student ids.
(define (attribute essay models)
  (infer-author (for/list ([m (in-list models)]) (cons (car m) (/ 1 (length models))))
                models essay))

;; VERIFICATION: did `student` write `essay`, or did someone else?
;; "Someone else" is modeled by `background`, a model built from many other
;; students. `prior` is how likely we think it is, before reading, that the
;; student wrote it. Returns a pmf over #t / #f.
(define (verify essay student-model background #:prior [prior 1/2])
  (infer-author (list (cons #t prior) (cons #f (- 1 prior)))
                (list (cons #t student-model) (cons #f background))
                essay))

;; ---------------------------------------------------------------------------
;; experiment (milestone 1 plan)
;; ---------------------------------------------------------------------------
;;
;; For each of N students with >= 5 essays:
;;   - their model is built from every essay but the first
;;   - attribution: run `attribute` on their held-out first essay; correct if
;;     they come out on top
;;   - verification: run `verify` on (a) their own held-out essay, (b) the
;;     held-out essay of the next student in the list (a student impostor),
;;     and (c) one AI-written essay (an AI impostor)

(define (pmf-argmax d)
  (car (argmax cdr (for/list ([(v p) (in-pmf d)]) (cons v p)))))

;; Margin: difference between top-1 and top-2 probabilities (0 = no preference, 1 = certain).
(define (pmf-margin d)
  (define probs (sort (map (lambda (vp) (exact->inexact (cdr vp)))
                           (for/list ([(v p) (in-pmf d)]) (cons v p))) >))
  (if (>= (length probs) 2)
      (- (first probs) (second probs))
      (exact->inexact (first probs))))

;; Verification confidence: how far a binary probability is from 0.5 (0 = uncertain, 1 = certain).
(define (verify-confidence p)
  (* 2.0 (abs (- (exact->inexact p) 0.5))))

(define (fmt p) (real->decimal-string p 3))

(define (run-experiment #:students [n 30] #:min-essays [min-essays 5])
  (define ids (take (students-with-essays min-essays) n))
  (define raw-train (for/hash ([id (in-list ids)]) (values id (read-freq-table (csv-path train-dir id)))))
  (define words (if (use-function-words)
                    function-words
                    (top-words (hash-values raw-train))))
  (define vocab (length words))
  (define train (for/hash ([(id t) (in-hash raw-train)]) (values id (restrict t words))))
  (define held-out (for/hash ([id (in-list ids)]) (values id (restrict (held-out-essay id) words))))
  (define ai (for/list ([e (in-list (synthetic-essays))]) (cons (car e) (restrict (cdr e) words))))
  (define models (for/list ([id (in-list ids)]) (cons id (build-model (list (hash-ref train id)) vocab))))
  (define background (build-model (hash-values train) vocab))

  (printf "~a students, ~a words (~a), smoothing ~a, temperature ~a, cap ~a, ~a AI essays\n\n"
          n vocab
          (if (use-function-words) "function words" "top frequent words")
          (smoothing) (temperature) (or (count-cap) "none") (length ai))
  (printf "student  top guess  P(top)  P(true)  attr-margin  P(own)  conf(own)  P(impostor)  conf(imp)  AI essay     P(AI)  conf(AI)\n")
  (define rows
    (for/list ([id (in-list ids)]
               [impostor (in-list (append (rest ids) (list (first ids))))]
               [i (in-naturals)])
      (define model (cdr (assoc id models)))
      (define d (attribute (hash-ref held-out id) models))
      (define guess (pmf-argmax d))
      (define margin (pmf-margin d))
      (define own ((verify (hash-ref held-out id) model background) #t))
      (define fake ((verify (hash-ref held-out impostor) model background) #t))
      (match-define (cons ai-name ai-essay) (list-ref ai (modulo i (length ai))))
      (define ai-p ((verify ai-essay model background) #t))
      (printf "~a     ~a       ~a   ~a    ~a        ~a   ~a      ~a       ~a      ~a  ~a   ~a\n"
              id guess
              (fmt (d guess)) (fmt (d id)) (fmt margin)
              (fmt own) (fmt (verify-confidence own))
              (fmt fake) (fmt (verify-confidence fake))
              (~a ai-name #:min-width 11) (fmt ai-p) (fmt (verify-confidence ai-p)))
      (flush-output)
      (list (equal? guess id) (> own 1/2) (<= fake 1/2) (<= ai-p 1/2)
            (verify-confidence own) (> own 1/2)
            (verify-confidence fake) (<= fake 1/2)
            (verify-confidence ai-p) (<= ai-p 1/2))))

  (define (cell-stats conf-k accepted-k)
    (define accepted (filter (lambda (r) (list-ref r accepted-k)) rows))
    (define rejected (filter (lambda (r) (not (list-ref r accepted-k))) rows))
    (define (avg-conf rs)
      (if (null? rs) "-"
          (real->decimal-string (/ (apply + (map (lambda (r) (list-ref r conf-k)) rs))
                                   (length rs)) 3)))
    (values (length accepted) (avg-conf accepted)
            (length rejected) (avg-conf rejected)))

  (define-values (own-acc own-conf-acc own-rej own-conf-rej)   (cell-stats 4 5))
  (define-values (imp-acc imp-conf-acc imp-rej imp-conf-rej)   (cell-stats 6 7))
  (define-values (ai-acc  ai-conf-acc  ai-rej  ai-conf-rej)    (cell-stats 8 9))

  (define (pct k) (real->decimal-string (* 100.0 (/ (count values (map k rows)) n)) 1))
  (printf "\nattribution accuracy (1 of ~a):          ~a%\n" n (pct first))

  (printf "\n--- Confusion Matrix (counts) ---\n")
  (printf "                  Accepted   Rejected\n")
  (printf "Own essay         ~a          ~a\n"      own-acc own-rej)
  (printf "Student impostor  ~a          ~a\n"      imp-acc imp-rej)
  (printf "AI essay          ~a          ~a\n"      ai-acc  ai-rej)

  (printf "\n--- Confusion Matrix (mean confidence) ---\n")
  (printf "                  Accepted   Rejected\n")
  (printf "Own essay         ~a      ~a\n"           own-conf-acc own-conf-rej)
  (printf "Student impostor  ~a      ~a\n"           imp-conf-acc imp-conf-rej)
  (printf "AI essay          ~a      ~a\n"           ai-conf-acc  ai-conf-rej))

;; ---------------------------------------------------------------------------
;; run it
;; ---------------------------------------------------------------------------

;; Check one essay's frequency table against one student's model:
;;   racket authorship.rkt synthetic_data_frequency/claude_01.csv 0001
(define (check-file path id #:min-essays [min-essays 5])
  (define ids (take (students-with-essays min-essays) 30))
  (define raw-train (for/list ([i (in-list ids)]) (read-freq-table (csv-path train-dir i))))
  (define words (top-words raw-train))
  (define vocab (length words))
  (define train (for/list ([t (in-list raw-train)]) (restrict t words)))
  (define own (restrict (read-freq-table (csv-path train-dir id)) words))
  (define essay (restrict (read-freq-table path) words))
  (define d (verify essay (build-model (list own) vocab) (build-model train vocab)))
  (printf "P(student ~a wrote ~a) = ~a\n" id path (real->decimal-string (d #t) 4)))

;; racket authorship.rkt [--top N] [--smoothing A] [essay-frequency.csv student-id]
(module+ main
  (define usage
    "usage: racket authorship.rkt [--top N] [--students N] [--function-words] [--smoothing A] [essay-frequency.csv student-id]")
  (define students 30)
  (let loop ([args (vector->list (current-command-line-arguments))])
    (match args
      [(list* "--top" n more) (top-n (string->number n)) (loop more)]
      [(list* "--students" n more) (set! students (string->number n)) (loop more)]
      [(list* "--function-words" more) (use-function-words #t) (loop more)]
      [(list* "--temperature" t more) (temperature (string->number t)) (loop more)]
      [(list* "--cap" c more) (count-cap (string->number c)) (loop more)]
      ;; read "0.01" as the exact fraction 1/100, so probabilities stay exact
      [(list* "--smoothing" a more)
       (smoothing (string->number a 10 'number-or-false 'decimal-as-exact))
       (loop more)]
      [(list) (run-experiment #:students students)]
      [(list path id) (check-file path id)]
      [_ (displayln usage)])))
