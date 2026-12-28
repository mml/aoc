#!/usr/bin/env racket
#lang debug racket

(require data/heap)
(require errortrace)
(require ffi/vector)
(require math/number-theory)
(require memoize)
(require racket/fixnum)
(require racket/generator)
(require racket/hash)
(require racket/trace)

(define forward (make-parameter #t))
(define broadcast (make-parameter #t))
(define timing (make-parameter #f))
(define strategies (make-parameter '(pairwise)))
(define combination-size (make-parameter 2))
(define grid-port (make-parameter (current-input-port)))

(define-syntax-rule
  (t label body ...)
  (let ([thunk (lambda () body ...)])
    (if (timing)
      (let-values ([(res cpu wall gc) (time-apply thunk '())])
        (eprintf "~a: wall=~a CPU=~a GC=~a~n"
                 label wall cpu gc)
        (apply values res))
      (thunk))))

(define-syntax-rule
  (t-every k label body ...)
  (let ([thunk (lambda () body ...)]
        [CPU 0] [WALL 0] [GC 0] [n 0])
    (if (timing)
      (let-values ([(res cpu wall gc) (time-apply thunk '())])
        (set! CPU (+ CPU cpu))
        (set! WALL (+ WALL wall))
        (set! GC (+ GC gc))
        (set! n (add1 n))
        (when (= n k)
          (eprintf "~a: n=~a wall=~a CPU=~a GC=~a~n"
                   label n (/ wall n) (/ cpu n) (/ gc n))
          (set! n 0) (set! CPU 0) (set! WALL 0) (set! GC 0))
        (apply values res))
      (thunk))))

(define-syntax-rule
  (maybe-time body ...)
  (let ([thunk (lambda () body ...)])
    (if (timing)
      (time (thunk))
      (thunk))))

(define-syntax (time-define stx)
  (syntax-case stx ()
    [(_ ((f arg1 ...) arg2 ...) body ...)
     #'(define f
         (lambda (arg1 ...)
           (lambda (arg2 ...)
             (maybe-time body ...))))]
    [(_ (f arg1 ...) body ...)
     #'(define f
         (lambda (arg1 ...)
           (maybe-time body ...)))]))

(struct node (vertex h-distance distance))
(define (node<= a b) (<= (node-h-distance a) (node-h-distance b)))

(define (min* a b) ; #f = +inf
  (cond [(not a) b]
        [(not b) a]
        [else (min a b)]))

(define ((make-ida* neighbors h) start goal?)
  (define (on-path? s path)
    (for/or ([p (in-list path)]) (equal? s p)))

  ;; => (values solution-or-#f smallest-f-over-bound-or-#f)
  (define (search path g bound)
    (let* ([node (car path)]
           [f (+ g (h node))])
      (cond
        [(> f bound)  (values #f f)]
        [(goal? node) (values (reverse path) f)]
        [else
          (let loop ([ns (neighbors node)] [next-bound #f])
            (if (null? ns)
              (values #f next-bound)
              (let ([nxt (car ns)])
                (if (on-path? nxt path)
                  (loop (cdr ns) next-bound)
                  (let-values ([(found t) (search (cons nxt path) (add1 g) bound)])
                    (if found
                      (values found t)
                      (loop (cdr ns) (min* next-bound t))))))))])))

  (trace-let deepen ([bound (h start)])
    (let-values ([(found t) (search (list start) 0 bound)])
      (cond
        [found found]
        [(not t) #f]
        [else (deepen t)]))))

; This A* stops when it hits a goal.
(define ((make-a* neighbors heur) start goal? dist)
  (dict-set! dist start 0)
  (define queue (make-heap node<=))
  (define pops 0)
  (define expanded 0)
  (heap-add! queue (node start (heur start) 0))

  (let loop ()
    (unless (zero? (heap-count queue))
      ;(eprintf "qlen=~a~n" (heap-count queue))
      (match-define (node vertex h-distance distance) (heap-min queue))
      (heap-remove-min! queue)
      (set! pops (add1 pops))
      (unless (goal? vertex)
        (unless (> distance (dict-ref dist vertex))
          (set! expanded (add1 expanded))
          (for ([nbr (in-list (neighbors vertex))])
            (let ([new-distance (add1 distance)])
              (when (new-distance . < . (dict-ref dist nbr +inf.0))
                (dict-set! dist nbr new-distance)
                (heap-add!
                  queue
                  (node nbr (+ (heur nbr) new-distance) new-distance))))))
        (loop))))
  ;(printf "pops ~a  expanded ~a  states ~a      \r"
  (printf "~n")
  dist)

(define (make-dijkstra neighbors)
  (make-a* neighbors (lambda (v) 0)))

(define (set-subtract* l s)
  (filter-not (lambda (x) (set-member? s x)) l))

(define ((make-bfs-mindist neighbors) start goal?)
  (define visited (mutable-set start))
  (let loop ([frontier (list start)] [d 0])
    (printf "frontier count ~v depth ~v~n" (length frontier) d)
    (if (null? frontier)
      #f
      (let node ([p (car frontier)] [ps (cdr frontier)] [queue '()])
        (if (goal? p)
          d
          (let* ([ns (set-subtract* (neighbors p) visited)] [queue (append queue ns)])
            (for ([n ns]) (set-add! visited n))
            (if (null? ps)
              (loop queue (add1 d))
              (node (car ps) (cdr ps) queue))))))))

; (struct gvec (vec cap)
;   #:transparent
;   #:mutable)
; (define (make-gvec [n 256]) (gvec (make-vector n #f)))
; (define (gvec-grow! gv n)
;   (let ([vec^ (make-vector n #f)])
;     (vector-copy! vec^ 0 (gv-vec gv))
;     (set-gvec-vec! gv vec^)
;     (set-gvec-cap! gv n)))
; (define (gvec-make-room! gv n)
;   (let ([cap (gvec-cap gv)])
;     (let lp ([ncap cap])
;       (cond
;         [(n . < . cap)]
;         [(n . < . ncap) (gvec-grow! gv ncap)]
;         [else (lp (* 2 ncap))]))))
; (define (gvec-set! gv n x)
;   (gvec-make-room! gv n)
;   (vector-set! (gvec-vec gv) n x))
; (define (gvec-ref gv n)
;   (if (n . < . (gvec-cap gv))
;     (vector-ref (gvec-vec gv) n)
;     #f))

; (define ((make-bfs-index neighbors) start)
;   (let ([dist (make-gvec)])
;     (gvec-set! dist start 0)
;     (let loop ([frontier (list start)] [d 1])
;       (eprintf "qlen=~a~n" (length frontier))
;       (if (null? frontier)
;         dist
;         (loop (t 'bfs-index-loop
;                  (for*/list ([p frontier]
;                              [q (neighbors p)]
;                              #:unless (gvec-ref dist q))
;                    (gvec-set! dist q d)
;                    q))
;               (add1 d))))))

(define FRONTIER_MAX 5000000)
(define ((make-bfs-dist-special neighbors dist-set! dist-ref) start dist)
  (define frontier (make-vector FRONTIER_MAX))
  (define len 0)
  (define queue (make-vector FRONTIER_MAX))
  (define next 0)
  (define (push! x)
    (vector-set! queue next x)
    (set! next (add1 next)))
  (define (swap!)
    (let ([tv frontier])
      (set! frontier queue)
      (set! queue tv)
      (set! len next)
      (set! next 0)))
  (dist-set! dist start 0)
  (push! start)
  (swap!)
  (let lp ([d 1])
    (cond
      [(zero? len) dist]
      [else
        (for ([i (in-range len)]
              #:do [(define p (vector-ref frontier i))
                    (define q* (neighbors p))]
              [q q*]
              #:unless (dist-ref dist q #f))
          (dist-set! dist q d)
          (push! q))
        (swap!)
        (lp (add1 d))])))

(define (make-bfs-dist neighbors)
  (make-bfs-dist-special neighbors dict-set! dict-ref!))

(define ((make-bfs neighbors) start)
  (let ([dist (make-hash (list (cons start 0)))])
    (let loop ([queue (list start)] [d 1])
      (eprintf "qlen=~a~n" (length queue))
      (if (null? queue)
        dist
        (loop (t 'bfs-loop
                 (for*/list ([p queue]
                             [q (neighbors p)]
                             #:unless (hash-has-key? dist q))
                   (hash-set! dist q d)
                   ;(when (multibot-goal? q)
                   ;  (printf "BFS SET goal ~v => ~v~n" q d))
                   q))
              (add1 d))))))

(define grid (void))
(define Width (void))
(define Height (void))
(define (reset)
  (set! grid (make-hasheqv))
  (set! Height 0)
  (set! Width 0))
(define (point row col) (make-rectangular col row))
(define at
  (case-lambda
    [(p) (hash-ref grid p #f)]
    [(row col) (at (make-rectangular col row))]))
(define grid-set!
  (case-lambda
    [(p v) (hash-set! grid p v)]
    [(row col v) (grid-set! (point row col) v)]))
(define (shelter? p) (eq? #\S (at p)))
(define (robot? p) (eq? #\@ (at p)))
(define (start? p)
  (if (forward) (robot? p) (shelter? p)))
(define (goal? p)
  (if (forward) (shelter? p) (robot? p)))
(define (starts)
  (filter start? (hash-keys grid)))
(define (goals)
  (filter goal? (hash-keys grid)))

(define (newline) (display #\newline))
(define (row-of p) (imag-part p))
(define (col-of p) (real-part p))
(define (manhattan-distance p q)
  (+ (abs (- (real-part p) (real-part q)))
     (abs (- (imag-part p) (imag-part q)))))

(define N -i)
(define E 1)
(define S +i)
(define W -1)
(define dirs (list N E S W))

; Returns #f when we didn't read a grid
(define (read-board!)
  (let loop ([line (read-line (grid-port))] [row 0])
    (cond
      [(or (eof-object? line)
           (zero? (string-length line)))
       (set! Height row)
       (positive? row)]
      [else
        (set! Width (string-length line))
        (for ([c (in-string line)]
              [col (in-naturals)])
          (hash-set! grid (point row col) c))
        (loop (read-line (grid-port)) (add1 row))])))

(define ind:dir-vec-vec (make-vector 4 #f))
(define ind:robots (make-parameter #f))
(define ind:shelters (make-parameter #f))
(define ind:position-count (make-parameter #f))
(define (ind:make-vec m [fill #f])
  (cond
    [(ind:maze? m) (make-vector (ind:maze-pos-count m) fill)]
    [(ind:multimaze? m)
     (ind:multivec
       m
       (make-vector
         (for/product ([m (in-vector (ind:multimaze-mazevec m))])
           (ind:maze-pos-count m))
         fill))]
    [else (error 'ind:make-vec "Unknown m: ~a" m)]))

; Treat it like a base-(ind:position-count) number
(define (ind:multi->index mm pv)
  (for/fold ([i 0])
            ([p pv]
             [m (ind:multimaze-mazevec mm)])
    (+ p (* (ind:maze-pos-count m) i))))

(define (ind:multivec-ref mv key [default (lambda () (error "key not found" key))])
  (vector-ref (ind:multivec-v mv) (ind:multi->index (ind:multivec-mm mv) key)))
(define (ind:multivec-set! mv key val)
  (vector-set! (ind:multivec-v mv) (ind:multi->index (ind:multivec-mm mv) key) val))

; A vector keyed by another vector, of N indices.
(struct ind:multivec (mm v)
  #:transparent
  #:methods gen:dict
  [(define dict-ref ind:multivec-ref)
   (define dict-set! ind:multivec-set!)
   (define (dict-iterate-first mv)
     (make-vector (vector-length (ind:multimaze-mazevec (ind:multivec-mm mv))) 0))
   (define (dict-iterate-next mv pos)
     (define (poscount i)
       (ind:maze-pos-count (vector-ref (ind:multimaze-mazevec (ind:multivec-mm mv)) i)))
     (define nxt (vector-copy pos))
     (let lp ([i 0])
       (if (= i (vector-length nxt))
         #f
         (let ([bump (add1 (vector-ref pos i))])
           (cond
             [(= bump (poscount i))
              (vector-set! nxt i 0)
              (lp (add1 i))]
             [else
               (vector-set! nxt i bump)
               nxt])))))
   (define (dict-iterate-key _ pos) pos)
   (define dict-iterate-value ind:multivec-ref)])

; A small layer over bytes^Wu16vectors.
;; Stores #f as 255^W#xFFFF, and retrieves 255^W#xFFFF as #f.
;; Implements the dict interface
(struct ind:bytes (b)
  #:transparent
  #:methods gen:dict
  [(define (dict-ref B k [default (lambda () (error "key not found" k))])
     (let ([x (u16vector-ref (ind:bytes-b B) k)])
       (if (= #xFFFF x)
         #f
         x)))
   (define (dict-set! B k v)
     (let ([x (if (eq? #f v) #xFFFF v)])
       (u16vector-set! (ind:bytes-b B) k v)))
   (define (dict-iterate-first _) 0)
   (define (dict-iterate-next B i)
     (let ([nxt (add1 i)])
       (and (nxt . < . (u16vector-length (ind:bytes-b B)))
            nxt)))
   (define (dict-iterate-key _ i) i)
   (define (dict-iterate-value B i)
     (dict-ref B i))])
(define (ind:make-bytes m [fill #xFFFF])
  (ind:bytes (make-u16vector (ind:maze-pos-count m) fill)))


(define (ind:set-dir-vec! dir v)
  (vector-set! ind:dir-vec-vec (index-of dirs dir) v))

(define (ind:gen-boards)
  (generator ()
    (let ([robot #f] [empties '()])
      (for* ([col Width]
             [row Height]
             #:do [(define p (point row col))
                   (define ch (at p))]
             #:unless (eq? #\# ch))
        (case ch
          [(#\@) (set! robot p)]
          [(#\.) (set! empties (cons p empties))]
          [(#\S) (yield robot p empties)
                 (set! robot #f)
                 (set! empties '())]))
      (values (void) (void) (void)))))

(define (ind:done? . vals)
  (andmap void? vals))

(define (ind:find-points)
  (for*/fold ([robots '()]
              [shelters '()]
              [empties '()])
             ([row Height]
              [col Width]
              #:do [(define p (point row col))
                    (define ch (at p))]
              #:unless (eq? #\# ch))
    (case ch
      [(#\@) (values (cons p robots) shelters empties)]
      [(#\S) (values robots (cons p shelters) empties)]
      [(#\.) (values robots shelters (cons p empties))])))

(struct ind:maze (robot shelter pos-count dir-vec-vec)
  #:transparent)

(define (in-index-tuples n k)
  (define base n)
  (for/stream ([i (in-range (expt base k))])
    (for/fold ([i i] [digits '()] #:result digits)
              ([_ (in-range k)])
      (values (quotient i base)
              (cons (remainder i base) digits)))))
(define (ind:combine-mazes maze*)
  (for* ([m1 maze*]
         [m2 maze*]
         #:unless (= (ind:maze-pos-count m1) (ind:maze-pos-count m2)))
    (error 'ind:combine-mazes "~a and ~a have differnt counts" m1 m2))
  (define maze-count (length maze*))
  (define pos-count1 (ind:maze-pos-count (car maze*)))
  (define pos-count (expt pos-count1 maze-count))
  (define (combine indices)
    (for/fold ([index 0])
              ([x indices]
               [m maze*])
      (+ x (* pos-count1 index))))
  (define maze (ind:maze (combine (map ind:maze-robot maze*))
                         (combine (map ind:maze-shelter maze*))
                         pos-count (make-vector 4)))
  (for ([dir dirs]
        [i (in-naturals)]
        #:do [(define v (make-vector pos-count))
              (define v* (map (lambda (m) (vector-ref (ind:maze-dir-vec-vec m) i))
                              maze*))]
        [index* (in-index-tuples pos-count1 maze-count)]
        #:do [(define index (combine index*))])
    (define dest (combine (map vector-ref v* index*)))
    (vector-set! v index dest)
    (ind:maze-set-dir-vec! maze dir v))
  maze)

(struct ind:multimaze (mazevec pos-count1)
  #:transparent)
(define (ind:maze-set-dir-vec! maze dir v)
  (vector-set! (ind:maze-dir-vec-vec maze) (index-of dirs dir) v))

(define (ind:make-multimaze maze*)
  (ind:multimaze (list->vector maze*) (ind:maze-pos-count (car maze*))))

(define (ind:number)
  (for/list ([(robot shelter empties) (in-producer (ind:gen-boards) ind:done?)])
    (let* ([points (list->vector (append (list robot shelter) empties))]
           [index (make-hash
                    (for/list ([p points] [i (in-naturals)])
                      (cons p i)))]
           [len (vector-length points)])
      (define (lookup p) (hash-ref index p))
      (define maze (ind:maze (lookup robot) (lookup shelter) len (make-vector 4)))
      (for ([dir dirs]
            #:do [(define v (make-vector len))]
            [p points]
            #:do [(define q (+ dir p))
                  (define ch (at q))
                  (define p~ (hash-ref index p))])
        (case ch
          [(#\#)         (vector-set! v p~ p~)]
          [(#\. #\S #\@) (vector-set! v p~ (lookup q))]
          [else (error 'number-board! "Unexpected ch ~v" ch)])
        (ind:maze-set-dir-vec! maze dir v))
      maze)))

(define ((ind:reachable-neighbors maze) p)
  (for/list ([v (ind:maze-dir-vec-vec maze)]
             #:do [(define q (vector-ref v p))]
             #:unless (= q p))
    q))

(define (ind:multi p*)
  (list->vector p*))

(define (ind:multipred mm)
  (define nbr (ind:reachable-neighbors-multi mm))
  (define pred (ind:make-vec mm))
  (for ([p (in-dict-keys pred)])
    (for ([n (nbr p)])
      (dict-set! pred n
                 (set-add (or (dict-ref pred n)
                              (set))
                          p))))
  pred)

(define (ind:pred-neighbors-multi mm)
  (let ([pred (ind:multipred mm)])
    (lambda (pv)
      (let ([s (dict-ref pred pv)])
        (if s
          (set->list s)
          '())))))

(define ((ind:reachable-neighbors-multi multimaze) pv)
  (define mazevec (ind:multimaze-mazevec multimaze))
  (define poscnt (ind:multimaze-pos-count1 multimaze))
  (define mazecnt (vector-length mazevec))
  (define cache-size (* poscnt mazecnt 4))
  (define (idx i p j)
    (+ p (* poscnt (+ j (* mazecnt i)))))
  (define lookup
    (let ([cache (make-fxvector cache-size -1)])
      (lambda (i j p)
        (let* ([k (idx i p j)]
               [x (fxvector-ref cache k)])
          (if (negative? x)
            (let* ([m (vector-ref mazevec j)]
                   [v (vector-ref (ind:maze-dir-vec-vec m) i)]
                   [q (vector-ref v p)])
              (fxvector-set! cache k q)
              q)
            x)))))
  (let ([len (vector-length pv)])
    (for/list
      ([i (in-range 4)]
       #:do [(define qv (make-vector len))]
       #:when (for/fold ([equal-count 0]
                         #:result (< equal-count len))      ; when we actually 
                        ([p (in-vector pv)]                 ; moved somewhere in
                         [j (in-naturals)]                  ; at least 1 robot
                         #:do [(define q (lookup i j p))])
                (vector-set! qv j q)
                (if (= q p)
                  (add1 equal-count)
                  equal-count)))
      qv)))

(define (neighbors p) (map (lambda (d) (+ p d)) dirs))
(define (mv-neighbor-contents p)
  (apply values (map at (neighbors p))))
(define (reachable-neighbors p)
  (if (eq? #\# (at p)) '()
    (for/list ([n (neighbors p)]
               #:when (memq (at n) '(#\@ #\. #\S)))
      n)))
(define (neighbor-ignoring-impossible-moves p dir)
  (let* ([dir (if (forward) dir (- dir))]
         [n (+ p dir)])
    (case (at n)
      [(#\@ #\. #\S) n]
      [else p])))

(define (bot<? a b)
  (let ([ca (col-of a)] [cb (col-of b)])
    (or (< ca cb)
        (and (= ca cb)
             (< (row-of a) (row-of b))))))

(struct multibot (bots)
  #:transparent
  #:guard (lambda (bots who)
           (sort bots bot<?)))

(define (multibot-start)
  (multibot (starts)))
(define (multibot-goal)
  (multibot (goals)))
(define (multibot-starts n)
  (let ([n (min n (length (starts)))])
    (map multibot (combinations (starts) n))))
(define (multibot-goals n)
  (let ([n (min n (length (goals)))])
    (map multibot (combinations (goals) n))))
(define (multibot-goal? m)
  (and (multibot? m)
       (andmap goal? (multibot-bots m))))

(define (multibot-neighbor m dir)
  (let ([bots (multibot-bots m)])
    (multibot
      (for/list ([bot bots])
        (neighbor-ignoring-impossible-moves bot dir)))))

(define (multibot-neighbors m)
  (map (lambda (dir) (multibot-neighbor m dir)) dirs))

(define dijkstra (make-dijkstra multibot-neighbors))
(define bfs (make-bfs multibot-neighbors))
(define (a* start)
  ((make-a* multibot-neighbors
            (lambda (p) (manhattan-distance start p))) start))
(define (time′ f . args)
  (let-values ([(result cpu real gc) (time-apply f args)])
    (apply printf "~a real  ~a cpu  ~a gc~n"
           (map (lambda (n) (real->decimal-string (/ n 1000) 3))
                (list real cpu gc)))
    (apply values result)))

(define (n-wise-db n)
  (define db (make-hash))
  (define bfs (make-bfs multibot-neighbors))
  (for* ([start (multibot-starts n)])
    (printf "group ~v~n" start)
    ; TODO: The map returned by bfs here is the min number of moves *from* the start.  But we really want the min number of moves **to the goal**!
    (let ([dist (bfs start)])
      (define to-goal #f)
      (t 'to-goal
         (for ([goal (multibot-goals n)]
               #:when (hash-has-key? dist goal))
           (set! to-goal (hash-ref dist goal))))
      (t 'hash-update!
         (for ([k (in-hash-keys dist)])
           (hash-update! dist k (lambda (d) (- to-goal d)))))
      (t 'hash-union!
         (hash-union! db dist))))
  db)

(trace-define (make-n-way-heur n)
  (define db (n-wise-db n))
  (lambda (m)
    (let ([n (min n (length (multibot-bots m)))])
      (for/fold ([largest -inf.0]) ;; aka for/max
                ([bots (in-combinations (multibot-bots m) n)])
        (let ([score (hash-ref db (multibot bots))])
          (if (score . > . largest)
            score
            largest))))))

(define (fewest-sum)
  (if (broadcast)
    (let ()
      (define bfs (make-bfs reachable-neighbors))
      (define dist (make-hash))
      (for ([p (starts) ])
        (hash-union! dist (bfs p)))

      ; Now dist contains the known shortest distance for
      ; each position, which we can use as a heuristic for
      ; A*

      (define (bfs-h m)
        (apply max
               (for/list ([bot (multibot-bots m)])
                 (hash-ref dist bot))))
      (define strategy-alist '())
      (when (memq 'bfs (strategies))
        (set! strategy-alist (cons (cons 'bfs bfs-h) strategy-alist)))
      (when (memq 'pairwise (strategies))
        (set! strategy-alist (cons (cons 'pairwise
                                         (make-n-way-heur (combination-size))) strategy-alist)))
      ; (define (a* start)
      ;   ((make-a* multibot-neighbors pairwise-h) start))
      (last
        (for/list ([(name h) (in-dict strategy-alist)])
          (eprintf "Start ~a~n" name)
          (time
            (for/sum ([(m dist) ((make-a* multibot-neighbors h)
                                 (multibot-start))])
              (cond
                [(multibot-goal? m)
                 (printf "~v ~v ~v~n" name m dist)
                 dist]
                [else 0]))))))
    (let ()
      (define dijkstra (make-dijkstra reachable-neighbors))
      (for/sum ([start (starts)])
        (for/sum ([(p dist) (dijkstra start)]
                  #:when (goal? p))
          dist)))))

(define (all-shelter? m)
  (for/and ([bot (multibot-bots m)]) (shelter? bot)))

(define (file! path)
  (grid-port (open-input-file path))
  (reset)
  (read-board!))

(define (bfs-multi)
  (define bfs (make-bfs-dist ind:reachable-neighbors-multi))
  (define n (length (ind:robots)))
  (define m (min n 3))
  (define dist (ind:make-vec m #f))
  (for/last ([start* (in-combinations (ind:robots) m)]
             [goal*  (in-combinations (ind:shelters) m)])
    (define start (ind:multi start*))
    (vector-fill! (ind:multivec-v dist) #f)
    (bfs start dist)
    (define goal (ind:multi goal*))
    (define d (dict-ref dist goal))
    (printf "~a: ~v~n" start d)
    d))
  ;(printf "~a: ~v~n" goal (dict-ref res goal)))

(define (A)
  (define (newline) (display #\newline))
  (define mazes (ind:number))
  (for ([maze mazes])
    (define bfs (make-bfs-dist (ind:reachable-neighbors maze)))
    (define dist (bfs (ind:maze-robot maze) (ind:make-vec maze #f)))
    (printf "~a: ~v~n" (ind:maze-robot maze) (dict-ref dist (ind:maze-shelter maze))))
  )

(define (vector-project v1 g)
  (for/vector #:length (vector-length g)
              ([i (in-vector g)])
    (vector-ref v1 i)))

; Needs to return a function from a multivec to the max across all the invocations.  :-o
(define (make-h mazes k)
  (define n (length mazes))
  (define gang-count (* 2 k))
  (define gang (make-vector gang-count))
  (define gangdist (make-vector gang-count))
  (define n/2 (/ n 2))
  (define (vector-max! v i x)
    (when (x . > . (vector-ref v i))
      (vector-set! v i x)))
  (for ([(j* m*) (in-splits mazes k)]
        [i (in-naturals)])
    (vector-set! gang i (list->vector j*))
    (define multimaze (ind:make-multimaze m*))
    (define dist (ind:make-vec multimaze))
    ;(define bfs (make-bfs-dist (ind:reachable-neighbors-multi multimaze)))
    (printf "Start pred...~n")
    (define nbr (t 'ind:pred-neighbors-multi (ind:pred-neighbors-multi multimaze)))
    (define bfs (make-bfs-dist-special nbr
                                       ind:multivec-set! ind:multivec-ref))
    (define goal (ind:multi (map ind:maze-robot m*)))
    (define start (ind:multi (map ind:maze-shelter m*)))
    (printf "make-h start ~a~n" start)
    (t 'make-h-bfs (bfs start dist))
    (vector-set! gangdist i dist))
  ; gang and gangdist now let me key in and find a heuristic for any point in
  ; the 12-space
  (lambda (pv)
    (for/fold ([hi -inf.0])
              ([i (in-range gang-count)]
               [g (in-vector gang)]
               [dist (in-vector gangdist)]
               #:do [(define k (vector-project pv g))])
      (max hi (dict-ref dist k)))))

(define (B-a* mazes)
  (define h (t 'make-h (make-h mazes 2)))
  (define mm (ind:make-multimaze mazes))
  (define start (ind:multi (map ind:maze-robot mazes)))
  (define goal (ind:multi (map ind:maze-shelter mazes)))
  (define (goal? x) (equal? goal x))
  (define a*
    (make-a* (ind:reachable-neighbors-multi mm) h))
  (printf "make-dist~n")
  (define dist (make-hash))
  (printf "a* start ~a~n" start)
  (t 'a* (a* start goal? dist))
  (define len (dict-ref dist goal))
  (unless len
    (error 'B-a* "Impossible: ~a~n" dist))
  (printf "~a: ~a~n" goal len)
  len)

; function is inefficient.
(define (B)
  (define (newline) (display #\newline))
  (define mazes (ind:number))
  (define m (min 6 (length mazes)))
  (if ((length mazes) . > . 6)
    (B-a* mazes)
    ; TODO don't just find the max here...
    ; either we run them all together and return the BFS result
    ; or we have to do splits, which we send off to another function which then tries to run A*
    (t 'B
       (define multimaze (ind:make-multimaze mazes))
       (define dist (ind:make-vec multimaze))
       ;(define bfs (make-bfs-dist (ind:reachable-neighbors-multi multimaze)))
       (define bfs (make-bfs-dist-special (ind:reachable-neighbors-multi multimaze)
                                          ind:multivec-set! ind:multivec-ref))
       (define start (ind:multi (map ind:maze-robot mazes)))
       (define goal (ind:multi (map ind:maze-shelter mazes)))
       (printf "B start ~a~n" start)
       (t 'bfs (bfs start dist))
       (define len (dict-ref dist goal))
       (printf "~a: ~v~n" goal len)
       (unless len
         (error 'B "Impossible: ~a~n" dist))
       len)))

(define (legendre a p)
  (define r (modulo a p))
  (cond
    [(zero? r) 0]
    [(= 1 (modular-expt r (quotient (sub1 p) 2) p)) 1]
    [else -1]))

(define (paley-hadamard p)
  (for/vector ([i (in-range (add1 p))])
    (for/vector ([j (in-range (add1 p))])
      (cond
        [(or (zero? i) (zero? j)) 1]
        [(= i j) -1]
        [else (legendre (- i j) p)]))))

(define (in-splits mazes k)
  (define len (length mazes))
  (unless (zero? (modulo len 4))
    (error 'splits "Need a multiple of 4."))
  (define H (paley-hadamard (sub1 len)))
  (for/stream ([i k]
               [h (cdr (vector->list H))]
               #:do []
               [x '(1 -1)])
    (for/fold ([j* '()] [m* '()])
              ([j (in-naturals)]
               [y h]
               #:when (= x y))
      (values (cons j j*) (cons (list-ref mazes j) m*)))))

(define (C)
  (define (newline) (display #\newline))
  (define mazes (ind:number))
  (define m (min 6 (length mazes)))
  (define dist (make-parameter #f))
  (for/fold ([hi -inf.0])
            ([m* (if ((length mazes) . > . 6)
                   (in-splits mazes 3)
                   (list mazes))])
    (t 'C
      (eprintf "Combining ~a mazes~n" (length m*))
      (define m^ (t 'ind:combine-mazes (ind:combine-mazes m*)))
      (if (dist)
        (bytes-fill! (ind:bytes-b (dist)) #xFF)
        (dist (ind:make-bytes m^)))
      (define bfs (make-bfs-dist (ind:reachable-neighbors m^)))
      (define start (ind:maze-robot m^))
      (define goal (ind:maze-shelter m^))
      ;(printf "C start ~a~n" m*)
      (t 'bfs (bfs start (dist)))
      (define len (dict-ref (dist) goal))
      (printf "~a: ~v~n" goal len)
      (if (len . > . hi) len hi)))
  )

(require rackunit)
(define (D)
  (define mazes (ind:number))
  (define mm (ind:make-multimaze mazes))
  (define nbr (ind:reachable-neighbors-multi mm))
  (define pred (ind:multipred mm))
  (for ([(k v) (in-dict pred)]
        #:do [(define n* (nbr k))])
    (printf "~a <- ~a~n" k v)
    (printf "~a -> ~a~n" k n*)))


(module+ main
  (command-line
    #:once-each
    [("-u" "--unicast" "--no-broadcast")
     "Run in unicast (part 1) mode"
     (broadcast #f)]
    [("-t" "--time")
     "Emit timing statistics"
     (timing #t)]
    [("-r" "--reverse")
     "Run search from shelters to robots"
     (forward #f)]
    #:once-any
    [("-b" "--bfs")
     "For broadcast, try BFS."
     (strategies '(bfs))]
    [("-c" "--combination-size")
     size
     "For broadcast, when using \"pairwise\", use \"pairs\" of the given size."
     (combination-size (string->number size))]
    #:args filename
    (unless (null? filename)
      (grid-port (open-input-file (car filename)))))

  (let ([prod 1])
    (let loop ()
      (reset)
      (when (read-board!)
        (A)
        (set! prod (* prod (B)))
        ;(set! prod (* prod (C)))
        ;(D)
        ;(printf "~v~n" ((make-ida* multibot-neighbors (make-pairwise-heur))
        ;                (multibot (starts))
        ;                all-shelter?))
        ;(set! prod (* prod (bfs-multi)))
        ;(printf "~v~n" ((make-bfs-mindist multibot-neighbors)
        ;                (multibot (starts))
        ;                all-shelter?))
        (printf "prod: ~a~n" prod)
        (loop)))
    (printf "Product is ~v~n" prod)))
