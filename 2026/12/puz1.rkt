#!/usr/bin/env racket
#lang debug racket

(require compatibility/package)
(require data/heap)
(require errortrace)
(require racket/fixnum)
(require racket/trace)
(require srfi/2) ; and-let*
(require memoize)

(module+ room
  (provide (struct-out rp)
           (struct-out port-table-entry)
           dijkstra
           make-neighbors
           make-neighbors2
           port-count
           port-table-ref
           port-number->point)
  (struct rp (coord portnum)
    #:transparent
    #:methods gen:custom-write
    [(define write-proc
       (lambda (p port mode)
         (match-define (rp coord portnum) p)
         (write-string "{row=" port)
         (write (row-of coord) port)
         (write-string " col=" port)
         (write (col-of coord) port)
         (write-string " port=" port)
         (write (port-number->string portnum) port)
         (write-string "}" port)))])

;  (define (ports grid side)
;    (let ([coord* (edge side)])
;      (for/list ([coord coord*]) (rp coord side))))

  (define (port-number->string n)
    (let-values ([(quo side) (quotient/remainder n 4)])
      (format "~a ~a" (side->symbol side) quo)))

  (module+ test
    (require rackunit)
    (parameterize ([Height 19] [Width 19])
      (check-equal? (port-number->string 0) "N 0")
      (check-equal? (port-number->string 1) "E 0")
      (check-equal? (port-number->string 2) "S 0")
      (check-equal? (port-number->string 3) "W 0")

      (check-equal? (port-number->string 75) "W 18")
      (check-equal? (port-number->string 74) "S 18")
      (check-equal? (port-number->string 73) "E 18")
      (check-equal? (port-number->string 72) "N 18")
      ))

  (define (move-toward-side coord side)
    (define (make-coord row col)
      (and (<= 0 row) (< row (Height))
           (<= 0 col) (< col (Width))
           (point row col)))

    (let ([row (row-of coord)] [col (col-of coord)])
      (cond
        [(= Nside side) (make-coord (sub1 row) col)]
        [(= Sside side) (make-coord (add1 row) col)]
        [(= Eside side) (make-coord row (add1 col))]
        [(= Wside side) (make-coord row (sub1 col))])))

  ;;; (module+ test
  ;;;   (parameterize ([Height 19] [Width 19])
  ;;;     (for* ([row (Height)]
  ;;;            [col (Width)]
  ;;;            [pnum (port-count)]
  ;;;            #:do [(define coord (point row col))
  ;;;                  (define p (rp coord pnum))
  ;;;                  (define ppnum (port-number p))
  ;;;                  (define side (modulo pnum 4))])
  ;;;       (if ppnum
  ;;;         (check-eq? (move-toward-side coord side) #f)
  ;;;         (check-not-eq?
  ;;;           (move-toward-side coord side) #f
  ;;;           (format "(row=~a col=~a) ~a -> ~a" row col coord (side->symbol side)))))))



  (module+ test
    (parameterize ([Height 19] [Width 19])
      (let ([p (point 9 9)])
        (for ([side (list Nside Eside Sside Wside)]
              [q (list (point 8 9)
                       (point 9 10)
                       (point 10 9)
                       (point 9 8))])
          (check-eq? (move-toward-side p side) q)))))

  (define ((make-neighbors grid subtables) p)
    (match-define (rp coord side) p)
    (define k (at grid coord))
    (unless k
      (error 'make-neighbors "Nothing at ~a?" p))
    (define subtable (dict-ref subtables k))
    (when (> side 3)
      (error 'make-neighbors "Huge side ~a" side))
    (let-values ([(ns ws)
                  (for/fold ([ns '()] [ws '()])
                            ([other-side (other-sides side)]
                             #:do [(define d (side-table-get subtable side other-side))]
                             #:unless (eq? (most-positive-fixnum) d))
                    (values (cons (rp coord other-side) ns)
                            (cons d ws)))])
      (let ([coord2 (move-toward-side coord side)])
        (if coord2
          (values (cons (rp coord2 (opposite side)) ns)
                  (cons 1 ws))
          (values ns ws)))))

  ; These subtables are full size, not the tiny BFS ones.
  (define ((make-neighbors2 grid subtables) p)
    (match-define (rp coord portnum) p)
    (define k (at grid coord))
    (unless k
      (error 'make-neighbors2 "Nothing at ~a?" p))
    (define subtable (dict-ref subtables k))
    (unless subtable
      (error 'make-neighbors2 "No subtable for ~a?" k))
    (let-values ([(ns ws)
                  (for/fold ([ns '()] [ws '()])
                            ([other-port (port-count)]
                             #:unless (= portnum other-port)
                             #:do [(define ent (port-table-ref subtable portnum other-port))]
                             #:when ent)
                    (match-define (port-table-entry path d) ent)
                    (values (cons (rp coord other-port) ns)
                            (cons d ws)))])
      (let ([coord2 (move-toward-side coord (modulo portnum 4))])
        (if coord2
          (values (cons (rp coord2 (opposite portnum)) ns)
                  (cons 1 ws))
          (values ns ws)))))

  (module+ test
    (let ([puzdat (read (open-input-file "test.scm"))])
      (parameterize ([Height 5]
                     [Width 5]
                     [tiles (dict-ref puzdat 'tiles)]
                     [rooms (dict-ref puzdat 'rooms)])
        (let ([table
                (for/hasheq ([k (in-dict-keys (tiles))])
                  (values
                    k
                    (for*/fold ([tab (make-port-table)])
                               ([src (port-count)]
                                [dst (port-count)]
                                #:when (dst . > . src))
                      (port-table-set! tab src dst (port-table-entry '() 100))
                      tab)))])
          (let ([res (dijkstra (make-neighbors2 (dict-ref (rooms) 'T) table))])
            (for* ([n (Width)]
                   [e (Height)]
                   #:do [(define np (port-number->point (* 4 n)))
                         (define ep (port-number->point (add1 (* 4 e))))
                         (define ent (port-table-ref res np ep))])
              (printf "~a <-> ~a = ~a~n" np ep ent)))))))

  (struct heap-entry (point distance))
  (define (heap-entry<=? a b)
    (<= (heap-entry-distance a) (heap-entry-distance b)))

  (define (port-index row col side)
    (cond
      [(and (= Nside side) (zero? row))             col]
      [(and (= Sside side) (= (sub1 (Height)) row)) col]
      [(and (= Wside side) (zero? col))             row]
      [(and (= Eside side) (= (sub1 (Width)) col))  row]
      [else #f]))

  (define (port-number p)
    (match-define (rp coord side) p)
    (and-let* ([i (port-index (row-of coord) (col-of coord) side)])
      (+ side (* 4 i))))

  (define (port-number->point n)
    (let-values ([(quo side) (quotient/remainder n 4)])
      (cond
        [(= Nside side) (rp (point 0                quo) side)]
        [(= Sside side) (rp (point (sub1 (Height))  quo) side)]
        [(= Wside side) (rp (point quo              0) side)]
        [(= Eside side) (rp (point quo              (sub1 (Width))) side)]
        [else (error 'number->port "Unmatched n ~a" n)])))

  (define (port-side portnum)
    (remainder portnum 4))

  (define (subports portnum)
    (define p (port-number->point portnum))
    (define side (port-side portnum))
    (for/list ([subport (in-range side (port-count) 4)])
      (rp (rp-coord p) subport)))

  (module+ test
    (parameterize ([Width 5 ] [Height 5])
      (for ([pn (in-list '(4 5 6 7))]
            #:do [(define p (port-number->point pn))
                  (define coord (rp-coord p))])

        (printf "(port-number ~a) => ~a~n" p (port-number p))
        (printf "SUBPORTS (~a) ~a~n" pn (subports pn))
        )))


  (module+ test
    (for ([x (in-list '(5 19))])
      (parameterize ([Height x] [Width x])
        (for*/fold ([points (set)]
                    #:result (check-eq? (port-count) (set-count points)))
                   ([row (Height)]
                    [col (Width)]
                    [side (in-list sides)]
                    #:do [(define p (rp (point row col) side))
                          (define num (port-number p))]
                    #:when num)
          (check-equal? (port-number->point num) p (format "Port number ~a is wrong" num))
          (set-add points p))

        (for/fold ([points (set)]
                   #:result (check-eq? (port-count) (set-count points)))
                  ([n (port-count)]
                   #:do [(define p (port-number->point n))])
          (check-equal? (port-number p) n)
          (set-add points p)))))

  (define (port-count)
    (* 2 (+ (Width) (Height))))

  (define (port-pair-count)
    (/ (* (port-count) (sub1 (port-count))) 2))

  (module+ test
    (parameterize ([Width 19][Height 19])
      (check-eq? (port-number (rp (point 0 0) Nside)) 0)
      (check-eq? (port-number (rp (point 0 1) Nside)) 4)
      (check-eq? (port-number (rp (point 0 1) Sside)) #f)
      (check-eq? (port-number (rp (point 0 1) Eside)) #f)
      (check-eq? (port-number (rp (point 0 1) Wside)) #f)

      (check-eq? (port-number (rp (point 0 18) Eside)) 1)

      (check-eq? (port-number (rp (point 18 0) Sside)) 2)
      (check-eq? (port-number (rp (point 18 1) Sside)) 6)
      (check-eq? (port-number (rp (point 18 1) Nside)) #f)
      (check-eq? (port-number (rp (point 18 1) Eside)) #f)
      (check-eq? (port-number (rp (point 18 1) Wside)) #f)

      (check-eq? (port-number (rp (point 0 0) Wside)) 3)

      (check-eq? (port-count) (* 4 19))
      (check-eq? (port-pair-count) 2850)
      ))

  (define (make-port-table) (make-vector (port-pair-count) #f))
  (define (port-table-set! tab p q x)
    (and-let* ([np (or (and (number? p) p) (port-number p))]
               [nq (or (and (number? q) q) (port-number q))])
      (vector-set! tab (triangle np nq) x)))
  (define (port-table-ref tab p q)
    (and-let* ([np (or (and (number? p) p) (port-number p))]
               [nq (or (and (number? q) q) (port-number q))])
      (vector-ref tab (triangle np nq))))
  (define (port-table-entry-count tab)
    (vector-count (lambda (x) x) tab))

  (struct port-table-entry (path dist) #:transparent)
  
  ; Returns a port-table where entries are port-table-entry structs
  (define dijkstra
    (case-lambda
      [(neighbors)
       (dijkstra neighbors subports)]
      [(neighbors subports)
       (define table (make-port-table))

       (for ([src (port-count)])
         (dijkstra1 src neighbors table subports))

       table]))

  (define (dijkstra1 src-port neighbors table subports)
    (define starts (subports src-port))
    (define dist (make-hash))
    (define prev (make-hash))

    (define (reconstruct dst)
      (let lp ([p dst] [rpath '()])
        (if (hash-has-key? prev p)
          (lp (hash-ref prev p) (cons p rpath))
          (reverse rpath))))

    (define queue (make-heap heap-entry<=?))
    (define (queue-empty?) (zero? (heap-count queue)))
    (define (push! p d) (heap-add! queue (heap-entry p d)))
    (define (pop!)
      (match-let ([(heap-entry p d) (heap-min queue)])
        (heap-remove-min! queue)
        (values p d)))

    (for ([start (in-list starts)])
      (hash-set! dist start 0)
      (hash-set! prev start #f)
      (push! start 0))

    (define (in-neighbors vertex)
      (call-with-values (lambda () (neighbors vertex))
                        in-parallel))

    (let loop ()
      (unless (queue-empty?)
        (let-values ([(vertex distance) (pop!)])
          (unless (distance . > . (hash-ref dist vertex))
            (for ([(nbr cost) (in-neighbors vertex)])
              (let ([new-distance (+ distance cost)])
                (when (new-distance . < . (hash-ref dist nbr +inf.0))
                  (hash-set! dist nbr new-distance)
                  (hash-set! prev nbr vertex)
                  (push! nbr new-distance))))))
        (loop)))

    (for ([goal-port (port-count)]
          #:unless (= goal-port src-port)
          #:do [(define goals (subports goal-port))])
      (let-values
        ([(goal d) (for/fold
                     ([lo-goal #f] [lo-dist +inf.0])
                     ([goal goals]
                      #:do [(define d (hash-ref dist goal +inf.0))]
                      #:when (d . < . lo-dist))
                     (values goal d))])
        (when goal
          (port-table-set! table src-port goal-port
                           (port-table-entry (reconstruct goal) d)))))


      #|
      ; and then we should be able to use this later to drill down a la A*

      (let ([goals (filter goal? (hash-keys dist))])
        (unless (null? goals)
          (let ([dest (argmin (lambda (p) (hash-ref dist p)) goals)])
            (let lp ([p dest])
              (if (hash-has-key? prev p)
                (let ([q (hash-ref prev p)])
                  (lp q)
                  (printf " -(~a)-> ~a" (hash-ref dist p) p))
                (printf "~a" p))))
          (display #\newline)))
      |#
  )
)

(module+ test
  (require rackunit)
  (require (submod ".." room test)))

(define data-input-port (make-parameter #f))
(define Width (make-parameter #f))
(define Height (make-parameter #f))
(define tiles (make-parameter #f))
(define rooms (make-parameter #f))

(define EMPTY-SPACE (char->integer #\.))
(define WALL        (char->integer #\#))
(define (point row col) (+ col (* row (Width))))
(define (row-of p) (quotient p (Width)))
(define (col-of p) (remainder p (Width)))
(module+ test
  (for ([x (in-list '(5 19))])
    (parameterize ([Height x] [Width x])
      (for* ([col (Width)]
             [row (Height)]
             #:do [(define p (point row col))])
        (check-eq? (row-of p) row)
        (check-eq? (col-of p) col)))))

(define (point<? p q) (< p q))
(define (max-point) (sub1 (* (Width) (Height))))
(define (in-bounds? p)
  (<= 0 p (max-point)))
(define at
  (case-lambda
    [(grid p)
     (and (in-bounds? p)
          (if (fxvector? grid)
            (fxvector-ref grid p)
            (vector-ref grid p)))]
    [(grid row col)
     (at grid (point row col))]))

(define N -i)
(define E 1)
(define S +i)
(define W -1)
(define dirs (list N E S W))
(define Nside 0)
(define Eside 1)
(define Sside 2)
(define Wside 3)
(define sides (list Nside Eside Sside Wside))
(define (opposite side) (bitwise-xor side 2))
(define (other-sides side) (map (lambda (n) (bitwise-xor side n)) '(1 2 3)))
(define side->symbol
  (let ([v (vector 'N 'E 'S 'W)])
    (lambda (side)
      (if (side . < . 4)
        (vector-ref v side)
        (string->symbol (format "~a" side))))))
(module+ test
  (for ([a (list Nside Eside Sside Wside)]
        [b (list Sside Wside Nside Eside)])
    (check-eq? (opposite a) b))
  (for ([n (list 0 4 8 16)]
        #:do [(define e (add1 n))
              (define s (add1 e))
              (define w (add1 s))])
    (check-eq? (opposite n) s)
    (check-eq? (opposite s) n)
    (check-eq? (opposite e) w)
    (check-eq? (opposite w) e))
  (for ([n (* 4 19)])
    (check-eq? (opposite (opposite n)) n))
  (for ([a sides])
    (let ([not-a (set-subtract sides (list a))])
      (check-eq? (set-symmetric-difference (other-sides a) not-a)
                 '())))
  )
(define side->dir
  (let ([dir (vector N E S W)])
    (lambda (side) (vector-ref dir side))))
(module+ test
  (for ([side (list Nside Eside Sside Wside)]
        [dir  (list N     E     S     W)])
    (check-eq? (side->dir side) dir)))

(define (neighbors p)
  (map (lambda (d)
         (+ p (real-part d) (* (Width) (imag-part d))))
       dirs))

(define ((reachable-neighbors grid) p)
  (filter (empty-space? grid) (neighbors p)))

(define empty-space?
  (case-lambda
    [(grid) (lambda (p)
              (eq? EMPTY-SPACE (at grid p)))]
    [(grid p)
     ((empty-space? grid) p)]))
(define (wall? grid p)
  (eq? WALL (at grid p)))

(define (edges)
  (set->list
    (set-union
      (for*/set ([row (list 0 (sub1 (Height)))]
                 [col (Width)])
        (point row col))
      (for*/set ([col (in-list (list 0 (sub1 (Width))))]
                 [row (Height)])
        (point row col)))))

(define/match (edge side)
  [((== Nside)) (for/list ([col (Width)])   (point 0 col))]               ; N
  [((== Eside)) (for/list ([row (Height)])  (point row (sub1 (Width))))]  ; E
  [((== Sside)) (for/list ([col (Width)])   (point (sub1 (Height)) col))] ; S
  [((== Wside)) (for/list ([row (Height)])  (point row 0))])              ; W
(module+ test
  (parameterize ([Width 5] [Height 5])
    (check-equal? (edge Nside)
                  '(0 1 2 3 4))
    (check-equal? (edge Wside)
                  '(0 5 10 15 20))))

(define (ports grid)
  (filter (empty-space? grid) (edges)))

(define (port grid side)
  (findf (empty-space? grid) (edge side)))

; returns which side it's on, or #f if it isn't
(define (port-side grid p)
  (and (empty-space? grid p)
       (match/values (values (col-of p) (row-of p))
         [(_ 0)                     Nside]
         [(0 _)                     Wside]
         [((== (sub1 (Width))) _)   Eside]
         [(_ (== (sub1 (Height))))  Sside]
         [(_ _)                     #f])))

(define (set-subtract* l s)
  (filter-not (lambda (x) (set-member? s x)) l))

(define (make-side-table) (make-fxvector 6 (most-positive-fixnum)))
(define (triangle p q)
  (when (= p q) (error 'triangle "p and q must differ (~a)" p))
  (if (< q p) (triangle q p)
    (+ (/ (* q (sub1 q)) 2) p)))
(define (side-table-get tab s t)
  (fxvector-ref tab (triangle s t)))
(define (side-table-set! tab s t x)
  (fxvector-set! tab (triangle s t) x))

(define (bfs-ports grid neighbors)
  (define dist (make-side-table))
  (for/list ([start-side (list Nside Eside Sside)]
             #:do [(define start (port grid start-side))])
    (define visited (mutable-set start))
    ;(printf "start=~v goal=~v~n" start goal)
    (let loop ([frontier (list start)] [d 0])
      (unless (null? frontier)
        (let node ([p (car frontier)] [ps (cdr frontier)] [queue '()])
          (unless (= p start)
            (let ([goal (port-side grid p)])
              (when goal (side-table-set!
                           dist start-side goal d))))
          (let* ([ns (set-subtract* (neighbors p) visited)]
                 [queue (append queue ns)])
            (for ([n ns]) (set-add! visited n))
            (if (null? ps)
              (loop queue (add1 d))
              (node (car ps) (cdr ps) queue)))))))
  dist)

(module+ recurse
  (provide make-table)
  (require (submod ".." room))
  (define (make-table subtable)
    (for/hasheq ([(k grid) (in-dict (rooms))])
                (define dist (make-side-table))
                (for* ([from-side sides]
                       [to-side sides]
                       #:unless (to-side . <= . from-side))
                  (side-table-set! dist from-side to-side
                                   (or (dijkstra (make-neighbors grid subtable)
                                                 from-side to-side)
                                       (most-positive-fixnum))))
                (values k dist))))

(define (read-puzdat filename)
  (let ([puzdat (read (open-input-file filename))])
    (tiles (dict-ref puzdat 'tiles))
    (rooms (dict-ref puzdat 'rooms))
    (Width (dict-ref puzdat 'width))
    (Height (dict-ref puzdat 'height))))

(module+ main
  (command-line
    #:args
    (filename)
    (data-input-port (open-input-file filename)))

  (let ([puzdat (read (data-input-port))])
    (tiles (dict-ref puzdat 'tiles))
    (rooms (dict-ref puzdat 'rooms))
    (Width (dict-ref puzdat 'width))
    (Height (dict-ref puzdat 'height))))

(module+ main
  (require (submod ".." room))
  (require (submod ".." recurse))
  ; (for ([row (Height)])
  ;   (for ([col (Width)])
  ;     (display (integer->char (at (dict-ref (tiles) 'T) row col))))
  ;   (display #\newline))

  (define/memo (table0)
    (for/hasheq ([(k tile) (in-dict (tiles))])
      (let ([st (bfs-ports tile (reachable-neighbors tile))])
        (values k st))))

  ; (define (tables)
  ;   (let lp ([n 8] [subtable (table0)] [tables '()])
  ;     (if (zero? n)
  ;       (cons subtable tables)
  ;       (lp (sub1 n) (time (make-table subtable)) (cons subtable tables)))))

  ; (let ([table (car (tables))])
  ;   (let ([subtable (dict-ref table 'T)])
  ;     (printf "E -> W = ~a~n" (side-table-get  subtable Eside Wside))))

  (define-syntax-rule
    (t body ...)
    (let-values ([(result cpu wall gc) (time-apply (lambda () body ...) '())])
      (display "\u23F1 ")
      (let lp ([label '(body ...)])
        (unless (null? label)
          (printf " ~a" (car label))
          (lp (cdr label))))
      (printf ": cpu=~a wall=~a gc=~a~n" cpu wall gc)
      (apply values result)))

  (define (subports1 portnum)
    (define p (port-number->point portnum))
    (define side (remainder portnum 4))
    (list (rp (rp-coord p) side)))

  (define/memo (table1)
    (for/hasheq ([(k grid) (in-dict (rooms))])
      ;(printf "k=~a~n" k)
      (let ([t1 (dijkstra (make-neighbors grid (table0)) subports1)])
        ;(printf "~a n=~a~n" k (vector-count (lambda (x) x) t1))
        (values k t1))))

  (define/memo (table n)
    ;(printf "(table ~a)..." n)
    (cond
      [(zero? n) (table0)]
      [(= 1 n) (table1)]
      [else
        (for/hasheq ([(k grid) (in-dict (rooms))])
          (let ([t1 (dijkstra (make-neighbors2 grid (table (sub1 n))))])
            ;(printf "~a ~a n=~a~n" n k (vector-count (lambda (x) x) t1))
            (values k t1)))]))

  ; (for ([level (in-list '(1 2 8 9))])
  ;   (printf "===~nLEVEL ~a~n===~n" level)
  ;   (for ([(k ptab) (in-dict (table level))])
  ;     (printf "~a~n" k)
  ;     (for* ([src (port-count)]
  ;            [dst (in-range (add1 src) (port-count))]
  ;            #:do [(define ent (port-table-ref ptab src dst))]
  ;            #:when ent)
  ;       (match-define (port-table-entry path cost) ent)
  ;       (printf "~a <-> ~a = ~a (len ~a)~n" (port-number->point src)
  ;                                           (port-number->point dst)
  ;                                           cost (length path)))
  ;     (printf "~n")))

  (table 9)
  (define (key<? a b)
    (if (number? a)
      (if (number? b)
        (< a b)
        b)            ; symbols come first
      (if (number? b) ; a is a symbol
        a
        (string<? (symbol->string a) (symbol->string b)))))

  (for* ([k (sort (dict-keys (tiles)) key<?)]
         [level (in-list '(1 2 8 9))]
          #:do [(define ptab (dict-ref (table level) k))])
      (printf "~a@~a: " k level)
      (if (or (not ptab) (zero? (vector-count (lambda (x) x) ptab)))
        (printf "\u2205")
        (for* ([src (port-count)]
               [dst (port-count)]
               #:unless (dst . <= . src)
               #:do [(define ent (port-table-ref ptab src dst))]
               #:when ent)
          (match-define (port-table-entry path cost) ent)
          (printf "~n~a <-> ~a =~a [~a]" src dst cost path)))
      (display #\newline))


  ; And now we have a lower bound (the E -> W) number.
  ; From here, we can, I think, drill down, assuming we saved the path (at
  ; level k=8), and it goes from grid G_8_0, ..., G_8_n, wher n >= 19.
  ; More specifically, it goes from G_8_i_in to G_8_i_out for all the G_8_i.
  ;
  ; But really, we have (* 19 19) = 361 estimates (lower bounds), so those
  ; initial heuristics show us how to place these 361 candidate paths in the
  ; prioq.
  ;
  ; We pop the top one off.  On the first round, this is our global lower bound
  ; case.  We refine this one down to level k-1.  This gives us a tighter,
  ; probably higher, bound.  We reinsert this work into the queue.  The next
  ; one we pop off is going to be the new global lower bound (could be the same
  ; path).  At each stage, we refine only that path, and only by 1 step.
  ;
  ; This is pretty good, but still that path is going to be extremely long.  I
  ; think we will benefit from trying to keep a cache of some kind, but I'm not
  ; sure how.  I guess I'll see how much time/memory it all takes.

  ; Next steps:
  ; TODO return all paths with distances, not just the min.
  ; (Maybe these aren't too big to just hold on to?)


  #|
  (for ([(k grid) (in-dict (rooms))])
    (for* ([from-side sides]
           [to-side sides]
           #:unless (to-side . <= . from-side))
      (let ([d (dijkstra grid
                         (make-neighbors grid table0)
                         from-side
                         to-side)])
        (printf "~a (from=~a to=~a) => ~a~n"
                k
                (side->symbol from-side)
                (side->symbol to-side)
                d))))
  |#
  )
