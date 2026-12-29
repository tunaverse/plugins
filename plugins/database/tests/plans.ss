#!tuna
(import (tuna) (test) (database plans))

(define measured
  '("Sort  (cost=1849.91..1850.41 rows=200 width=12) (actual time=5.627..5.700 rows=10 loops=1)"
    "  Sort Key: (count(*)) DESC"
    "  Buffers: shared hit=549"
    "  ->  HashAggregate  (cost=1840.26..1842.26 rows=200 width=12) (actual time=5.613..5.600 rows=10 loops=1)"
    "        Group Key: c.name"
    "        ->  Nested Loop  (cost=5.50..1814.38 rows=5177 width=4) (actual time=0.043..5.100 rows=5000 loops=1)"
    "              ->  Seq Scan on ev e  (cost=0.00..1795.00 rows=5177 width=4) (actual time=0.007..4.100 rows=5000 loops=1)"
    "                    Filter: (kind = 'payment.failed'::text)"
    "                    Rows Removed by Filter: 95000"
    "              ->  Index Scan using c_pkey on c  (cost=0.10..0.20 rows=1 width=8) (actual time=0.0001..0.0001 rows=1 loops=5000)"
    "                    Index Cond: (id = e.cid)"
    "Planning Time: 0.209 ms"
    "Execution Time: 5.656 ms"))

(define (near? a b) (< (abs (- a b)) 0.001))
(define (flat steps) (apply append (map (lambda (s) (cons s (flat (step-children s)))) steps)))

(test "a plan is read into steps with their own times and in words"
  (let* ([p (read-postgres-plan measured)] [steps (flat (plan-steps p))])
    (check-equal? '(0.209 5.656 ()) (list (plan-planning p) (plan-execution p) (plan-notes p)))
    (check-equal? '(("Sort" "by count(*) desc") ("Aggregate" "by c.name, hashed") ("Nested loop" "") ("Sequential scan" "ev e, where kind = 'payment.failed'") ("Index scan" "c by c_pkey, id = e.cid"))
      (map (lambda (s) (list (step-name s) (step-about s))) steps))
    (check (for-all near? '(0.1 0.5 0.5 4.1 0.5) (map step-time steps)))
    (check (for-all near? '(8.15 27.88 19.18 1795 0.2) (map step-cost steps)))
    (check-equal? '(10 10 5000 5000 1) (map step-rows steps))
    (check-equal? '(1 1 1 1 5000) (map step-loops steps))
    (check-equal? '("Filter: (kind = 'payment.failed'::text)" "Rows Removed by Filter: 95000") (step-notes (cadddr steps)))))

(test "a CTE and an InitPlan count where they are read, and workers count as one"
  (let ([steps (flat (plan-steps (read-postgres-plan
                 '("Limit  (cost=1798.01..1809.62 rows=1 width=40) (actual time=9.219..9.250 rows=1 loops=1)"
                   "  CTE x"
                   "    ->  Seq Scan on c  (cost=0.00..3.00 rows=200 width=8) (actual time=0.004..0.010 rows=200 loops=1)"
                   "  InitPlan 4"
                   "    ->  Result  (cost=1795.00..1795.01 rows=1 width=4) (actual time=9.191..9.200 rows=1 loops=1)"
                   "  ->  CTE Scan on x  (cost=0.00..11.61 rows=1 width=40) (actual time=9.218..9.240 rows=1 loops=1)"
                   "        Filter: (id = (InitPlan 4).col1)"))))])
    (check-equal? '(#f "CTE x" "InitPlan 4" #f) (map step-label steps))
    (check (for-all near? '(0.01 0.01 9.2 0.03) (map step-time steps))))
  (let ([steps (flat (plan-steps (read-postgres-plan
                 '("Gather  (cost=0.00..10.00 rows=10 width=4) (actual time=1.00..12.00 rows=10 loops=1)"
                   "  Workers Planned: 2"
                   "  Workers Launched: 2"
                   "  ->  Parallel Seq Scan on t  (cost=0.00..9.00 rows=4 width=4) (actual time=0.10..10.00 rows=3 loops=3)"
                   "  ->  Seq Scan on u  (cost=0.00..9.00 rows=4 width=4) (never executed)"))))])
    (check (for-all near? '(2 10 0) (map step-time steps)))
    (check-equal? '(#f #f #t) (map step-never-run? steps))))

(test "an estimated plan has costs and no times"
  (let ([steps (plan-steps (read-postgres-plan '("Seq Scan on \"Change Log\"  (cost=0.00..3.00 rows=200 width=8)" "  Filter: ((a)::text = 'it''s'::character varying)")))])
    (check-equal? '(#f #f 200 3.0 "\"Change Log\", where (a)::text = 'it''s'") (list (step-time (car steps)) (step-rows (car steps)) (step-estimate (car steps)) (step-cost (car steps)) (step-about (car steps))))))

(test "SQLite's steps stand under one another"
  (let ([steps (plan-steps (read-sqlite-plan '((3 0 "SCAN e") (5 0 "SEARCH c USING INTEGER PRIMARY KEY (rowid=?)") (9 0 "CO-ROUTINE x") (11 9 "SCAN t"))))])
    (check-equal? '(("Scan" "e") ("Search" "c USING INTEGER PRIMARY KEY (rowid=?)") ("Co-routine x" "")) (map (lambda (s) (list (step-name s) (step-about s))) steps))
    (check-equal? '("t") (map step-about (step-children (caddr steps))))))
