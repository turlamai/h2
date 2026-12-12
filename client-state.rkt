#lang racket/base
(require "connection.rkt")
(provide make-h2-client-state h2-client-state?
         h2-client-state-peer-settings h2-client-state-send-window
         h2-client-open-stream h2-client-stream-state h2-client-stream-window
         h2-client-end-stream h2-client-reset-stream
         h2-client-apply-settings h2-client-window-update h2-client-reserve-data)

;; Immutable client-side state; the caller serializes transitions and I/O.
;; Only locally initiated streams are supported (server push disabled).
(struct stream (phase window) #:transparent)
(struct h2-client-state (next-id peer-settings send-window streams) #:transparent)
(define max-window #x7fffffff)
(define (make-h2-client-state)
  (h2-client-state 1 (make-h2-peer-settings) 65535 (hasheqv)))
(define (lookup s id)
  (hash-ref (h2-client-state-streams s) id
            (lambda () (error 'h2-client-state "unknown stream"))))
(define (replace-stream s id st)
  (struct-copy h2-client-state s
               [streams (hash-set (h2-client-state-streams s) id st)]))
(define (h2-client-stream-state s id) (stream-phase (lookup s id)))
(define (h2-client-stream-window s id) (stream-window (lookup s id)))
(define (h2-client-open-stream s)
  (define id (h2-client-state-next-id s))
  (define settings (h2-client-state-peer-settings s))
  (define limit (h2-peer-setting settings 3))
  (define active
    (for/sum ([st (in-hash-values (h2-client-state-streams s))])
      (if (eq? (stream-phase st) 'closed) 0 1)))
  (when (> id max-window) (error 'h2-client-open-stream "stream IDs exhausted"))
  (when (and limit (>= active limit))
    (error 'h2-client-open-stream "peer concurrency limit reached"))
  (values (struct-copy h2-client-state
                       (replace-stream s id (stream 'open (h2-peer-setting settings 4)))
                       [next-id (+ id 2)])
          id))
(define (h2-client-end-stream s id side)
  (define st (lookup s id))
  (define phase (stream-phase st))
  (define next
    (case side
      [(local) (case phase [(open) 'half-closed-local] [(half-closed-remote) 'closed] [else #f])]
      [(remote) (case phase [(open) 'half-closed-remote] [(half-closed-local) 'closed] [else #f])]
      [else (raise-argument-error 'h2-client-end-stream "'local or 'remote" side)]))
  (unless next (error 'h2-client-end-stream "invalid END_STREAM transition"))
  (replace-stream s id (struct-copy stream st [phase next])))
(define (h2-client-reset-stream s id)
  (replace-stream s id (struct-copy stream (lookup s id) [phase 'closed])))
(define (h2-client-apply-settings s f)
  (define old (h2-client-state-peer-settings s))
  (define next (h2-apply-peer-settings old f))
  (define delta (- (h2-peer-setting next 4) (h2-peer-setting old 4)))
  (define streams
    (for/hasheqv ([(id st) (in-hash (h2-client-state-streams s))])
      (define w (+ (stream-window st) delta))
      (values id
              (if (eq? (stream-phase st) 'closed)
                  st
                  (begin
                    (when (> w max-window) (error 'h2-client-apply-settings "stream window overflow"))
                    (struct-copy stream st [window w]))))))
  (struct-copy h2-client-state s [peer-settings next] [streams streams]))
(define (h2-client-window-update s id increment)
  (unless (and (exact-integer? increment) (<= 1 increment max-window))
    (raise-argument-error 'h2-client-window-update "positive 31-bit increment" increment))
  (define (add w)
    (define next (+ w increment))
    (when (> next max-window) (error 'h2-client-window-update "window overflow"))
    next)
  (if (zero? id)
      (struct-copy h2-client-state s [send-window (add (h2-client-state-send-window s))])
      (let ([st (lookup s id)])
        (if (eq? (stream-phase st) 'closed)
            s
            (replace-stream s id (struct-copy stream st [window (add (stream-window st))]))))))
;; Reserve the full DATA payload length, including padding, before sending.
;; A zero-length DATA frame is permitted even with negative stream credit.
(define (h2-client-reserve-data s id n)
  (define st (lookup s id))
  (unless (memq (stream-phase st) '(open half-closed-remote))
    (error 'h2-client-reserve-data "local side closed"))
  (unless (and (exact-nonnegative-integer? n)
               (<= n (h2-peer-setting (h2-client-state-peer-settings s) 5)))
    (raise-argument-error 'h2-client-reserve-data "valid DATA payload length" n))
  (unless (or (zero? n)
              (and (<= n (stream-window st)) (<= n (h2-client-state-send-window s))))
    (error 'h2-client-reserve-data "insufficient send window"))
  (struct-copy h2-client-state
               (replace-stream s id (struct-copy stream st [window (- (stream-window st) n)]))
               [send-window (- (h2-client-state-send-window s) n)]))
