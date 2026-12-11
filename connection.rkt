#lang racket/base
(require "frames.rkt")
(provide read-h2-frame write-h2-frame! start-h2-client!
         h2-control-reply)

;; Blocking port I/O; caller owns transport, deadlines and synchronization.
;; Bound the payload before allocating or reading it.
(define (read-h2-frame in #:max-frame-size [limit 16384])
  (unless (and (exact-integer? limit) (<= 16384 limit #xffffff))
    (raise-argument-error 'read-h2-frame "integer between 16384 and 16777215" limit))
  (define header (read-bytes 9 in))
  (cond
    [(eof-object? header) eof]
    [else
     (unless (= (bytes-length header) 9)
       (error 'read-h2-frame "truncated frame header"))
     (define len (+ (arithmetic-shift (bytes-ref header 0) 16)
                    (arithmetic-shift (bytes-ref header 1) 8)
                    (bytes-ref header 2)))
     (when (> len limit)
       (error 'read-h2-frame "frame exceeds receive size limit"))
     (define payload (if (zero? len) #"" (read-bytes len in)))
     (unless (and (bytes? payload) (= (bytes-length payload) len))
       (error 'read-h2-frame "truncated frame payload"))
     (define-values (f _) (bytes->frame (bytes-append header payload) 0))
     f]))

(define (write-h2-frame! out f)
  (write-bytes (frame->bytes f) out)
  (flush-output out))

;; Disable server push until a client implements PUSH_PROMISE handling.
(define (start-h2-client! out)
  (write-bytes connection-preface out)
  (write-h2-frame! out (make-settings-frame (list (cons 2 0)))))

;; Stateless control reply helper, not a complete connection state machine.
;; SETTINGS application, ACK tracking and connection error mapping belong
;; to the stateful caller. Unknown/non-control frames return #f.
(define (h2-control-reply f)
  (define payload (frame-payload f))
  (define len (bytes-length payload))
  (define ack? (bitwise-bit-set? (frame-flags f) 0))
  (case (frame-type f)
    [(4)
     (unless (and (zero? (frame-stream-id f))
                  (zero? (remainder len 6))
                  (or (not ack?) (zero? len)))
       (error 'h2-control-reply "invalid SETTINGS frame"))
     (and (not ack?) (frame 0 settings-frame 1 0 #""))]
    [(6)
     (unless (and (zero? (frame-stream-id f)) (= len 8))
       (error 'h2-control-reply "invalid PING frame"))
     (and (not ack?) (frame 8 ping-frame 1 0 payload))]
    [else #f]))
