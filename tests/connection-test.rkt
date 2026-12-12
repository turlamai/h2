#lang racket/base
(require rackunit h2/connection h2/frames)

(test-case "client preface disables server push"
  (define out (open-output-bytes))
  (start-h2-client! out)
  (define in (open-input-bytes (get-output-bytes out)))
  (check-equal? (read-bytes (bytes-length connection-preface) in) connection-preface)
  (check-equal? (settings-payload->list (frame-payload (read-h2-frame in))) (list (cons 2 0)))
  (check-true (eof-object? (read-h2-frame in))))

(test-case "bounded frame reader rejects truncated or oversized input"
  (for ([b (list #"abc" (bytes 0 0 1 0 0 0 0 0 1)
                 (bytes 0 64 1 0 0 0 0 0 1))])
    (check-exn exn:fail? (lambda () (read-h2-frame (open-input-bytes b))))))

(test-case "PING ACK echoes all eight opaque bytes"
  (define p (bytes 1 2 3 4 5 6 7 8))
  (define reply (h2-control-reply (frame 8 ping-frame 0 0 p)))
  (check-equal? reply (frame 8 ping-frame 1 0 p))
  (check-false (h2-control-reply reply)))

(test-case "SETTINGS ACK and validation"
  (define reply (h2-control-reply (make-settings-frame '())))
  (check-equal? reply (frame 0 settings-frame 1 0 #""))
  (check-false (h2-control-reply reply))
  (for ([f (list (frame 0 settings-frame 0 1 #"")
                 (frame 1 settings-frame 0 0 #"x")
                 (frame 6 settings-frame 1 0 (make-bytes 6))
                 (frame 7 ping-frame 0 0 (make-bytes 7)))])
    (check-exn exn:fail? (lambda () (h2-control-reply f)))))

(test-case "peer SETTINGS defaults and ordered updates"
  (define initial (make-h2-peer-settings))
  (check-equal? (h2-peer-setting initial 4) 65535)
  (check-equal? (h2-peer-setting initial 5) 16384)
  (define next (h2-apply-peer-settings initial
                  (make-settings-frame (list (cons 4 10) (cons 4 20)
                                             (cons 5 32768) (cons 99 1)))))
  (check-equal? (h2-peer-setting next 4) 20)
  (check-equal? (h2-peer-setting next 5) 32768)
  (check-false (h2-peer-setting next 99))
  (check-equal? (h2-peer-setting initial 4) 65535)
  (check-eq? (h2-apply-peer-settings next (frame 0 settings-frame 1 0 #"")) next))

(test-case "invalid peer SETTINGS never modify existing snapshot"
  (define initial (make-h2-peer-settings))
  (for ([bad (list (cons 2 0) (cons 4 #x80000000)
                   (cons 5 16383) (cons 5 #x1000000))])
    (check-exn exn:fail?
               (lambda ()
                 (h2-apply-peer-settings initial
                   (make-settings-frame (list (cons 4 7) bad)))))
    (check-equal? (h2-peer-setting initial 4) 65535)))
