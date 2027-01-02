;; Copyright 2018 - 2026 guenchi
;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;; You may obtain a copy of the License at
;;     http://www.apache.org/licenses/LICENSE-2.0
;; Unless required by applicable law or agreed to in writing, software
;; distributed under the License is distributed on an "AS IS" BASIS,
;; WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
;; See the License for the specific language governing permissions and
;; limitations under the License.

;; A RECORD NO PRODUCER WRITES, AT THE END OF THE STORE'S OWN LOG.
;;
;; (append-own-record! store actor cut payload) appends one record on the writer
;; STORE owns, through a session of the log layer, as the product's records go
;; on. -> its event (<writer> . <seq>). CUT is what the record depends on, the
;; store's own writer left out of it as in every record.
;;
;; For a plan that is to be completed: a completion is written only by a store
;; whose writer continues the plan's, so a plan published under another
;; writer's name is refused before anything the fixture asks about. The
;; including fixture imports (theourgia log).
(define (append-own-record! store actor cut payload)
  (let* ((s (log-begin store (lambda args 'applied)))
         (v (session-view s))
         (own (view-writer v))
         (at (view-expect-seq v))
         (r (session-append! s (make-frame (view-revision v) (view-epoch v) own at actor
                                           (remp (lambda (d) (string=? own (car d))) cut) payload))))
    (session-commit! s)
    (log-end! s)
    (unless (eq? 'committed (car r)) (assertion-violation 'append-own-record! "the record was not written" r))
    (cons own at)))
