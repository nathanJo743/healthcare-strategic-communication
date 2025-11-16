
(define-data-var message-id-counter uint u0)
(define-data-var crisis-alert-active bool false)

(define-map messages
  { sender: principal, msg-id: uint }
  { content: (string-ascii 500), stakeholder-type: (string-ascii 50), timestamp: uint, category: (string-ascii 30) }
)

(define-map stakeholders
  { principal: principal }
  { entity-name: (string-ascii 100), engagement-level: uint, reputation-score: uint }
)

(define-map crisis-events
  { event-id: uint }
  { description: (string-ascii 200), severity: uint, status: (string-ascii 20), created-at: uint }
)

(define-map media-relations
  { media-outlet: principal }
  { outlet-name: (string-ascii 100), press-release-count: uint, last-contact: uint }
)

(define-public (register-stakeholder (entity-name (string-ascii 100)) (engagement-level uint))
  (if (and (> engagement-level u0) (<= engagement-level u10))
    (begin
      (map-set stakeholders { principal: tx-sender }
        { entity-name: entity-name, engagement-level: engagement-level, reputation-score: u50 }
      )
      (ok true)
    )
    (err u1)
  )
)

(define-public (send-message (content (string-ascii 500)) (stakeholder-type (string-ascii 50)) (category (string-ascii 30)))
  (let ((msg-id (var-get message-id-counter)))
    (map-set messages { sender: tx-sender, msg-id: msg-id }
      { content: content, stakeholder-type: stakeholder-type, timestamp: u0, category: category }
    )
    (var-set message-id-counter (+ msg-id u1))
    (ok msg-id)
  )
)

(define-public (initiate-crisis-response (description (string-ascii 200)) (severity uint))
  (if (<= severity u10)
    (let ((event-id (var-get message-id-counter)))
      (map-set crisis-events { event-id: event-id }
        { description: description, severity: severity, status: "active", created-at: u0 }
      )
      (var-set crisis-alert-active true)
      (var-set message-id-counter (+ event-id u1))
      (ok event-id)
    )
    (err u2)
  )
)

(define-public (resolve-crisis (event-id uint))
  (match (map-get? crisis-events { event-id: event-id })
    event
      (begin
        (map-set crisis-events { event-id: event-id }
          (merge event { status: "resolved" })
        )
        (var-set crisis-alert-active false)
        (ok true)
      )
    (err u3)
  )
)

(define-public (update-reputation (target principal) (score-change uint))
  (match (map-get? stakeholders { principal: target })
    stakeholder
      (let ((current-score (get reputation-score stakeholder)))
        (let ((new-score (if (< current-score score-change) u0 (- current-score score-change))))
          (map-set stakeholders { principal: target }
            (merge stakeholder { reputation-score: (if (> new-score u100) u100 new-score) })
          )
          (ok true)
        )
      )
    (err u4)
  )
)

(define-public (register-media-outlet (outlet-name (string-ascii 100)))
  (begin
    (map-set media-relations { media-outlet: tx-sender }
      { outlet-name: outlet-name, press-release-count: u0, last-contact: u0 }
    )
    (ok true)
  )
)

(define-read-only (get-message (sender principal) (msg-id uint))
  (map-get? messages { sender: sender, msg-id: msg-id })
)

(define-read-only (get-stakeholder-info (principal-addr principal))
  (map-get? stakeholders { principal: principal-addr })
)

(define-read-only (get-crisis-status (event-id uint))
  (map-get? crisis-events { event-id: event-id })
)

(define-read-only (is-crisis-active)
  (var-get crisis-alert-active)
)

