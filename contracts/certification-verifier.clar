;; Organic Certification Verifier
;; Verify organic practices, track certification, conduct audits, maintain compliance, enable verification

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u103))
(define-constant err-not-certified (err u104))
(define-constant err-expired (err u105))

(define-data-var farm-counter uint u0)
(define-data-var cert-counter uint u0)
(define-data-var audit-counter uint u0)

(define-map farms uint {
  farmer: principal, name: (string-ascii 100), location: (string-ascii 100),
  size-acres: uint, organic-since: uint, certified: bool
})

(define-map certifications uint {
  farm-id: uint, cert-body: (string-ascii 100), issue-date: uint,
  expiry-date: uint, cert-level: uint, status: bool
})

(define-map auditors principal {
  name: (string-ascii 100), authorized: bool, audits-completed: uint
})

(define-map audits uint {
  farm-id: uint, auditor: principal, audit-date: uint,
  compliance-score: uint, passed: bool, notes: (string-ascii 200)
})

(define-map compliance-records uint {
  farm-id: uint, period: uint, practices-verified: uint,
  violations: uint, status: bool
})

(define-read-only (get-farm (id uint)) (ok (map-get? farms id)))
(define-read-only (get-certification (id uint)) (ok (map-get? certifications id)))
(define-read-only (get-audit (id uint)) (ok (map-get? audits id)))
(define-read-only (get-auditor (auditor principal)) (ok (map-get? auditors auditor)))

(define-read-only (verify-farm-certification (farm-id uint))
  (let ((farm (unwrap! (map-get? farms farm-id) err-not-found)))
    (ok {certified: (get certified farm), organic-since: (get organic-since farm)})))

(define-public (register-farm (name (string-ascii 100)) (location (string-ascii 100)) (size-acres uint))
  (let ((id (+ (var-get farm-counter) u1)))
    (map-set farms id {farmer: tx-sender, name: name, location: location,
      size-acres: size-acres, organic-since: block-height, certified: false})
    (var-set farm-counter id)
    (ok id)))

(define-public (register-auditor (name (string-ascii 100)))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set auditors tx-sender {name: name, authorized: true, audits-completed: u0})
    (ok true)))

(define-public (issue-certification (farm-id uint) (cert-body (string-ascii 100)) (validity-period uint) (cert-level uint))
  (let ((cert-id (+ (var-get cert-counter) u1))
        (farm (unwrap! (map-get? farms farm-id) err-not-found))
        (auditor-data (unwrap! (map-get? auditors tx-sender) err-not-found)))
    (asserts! (get authorized auditor-data) err-unauthorized)
    (map-set certifications cert-id {farm-id: farm-id, cert-body: cert-body,
      issue-date: block-height, expiry-date: (+ block-height validity-period),
      cert-level: cert-level, status: true})
    (map-set farms farm-id (merge farm {certified: true}))
    (var-set cert-counter cert-id)
    (ok cert-id)))

(define-public (conduct-audit (farm-id uint) (compliance-score uint) (passed bool) (notes (string-ascii 200)))
  (let ((audit-id (+ (var-get audit-counter) u1))
        (auditor-data (unwrap! (map-get? auditors tx-sender) err-not-found))
        (farm (unwrap! (map-get? farms farm-id) err-not-found)))
    (asserts! (get authorized auditor-data) err-unauthorized)
    (map-set audits audit-id {farm-id: farm-id, auditor: tx-sender,
      audit-date: block-height, compliance-score: compliance-score,
      passed: passed, notes: notes})
    (map-set auditors tx-sender (merge auditor-data {
      audits-completed: (+ (get audits-completed auditor-data) u1)}))
    (var-set audit-counter audit-id)
    (ok audit-id)))

(define-public (record-compliance (farm-id uint) (period uint) (practices-verified uint) (violations uint))
  (let ((farm (unwrap! (map-get? farms farm-id) err-not-found)))
    (asserts! (is-eq (get farmer farm) tx-sender) err-unauthorized)
    (map-set compliance-records farm-id {farm-id: farm-id, period: period,
      practices-verified: practices-verified, violations: violations,
      status: (is-eq violations u0)})
    (ok true)))

(define-public (revoke-certification (cert-id uint))
  (let ((cert (unwrap! (map-get? certifications cert-id) err-not-found))
        (auditor-data (unwrap! (map-get? auditors tx-sender) err-not-found)))
    (asserts! (get authorized auditor-data) err-unauthorized)
    (map-set certifications cert-id (merge cert {status: false}))
    (ok true)))
