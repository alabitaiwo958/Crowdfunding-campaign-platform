;; Crowdfunding Campaign Manager
;; Manage campaigns, process contributions, release funds on milestones, protect backers, track delivery

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-campaign-ended (err u105))
(define-constant err-goal-not-met (err u106))
(define-constant err-milestone-incomplete (err u107))

(define-data-var campaign-counter uint u0)
(define-data-var contribution-counter uint u0)
(define-data-var milestone-counter uint u0)

(define-map campaigns uint {
  creator: principal, title: (string-ascii 100), goal: uint, raised: uint,
  deadline: uint, status: uint, milestones-total: uint, milestones-completed: uint
})

(define-map contributions uint {
  campaign-id: uint, backer: principal, amount: uint,
  timestamp: uint, refunded: bool
})

(define-map milestones uint {
  campaign-id: uint, milestone-num: uint, description: (string-ascii 200),
  amount: uint, completed: bool, verified: bool
})

(define-read-only (get-campaign (id uint)) (ok (map-get? campaigns id)))
(define-read-only (get-contribution (id uint)) (ok (map-get? contributions id)))
(define-read-only (get-milestone (id uint)) (ok (map-get? milestones id)))

(define-public (create-campaign (title (string-ascii 100)) (goal uint) (deadline uint) (milestones-total uint))
  (let ((id (+ (var-get campaign-counter) u1)))
    (map-set campaigns id {creator: tx-sender, title: title, goal: goal, raised: u0,
      deadline: deadline, status: u1, milestones-total: milestones-total, milestones-completed: u0})
    (var-set campaign-counter id)
    (ok id)))

(define-public (contribute (campaign-id uint) (amount uint))
  (let (
    (campaign (unwrap! (map-get? campaigns campaign-id) err-not-found))
    (contrib-id (+ (var-get contribution-counter) u1)))
    (asserts! (< block-height (get deadline campaign)) err-campaign-ended)
    (asserts! (> amount u0) err-invalid-amount)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (map-set contributions contrib-id {campaign-id: campaign-id, backer: tx-sender,
      amount: amount, timestamp: block-height, refunded: false})
    (map-set campaigns campaign-id (merge campaign {raised: (+ (get raised campaign) amount)}))
    (var-set contribution-counter contrib-id)
    (ok contrib-id)))

(define-public (add-milestone (campaign-id uint) (milestone-num uint) (description (string-ascii 200)) (amount uint))
  (let (
    (campaign (unwrap! (map-get? campaigns campaign-id) err-not-found))
    (ms-id (+ (var-get milestone-counter) u1)))
    (asserts! (is-eq (get creator campaign) tx-sender) err-unauthorized)
    (map-set milestones ms-id {campaign-id: campaign-id, milestone-num: milestone-num,
      description: description, amount: amount, completed: false, verified: false})
    (var-set milestone-counter ms-id)
    (ok ms-id)))

(define-public (complete-milestone (milestone-id uint))
  (let ((milestone (unwrap! (map-get? milestones milestone-id) err-not-found))
        (campaign (unwrap! (map-get? campaigns (get campaign-id milestone)) err-not-found)))
    (asserts! (is-eq (get creator campaign) tx-sender) err-unauthorized)
    (map-set milestones milestone-id (merge milestone {completed: true}))
    (ok true)))

(define-public (verify-milestone (milestone-id uint))
  (let ((milestone (unwrap! (map-get? milestones milestone-id) err-not-found))
        (campaign (unwrap! (map-get? campaigns (get campaign-id milestone)) err-not-found)))
    (asserts! (get completed milestone) err-milestone-incomplete)
    (map-set milestones milestone-id (merge milestone {verified: true}))
    (try! (as-contract (stx-transfer? (get amount milestone) tx-sender (get creator campaign))))
    (map-set campaigns (get campaign-id milestone) (merge campaign {
      milestones-completed: (+ (get milestones-completed campaign) u1)}))
    (ok true)))

(define-public (refund-backer (contribution-id uint))
  (let ((contrib (unwrap! (map-get? contributions contribution-id) err-not-found))
        (campaign (unwrap! (map-get? campaigns (get campaign-id contrib)) err-not-found)))
    (asserts! (< (get raised campaign) (get goal campaign)) err-goal-not-met)
    (asserts! (> block-height (get deadline campaign)) err-campaign-ended)
    (asserts! (not (get refunded contrib)) err-unauthorized)
    (try! (as-contract (stx-transfer? (get amount contrib) tx-sender (get backer contrib))))
    (map-set contributions contribution-id (merge contrib {refunded: true}))
    (ok true)))
