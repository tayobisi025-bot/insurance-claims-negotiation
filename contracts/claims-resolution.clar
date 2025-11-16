
(define-map claims
  { claim-id: uint }
  {
    claimant: principal,
    status: (string-ascii 20),
    damage-amount: uint,
    settlement-offer: uint,
    negotiation-round: uint,
    created-at: uint,
    updated-at: uint,
    evidence-hash: (buff 32)
  }
)

(define-map settlement-history
  { claim-id: uint, round: uint }
  {
    proposed-amount: uint,
    counterOffer: uint,
    timestamp: uint,
    proposer: principal
  }
)

(define-data-var next-claim-id uint u0)
(define-data-var max-negotiation-rounds uint u5)

(define-public (submit-claim (damage-amount uint) (evidence-hash (buff 32)))
  (let
    (
      (claim-id (var-get next-claim-id))
      (caller tx-sender)
    )
    (if (> damage-amount u0)
      (begin
        (map-set claims
          { claim-id: claim-id }
          {
            claimant: caller,
            status: "submitted",
            damage-amount: damage-amount,
            settlement-offer: u0,
            negotiation-round: u0,
            created-at: burn-block-height,
            updated-at: burn-block-height,
            evidence-hash: evidence-hash
          }
        )
        (var-set next-claim-id (+ claim-id u1))
        (ok claim-id)
      )
      (err u1)
    )
  )
)

(define-public (assess-claim (claim-id uint) (assessed-amount uint))
  (match (map-get? claims { claim-id: claim-id })
    claim-data
      (if (is-eq (get status claim-data) "submitted")
        (begin
          (map-set claims
            { claim-id: claim-id }
            (merge claim-data {
              status: "assessed",
              settlement-offer: assessed-amount,
              updated-at: burn-block-height
            })
          )
          (ok true)
        )
        (err u2)
      )
    (err u3)
  )
)

(define-public (submit-counter-offer (claim-id uint) (offer-amount uint))
  (let ((caller tx-sender))
    (match (map-get? claims { claim-id: claim-id })
      claim-data
        (if (is-eq (get claimant claim-data) caller)
          (if (< (get negotiation-round claim-data) (var-get max-negotiation-rounds))
            (let
              (
                (round (+ (get negotiation-round claim-data) u1))
              )
              (map-set settlement-history
                { claim-id: claim-id, round: round }
                {
                  proposed-amount: (get settlement-offer claim-data),
                  counterOffer: offer-amount,
                  timestamp: burn-block-height,
                  proposer: caller
                }
              )
              (map-set claims
                { claim-id: claim-id }
                (merge claim-data {
                  settlement-offer: offer-amount,
                  negotiation-round: round,
                  updated-at: burn-block-height
                })
              )
              (ok round)
            )
            (err u4)
          )
          (err u5)
        )
      (err u3)
    )
  )
)

(define-public (settle-claim (claim-id uint) (final-amount uint))
  (match (map-get? claims { claim-id: claim-id })
    claim-data
      (if (and
            (is-eq (get status claim-data) "assessed")
            (<= final-amount (get damage-amount claim-data))
          )
        (begin
          (map-set claims
            { claim-id: claim-id }
            (merge claim-data {
              status: "settled",
              settlement-offer: final-amount,
              updated-at: burn-block-height
            })
          )
          (ok true)
        )
        (err u6)
      )
    (err u3)
  )
)

(define-read-only (get-claim (claim-id uint))
  (map-get? claims { claim-id: claim-id })
)

(define-read-only (get-settlement-history (claim-id uint) (round uint))
  (map-get? settlement-history { claim-id: claim-id, round: round })
)

(define-read-only (get-next-claim-id)
  (var-get next-claim-id)
)

