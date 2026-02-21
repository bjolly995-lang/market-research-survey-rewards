;; title: market_research_survey_rewards
;; version: 1.0.0
;; summary: Smart contract for Market Research Survey Rewards

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-REWARD u400)
(define-constant ERR-SURVEY-CLOSED u403)

(define-data-var contract-owner principal tx-sender)
(define-data-var total-surveys uint u0)
(define-data-var total-rewards-distributed uint u0)

(define-map surveys
  { survey-id: uint }
  {
    creator: principal,
    reward-amount: uint,
    target-responses: uint,
    current-responses: uint,
    status: (string-ascii 10),
    created-at: uint
  }
)

(define-map survey-responses
  { survey-id: uint, respondent: principal }
  {
    completed-at: uint,
    reward-claimed: bool
  }
)

(define-map user-rewards
  { user: principal }
  {
    total-earned: uint,
    surveys-completed: uint
  }
)

(define-public (create-survey (target-responses uint) (reward-per-response uint))
  (let (
    (survey-id (+ (var-get total-surveys) u1))
    (total-reward (* target-responses reward-per-response))
  )
    (if (> reward-per-response u0)
      (begin
        (map-set surveys
          { survey-id: survey-id }
          {
            creator: tx-sender,
            reward-amount: reward-per-response,
            target-responses: target-responses,
            current-responses: u0,
            status: "open",
            created-at: burn-block-height
          }
        )
        (var-set total-surveys survey-id)
        (ok survey-id)
      )
      (err ERR-INVALID-REWARD)
    )
  )
)

(define-public (submit-response (survey-id uint))
  (let (
    (survey (map-get? surveys { survey-id: survey-id }))
  )
    (match survey
      survey-data
        (if (is-eq (get status survey-data) "open")
          (let (
            (current-responses (get current-responses survey-data))
            (target-responses (get target-responses survey-data))
          )
            (if (< current-responses target-responses)
              (begin
                (map-set surveys
                  { survey-id: survey-id }
                  (merge survey-data { current-responses: (+ current-responses u1) })
                )
                (map-set survey-responses
                  { survey-id: survey-id, respondent: tx-sender }
                  { completed-at: burn-block-height, reward-claimed: false }
                )
                (ok true)
              )
              (err ERR-SURVEY-CLOSED)
            )
          )
          (err ERR-SURVEY-CLOSED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (claim-reward (survey-id uint))
  (let (
    (survey (map-get? surveys { survey-id: survey-id }))
    (response (map-get? survey-responses { survey-id: survey-id, respondent: tx-sender }))
  )
    (match response
      response-data
        (if (not (get reward-claimed response-data))
          (let (
            (reward-amount (get reward-amount (unwrap! survey (err ERR-NOT-FOUND))))
            (user-data (map-get? user-rewards { user: tx-sender }))
          )
            (begin
              (map-set survey-responses
                { survey-id: survey-id, respondent: tx-sender }
                (merge response-data { reward-claimed: true })
              )
              (match user-data
                existing
                  (map-set user-rewards
                    { user: tx-sender }
                    {
                      total-earned: (+ (get total-earned existing) reward-amount),
                      surveys-completed: (+ (get surveys-completed existing) u1)
                    }
                  )
                (map-set user-rewards
                  { user: tx-sender }
                  { total-earned: reward-amount, surveys-completed: u1 }
                )
              )
              (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) reward-amount))
              (ok reward-amount)
            )
          )
          (err ERR-INVALID-REWARD)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (close-survey (survey-id uint))
  (let (
    (survey (map-get? surveys { survey-id: survey-id }))
  )
    (match survey
      survey-data
        (if (is-eq (get creator survey-data) tx-sender)
          (begin
            (map-set surveys
              { survey-id: survey-id }
              (merge survey-data { status: "closed" })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-survey (survey-id uint))
  (map-get? surveys { survey-id: survey-id })
)

(define-read-only (get-user-stats (user principal))
  (map-get? user-rewards { user: user })
)

(define-read-only (get-total-rewards)
  (var-get total-rewards-distributed)
)
