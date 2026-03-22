;; ------------------------------------------------------------
;; Pawn Service: Blockchain-Verified P2P NFT Collateral Lending
;; ------------------------------------------------------------
;; One-contract implementation with internal NFT registry, loan
;; lifecycle, repayment, and default liquidation.
;;
;; Design goals:
;; - No cross-contract calls or traits
;; - Use native STX transfers for principal and repayments
;; - Internal non-fungible collateral registry (no external NFTs)
;; - Simple flat interest (basis points), block-based durations
;; - Conservative checks and explicit status flags
;; ------------------------------------------------------------

;; -----------------------
;; Constants and settings
;; -----------------------
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_INVALID (err u102))
(define-constant ERR_EXISTS (err u103))
(define-constant ERR_STATUS (err u104))
(define-constant ERR_FUNDS (err u105))
(define-constant ERR_BOUNDS (err u106))

(define-constant STATUS_REQUESTED u0)     ;; borrower posted request
(define-constant STATUS_FUNDED u1)        ;; lender funded principal
(define-constant STATUS_REPAID u2)        ;; borrower fully repaid
(define-constant STATUS_DEFAULTED u3)     ;; time exceeded, not fully repaid
(define-constant STATUS_LIQUIDATED u4)    ;; lender claimed collateral
(define-constant STATUS_CANCELLED u5)     ;; borrower cancelled request

(define-constant MIN_PRINCIPAL u100000000) ;; 100 STX (microstacks)
(define-constant MIN_BPS u500)             ;; 5%
(define-constant MAX_BPS u5000)            ;; 50%
(define-constant BPS_DENOM u10000)
(define-constant BLOCKS_PER_DAY u144)
(define-constant MAX_DURATION (* u180 BLOCKS_PER_DAY)) ;; 180 days
(define-constant DEFAULT_GRACE (* u7 BLOCKS_PER_DAY))  ;; 7 days

;; -----------------------
;; Admin controls
;; -----------------------
;; Admin is optional and must be initialized once.
(define-data-var admin (optional principal) none)

(define-public (init-admin (who principal))
  (if (is-some (var-get admin))
      ERR_STATUS
      (begin (var-set admin (some who)) (ok who))))

(define-read-only (get-admin)
  (var-get admin))

(define-private (is-admin (p principal))
  (match (var-get admin)
    a (is-eq a p)
    false))

;; Emergency unlock by admin for stuck collateral in REQUESTED/CANCELLED
(define-public (admin-unlock (token-id uint) (to principal))
  (begin
    (asserts! (is-admin tx-sender) ERR_UNAUTHORIZED)
    (match (map-get? nfts {id: token-id})
      nft-data
        (let
          (
            (locked (get locked nft-data))
            (current-owner (get owner nft-data))
            (active (get active-loan nft-data))
          )
          (if (and locked (is-none active))
              (begin
                (map-set nfts {id: token-id}
                  { owner: to,
                    uri: (get uri nft-data),
                    note: (get note nft-data),
                    locked: false,
                    depositor: (get depositor nft-data),
                    active-loan: none
                  })
                (ok token-id))
              ERR_STATUS))
      ERR_NOT_FOUND)))

;; -----------------------
;; Internal NFT registry
;; -----------------------
;; Each deposited item is represented as an internal NFT id.
;; Ownership is tracked in the same contract; when deposited, the
;; token is owned by the contract principal and marked locked.

(define-data-var next-nft-id uint u1)

(define-map nfts
  { id: uint }
  {
    owner: principal,                     ;; current owner principal
    uri: (optional (string-ascii 256)),   ;; reference/metadata link
    note: (optional (string-utf8 256)),   ;; free-form description
    locked: bool,                         ;; true when escrowed
    depositor: principal,                 ;; original depositor
    active-loan: (optional uint)          ;; loan-id if engaged
  }
)

(define-read-only (get-nft (token-id uint))
  (map-get? nfts {id: token-id}))

(define-read-only (get-next-nft-id)
  (var-get next-nft-id))

(define-private (nft-safe-transfer (token-id uint) (from principal) (to principal))
  (match (map-get? nfts {id: token-id})
    nft
      (let
        (
          (owner (get owner nft))
          (locked (get locked nft))
        )
        (if (or (not (is-eq owner from)) locked)
            ERR_STATUS
            (begin
              (map-set nfts {id: token-id}
                { owner: to,
                  uri: (get uri nft),
                  note: (get note nft),
                  locked: locked,
                  depositor: (get depositor nft),
                  active-loan: (get active-loan nft)
                })
              (ok token-id))))
    ERR_NOT_FOUND))

;; Borrower mints and deposits collateral into contract escrow
(define-public (deposit-collateral (uri (optional (string-ascii 256))) (note (optional (string-utf8 256))))
  (let
    (
      (new-id (var-get next-nft-id))
    )
    (begin
      (var-set next-nft-id (+ new-id u1))
      (map-set nfts {id: new-id}
        { owner: (as-contract tx-sender),  ;; contract principal holds while locked
          uri: uri,
          note: note,
          locked: true,
          depositor: tx-sender,
          active-loan: none
        })
      (ok new-id))))

;; Allow depositor to withdraw only if not tied to an active loan and unlocked
(define-public (withdraw-collateral (token-id uint))
  (match (map-get? nfts {id: token-id})
    nft
      (let
        (
          (is-depositor (is-eq (get depositor nft) tx-sender))
          (active (get active-loan nft))
          (locked (get locked nft))
        )
        (if (and is-depositor (is-none active) (is-eq locked false))
            (begin
              (map-set nfts {id: token-id}
                { owner: tx-sender,
                  uri: (get uri nft),
                  note: (get note nft),
                  locked: false,
                  depositor: (get depositor nft),
                  active-loan: none
                })
              (ok token-id))
            ERR_STATUS))
    ERR_NOT_FOUND))

;; -----------------------
;; Loans
;; -----------------------
(define-data-var next-loan-id uint u1)

(define-map loans
  { id: uint }
  {
    borrower: principal,
    lender: (optional principal),
    token-id: uint,
    principal: uint,
    interest-bps: uint,
    duration: uint,
    grace: uint,
    created-at: uint,
    funded-at: (optional uint),
    repaid: uint,
    status: uint
  }
)

(define-read-only (get-loan (loan-id uint))
  (map-get? loans {id: loan-id}))

(define-read-only (get-next-loan-id)
  (var-get next-loan-id))

(define-read-only (compute-interest (principal uint) (bps uint))
  (ok (/ (* principal bps) BPS_DENOM)))

(define-read-only (compute-total-due (principal uint) (bps uint))
  (ok (+ principal (unwrap-panic (compute-interest principal bps)))))

(define-private (valid-terms (principal uint) (bps uint) (duration uint))
  (and (>= principal MIN_PRINCIPAL)
       (>= bps MIN_BPS)
       (<= bps MAX_BPS)
       (> duration u0)
       (<= duration MAX_DURATION)))

(define-public (create-loan-request (token-id uint) (principal uint) (interest-bps uint) (duration uint))
  (begin
    (asserts! (valid-terms principal interest-bps duration) ERR_BOUNDS)
    (match (map-get? nfts {id: token-id})
      nft
        (let
          (
            (is-depositor (is-eq (get depositor nft) tx-sender))
            (active (get active-loan nft))
            (locked (get locked nft))
          )
          (if (and is-depositor (is-none active) locked)
              (let
                (
                  (new-loan-id (var-get next-loan-id))
                )
                (begin
                  (var-set next-loan-id (+ new-loan-id u1))
                  (map-set loans {id: new-loan-id}
                    { borrower: tx-sender,
                      lender: none,
                      token-id: token-id,
                      principal: principal,
                      interest-bps: interest-bps,
                      duration: duration,
                      grace: DEFAULT_GRACE,
                      created-at: stacks-block-height,
                      funded-at: none,
                      repaid: u0,
                      status: STATUS_REQUESTED
                    })
                  (map-set nfts {id: token-id}
                    { owner: (get owner nft),
                      uri: (get uri nft),
                      note: (get note nft),
                      locked: true,
                      depositor: (get depositor nft),
                      active-loan: (some new-loan-id)
                    })
                  (ok new-loan-id)))
              ERR_STATUS))
      ERR_NOT_FOUND)))

(define-public (cancel-loan-request (loan-id uint))
  (match (map-get? loans {id: loan-id})
    loan
      (let
        (
          (borrower (get borrower loan))
          (status (get status loan))
          (token-id (get token-id loan))
        )
        (if (and (is-eq borrower tx-sender) (is-eq status STATUS_REQUESTED))
            (begin
              (map-set loans {id: loan-id}
                { borrower: borrower,
                  lender: (get lender loan),
                  token-id: token-id,
                  principal: (get principal loan),
                  interest-bps: (get interest-bps loan),
                  duration: (get duration loan),
                  grace: (get grace loan),
                  created-at: (get created-at loan),
                  funded-at: (get funded-at loan),
                  repaid: (get repaid loan),
                  status: STATUS_CANCELLED
                })
              (match (map-get? nfts {id: token-id})
                nft (begin
                      (map-set nfts {id: token-id}
                        { owner: (get owner nft),
                          uri: (get uri nft),
                          note: (get note nft),
                          locked: false,                         ;; unlock on cancel
                          depositor: (get depositor nft),
                          active-loan: none
                        })
                      (ok loan-id))
                ERR_NOT_FOUND))
            ERR_STATUS))
    ERR_NOT_FOUND))

(define-public (fund-loan (loan-id uint))
  (match (map-get? loans {id: loan-id})
    loan
      (let
        (
          (status (get status loan))
          (borrower (get borrower loan))
          (principal (get principal loan))
        )
        (if (or (is-eq borrower tx-sender) (not (is-eq status STATUS_REQUESTED)))
            ERR_STATUS
            (let ((transfer (stx-transfer? principal tx-sender borrower)))
              (match transfer
                success
                  (begin
                    (map-set loans {id: loan-id}
                      { borrower: borrower,
                        lender: (some tx-sender),
                        token-id: (get token-id loan),
                        principal: principal,
                        interest-bps: (get interest-bps loan),
                        duration: (get duration loan),
                        grace: (get grace loan),
                        created-at: (get created-at loan),
                        funded-at: (some stacks-block-height),
                        repaid: (get repaid loan),
                        status: STATUS_FUNDED
                      })
                    (ok loan-id))
                failure ERR_FUNDS))))
    ERR_NOT_FOUND))

(define-read-only (loan-total-due (loan-id uint))
  (match (map-get? loans {id: loan-id})
    loan (compute-total-due (get principal loan) (get interest-bps loan))
    ERR_NOT_FOUND))

(define-read-only (loan-deadline (loan-id uint))
  (match (map-get? loans {id: loan-id})
    loan
      (match (get funded-at loan)
        f (ok (+ f (get duration loan)))
        ERR_STATUS)
    ERR_NOT_FOUND))

(define-read-only (loan-claimable-after (loan-id uint))
  (match (map-get? loans {id: loan-id})
    loan
      (match (get funded-at loan)
        f (ok (+ (+ f (get duration loan)) (get grace loan)))
        ERR_STATUS)
    ERR_NOT_FOUND))

(define-public (repay (loan-id uint) (amount uint))
  (match (map-get? loans {id: loan-id})
    loan
      (let
        (
          (status (get status loan))
          (borrower (get borrower loan))
          (lender (get lender loan))
          (already (get repaid loan))
          (total (unwrap-panic (compute-total-due (get principal loan) (get interest-bps loan))))
        )
        (begin
          (asserts! (and (is-eq status STATUS_FUNDED) (is-eq borrower tx-sender)) ERR_STATUS)
          (match lender
            l
              (if (>= amount (- total already))
                  (let
                    (
                      (pay-amount (- total already))
                      (xfer (stx-transfer? (- total already) tx-sender l))
                    )
                    (match xfer
                      success
                        (begin
                          (map-set loans {id: loan-id}
                            { borrower: borrower,
                              lender: (some l),
                              token-id: (get token-id loan),
                              principal: (get principal loan),
                              interest-bps: (get interest-bps loan),
                              duration: (get duration loan),
                              grace: (get grace loan),
                              created-at: (get created-at loan),
                              funded-at: (get funded-at loan),
                              repaid: total,
                              status: STATUS_REPAID
                            })
                          ;; unlock collateral for borrower
                          (match (map-get? nfts {id: (get token-id loan)})
                            nft
                              (begin
                                (map-set nfts {id: (get token-id loan)}
                                  { owner: borrower,               ;; return to borrower
                                    uri: (get uri nft),
                                    note: (get note nft),
                                    locked: false,
                                    depositor: (get depositor nft),
                                    active-loan: none
                                  })
                                (ok loan-id))
                            ERR_NOT_FOUND))
                      failure ERR_FUNDS))
                  (let ((xfer (stx-transfer? amount tx-sender l)))
                    (match xfer
                      success
                        (begin
                          (map-set loans {id: loan-id}
                            { borrower: borrower,
                              lender: (some l),
                              token-id: (get token-id loan),
                              principal: (get principal loan),
                              interest-bps: (get interest-bps loan),
                              duration: (get duration loan),
                              grace: (get grace loan),
                              created-at: (get created-at loan),
                              funded-at: (get funded-at loan),
                              repaid: (+ already amount),
                              status: status
                            })
                          (ok loan-id))
                      failure ERR_FUNDS)))
            ERR_STATUS)))
    ERR_NOT_FOUND))

(define-public (claim-default (loan-id uint))
  (match (map-get? loans {id: loan-id})
    loan
      (let
        (
          (status (get status loan))
          (lender (get lender loan))
          (token-id (get token-id loan))
          (total (unwrap-panic (compute-total-due (get principal loan) (get interest-bps loan))))
          (repaid (get repaid loan))
        )
        (match lender
          l
            (if (not (and (is-eq status STATUS_FUNDED) (is-eq tx-sender l)))
                ERR_STATUS
                (match (get funded-at loan)
                  funded
                    (let ((deadline (+ (+ funded (get duration loan)) (get grace loan))))
                      (if (and (> stacks-block-height deadline) (< repaid total))
                          (begin
                            (map-set loans {id: loan-id}
                              { borrower: (get borrower loan),
                                lender: (some l),
                                token-id: token-id,
                                principal: (get principal loan),
                                interest-bps: (get interest-bps loan),
                                duration: (get duration loan),
                                grace: (get grace loan),
                                created-at: (get created-at loan),
                                funded-at: (get funded-at loan),
                                repaid: repaid,
                                status: STATUS_LIQUIDATED
                              })
                            (match (map-get? nfts {id: token-id})
                              nft
                                (begin
                                  (map-set nfts {id: token-id}
                                    { owner: l,
                                      uri: (get uri nft),
                                      note: (get note nft),
                                      locked: false,
                                      depositor: (get depositor nft),
                                      active-loan: none
                                    })
                                  (ok loan-id))
                              ERR_NOT_FOUND))
                          ERR_STATUS))
                  ERR_STATUS))
          ERR_STATUS))
    ERR_NOT_FOUND))

;; Optional: borrower can unlock collateral if request expired before funding
(define-public (expire-request (loan-id uint))
  (match (map-get? loans {id: loan-id})
    loan
      (let
        (
          (status (get status loan))
          (borrower (get borrower loan))
          (token-id (get token-id loan))
          (created (get created-at loan))
        )
        (if (not (and (is-eq status STATUS_REQUESTED) (is-eq borrower tx-sender)))
            ERR_STATUS
            (if (> stacks-block-height (+ created DEFAULT_GRACE))
                (begin
                  (map-set loans {id: loan-id}
                    { borrower: borrower,
                      lender: (get lender loan),
                      token-id: token-id,
                      principal: (get principal loan),
                      interest-bps: (get interest-bps loan),
                      duration: (get duration loan),
                      grace: (get grace loan),
                      created-at: created,
                      funded-at: (get funded-at loan),
                      repaid: (get repaid loan),
                      status: STATUS_CANCELLED
                    })
                  (match (map-get? nfts {id: token-id})
                    nft (begin
                          (map-set nfts {id: token-id}
                            { owner: (get owner nft),
                              uri: (get uri nft),
                              note: (get note nft),
                              locked: false,
                              depositor: (get depositor nft),
                              active-loan: none
                            })
                          (ok loan-id))
                    ERR_NOT_FOUND))
                ERR_STATUS)))
    ERR_NOT_FOUND))

;; -----------------------
;; Convenience getters
;; -----------------------
(define-read-only (loan-status (loan-id uint))
  (match (map-get? loans {id: loan-id})
    loan (ok (get status loan))
    ERR_NOT_FOUND))

(define-read-only (loan-summary (loan-id uint))
  (match (map-get? loans {id: loan-id})
    loan (ok {
            borrower: (get borrower loan),
            lender: (get lender loan),
            token-id: (get token-id loan),
            principal: (get principal loan),
            interest-bps: (get interest-bps loan),
            total-due: (unwrap-panic (compute-total-due (get principal loan) (get interest-bps loan))),
            repaid: (get repaid loan),
            status: (get status loan)
          })
    ERR_NOT_FOUND))

;; ------------------------------------------------------------
