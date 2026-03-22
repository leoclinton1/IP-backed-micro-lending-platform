;; ================================================================
;; IP-Backed Micro-Lending Platform
;; Language  : Clarity (Clarinet compatible - NO block-height used)
;; Ordering  : Epoch counter - a monotonic uint incremented on every
;;             state-changing call, used wherever block-height would
;;             normally appear (timestamps, deadlines, age checks).
;; ================================================================
;;
;; LIFECYCLE OVERVIEW
;; ------------------
;;  1. IP owner appraises their IP asset  ->  get an LTV-capped borrow limit
;;  2. Owner opens a loan request         ->  locked as collateral
;;  3. Lender funds the loan              ->  STX sent to borrower
;;  4. Borrower repays principal + interest->  collateral released
;;  5. If borrower misses deadline        ->  lender triggers liquidation
;;  6. Arbitrator can override disputes
;;
;; NO block-height ANYWHERE - epoch counter drives all timing.
;; ================================================================


;; ----------------------------------------------------------------
;; CONSTANTS
;; ----------------------------------------------------------------

(define-constant CONTRACT-OWNER tx-sender)

;; -- Error codes --
(define-constant ERR-NOT-OWNER            (err u100))
(define-constant ERR-NOT-FOUND            (err u101))
(define-constant ERR-UNAUTHORIZED         (err u102))
(define-constant ERR-INVALID-INPUT        (err u103))
(define-constant ERR-ALREADY-EXISTS       (err u104))
(define-constant ERR-WRONG-STATE          (err u105))
(define-constant ERR-INSUFFICIENT-FUNDS   (err u106))
(define-constant ERR-LOAN-NOT-DUE         (err u107))
(define-constant ERR-COLLATERAL-LOCKED    (err u108))
(define-constant ERR-IP-NOT-ACTIVE        (err u109))
(define-constant ERR-BELOW-MIN-LOAN       (err u110))
(define-constant ERR-EXCEEDS-LTV          (err u111))
(define-constant ERR-SELF-DEAL            (err u112))
(define-constant ERR-APPRAISAL-EXPIRED   (err u113))

;; -- Loan states --
(define-constant LOAN-PENDING     u1)   ;; awaiting a lender
(define-constant LOAN-ACTIVE      u2)   ;; funded, repayment running
(define-constant LOAN-REPAID      u3)   ;; closed successfully
(define-constant LOAN-LIQUIDATED  u4)   ;; collateral seized
(define-constant LOAN-CANCELLED   u5)   ;; cancelled before funding

;; -- IP types --
(define-constant IP-COPYRIGHT     u1)
(define-constant IP-PATENT        u2)
(define-constant IP-TRADEMARK     u3)
(define-constant IP-TRADE-SECRET  u4)

;; -- Platform parameters --
;; LTV = loan-to-value ceiling in basis points (7000 = 70%)
(define-constant MAX-LTV-BPS        u7000)
;; Protocol fee in basis points (200 = 2%)
(define-constant PROTOCOL-FEE-BPS   u200)
;; Minimum loan in micro-STX (1 STX = 1_000_000 uSTX)
(define-constant MIN-LOAN-USTX      u1000000)
;; Appraisal validity in epoch units (represents ~30 "actions")
(define-constant APPRAISAL-TTL      u30)
;; Grace period after repayment deadline in epoch units
(define-constant GRACE-PERIOD       u5)


;; ----------------------------------------------------------------
;; DATA VARIABLES
;; ----------------------------------------------------------------

;; -- Monotonic epoch counter (replaces block-height) --
(define-data-var epoch          uint u0)

;; -- Auto-increment IDs --
(define-data-var next-ip-id     uint u1)
(define-data-var next-loan-id   uint u1)

;; -- Protocol treasury --
(define-data-var treasury-ustx  uint u0)

;; -- Designated arbitrator (can be changed by CONTRACT-OWNER) --
(define-data-var arbitrator     principal CONTRACT-OWNER)


;; ----------------------------------------------------------------
;; DATA MAPS
;; ----------------------------------------------------------------

;; -- IP Asset registry --
(define-map ip-assets
  { ip-id : uint }
  {
    owner          : principal,
    title          : (string-utf8 256),
    ip-type        : uint,
    content-hash   : (buff 32),       ;; SHA-256 of IP content
    registered-at  : uint,            ;; epoch at registration
    is-active      : bool,
    collateral-locked : bool           ;; true while backing a live loan
  }
)

;; -- Content-hash deduplication --
(define-map hash-to-ip
  { content-hash : (buff 32) }
  { ip-id : uint }
)

;; -- Appraisal record --
(define-map appraisals
  { ip-id : uint }
  {
    appraised-value-ustx : uint,
    appraised-by         : principal,  ;; appraiser wallet
    appraised-at         : uint,       ;; epoch
    expires-at           : uint        ;; epoch (appraised-at + APPRAISAL-TTL)
  }
)

;; -- Loan record --
(define-map loans
  { loan-id : uint }
  {
    ip-id            : uint,
    borrower         : principal,
    lender           : principal,       ;; zero-address until funded
    principal-ustx   : uint,
    interest-bps     : uint,            ;; annual rate in basis points
    repay-amount-ustx: uint,            ;; principal + interest (computed at funding)
    duration-epochs  : uint,            ;; how many epochs the loan runs
    funded-at        : uint,            ;; epoch when lender funded
    due-at           : uint,            ;; funded-at + duration-epochs
    repaid-at        : uint,            ;; epoch of repayment (0 if not yet)
    state            : uint,
    ltv-bps          : uint             ;; actual LTV at origination
  }
)

;; -- One active loan per IP (prevents double-collateralisation) --
(define-map ip-active-loan
  { ip-id : uint }
  { loan-id : uint }
)

;; -- Borrower loan history (max 20) --
(define-map borrower-loans
  { borrower : principal }
  { loan-ids : (list 20 uint) }
)

;; -- Lender loan history (max 20) --
(define-map lender-loans
  { lender : principal }
  { loan-ids : (list 20 uint) }
)

;; -- Repayment log --
(define-map repayment-log
  { loan-id : uint }
  {
    amount-ustx    : uint,
    repaid-by      : principal,
    repaid-at      : uint,
    protocol-fee   : uint,
    lender-received: uint
  }
)

;; -- Credit score: tracks on-time repayments per borrower --
(define-map credit-score
  { borrower : principal }
  {
    on-time-repayments  : uint,
    late-repayments     : uint,
    liquidations        : uint,
    total-borrowed-ustx : uint,
    total-repaid-ustx   : uint
  }
)


;; ----------------------------------------------------------------
;; PRIVATE HELPERS
;; ----------------------------------------------------------------

;; Advance epoch and return new value
(define-private (tick)
  (let ((e (+ (var-get epoch) u1)))
    (var-set epoch e)
    e
  )
)

;; Safe multiply to avoid overflow in basis-point math
(define-private (bps-of (amount uint) (bps uint))
  (/ (* amount bps) u10000)
)

;; Append loan-id to borrower list
(define-private (track-borrower-loan (borrower principal) (loan-id uint))
  (let ((cur (default-to { loan-ids: (list) } (map-get? borrower-loans { borrower: borrower }))))
    (map-set borrower-loans { borrower: borrower }
      { loan-ids: (unwrap-panic (as-max-len? (append (get loan-ids cur) loan-id) u20)) })
  )
)

;; Append loan-id to lender list
(define-private (track-lender-loan (lender principal) (loan-id uint))
  (let ((cur (default-to { loan-ids: (list) } (map-get? lender-loans { lender: lender }))))
    (map-set lender-loans { lender: lender }
      { loan-ids: (unwrap-panic (as-max-len? (append (get loan-ids cur) loan-id) u20)) })
  )
)

;; Initialise or update credit score entry
(define-private (update-credit
    (borrower principal)
    (on-time-delta  uint)
    (late-delta     uint)
    (liq-delta      uint)
    (borrowed-delta uint)
    (repaid-delta   uint))
  (let ((cur (default-to
              { on-time-repayments: u0, late-repayments: u0,
                liquidations: u0, total-borrowed-ustx: u0, total-repaid-ustx: u0 }
              (map-get? credit-score { borrower: borrower }))))
    (map-set credit-score { borrower: borrower }
      {
        on-time-repayments  : (+ (get on-time-repayments cur)  on-time-delta),
        late-repayments     : (+ (get late-repayments cur)     late-delta),
        liquidations        : (+ (get liquidations cur)        liq-delta),
        total-borrowed-ustx : (+ (get total-borrowed-ustx cur) borrowed-delta),
        total-repaid-ustx   : (+ (get total-repaid-ustx cur)   repaid-delta)
      }
    )
  )
)

;; Validate IP type
(define-private (valid-ip-type (t uint))
  (or (is-eq t IP-COPYRIGHT) (is-eq t IP-PATENT)
      (is-eq t IP-TRADEMARK) (is-eq t IP-TRADE-SECRET))
)


;; ----------------------------------------------------------------
;; PUBLIC - IP REGISTRATION
;; ----------------------------------------------------------------

;; Register an IP asset to use as collateral
(define-public (register-ip
    (title        (string-utf8 256))
    (ip-type      uint)
    (content-hash (buff 32)))
  (let
    (
      (ts     (tick))
      (new-id (var-get next-ip-id))
    )
    (asserts! (valid-ip-type ip-type)   ERR-INVALID-INPUT)
    (asserts! (> (len title) u0)        ERR-INVALID-INPUT)
    (asserts! (is-none (map-get? hash-to-ip { content-hash: content-hash }))
              ERR-ALREADY-EXISTS)

    (map-set ip-assets { ip-id: new-id }
      {
        owner             : tx-sender,
        title             : title,
        ip-type           : ip-type,
        content-hash      : content-hash,
        registered-at     : ts,
        is-active         : true,
        collateral-locked : false
      }
    )
    (map-set hash-to-ip { content-hash: content-hash } { ip-id: new-id })
    (var-set next-ip-id (+ new-id u1))
    (ok new-id)
  )
)


;; ----------------------------------------------------------------
;; PUBLIC - APPRAISAL  (called by authorised appraisers)
;; ----------------------------------------------------------------

;; Anyone can submit an appraisal; the platform trusts the result.
;; In production you would whitelist appraisers; kept open here for
;; hackathon / MVP simplicity.
(define-public (appraise-ip (ip-id uint) (value-ustx uint))
  (let
    (
      (ts  (tick))
      (rec (unwrap! (map-get? ip-assets { ip-id: ip-id }) ERR-NOT-FOUND))
    )
    (asserts! (get is-active rec)     ERR-IP-NOT-ACTIVE)
    (asserts! (> value-ustx u0)       ERR-INVALID-INPUT)

    (map-set appraisals { ip-id: ip-id }
      {
        appraised-value-ustx : value-ustx,
        appraised-by         : tx-sender,
        appraised-at         : ts,
        expires-at           : (+ ts APPRAISAL-TTL)
      }
    )
    (ok true)
  )
)


;; ----------------------------------------------------------------
;; PUBLIC - LOAN REQUEST
;; ----------------------------------------------------------------

;; Borrower requests a loan, locking their IP as collateral.
;; - principal-ustx : amount they want to borrow
;; - interest-bps   : annual interest rate they offer to pay (e.g. 1000 = 10%)
;; - duration-epochs: how many epochs until repayment is due
(define-public (request-loan
    (ip-id           uint)
    (principal-ustx  uint)
    (interest-bps    uint)
    (duration-epochs uint))
  (let
    (
      (ts       (tick))
      (new-lid  (var-get next-loan-id))
      (ip-rec   (unwrap! (map-get? ip-assets  { ip-id: ip-id }) ERR-NOT-FOUND))
      (appr     (unwrap! (map-get? appraisals { ip-id: ip-id }) ERR-NOT-FOUND))
    )
    ;; Ownership check
    (asserts! (is-eq (get owner ip-rec) tx-sender) ERR-UNAUTHORIZED)
    ;; IP must be active and not already pledged
    (asserts! (get is-active ip-rec)               ERR-IP-NOT-ACTIVE)
    (asserts! (not (get collateral-locked ip-rec)) ERR-COLLATERAL-LOCKED)
    ;; Appraisal must still be valid
    (asserts! (>= (get expires-at appr) ts)        ERR-APPRAISAL-EXPIRED)
    ;; Minimum loan guard
    (asserts! (>= principal-ustx MIN-LOAN-USTX)    ERR-BELOW-MIN-LOAN)
    ;; LTV check: principal <= appraisal x MAX-LTV-BPS / 10000
    (asserts! (<= principal-ustx
                  (bps-of (get appraised-value-ustx appr) MAX-LTV-BPS))
              ERR-EXCEEDS-LTV)
    ;; Sensible duration
    (asserts! (> duration-epochs u0)               ERR-INVALID-INPUT)
    ;; No duplicate active loan on same IP
    (asserts! (is-none (map-get? ip-active-loan { ip-id: ip-id }))
              ERR-ALREADY-EXISTS)

    (let
      (
        (actual-ltv (/ (* principal-ustx u10000)
                       (get appraised-value-ustx appr)))
      )
      ;; Lock IP collateral
      (map-set ip-assets { ip-id: ip-id }
        (merge ip-rec { collateral-locked: true }))

      ;; Create loan in PENDING state
      (map-set loans { loan-id: new-lid }
        {
          ip-id             : ip-id,
          borrower          : tx-sender,
          lender            : tx-sender,        ;; placeholder until funded
          principal-ustx    : principal-ustx,
          interest-bps      : interest-bps,
          repay-amount-ustx : u0,               ;; computed at funding
          duration-epochs   : duration-epochs,
          funded-at         : u0,
          due-at            : u0,
          repaid-at         : u0,
          state             : LOAN-PENDING,
          ltv-bps           : actual-ltv
        }
      )

      (map-set ip-active-loan { ip-id: ip-id } { loan-id: new-lid })
      (track-borrower-loan tx-sender new-lid)
      (var-set next-loan-id (+ new-lid u1))

      ;; Update credit: record borrowed amount
      (update-credit tx-sender u0 u0 u0 principal-ustx u0)

      (ok new-lid)
    )
  )
)

;; Cancel a pending loan request (borrower only, before a lender funds it)
(define-public (cancel-loan-request (loan-id uint))
  (let
    (
      (ts (tick))
      (ln (unwrap! (map-get? loans { loan-id: loan-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq (get borrower ln) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get state ln) LOAN-PENDING)  ERR-WRONG-STATE)

    ;; Release collateral
    (let ((ip-rec (unwrap! (map-get? ip-assets { ip-id: (get ip-id ln) }) ERR-NOT-FOUND)))
      (map-set ip-assets { ip-id: (get ip-id ln) }
        (merge ip-rec { collateral-locked: false }))
    )

    (map-delete ip-active-loan { ip-id: (get ip-id ln) })
    (map-set loans { loan-id: loan-id }
      (merge ln { state: LOAN-CANCELLED }))

    (ok true)
  )
)


;; ----------------------------------------------------------------
;; PUBLIC - FUNDING
;; ----------------------------------------------------------------

;; Lender funds a pending loan request.
;; Sends exact principal-ustx in STX to the borrower.
(define-public (fund-loan (loan-id uint))
  (let
    (
      (ts (tick))
      (ln (unwrap! (map-get? loans { loan-id: loan-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq (get state ln) LOAN-PENDING)           ERR-WRONG-STATE)
    (asserts! (not (is-eq tx-sender (get borrower ln)))     ERR-SELF-DEAL)

    (let
      (
        (principal (get principal-ustx ln))
        (due       (+ ts (get duration-epochs ln)))
      )
      (let
        (
          (interest  (bps-of principal (get interest-bps ln)))
        )
        (let
          (
            (repay-amt (+ principal interest))
          )
          ;; Transfer STX from lender to borrower
          (try! (stx-transfer? principal tx-sender (get borrower ln)))

          (map-set loans { loan-id: loan-id }
            (merge ln {
              lender            : tx-sender,
              repay-amount-ustx : repay-amt,
              funded-at         : ts,
              due-at            : due,
              state             : LOAN-ACTIVE
            })
          )

          (track-lender-loan tx-sender loan-id)

          (ok { repay-amount: repay-amt, due-at: due })
        )
      )
    )
  )
)


;; ----------------------------------------------------------------
;; PUBLIC - REPAYMENT
;; ----------------------------------------------------------------

;; Borrower repays the loan.
;; Must send exactly repay-amount-ustx.
;; Protocol takes a fee; remainder goes to lender.
(define-public (repay-loan (loan-id uint))
  (let
    (
      (ts (tick))
      (ln (unwrap! (map-get? loans { loan-id: loan-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq (get state ln) LOAN-ACTIVE)          ERR-WRONG-STATE)
    (asserts! (is-eq (get borrower ln) tx-sender)         ERR-UNAUTHORIZED)

    (let
      (
        (repay-amt  (get repay-amount-ustx ln))
        (is-on-time (<= ts (get due-at ln)))
      )
      (let
        (
          (fee        (bps-of repay-amt PROTOCOL-FEE-BPS))
        )
        (let
          (
            (lender-amt (- repay-amt fee))
          )
          ;; Transfer full repay amount from borrower to contract first
          (try! (stx-transfer? repay-amt tx-sender (as-contract tx-sender)))

          ;; Pay lender their share
          (try! (as-contract (stx-transfer? lender-amt tx-sender (get lender ln))))

          ;; Accumulate protocol fee in treasury
          (var-set treasury-ustx (+ (var-get treasury-ustx) fee))

          ;; Release IP collateral
          (let ((ip-rec (unwrap! (map-get? ip-assets { ip-id: (get ip-id ln) }) ERR-NOT-FOUND)))
            (map-set ip-assets { ip-id: (get ip-id ln) }
              (merge ip-rec { collateral-locked: false }))
          )
          (map-delete ip-active-loan { ip-id: (get ip-id ln) })

          ;; Update loan record
          (map-set loans { loan-id: loan-id }
            (merge ln { state: LOAN-REPAID, repaid-at: ts }))

          ;; Log repayment
          (map-set repayment-log { loan-id: loan-id }
            {
              amount-ustx     : repay-amt,
              repaid-by       : tx-sender,
              repaid-at       : ts,
              protocol-fee    : fee,
              lender-received : lender-amt
            }
          )

          ;; Update credit score
          (update-credit tx-sender
            (if is-on-time u1 u0)
            (if is-on-time u0 u1)
            u0 u0 repay-amt)

          (ok { lender-received: lender-amt, fee-paid: fee, on-time: is-on-time })
        )
      )
    )
  )
)


;; ----------------------------------------------------------------
;; PUBLIC - LIQUIDATION
;; ----------------------------------------------------------------

;; Lender calls liquidation once loan is overdue (past due-at + grace).
;; IP ownership is transferred to the lender as compensation.
(define-public (liquidate (loan-id uint))
  (let
    (
      (ts (tick))
      (ln (unwrap! (map-get? loans { loan-id: loan-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq (get state ln) LOAN-ACTIVE)          ERR-WRONG-STATE)
    (asserts! (is-eq (get lender ln) tx-sender)           ERR-UNAUTHORIZED)
    ;; Must be past grace period
    (asserts! (> ts (+ (get due-at ln) GRACE-PERIOD))     ERR-LOAN-NOT-DUE)

    (let ((ip-rec (unwrap! (map-get? ip-assets { ip-id: (get ip-id ln) }) ERR-NOT-FOUND)))
      ;; Transfer IP ownership to lender
      (map-set ip-assets { ip-id: (get ip-id ln) }
        (merge ip-rec {
          owner             : tx-sender,
          collateral-locked : false
        })
      )
    )

    (map-delete ip-active-loan { ip-id: (get ip-id ln) })

    (map-set loans { loan-id: loan-id }
      (merge ln { state: LOAN-LIQUIDATED }))

    ;; Update borrower credit: record liquidation
    (update-credit (get borrower ln) u0 u0 u1 u0 u0)

    (ok true)
  )
)


;; ----------------------------------------------------------------
;; PUBLIC - ARBITRATION
;; ----------------------------------------------------------------

;; Arbitrator can force-release collateral (e.g. fraudulent appraisal)
(define-public (arbitrate-release (loan-id uint))
  (let
    (
      (ts (tick))
      (ln (unwrap! (map-get? loans { loan-id: loan-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (var-get arbitrator)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get state ln) LOAN-ACTIVE)     ERR-WRONG-STATE)

    (let ((ip-rec (unwrap! (map-get? ip-assets { ip-id: (get ip-id ln) }) ERR-NOT-FOUND)))
      (map-set ip-assets { ip-id: (get ip-id ln) }
        (merge ip-rec { collateral-locked: false }))
    )
    (map-delete ip-active-loan { ip-id: (get ip-id ln) })
    (map-set loans { loan-id: loan-id }
      (merge ln { state: LOAN-CANCELLED }))

    (ok true)
  )
)

;; Arbitrator can seize IP on behalf of lender without waiting for grace period
(define-public (arbitrate-liquidate (loan-id uint))
  (let
    (
      (ts (tick))
      (ln (unwrap! (map-get? loans { loan-id: loan-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (var-get arbitrator)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get state ln) LOAN-ACTIVE)     ERR-WRONG-STATE)

    (let ((ip-rec (unwrap! (map-get? ip-assets { ip-id: (get ip-id ln) }) ERR-NOT-FOUND)))
      (map-set ip-assets { ip-id: (get ip-id ln) }
        (merge ip-rec { owner: (get lender ln), collateral-locked: false }))
    )
    (map-delete ip-active-loan { ip-id: (get ip-id ln) })
    (map-set loans { loan-id: loan-id }
      (merge ln { state: LOAN-LIQUIDATED }))

    (update-credit (get borrower ln) u0 u0 u1 u0 u0)
    (ok true)
  )
)


;; ----------------------------------------------------------------
;; PUBLIC - ADMIN
;; ----------------------------------------------------------------

;; Change arbitrator (CONTRACT-OWNER only)
(define-public (set-arbitrator (new-arb principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-OWNER)
    (var-set arbitrator new-arb)
    (ok true)
  )
)

;; Withdraw accumulated protocol fees (CONTRACT-OWNER only)
(define-public (withdraw-treasury (amount-ustx uint))
  (let ((bal (var-get treasury-ustx)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER)  ERR-NOT-OWNER)
    (asserts! (<= amount-ustx bal)              ERR-INSUFFICIENT-FUNDS)
    (try! (as-contract (stx-transfer? amount-ustx tx-sender CONTRACT-OWNER)))
    (var-set treasury-ustx (- bal amount-ustx))
    (ok amount-ustx)
  )
)


;; ----------------------------------------------------------------
;; READ-ONLY FUNCTIONS
;; ----------------------------------------------------------------

(define-read-only (get-ip (ip-id uint))
  (map-get? ip-assets { ip-id: ip-id })
)

(define-read-only (get-appraisal (ip-id uint))
  (map-get? appraisals { ip-id: ip-id })
)

(define-read-only (get-loan (loan-id uint))
  (map-get? loans { loan-id: loan-id })
)

(define-read-only (get-repayment-log (loan-id uint))
  (map-get? repayment-log { loan-id: loan-id })
)

(define-read-only (get-active-loan-for-ip (ip-id uint))
  (map-get? ip-active-loan { ip-id: ip-id })
)

(define-read-only (get-borrower-loans (borrower principal))
  (default-to { loan-ids: (list) }
    (map-get? borrower-loans { borrower: borrower }))
)

(define-read-only (get-lender-loans (lender principal))
  (default-to { loan-ids: (list) }
    (map-get? lender-loans { lender: lender }))
)

(define-read-only (get-credit-score (borrower principal))
  (default-to
    { on-time-repayments: u0, late-repayments: u0,
      liquidations: u0, total-borrowed-ustx: u0, total-repaid-ustx: u0 }
    (map-get? credit-score { borrower: borrower }))
)

;; Compute maximum borrowable amount for an IP given current appraisal
(define-read-only (max-borrow-for-ip (ip-id uint))
  (match (map-get? appraisals { ip-id: ip-id })
    appr (ok (bps-of (get appraised-value-ustx appr) MAX-LTV-BPS))
    ERR-NOT-FOUND
  )
)

;; Check whether an appraisal is still valid at current epoch
(define-read-only (is-appraisal-valid (ip-id uint))
  (match (map-get? appraisals { ip-id: ip-id })
    appr (>= (get expires-at appr) (var-get epoch))
    false
  )
)

(define-read-only (get-epoch)
  (var-get epoch)
)

(define-read-only (get-treasury)
  (var-get treasury-ustx)
)

(define-read-only (get-arbitrator)
  (var-get arbitrator)
)
