(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_LICENSE_NOT_FOUND (err u101))
(define-constant ERR_LICENSE_EXPIRED (err u102))
(define-constant ERR_INSUFFICIENT_PAYMENT (err u103))
(define-constant ERR_INVALID_DURATION (err u104))
(define-constant ERR_INVALID_ROYALTY (err u105))
(define-constant ERR_IP_NOT_FOUND (err u106))
(define-constant ERR_ALREADY_LICENSED (err u107))
(define-constant ERR_TRANSFER_TO_SELF (err u108))
(define-constant ERR_RECIPIENT_ALREADY_LICENSED (err u109))
(define-constant ERR_RENEWAL_NOT_ALLOWED (err u110))
(define-constant ERR_TOO_EARLY_TO_RENEW (err u111))
(define-constant ERR_INVALID_PERCENTAGE (err u112))
(define-constant ERR_PERCENTAGE_TOTAL_INVALID (err u113))
(define-constant ERR_MAX_BENEFICIARIES_EXCEEDED (err u114))
(define-constant ERR_NO_EARNINGS_AVAILABLE (err u115))
(define-constant ERR_WITHDRAWAL_FAILED (err u116))
 (define-constant ERR_METADATA_NOT_FOUND (err u117))

(define-map intellectual-properties
  { ip-id: uint }
  {
    owner: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    base-price: uint,
    royalty-rate: uint,
    max-duration: uint,
    is-active: bool,
    renewal-discount: uint,
    renewal-window: uint
  }
)

(define-map licenses
  { license-id: uint }
  {
    ip-id: uint,
    licensee: principal,
    licensor: principal,
    start-block: uint,
    end-block: uint,
    total-paid: uint,
    royalty-rate: uint,
    is-active: bool
  }
)

(define-map user-licenses
  { user: principal, ip-id: uint }
  { license-id: uint }
)

(define-map royalty-beneficiaries
  { ip-id: uint, beneficiary: principal }
  { percentage: uint }
)

(define-map beneficiary-earnings
  { beneficiary: principal, ip-id: uint }
  { accumulated: uint, withdrawn: uint }
)

(define-data-var next-ip-id uint u1)
(define-data-var next-license-id uint u1)
(define-data-var platform-fee-rate uint u250)

(define-public (register-ip (title (string-ascii 100)) (description (string-ascii 500)) (base-price uint) (royalty-rate uint) (max-duration uint) (renewal-discount uint) (renewal-window uint))
  (let
    (
      (ip-id (var-get next-ip-id))
    )
    (asserts! (<= royalty-rate u10000) ERR_INVALID_ROYALTY)
    (asserts! (> max-duration u0) ERR_INVALID_DURATION)
    (asserts! (> base-price u0) ERR_INSUFFICIENT_PAYMENT)
    (asserts! (<= renewal-discount u10000) ERR_INVALID_ROYALTY)
    (asserts! (> renewal-window u0) ERR_INVALID_DURATION)
    
    (map-set intellectual-properties
      { ip-id: ip-id }
      {
        owner: tx-sender,
        title: title,
        description: description,
        base-price: base-price,
        royalty-rate: royalty-rate,
        max-duration: max-duration,
        is-active: true,
        renewal-discount: renewal-discount,
        renewal-window: renewal-window
      }
    )
    
    (var-set next-ip-id (+ ip-id u1))
    (ok ip-id)
  )
)

(define-public (purchase-license (ip-id uint) (duration uint))
  (let
    (
      (ip-data (unwrap! (map-get? intellectual-properties { ip-id: ip-id }) ERR_IP_NOT_FOUND))
      (license-id (var-get next-license-id))
      (license-cost (calculate-license-cost ip-id duration))
      (existing-license (map-get? user-licenses { user: tx-sender, ip-id: ip-id }))
    )
    (asserts! (get is-active ip-data) ERR_IP_NOT_FOUND)
    (asserts! (<= duration (get max-duration ip-data)) ERR_INVALID_DURATION)
    (asserts! (> duration u0) ERR_INVALID_DURATION)
    (asserts! (is-none existing-license) ERR_ALREADY_LICENSED)
    
    (try! (stx-transfer? license-cost tx-sender (get owner ip-data)))
    
    (map-set licenses
      { license-id: license-id }
      {
        ip-id: ip-id,
        licensee: tx-sender,
        licensor: (get owner ip-data),
        start-block: stacks-block-height,
        end-block: (+ stacks-block-height duration),
        total-paid: license-cost,
        royalty-rate: (get royalty-rate ip-data),
        is-active: true
      }
    )
    
    (map-set user-licenses
      { user: tx-sender, ip-id: ip-id }
      { license-id: license-id }
    )
    
    (var-set next-license-id (+ license-id u1))
    (ok license-id)
  )
)

(define-public (pay-royalty (license-id uint) (amount uint))
  (let
    (
      (license-data (unwrap! (map-get? licenses { license-id: license-id }) ERR_LICENSE_NOT_FOUND))
      (platform-fee (/ (* amount (var-get platform-fee-rate)) u10000))
      (royalty-amount (- amount platform-fee))
      (ip-id (get ip-id license-data))
    )
    (asserts! (get is-active license-data) ERR_LICENSE_EXPIRED)
    (asserts! (<= stacks-block-height (get end-block license-data)) ERR_LICENSE_EXPIRED)
    (asserts! (is-eq tx-sender (get licensee license-data)) ERR_NOT_AUTHORIZED)
    (asserts! (> amount u0) ERR_INSUFFICIENT_PAYMENT)
    
    (try! (distribute-royalty-payments ip-id royalty-amount))
    (try! (stx-transfer? platform-fee tx-sender CONTRACT_OWNER))
    
    (map-set licenses
      { license-id: license-id }
      (merge license-data { total-paid: (+ (get total-paid license-data) amount) })
    )
    
    (ok true)
  )
)

(define-public (extend-license (license-id uint) (additional-duration uint))
  (let
    (
      (license-data (unwrap! (map-get? licenses { license-id: license-id }) ERR_LICENSE_NOT_FOUND))
      (ip-data (unwrap! (map-get? intellectual-properties { ip-id: (get ip-id license-data) }) ERR_IP_NOT_FOUND))
      (extension-cost (calculate-extension-cost license-id additional-duration))
      (new-end-block (+ (get end-block license-data) additional-duration))
      (total-duration (- new-end-block (get start-block license-data)))
    )
    (asserts! (is-eq tx-sender (get licensee license-data)) ERR_NOT_AUTHORIZED)
    (asserts! (get is-active license-data) ERR_LICENSE_EXPIRED)
    (asserts! (> additional-duration u0) ERR_INVALID_DURATION)
    (asserts! (<= total-duration (get max-duration ip-data)) ERR_INVALID_DURATION)
    
    (try! (stx-transfer? extension-cost tx-sender (get licensor license-data)))
    
    (map-set licenses
      { license-id: license-id }
      (merge license-data { 
        end-block: new-end-block,
        total-paid: (+ (get total-paid license-data) extension-cost)
      })
    )
    
    (ok true)
  )
)

(define-public (revoke-license (license-id uint))
  (let
    (
      (license-data (unwrap! (map-get? licenses { license-id: license-id }) ERR_LICENSE_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (get licensor license-data)) ERR_NOT_AUTHORIZED)
    (asserts! (get is-active license-data) ERR_LICENSE_EXPIRED)
    
    (map-set licenses
      { license-id: license-id }
      (merge license-data { is-active: false })
    )
    
    (ok true)
  )
)

(define-public (deactivate-ip (ip-id uint))
  (let
    (
      (ip-data (unwrap! (map-get? intellectual-properties { ip-id: ip-id }) ERR_IP_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (get owner ip-data)) ERR_NOT_AUTHORIZED)
    
    (map-set intellectual-properties
      { ip-id: ip-id }
      (merge ip-data { is-active: false })
    )
    
    (ok true)
  )
)

(define-public (update-platform-fee (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (<= new-rate u1000) ERR_INVALID_ROYALTY)
    (var-set platform-fee-rate new-rate)
    (ok true)
  )
)

(define-public (transfer-license (license-id uint) (recipient principal))
  (let
    (
      (license-data (unwrap! (map-get? licenses { license-id: license-id }) ERR_LICENSE_NOT_FOUND))
      (ip-id (get ip-id license-data))
      (current-licensee (get licensee license-data))
      (existing-recipient-license (map-get? user-licenses { user: recipient, ip-id: ip-id }))
    )
    (asserts! (is-eq tx-sender current-licensee) ERR_NOT_AUTHORIZED)
    (asserts! (get is-active license-data) ERR_LICENSE_EXPIRED)
    (asserts! (<= stacks-block-height (get end-block license-data)) ERR_LICENSE_EXPIRED)
    (asserts! (not (is-eq current-licensee recipient)) ERR_TRANSFER_TO_SELF)
    (asserts! (is-none existing-recipient-license) ERR_RECIPIENT_ALREADY_LICENSED)
    
    (map-set licenses
      { license-id: license-id }
      (merge license-data { licensee: recipient })
    )
    
    (map-delete user-licenses { user: current-licensee, ip-id: ip-id })
    (map-set user-licenses
      { user: recipient, ip-id: ip-id }
      { license-id: license-id }
    )
    
    (ok true)
  )
)

(define-public (renew-license (license-id uint) (duration uint))
  (let
    (
      (license-data (unwrap! (map-get? licenses { license-id: license-id }) ERR_LICENSE_NOT_FOUND))
      (ip-data (unwrap! (map-get? intellectual-properties { ip-id: (get ip-id license-data) }) ERR_IP_NOT_FOUND))
      (blocks-remaining (- (get end-block license-data) stacks-block-height))
      (renewal-cost (calculate-renewal-cost license-id duration))
    )
    (asserts! (is-eq tx-sender (get licensee license-data)) ERR_NOT_AUTHORIZED)
    (asserts! (get is-active license-data) ERR_LICENSE_EXPIRED)
    (asserts! (> duration u0) ERR_INVALID_DURATION)
    (asserts! (<= duration (get max-duration ip-data)) ERR_INVALID_DURATION)
    (asserts! (<= blocks-remaining (get renewal-window ip-data)) ERR_TOO_EARLY_TO_RENEW)
    (asserts! (> (get renewal-window ip-data) u0) ERR_RENEWAL_NOT_ALLOWED)
    
    (try! (stx-transfer? renewal-cost tx-sender (get licensor license-data)))
    
    (map-set licenses
      { license-id: license-id }
      (merge license-data { 
        end-block: (+ (get end-block license-data) duration),
        total-paid: (+ (get total-paid license-data) renewal-cost)
      })
    )
    
    (ok true)
  )
)

(define-public (set-royalty-beneficiaries (ip-id uint) (beneficiaries (list 10 { beneficiary: principal, percentage: uint })))
  (let
    (
      (ip-data (unwrap! (map-get? intellectual-properties { ip-id: ip-id }) ERR_IP_NOT_FOUND))
      (total-percentage (fold calculate-total-percentage beneficiaries u0))
    )
    (asserts! (is-eq tx-sender (get owner ip-data)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq total-percentage u10000) ERR_PERCENTAGE_TOTAL_INVALID)
    (asserts! (<= (len beneficiaries) u10) ERR_MAX_BENEFICIARIES_EXCEEDED)
    (asserts! (validate-beneficiaries beneficiaries) ERR_INVALID_PERCENTAGE)
    
    (unwrap! (fold set-beneficiary-entry beneficiaries (ok ip-id)) ERR_INVALID_PERCENTAGE)
    (ok true)
  )
)

(define-private (calculate-total-percentage (beneficiary-data { beneficiary: principal, percentage: uint }) (current-total uint))
  (+ current-total (get percentage beneficiary-data))
)

(define-private (validate-beneficiaries (beneficiaries (list 10 { beneficiary: principal, percentage: uint })))
  (fold validate-single-beneficiary beneficiaries true)
)

(define-private (validate-single-beneficiary (beneficiary-data { beneficiary: principal, percentage: uint }) (is-valid bool))
  (and is-valid (and (> (get percentage beneficiary-data) u0) (<= (get percentage beneficiary-data) u10000)))
)

(define-private (set-beneficiary-entry (beneficiary-data { beneficiary: principal, percentage: uint }) (ip-id-result (response uint uint)))
  (match ip-id-result
    ip-id (begin
      (map-set royalty-beneficiaries
        { ip-id: ip-id, beneficiary: (get beneficiary beneficiary-data) }
        { percentage: (get percentage beneficiary-data) }
      )
      (ok ip-id)
    )
    err-val (err err-val)
  )
)



(define-private (distribute-royalty-payments (ip-id uint) (total-amount uint))
  (let
    (
      (ip-data (unwrap! (map-get? intellectual-properties { ip-id: ip-id }) ERR_IP_NOT_FOUND))
      (owner (get owner ip-data))
    )
    (try! (stx-transfer? total-amount tx-sender (as-contract tx-sender)))
    (accumulate-earnings-for-beneficiaries ip-id total-amount owner)
  )
)

(define-private (accumulate-earnings-for-beneficiaries (ip-id uint) (total-amount uint) (owner principal))
  (let
    (
      (owner-percentage (get-beneficiary-percentage ip-id owner))
    )
    (if (> owner-percentage u0)
      (let
        (
          (owner-amount (/ (* total-amount owner-percentage) u10000))
          (current-earnings (default-to { accumulated: u0, withdrawn: u0 } 
            (map-get? beneficiary-earnings { beneficiary: owner, ip-id: ip-id })))
        )
        (map-set beneficiary-earnings
          { beneficiary: owner, ip-id: ip-id }
          { 
            accumulated: (+ (get accumulated current-earnings) owner-amount),
            withdrawn: (get withdrawn current-earnings)
          }
        )
        (ok true)
      )
      (let
        (
          (current-earnings (default-to { accumulated: u0, withdrawn: u0 } 
            (map-get? beneficiary-earnings { beneficiary: owner, ip-id: ip-id })))
        )
        (map-set beneficiary-earnings
          { beneficiary: owner, ip-id: ip-id }
          { 
            accumulated: (+ (get accumulated current-earnings) total-amount),
            withdrawn: (get withdrawn current-earnings)
          }
        )
        (ok true)
      )
    )
  )
)

(define-public (withdraw-earnings (ip-id uint))
  (let
    (
      (earnings-data (unwrap! (map-get? beneficiary-earnings { beneficiary: tx-sender, ip-id: ip-id }) ERR_NO_EARNINGS_AVAILABLE))
      (available-balance (- (get accumulated earnings-data) (get withdrawn earnings-data)))
    )
    (asserts! (> available-balance u0) ERR_NO_EARNINGS_AVAILABLE)
    
    (try! (as-contract (stx-transfer? available-balance tx-sender tx-sender)))
    
    (map-set beneficiary-earnings
      { beneficiary: tx-sender, ip-id: ip-id }
      { 
        accumulated: (get accumulated earnings-data),
        withdrawn: (+ (get withdrawn earnings-data) available-balance)
      }
    )
    
    (ok available-balance)
  )
)

(define-read-only (get-ip-details (ip-id uint))
  (map-get? intellectual-properties { ip-id: ip-id })
)

(define-read-only (get-license-details (license-id uint))
  (map-get? licenses { license-id: license-id })
)

(define-read-only (get-user-license (user principal) (ip-id uint))
  (map-get? user-licenses { user: user, ip-id: ip-id })
)

(define-read-only (is-license-valid (license-id uint))
  (match (map-get? licenses { license-id: license-id })
    license-data (and 
      (get is-active license-data)
      (<= stacks-block-height (get end-block license-data))
    )
    false
  )
)

(define-read-only (calculate-license-cost (ip-id uint) (duration uint))
  (match (map-get? intellectual-properties { ip-id: ip-id })
    ip-data (let
      (
        (base-cost (get base-price ip-data))
        (duration-multiplier (/ (* duration u10000) (get max-duration ip-data)))
      )
      (/ (* base-cost duration-multiplier) u10000)
    )
    u0
  )
)

(define-read-only (calculate-extension-cost (license-id uint) (additional-duration uint))
  (match (map-get? licenses { license-id: license-id })
    license-data (calculate-license-cost (get ip-id license-data) additional-duration)
    u0
  )
)

(define-read-only (calculate-renewal-cost (license-id uint) (duration uint))
  (match (map-get? licenses { license-id: license-id })
    license-data (match (map-get? intellectual-properties { ip-id: (get ip-id license-data) })
      ip-data (let
        (
          (base-cost (calculate-license-cost (get ip-id license-data) duration))
          (discount-amount (/ (* base-cost (get renewal-discount ip-data)) u10000))
        )
        (- base-cost discount-amount)
      )
      u0
    )
    u0
  )
)

(define-read-only (get-platform-fee-rate)
  (var-get platform-fee-rate)
)

(define-read-only (get-next-ip-id)
  (var-get next-ip-id)
)

(define-read-only (get-next-license-id)
  (var-get next-license-id)
)

(define-read-only (can-transfer-license (license-id uint) (recipient principal))
  (match (map-get? licenses { license-id: license-id })
    license-data (let
      (
        (ip-id (get ip-id license-data))
        (current-licensee (get licensee license-data))
        (existing-recipient-license (map-get? user-licenses { user: recipient, ip-id: ip-id }))
      )
      (and
        (get is-active license-data)
        (<= stacks-block-height (get end-block license-data))
        (not (is-eq current-licensee recipient))
        (is-none existing-recipient-license)
      )
    )
    false
  )
)

(define-read-only (can-renew-license (license-id uint))
  (match (map-get? licenses { license-id: license-id })
    license-data (match (map-get? intellectual-properties { ip-id: (get ip-id license-data) })
      ip-data (let
        (
          (blocks-remaining (- (get end-block license-data) stacks-block-height))
        )
        (and
          (get is-active license-data)
          (> (get renewal-window ip-data) u0)
          (<= blocks-remaining (get renewal-window ip-data))
        )
      )
      false
    )
    false
  )
)

(define-read-only (get-renewal-info (license-id uint))
  (match (map-get? licenses { license-id: license-id })
    license-data (match (map-get? intellectual-properties { ip-id: (get ip-id license-data) })
      ip-data (some {
        renewal-discount: (get renewal-discount ip-data),
        renewal-window: (get renewal-window ip-data),
        blocks-remaining: (- (get end-block license-data) stacks-block-height),
        can-renew: (can-renew-license license-id)
      })
      none
    )
    none
  )
)

(define-read-only (get-beneficiary-percentage (ip-id uint) (beneficiary principal))
  (match (map-get? royalty-beneficiaries { ip-id: ip-id, beneficiary: beneficiary })
    beneficiary-data (get percentage beneficiary-data)
    u0
  )
)

(define-read-only (get-beneficiary-count (ip-id uint))
  (some u0)
)

(define-read-only (get-royalty-beneficiaries (ip-id uint))
  (list)
)

(define-read-only (get-beneficiary-earnings (beneficiary principal) (ip-id uint))
  (map-get? beneficiary-earnings { beneficiary: beneficiary, ip-id: ip-id })
)

(define-read-only (get-available-balance (beneficiary principal) (ip-id uint))
  (match (map-get? beneficiary-earnings { beneficiary: beneficiary, ip-id: ip-id })
    earnings-data (- (get accumulated earnings-data) (get withdrawn earnings-data))
    u0
  )
)

(define-read-only (get-total-accumulated (beneficiary principal) (ip-id uint))
  (match (map-get? beneficiary-earnings { beneficiary: beneficiary, ip-id: ip-id })
    earnings-data (get accumulated earnings-data)
    u0
  )
)

(define-read-only (get-total-withdrawn (beneficiary principal) (ip-id uint))
  (match (map-get? beneficiary-earnings { beneficiary: beneficiary, ip-id: ip-id })
    earnings-data (get withdrawn earnings-data)
    u0
  )
)

(define-map ip-metadata
  { ip-id: uint }
  { uri: (string-utf8 256), version: uint }
)

(define-public (set-ip-metadata (ip-id uint) (uri (string-utf8 256)))
  (let
    (
      (ip-data (unwrap! (map-get? intellectual-properties { ip-id: ip-id }) ERR_IP_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (get owner ip-data)) ERR_NOT_AUTHORIZED)
    (map-set ip-metadata
      { ip-id: ip-id }
      { uri: uri, version: (match (map-get? ip-metadata { ip-id: ip-id }) meta-data (+ (get version meta-data) u1) u1) }
    )
    (ok true)
  )
)

(define-public (increment-ip-metadata-version (ip-id uint))
  (let
    (
      (ip-data (unwrap! (map-get? intellectual-properties { ip-id: ip-id }) ERR_IP_NOT_FOUND))
      (current (unwrap! (map-get? ip-metadata { ip-id: ip-id }) ERR_METADATA_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (get owner ip-data)) ERR_NOT_AUTHORIZED)
    (map-set ip-metadata
      { ip-id: ip-id }
      { uri: (get uri current), version: (+ (get version current) u1) }
    )
    (ok true)
  )
)

(define-read-only (get-ip-metadata (ip-id uint))
  (map-get? ip-metadata { ip-id: ip-id })
)
