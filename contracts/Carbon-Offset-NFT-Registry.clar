(define-constant ERR-LISTING-NOT-FOUND (err u405))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u406))
(define-constant ERR-LISTING-INACTIVE (err u407))
(define-constant ERR-ESCROW-NOT-FOUND (err u408))

(define-constant ERR-BUNDLE-NOT-FOUND (err u410))
(define-constant ERR-INVALID-BUNDLE-SIZE (err u411))
(define-constant ERR-TOKEN-NOT-RETIRED (err u412))

(define-constant ERR-LEASE-ACTIVE (err u701))
(define-constant ERR-LEASE-NOT-FOUND (err u702))
(define-constant ERR-LEASE-EXPIRED (err u703))
(define-constant ERR-INVALID-DURATION (err u704))

(define-data-var next-bundle-id uint u1)

(define-non-fungible-token carbon-offset-nft uint)

(define-data-var next-token-id uint u1)
(define-data-var contract-owner principal tx-sender)

(define-map token-uris uint (string-ascii 256))
(define-map token-metadata uint {
    project-name: (string-ascii 64),
    organization: principal,
    carbon-amount: uint,
    verification-standard: (string-ascii 32),
    project-location: (string-ascii 64),
    vintage-year: uint,
    registered-at: uint,
    is-retired: bool,
    retired-by: (optional principal),
    retired-at: (optional uint)
})

(define-map verified-organizations principal bool)
(define-map organization-profiles principal {
    name: (string-ascii 64),
    verified-at: uint,
    total-credits-issued: uint
})

(define-map retirement-certificates principal (list 100 uint))
(define-map user-retirement-totals principal uint)

(define-constant ERR-NOT-AUTHORIZED (err u401))
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-INVALID-INPUT (err u400))
(define-constant ERR-ALREADY-RETIRED (err u409))
(define-constant ERR-NOT-VERIFIED-ORG (err u403))
(define-constant ERR-TOKEN-NOT-OWNED (err u402))

(define-public (set-contract-owner (new-owner principal))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
        (ok (var-set contract-owner new-owner))))

(define-public (verify-organization (organization principal) (name (string-ascii 64)))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
        (map-set verified-organizations organization true)
        (map-set organization-profiles organization {
            name: name,
            verified-at: stacks-block-height,
            total-credits-issued: u0
        })
        (ok true)))

(define-public (revoke-organization-verification (organization principal))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
        (map-delete verified-organizations organization)
        (map-delete organization-profiles organization)
        (ok true)))

(define-public (register-carbon-offset 
    (project-name (string-ascii 64))
    (carbon-amount uint)
    (verification-standard (string-ascii 32))
    (project-location (string-ascii 64))
    (vintage-year uint)
    (token-uri (string-ascii 256)))
    (let ((token-id (var-get next-token-id))
          (organization tx-sender))
        (asserts! (default-to false (map-get? verified-organizations organization)) ERR-NOT-VERIFIED-ORG)
        (asserts! (> carbon-amount u0) ERR-INVALID-INPUT)
        (asserts! (>= vintage-year u2000) ERR-INVALID-INPUT)
        (asserts! (<= vintage-year u2030) ERR-INVALID-INPUT)
        
        (try! (nft-mint? carbon-offset-nft token-id organization))
        
        (map-set token-uris token-id token-uri)
        (map-set token-metadata token-id {
            project-name: project-name,
            organization: organization,
            carbon-amount: carbon-amount,
            verification-standard: verification-standard,
            project-location: project-location,
            vintage-year: vintage-year,
            registered-at: stacks-block-height,
            is-retired: false,
            retired-by: none,
            retired-at: none
        })
        
        (let ((current-profile (unwrap-panic (map-get? organization-profiles organization))))
            (map-set organization-profiles organization 
                (merge current-profile { 
                    total-credits-issued: (+ (get total-credits-issued current-profile) carbon-amount) 
                })))
        
        (var-set next-token-id (+ token-id u1))
        (ok token-id)))

(define-public (transfer-token (token-id uint) (sender principal) (recipient principal))
    (let ((token-owner (unwrap! (nft-get-owner? carbon-offset-nft token-id) ERR-NOT-FOUND))
          (metadata (unwrap! (map-get? token-metadata token-id) ERR-NOT-FOUND)))
        (asserts! (is-eq tx-sender sender) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq sender token-owner) ERR-TOKEN-NOT-OWNED)
        (asserts! (not (get is-retired metadata)) ERR-ALREADY-RETIRED)
        
        (try! (nft-transfer? carbon-offset-nft token-id sender recipient))
        (ok true)))

(define-public (retire-carbon-offset (token-id uint))
    (let ((token-owner (unwrap! (nft-get-owner? carbon-offset-nft token-id) ERR-NOT-FOUND))
          (metadata (unwrap! (map-get? token-metadata token-id) ERR-NOT-FOUND)))
        (asserts! (is-eq tx-sender token-owner) ERR-TOKEN-NOT-OWNED)
        (asserts! (not (get is-retired metadata)) ERR-ALREADY-RETIRED)
        
        (map-set token-metadata token-id 
            (merge metadata {
                is-retired: true,
                retired-by: (some tx-sender),
                retired-at: (some stacks-block-height)
            }))
        
        (let ((current-certificates (default-to (list) (map-get? retirement-certificates tx-sender)))
              (current-total (default-to u0 (map-get? user-retirement-totals tx-sender)))
              (carbon-amount (get carbon-amount metadata)))
            (map-set retirement-certificates tx-sender 
                (match (as-max-len? (append current-certificates token-id) u100)
                    some-list some-list
                    current-certificates))
            (map-set user-retirement-totals tx-sender (+ current-total carbon-amount)))
        
        (ok true)))

(define-public (batch-retire-offsets (token-ids (list 10 uint)))
    (fold retire-single-token token-ids (ok (list))))

(define-private (retire-single-token (token-id uint) (prev-result (response (list 10 uint) uint)))
    (match prev-result
        ok-list (match (retire-carbon-offset token-id)
            ok-val (ok (unwrap-panic (as-max-len? (append ok-list token-id) u10)))
            err-val (err err-val))
        err-val (err err-val)))

(define-read-only (get-token-metadata (token-id uint))
    (map-get? token-metadata token-id))

(define-read-only (get-token-uri (token-id uint))
    (map-get? token-uris token-id))

(define-read-only (get-last-token-id)
    (- (var-get next-token-id) u1))

(define-read-only (get-owner (token-id uint))
    (nft-get-owner? carbon-offset-nft token-id))

(define-read-only (is-organization-verified (organization principal))
    (default-to false (map-get? verified-organizations organization)))

(define-read-only (get-organization-profile (organization principal))
    (map-get? organization-profiles organization))

(define-read-only (get-retirement-certificates (user principal))
    (default-to (list) (map-get? retirement-certificates user)))

(define-read-only (get-user-retirement-total (user principal))
    (default-to u0 (map-get? user-retirement-totals user)))

(define-read-only (is-token-retired (token-id uint))
    (match (map-get? token-metadata token-id)
        some-metadata (get is-retired some-metadata)
        false))

(define-read-only (get-tokens-by-organization (organization principal))
    (let ((last-id (var-get next-token-id)))
        (filter-tokens-by-org organization (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15 u16 u17 u18 u19 u20))))

(define-private (filter-tokens-by-org (target-org principal) (token-ids (list 20 uint)))
    (filter is-token-by-org token-ids))

(define-private (is-token-by-org (token-id uint))
    (match (map-get? token-metadata token-id)
        some-metadata (is-eq (get organization some-metadata) tx-sender)
        false))

(define-read-only (get-active-tokens-count)
    (let ((last-id (var-get next-token-id)))
        (fold count-active-tokens (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15 u16 u17 u18 u19 u20) u0)))

(define-private (count-active-tokens (token-id uint) (acc uint))
    (if (and (<= token-id (var-get next-token-id)) 
             (match (map-get? token-metadata token-id)
                 some-metadata (not (get is-retired some-metadata))
                 false))
        (+ acc u1)
        acc))

(define-read-only (get-total-carbon-retired)
    (fold sum-retired-tokens (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15 u16 u17 u18 u19 u20) u0))

(define-private (sum-retired-tokens (token-id uint) (acc uint))
    (if (<= token-id (var-get next-token-id))
        (match (map-get? token-metadata token-id)
            some-metadata (if (get is-retired some-metadata)
                            (+ acc (get carbon-amount some-metadata))
                            acc)
            acc)
        acc))

(define-read-only (get-contract-stats)
    {
        total-tokens: (var-get next-token-id),
        active-tokens: (get-active-tokens-count),
        total-carbon-retired: (get-total-carbon-retired),
        contract-owner: (var-get contract-owner)
    })

(define-map marketplace-listings uint {
    seller: principal,
    price: uint,
    listed-at: uint,
    is-active: bool
})

(define-map marketplace-escrow uint {
    buyer: principal,
    amount: uint,
    created-at: uint
})


(define-public (list-token-for-sale (token-id uint) (price uint))
    (let ((token-owner (unwrap! (nft-get-owner? carbon-offset-nft token-id) ERR-NOT-FOUND))
          (metadata (unwrap! (map-get? token-metadata token-id) ERR-NOT-FOUND)))
        (asserts! (is-eq tx-sender token-owner) ERR-TOKEN-NOT-OWNED)
        (asserts! (not (get is-retired metadata)) ERR-ALREADY-RETIRED)
        (asserts! (> price u0) ERR-INVALID-INPUT)
        
        (map-set marketplace-listings token-id {
            seller: tx-sender,
            price: price,
            listed-at: stacks-block-height,
            is-active: true
        })
        (ok true)))

(define-public (purchase-token (token-id uint))
    (let ((listing (unwrap! (map-get? marketplace-listings token-id) ERR-LISTING-NOT-FOUND))
          (token-owner (unwrap! (nft-get-owner? carbon-offset-nft token-id) ERR-NOT-FOUND)))
        (asserts! (get is-active listing) ERR-LISTING-INACTIVE)
        (asserts! (is-eq (get seller listing) token-owner) ERR-TOKEN-NOT-OWNED)
        
        (try! (stx-transfer? (get price listing) tx-sender (get seller listing)))
        (try! (nft-transfer? carbon-offset-nft token-id token-owner tx-sender))
        
        (map-set marketplace-listings token-id 
            (merge listing { is-active: false }))
        (ok true)))

(define-public (cancel-listing (token-id uint))
    (let ((listing (unwrap! (map-get? marketplace-listings token-id) ERR-LISTING-NOT-FOUND))
          (token-owner (unwrap! (nft-get-owner? carbon-offset-nft token-id) ERR-NOT-FOUND)))
        (asserts! (is-eq tx-sender token-owner) ERR-TOKEN-NOT-OWNED)
        (asserts! (is-eq (get seller listing) token-owner) ERR-TOKEN-NOT-OWNED)
        (asserts! (get is-active listing) ERR-LISTING-INACTIVE)
        
        (map-set marketplace-listings token-id 
            (merge listing { is-active: false }))
        (ok true)))

(define-read-only (get-marketplace-listing (token-id uint))
    (map-get? marketplace-listings token-id))

(define-read-only (is-token-listed (token-id uint))
    (match (map-get? marketplace-listings token-id)
        some-listing (get is-active some-listing)
        false))

(define-read-only (get-token-price (token-id uint))
    (match (map-get? marketplace-listings token-id)
        some-listing (if (get is-active some-listing) 
                        (some (get price some-listing))
                        none)
        none))


(define-map carbon-bundles uint {
    creator: principal,
    owner: principal,
    total-carbon: uint,
    token-count: uint,
    created-at: uint,
    bundle-name: (string-ascii 64),
    description: (string-ascii 128)
})

(define-map bundle-tokens uint (list 20 uint))

(define-public (create-carbon-bundle 
    (token-ids (list 20 uint))
    (bundle-name (string-ascii 64))
    (description (string-ascii 128)))
    (let ((bundle-id (var-get next-bundle-id))
          (validated-tokens (unwrap! (validate-bundle-tokens token-ids) ERR-INVALID-INPUT))
          (total-carbon (get total-carbon validated-tokens))
          (token-count (get token-count validated-tokens)))
        (asserts! (> token-count u0) ERR-INVALID-BUNDLE-SIZE)
        (asserts! (<= token-count u20) ERR-INVALID-BUNDLE-SIZE)
        
        (map-set carbon-bundles bundle-id {
            creator: tx-sender,
            owner: tx-sender,
            total-carbon: total-carbon,
            token-count: token-count,
            created-at: stacks-block-height,
            bundle-name: bundle-name,
            description: description
        })
        (map-set bundle-tokens bundle-id token-ids)
        (var-set next-bundle-id (+ bundle-id u1))
        (ok bundle-id)))

(define-public (transfer-bundle (bundle-id uint) (recipient principal))
    (let ((bundle (unwrap! (map-get? carbon-bundles bundle-id) ERR-BUNDLE-NOT-FOUND)))
        (asserts! (is-eq tx-sender (get owner bundle)) ERR-NOT-AUTHORIZED)
        (map-set carbon-bundles bundle-id 
            (merge bundle { owner: recipient }))
        (ok true)))

(define-private (validate-bundle-tokens (token-ids (list 20 uint)))
    (fold validate-single-token token-ids (ok { total-carbon: u0, token-count: u0 })))

(define-private (validate-single-token (token-id uint) (prev-result (response { total-carbon: uint, token-count: uint } uint)))
    (match prev-result
        ok-data (let ((metadata (unwrap! (map-get? token-metadata token-id) ERR-NOT-FOUND))
                      (owner (unwrap! (nft-get-owner? carbon-offset-nft token-id) ERR-NOT-FOUND)))
                    (asserts! (is-eq tx-sender owner) ERR-TOKEN-NOT-OWNED)
                    (asserts! (get is-retired metadata) ERR-TOKEN-NOT-RETIRED)
                    (ok {
                        total-carbon: (+ (get total-carbon ok-data) (get carbon-amount metadata)),
                        token-count: (+ (get token-count ok-data) u1)
                    }))
        err-val (err err-val)))

(define-read-only (get-bundle-info (bundle-id uint))
    (map-get? carbon-bundles bundle-id))

(define-read-only (get-bundle-tokens (bundle-id uint))
    (map-get? bundle-tokens bundle-id))

(define-data-var current-filter-user principal tx-sender)

(define-read-only (get-user-bundles (user principal))
    (list))

(define-private (is-bundle-owned-by-user (bundle-id uint) (target-user principal))
    (match (map-get? carbon-bundles bundle-id)
        some-bundle (is-eq (get owner some-bundle) target-user)
        false))

(define-read-only (get-bundle-carbon-details (bundle-id uint))
    (match (map-get? bundle-tokens bundle-id)
        some-tokens (map get-token-carbon-amount some-tokens)
        (list)))

(define-private (get-token-carbon-amount (token-id uint))
    (match (map-get? token-metadata token-id)
        some-metadata (get carbon-amount some-metadata)
        u0))


(define-constant ERR-ALREADY-STAKED (err u601))
(define-constant ERR-NOT-STAKED (err u602))
(define-constant ERR-INSUFFICIENT-STAKE-TIME (err u603))

(define-data-var base-reward-rate uint u10)
(define-data-var minimum-stake-blocks uint u144)
(define-data-var total-staked-tokens uint u0)

(define-map staking-positions uint {
    staker: principal,
    staked-at: uint,
    last-claim: uint,
    carbon-weight: uint
})

(define-map user-staking-rewards principal uint)
(define-map user-staked-tokens principal (list 50 uint))

(define-public (stake-token (token-id uint))
    (let ((token-owner (unwrap! (nft-get-owner? carbon-offset-nft token-id) ERR-NOT-FOUND))
          (metadata (unwrap! (map-get? token-metadata token-id) ERR-NOT-FOUND))
          (existing-stake (map-get? staking-positions token-id)))
        (asserts! (is-eq tx-sender token-owner) ERR-TOKEN-NOT-OWNED)
        (asserts! (not (get is-retired metadata)) ERR-ALREADY-RETIRED)
        (asserts! (is-none existing-stake) ERR-ALREADY-STAKED)
        
        (map-set staking-positions token-id {
            staker: tx-sender,
            staked-at: stacks-block-height,
            last-claim: stacks-block-height,
            carbon-weight: (get carbon-amount metadata)
        })
        
        (let ((current-staked (default-to (list) (map-get? user-staked-tokens tx-sender))))
            (map-set user-staked-tokens tx-sender 
                (unwrap-panic (as-max-len? (append current-staked token-id) u50))))
        
        (var-set total-staked-tokens (+ (var-get total-staked-tokens) u1))
        (ok true)))

(define-public (unstake-token (token-id uint))
    (let ((stake-info (unwrap! (map-get? staking-positions token-id) ERR-NOT-STAKED))
          (blocks-staked (- stacks-block-height (get staked-at stake-info))))
        (asserts! (is-eq tx-sender (get staker stake-info)) ERR-NOT-AUTHORIZED)
        (asserts! (>= blocks-staked (var-get minimum-stake-blocks)) ERR-INSUFFICIENT-STAKE-TIME)
        
        (try! (claim-staking-rewards token-id))
        (map-delete staking-positions token-id)
        (var-set total-staked-tokens (- (var-get total-staked-tokens) u1))
        (ok true)))

(define-public (claim-staking-rewards (token-id uint))
    (let ((stake-info (unwrap! (map-get? staking-positions token-id) ERR-NOT-STAKED))
          (current-rewards (default-to u0 (map-get? user-staking-rewards tx-sender)))
          (pending-rewards (get-pending-rewards token-id)))
        (asserts! (is-eq tx-sender (get staker stake-info)) ERR-NOT-AUTHORIZED)
        
        (map-set user-staking-rewards tx-sender (+ current-rewards pending-rewards))
        (map-set staking-positions token-id 
            (merge stake-info { last-claim: stacks-block-height }))
        (ok pending-rewards)))

(define-read-only (get-pending-rewards (token-id uint))
    (match (map-get? staking-positions token-id)
        some-stake (let ((blocks-since-claim (- stacks-block-height (get last-claim some-stake)))
                         (carbon-weight (get carbon-weight some-stake))
                         (base-rate (var-get base-reward-rate)))
                       (* blocks-since-claim (* carbon-weight base-rate)))
        u0))

(define-read-only (get-staking-info (token-id uint))
    (map-get? staking-positions token-id))

(define-read-only (get-user-total-rewards (user principal))
    (default-to u0 (map-get? user-staking-rewards user)))

(define-read-only (get-user-staked-tokens (user principal))
    (default-to (list) (map-get? user-staked-tokens user)))

(define-read-only (is-token-staked (token-id uint))
    (is-some (map-get? staking-positions token-id)))

(define-read-only (get-staking-stats)
    {
        total-staked: (var-get total-staked-tokens),
        reward-rate: (var-get base-reward-rate),
        minimum-blocks: (var-get minimum-stake-blocks)
    })


(define-map carbon-leases uint {
    lessor: principal,
    lessee: principal,
    token-id: uint,
    rate-per-block: uint,
    start-block: uint,
    end-block: uint,
    total-paid: uint,
    is-active: bool
})

(define-data-var next-lease-id uint u1)
(define-map active-token-leases uint uint)
(define-map user-lease-earnings principal uint)

(define-public (create-lease (token-id uint) (rate-per-block uint) (duration-blocks uint))
    (let ((owner (unwrap! (nft-get-owner? carbon-offset-nft token-id) ERR-NOT-FOUND))
          (metadata (unwrap! (map-get? token-metadata token-id) ERR-NOT-FOUND))
          (lease-id (var-get next-lease-id)))
        (asserts! (is-eq tx-sender owner) ERR-TOKEN-NOT-OWNED)
        (asserts! (not (get is-retired metadata)) ERR-ALREADY-RETIRED)
        (asserts! (is-none (map-get? active-token-leases token-id)) ERR-LEASE-ACTIVE)
        (asserts! (> duration-blocks u0) ERR-INVALID-DURATION)
        (asserts! (<= duration-blocks u52560) ERR-INVALID-DURATION)
        (asserts! (> rate-per-block u0) ERR-INVALID-INPUT)
        
        (map-set carbon-leases lease-id {
            lessor: tx-sender,
            lessee: tx-sender,
            token-id: token-id,
            rate-per-block: rate-per-block,
            start-block: u0,
            end-block: u0,
            total-paid: u0,
            is-active: false
        })
        (map-set active-token-leases token-id lease-id)
        (var-set next-lease-id (+ lease-id u1))
        (ok lease-id)))

(define-public (accept-lease (lease-id uint) (duration-blocks uint))
    (let ((lease (unwrap! (map-get? carbon-leases lease-id) ERR-LEASE-NOT-FOUND))
          (total-cost (* (get rate-per-block lease) duration-blocks)))
        (asserts! (not (get is-active lease)) ERR-LEASE-ACTIVE)
        (asserts! (> duration-blocks u0) ERR-INVALID-DURATION)
        
        (try! (stx-transfer? total-cost tx-sender (get lessor lease)))
        (map-set carbon-leases lease-id (merge lease {
            lessee: tx-sender,
            start-block: stacks-block-height,
            end-block: (+ stacks-block-height duration-blocks),
            total-paid: total-cost,
            is-active: true
        }))
        (let ((current-earnings (default-to u0 (map-get? user-lease-earnings (get lessor lease)))))
            (map-set user-lease-earnings (get lessor lease) (+ current-earnings total-cost)))
        (ok true)))

(define-public (end-lease (lease-id uint))
    (let ((lease (unwrap! (map-get? carbon-leases lease-id) ERR-LEASE-NOT-FOUND)))
        (asserts! (or (is-eq tx-sender (get lessor lease)) (>= stacks-block-height (get end-block lease))) ERR-NOT-AUTHORIZED)
        (map-set carbon-leases lease-id (merge lease { is-active: false }))
        (map-delete active-token-leases (get token-id lease))
        (ok true)))

(define-read-only (get-lease-info (lease-id uint))
    (map-get? carbon-leases lease-id))

(define-read-only (get-user-lease-earnings (user principal))
    (default-to u0 (map-get? user-lease-earnings user)))