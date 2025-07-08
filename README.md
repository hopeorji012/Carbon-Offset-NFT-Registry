# 🌱 Carbon Offset NFT Registry

A blockchain-based registry for verified carbon offset projects built on the Stacks blockchain using Clarity smart contracts. Organizations can register carbon reduction actions as NFTs, and buyers can retire these tokens to prove their carbon neutrality commitments.

## 🌍 Overview

The Carbon Offset NFT Registry enables:
- 🏢 **Organization Verification**: Only verified organizations can register carbon offset projects
- 🌳 **Carbon Credit Tokenization**: Convert verified carbon reduction actions into tradeable NFTs
- 🔄 **Transparent Trading**: Transfer ownership of carbon credits between parties
- ♻️ **Retirement System**: Permanently retire carbon credits to claim carbon neutrality
- 📊 **Comprehensive Tracking**: Monitor all transactions and retirement activities

## 🚀 Features

### For Contract Administrators
- ✅ Verify and manage organizations
- 📋 Monitor contract statistics
- 🔐 Update contract ownership

### For Verified Organizations
- 🌿 Register new carbon offset projects as NFTs
- 📈 Track total credits issued
- 🔍 View organization profile and verification status

### For Token Holders
- 💰 Trade carbon offset NFTs
- ♻️ Retire tokens for carbon neutrality claims
- 📜 View retirement certificates
- 📊 Track personal carbon offset totals

## 📖 Usage Instructions

### 1. Organization Verification
Only the contract owner can verify organizations:
```clarity
(contract-call? .carbon-offset-nft-registry verify-organization 'SP123... "EcoGreen Solutions")
```

### 2. Register Carbon Offset Project
Verified organizations can register new carbon offset projects:
```clarity
(contract-call? .carbon-offset-nft-registry register-carbon-offset 
    "Solar Farm Project Alpha"  ;; project-name
    u1000                       ;; carbon-amount (tons CO2)
    "VCS"                       ;; verification-standard
    "California, USA"           ;; project-location
    u2023                       ;; vintage-year
    "https://ipfs.io/ipfs/...")  ;; token-uri
```

### 3. Transfer Carbon Credits
Token owners can transfer their NFTs:
```clarity
(contract-call? .carbon-offset-nft-registry transfer-token 
    u1                          ;; token-id
    tx-sender                   ;; sender
    'SP456...)                  ;; recipient
```

### 4. Retire Carbon Credits
Token holders can retire credits for carbon neutrality:
```clarity
(contract-call? .carbon-offset-nft-registry retire-carbon-offset u1)
```

### 5. Batch Retirement
Retire multiple tokens at once:
```clarity
(contract-call? .carbon-offset-nft-registry batch-retire-offsets (list u1 u2 u3))
```

## 🔍 Read-Only Functions

### Token Information
- `get-token-metadata(token-id)` - Get complete token metadata
- `get-token-uri(token-id)` - Get token URI
- `get-owner(token-id)` - Get current token owner
- `is-token-retired(token-id)` - Check if token is retired

### Organization Data
- `is-organization-verified(organization)` - Check verification status
- `get-organization-profile(organization)` - Get organization details

### User Retirement Data
- `get-retirement-certificates(user)` - Get list of retired token IDs
- `get-user-retirement-total(user)` - Get total carbon offset by user

### Contract Statistics
- `get-contract-stats()` - Get overall contract metrics
- `get-total-carbon-retired()` - Get total retired carbon credits
- `get-active-tokens-count()` - Get count of active (non-retired) tokens

## 📊 Data Structures

### Token Metadata
Each carbon offset NFT contains:
- **project-name**: Name of the carbon offset project
- **organization**: Principal of the issuing organization
- **carbon-amount**: Amount of CO2 offset (in tons)
- **verification-standard**: Certification standard (VCS, Gold Standard, etc.)
- **project-location**: Geographic location of the project
- **vintage-year**: Year the carbon reduction occurred
- **registered-at**: Block height when registered
- **is-retired**: Retirement status
- **retired-by**: Principal who retired the token (if retired)
- **retired-at**: Block height when retired (if retired)

### Organization Profile
- **name**: Organization display name
- **verified-at**: Block height when verified
- **total-credits-issued**: Total carbon credits issued

## 🛡️ Security Features

- **Role-based Access**: Only verified organizations can mint tokens
- **Ownership Validation**: Only owners can transfer or retire tokens
- **Retirement Protection**: Retired tokens cannot be transferred
- **Input Validation**: Comprehensive validation of all inputs
- **Administrative Controls**: Contract owner controls organization verification

## ⚡ Getting Started

1. **Deploy the Contract**: Deploy using Clarinet to your preferred Stacks network
2. **Verify Organizations**: Contract owner verifies legitimate organizations
3. **Register Projects**: Organizations register carbon offset projects
4. **Trade & Retire**: Users trade tokens and retire for carbon neutrality

## 🔧 Development

This contract is built with Clarinet and tested on the Stacks blockchain. Make sure you have Clarinet installed and configured for your development environment.

## 📝 License

This project is open source and available under the MIT License.

---

**🌱 Together, let's build a transparent and efficient carbon offset marketplace! 🌍**
