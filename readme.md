# 🌐 Netflow - Decentralized ISP Payments

> Tokenized bandwidth payments for a decentralized internet infrastructure

## 📋 Overview

Netflow is a revolutionary smart contract that enables **pay-per-use bandwidth** through tokenized payments. Internet Service Providers (ISPs) can register as bandwidth providers, while users can purchase bandwidth on-demand using STX tokens.

## ✨ Features

- 🏢 **Provider Registration** - ISPs can register and set bandwidth rates
- 💰 **Tokenized Payments** - Users pay for bandwidth using STX tokens  
- ⚡ **Real-time Sessions** - Track bandwidth usage with time-based sessions
- 🔒 **Secure Escrow** - Funds held in contract until service completion
- 📊 **Reputation System** - Provider scoring for quality assurance
- 💸 **Automated Payouts** - Instant earnings withdrawal for providers

## 🚀 Quick Start

### For ISP Providers

1. **Register as Provider**
```clarity
(contract-call? .netflow register-provider "MyISP" u1000000)
```

2. **Update Bandwidth Rate** (per GB in microSTX)
```clarity
(contract-call? .netflow update-bandwidth-rate u1500000)
```

3. **Complete Sessions & Earn**
```clarity
(contract-call? .netflow complete-session u1)
```

4. **Withdraw Earnings**
```clarity
(contract-call? .netflow withdraw-earnings)
```

### For Users

1. **Deposit Funds**
```clarity
(contract-call? .netflow deposit-funds u10000000)
```

2. **Request Bandwidth** (provider, GB, duration in blocks)
```clarity
(contract-call? .netflow request-bandwidth 'SP1ABC... u5 u144)
```

3. **Check Balance**
```clarity
(contract-call? .netflow get-user-balance tx-sender)
```

## 📖 Contract Functions

### Public Functions

| Function | Description |
|----------|-------------|
| `register-provider` | Register as bandwidth provider |
| `deposit-funds` | Add STX to user balance |
| `request-bandwidth` | Purchase bandwidth session |
| `complete-session` | Mark session complete (provider only) |
| `withdraw-earnings` | Withdraw provider earnings |
| `withdraw-balance` | Withdraw user balance |
| `update-provider-status` | Enable/disable provider |
| `update-bandwidth-rate` | Change bandwidth pricing |

### Read-Only Functions

| Function | Description |
|----------|-------------|
| `get-provider-info` | Get provider details |
| `get-user-balance` | Check user STX balance |
| `get-session-info` | Get bandwidth session details |
| `get-user-sessions` | List user's sessions |
| `get-provider-earnings` | Check pending earnings |
| `is-session-active` | Check if session is active |

## 💡 Usage Examples

### Complete Provider Workflow
```clarity
;; 1. Register
(contract-call? .netflow register-provider "FastNet ISP" u2000000)

;; 2. User requests bandwidth
;; (User calls request-bandwidth)

;; 3. Complete service
(contract-call? .netflow complete-session u1)

;; 4. Withdraw earnings
(contract-call? .netflow withdraw-earnings)
```

### Complete User Workflow
```clarity
;; 1. Deposit funds (10 STX)
(contract-call? .netflow deposit-funds u10000000)

;; 2. Request 5GB for 1 day (144 blocks)
(contract-call? .netflow request-bandwidth 'SP1PROVIDER... u5 u144)

;; 3. Check session status
(contract-call? .netflow get-session-info u1)
```

## 🔧 Configuration

- **Platform Fee**: 2.5% (250 basis points)
- **Session Duration**: Measured in Stacks blocks
- **Pricing**: Set by individual providers (microSTX per GB)

## 🛡️ Security Features

- ✅ Escrow-based payments
- ✅ Time-locked sessions  
- ✅ Provider verification
- ✅ Balance validation
- ✅ Access control

## 📈 Economics

The platform takes a 2.5% fee from each completed session, with the remainder going to the bandwidth provider. This creates sustainable incentives for both platform maintenance and provider participation.


