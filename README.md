# ⚖️ ResolveDAO - Community Conflict Resolution

> 🤝 Peer-reviewed arbitration system powered by decentralized governance

## 📋 Overview

ResolveDAO is a decentralized autonomous organization that enables community-driven conflict resolution through peer arbitration. Disputes are resolved by staked arbitrators who vote on outcomes based on evidence and arguments presented by both parties.

## ✨ Features

- 🏛️ **Decentralized Arbitration**: Community members stake tokens to become arbitrators
- ⚡ **Dispute Creation**: Anyone can create disputes with evidence and stake amounts  
- 🗳️ **Weighted Voting**: Arbitrator votes are weighted by their stake amount
- 💰 **Economic Incentives**: Winners receive disputed stakes, arbitrators build reputation
- 🔒 **Stake-based Security**: Minimum stake requirements prevent spam and ensure quality
- ⏰ **Time-bounded Voting**: Disputes have fixed voting periods for timely resolution

## 🚀 Getting Started

### Prerequisites

- Clarinet CLI installed
- Stacks wallet with STX tokens

### Installation

```bash
git clone <repository-url>
cd resolvedao
clarinet check
```

## 📖 Usage Guide

### 1. 💳 Deposit Funds

Before participating, deposit STX tokens to your contract balance:

```clarity
(contract-call? .ResolveDAO deposit u5000000)
```

### 2. 👨‍⚖️ Become an Arbitrator

Stake minimum 1,000,000 microSTX to become an arbitrator:

```clarity
(contract-call? .ResolveDAO register-arbitrator u1000000)
```

### 3. 📝 Create a Dispute

Submit a dispute with evidence and stake:

```clarity
(contract-call? .ResolveDAO create-dispute 
  'SP2J6ZY48GV1EZ5V2V5RB9MP66SW86PYKKNRV9EJ7  ;; defendant
  "Contract Payment Dispute"                      ;; title
  "Payment not received for completed work"       ;; description  
  "QmX4Hd2f9YQwYvRxH8KcP3nM7sL6tE9wQ1zR5vB8nC2mA"  ;; evidence hash
  u500000                                         ;; stake amount
)
```

### 4. 🗳️ Vote on Disputes

Arbitrators can vote during the voting period:

```clarity
(contract-call? .ResolveDAO vote-on-dispute u1 true)  ;; vote for plaintiff
(contract-call? .ResolveDAO vote-on-dispute u1 false) ;; vote for defendant
```

### 5. ✅ Finalize Disputes

After voting period ends, anyone can finalize:

```clarity
(contract-call? .ResolveDAO finalize-dispute u1)
```

### 6. 💸 Withdraw Stake

Arbitrators can withdraw their stake and leave:

```clarity
(contract-call? .ResolveDAO withdraw-stake)
```

## 🔍 Read-Only Functions

Query contract state without transactions:

```clarity
;; Get dispute details
(contract-call? .ResolveDAO get-dispute u1)

;; Check arbitrator info  
(contract-call? .ResolveDAO get-arbitrator 'SP2J6ZY48GV1EZ5V2V5RB9MP66SW86PYKKNRV9EJ7)

;; View user balance
(contract-call? .ResolveDAO get-user-balance 'SP2J6ZY48GV1EZ5V2V5RB9MP66SW86PYKKNRV9EJ7)

;; Check vote details
(contract-call? .ResolveDAO get-vote u1 'SP2J6ZY48GV1EZ5V2V5RB9MP66SW86PYKKNRV9EJ7)
```

## ⚙️ Configuration

- **Minimum Arbitrator Stake**: 1,000,000 microSTX
- **Dispute Fee**: 100,000 microSTX  
- **Voting Period**: 144 blocks (~24 hours)

## 🏗️ Architecture

The contract uses three main data structures:

- **Disputes**: Store case details, voting results, and resolution status
- **Arbitrators**: Track stake amounts, reputation, and voting history
- **User Balances**: Manage internal token bal# ResolveDAO

