# ⚡ Solarpay - Pay-as-You-Go Solar Contracts

> 🌞 Unlock power daily with token payments

## 📋 Overview

Solarpay is a blockchain-based smart contract system that enables pay-as-you-go solar energy access. Users can register solar devices, make token-based payments, and receive energy credits that unlock daily solar power access.

## ✨ Key Features

- 🔋 **Token-Based Payments**: Use SOL tokens to pay for solar energy access
- 📱 **Device Registration**: Register and manage multiple solar devices
- ⏰ **Daily Payment System**: Pay once per day to unlock 24-hour energy access
- 💰 **Energy Credits**: Receive proportional energy credits based on payments
- 👥 **Multi-Device Support**: Manage up to 10 devices per user
- 🔄 **Transfer Ownership**: Transfer device ownership between users
- 📊 **Payment History**: Track all payments and energy consumption

## 🚀 Getting Started

### Prerequisites

- Clarinet CLI installed
- Stacks wallet for testing

### Installation

1. Clone the repository:
```bash
git clone https://github.com/blessingenefola/Pay-as-You-Go-Solar-Contracts.git
cd Pay-as-You-Go-Solar-Contracts
```

2. Install dependencies:
```bash
npm install
```

3. Run tests:
```bash
clarinet test
```

## 💡 Usage

### 1. Register a Solar Device

```clarity
(contract-call? .Solarpay register-device u100)
```

Register a new solar device with a daily rate of 100 tokens.

### 2. Deposit Tokens

```clarity
(contract-call? .Solarpay deposit-tokens u1000)
```

Deposit 1000 SOL tokens to your account balance.

### 3. Make Payment

```clarity
(contract-call? .Solarpay make-payment u1 u100)
```

Pay 100 tokens for device #1 to unlock daily energy access.

### 4. Check Device Status

```clarity
(contract-call? .Solarpay get-device-info u1)
```

Get comprehensive information about device #1.

### 5. View Energy Credits

```clarity
(contract-call? .Solarpay get-current-energy-credits u1)
```

Check current energy credits for device #1.

## 📊 Contract Functions

### Public Functions

| Function | Description |
|----------|-------------|
| `register-device` | Register a new solar device |
| `make-payment` | Pay for daily energy access |
| `deposit-tokens` | Deposit SOL tokens to balance |
| `withdraw-tokens` | Withdraw SOL tokens from balance |
| `toggle-device-status` | Enable/disable device |
| `transfer-ownership` | Transfer device to new owner |

### Read-Only Functions

| Function | Description |
|----------|-------------|
| `get-device-info` | Get device details |
| `get-user-devices` | List user's devices |
| `get-user-balance` | Check user's token balance |
| `get-energy-credits` | Check energy credits for date |
| `check-payment-status` | Verify payment status |
| `get-contract-stats` | Get contract statistics |

## 🏗️ Architecture

```
┌─────────────────┐    ┌──────────────────┐    ┌─────────────────┐
│   Solar Device  │    │   Smart Contract │    │   User Wallet   │
│                 │    │                  │    │                 │
│ ┌─────────────┐ │    │ ┌──────────────┐ │    │ ┌─────────────┐ │
│ │   Hardware  │ │◄──►│ │   Payment    │ │◄──►│ │ SOL Tokens  │ │
│ │             │ │    │ │   System     │ │    │ │             │ │
│ └─────────────┘ │    │ └──────────────┘ │    │ └─────────────┘ │
│                 │    │                  │    │                 │
│ ┌─────────────┐ │    │ ┌──────────────┐ │    │ ┌─────────────┐ │
│ │   Energy    │ │◄──►│ │   Credits    │ │◄──►│ │   Balance   │ │
│ │   Monitor   │ │    │ │   Tracking   │ │    │ │   Manager   │ │
│ └─────────────┘ │    │ └──────────────┘ │    │ └─────────────┘ │
└─────────────────┘    └──────────────────┘    └─────────────────┘
```

## 🔧 Configuration

### Constants

- **DAILY_RATE**: Default 100 tokens per day
- **BLOCKS_PER_DAY**: 144 blocks (approximately 24 hours)
- **MAX_DEVICES**: 1000 devices maximum

### Token Details

- **Name**: Solar Token
- **Symbol**: SOL
- **Decimals**: 6
- **Type**: Fungible Token (SIP-010)

## 🧪 Testing

Run the test suite:

```bash
clarinet test
```

Check contract syntax:

```bash
clarinet check
```

## 📈 Roadmap

- [ ] 🌐 Web dashboard integration
- [ ] 📱 Mobile app support
- [ ] 🔌 IoT device SDK
- [ ] 💡 Smart metering integration
- [ ] 🏪 Marketplace for energy trading
- [ ] 🔋 Battery storage management

## 🤝 Contributing

1. Fork the repository
2. Create a feature branch
3. Make your changes
4. Run tests
5. Submit a pull request

## 📜 License

This project is licensed under the MIT License.

## 🙋 Support

For questions and support, please open an issue or contact the development team.

---

*Built with ❤️ for sustainable energy access*
