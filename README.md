# 🗳️ Electix - Decentralized Voting Protocol

> 🚀 **Enable secure, transparent, and remote participation in elections on the Stacks blockchain**

## 📋 Overview

Electix is a decentralized voting protocol built on Clarity that enables secure remote participation in elections. The smart contract provides a complete voting infrastructure with voter registration, candidate management, and transparent vote counting.

## ✨ Features

- 🏛️ **Election Creation**: Create elections with custom duration and descriptions
- 👥 **Candidate Management**: Add candidates with detailed information
- 📝 **Voter Registration**: Controlled voter registration system
- 🔒 **Secure Voting**: One vote per registered voter with tamper-proof records
- 📊 **Real-time Results**: Transparent vote counting and results
- ⏰ **Time-bound Elections**: Automatic election start/end based on block height

## 🛠️ Core Functions

### Public Functions

#### `create-election`
```clarity
(create-election title description duration-blocks)
```
Creates a new election with specified parameters.

#### `add-candidate`
```clarity
(add-candidate election-id name description)
```
Adds a candidate to an existing election (only by election creator).

#### `register-voter`
```clarity
(register-voter election-id voter)
```
Registers a voter for a specific election (only by election creator).

#### `cast-vote`
```clarity
(cast-vote election-id candidate-id)
```
Casts a vote for a specific candidate in an election.

#### `end-election`
```clarity
(end-election election-id)
```
Ends an election after the specified duration (only by election creator).

### Read-Only Functions

#### `get-election`
Returns election details by ID.

#### `get-candidate`
Returns candidate information for a specific election.

#### `get-voter-status`
Checks if a voter has voted and their voting details.

#### `is-voter-registered`
Verifies if a voter is registered for an election.

#### `get-election-results`
Returns final results for completed elections.

## 🚀 Quick Start

### Prerequisites
- Clarinet CLI installed
- Stacks wallet for testing

### Installation

```bash
git clone <repository-url>
cd electix
clarinet check
```

### Testing

```bash
clarinet test
```

### Deployment

```bash
clarinet deploy
```

## 📖 Usage Example

### 1. Create an Election
```clarity
(contract-call? .electix create-election "City Mayor Election" "Vote for the next city mayor" u1000)
```

### 2. Add Candidates
```clarity
(contract-call? .electix add-candidate u1 "Alice Johnson" "Experienced leader with 10 years in public service")
(contract-call? .electix add-candidate u1 "Bob Smith" "Business owner focused on economic growth")
```

### 3. Register Voters
```clarity
(contract-call? .electix register-voter u1 'ST1VOTER1...)
(contract-call? .electix register-voter u1 'ST1VOTER2...)
```

### 4. Cast Votes
```clarity
(contract-call? .electix cast-vote u1 u1)
```

### 5. View Results
```clarity
(contract-call? .electix get-election-results u1)
```

## 🔐 Security Features

- ✅ **Single Vote Enforcement**: Each registered voter can only vote once
- ✅ **Time-bound Voting**: Elections have defined start and end blocks
- ✅ **Access Control**: Only election creators can manage their elections
- ✅ **Voter Registration**: Controlled registration prevents unauthorized voting
- ✅ **Immutable Records**: All votes are permanently recorded on-chain

## 🏗️ Architecture

The contract uses several data structures:

- **Elections Map**: Stores election metadata and status
- **Candidates Map**: Manages candidate information and vote counts
- **Voters Map**: Tracks voting status and choices
- **Registered Voters Map**: Controls election access

## 🤝 Contributing

1. Fork the repository
2. Create a feature branch
3. Make your changes
4. Add tests
5. Submit a pull request

## 📄 License

MIT License - see LICENSE file for details

## 🆘 Support

For questions and support, please open an issue in the repository.



