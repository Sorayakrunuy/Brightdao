# 🌟 BrightDAO - Streetlight Maintenance DAO

A decentralized autonomous organization for tracking and funding streetlight maintenance and repairs. Community members can report issues, vote on funding proposals, and contractors can complete maintenance work.

## 🚀 Features

- 🏛️ **DAO Membership**: Join the community and participate in governance
- 🔧 **Contractor Registration**: Register as a maintenance contractor
- 💰 **Treasury Management**: Contribute funds to support maintenance work
- 📍 **Issue Reporting**: Report streetlight problems with location and funding requests
- 🗳️ **Democratic Voting**: Vote on which issues should receive funding
- ⚡ **Job Management**: Contractors can accept and complete maintenance jobs
- 📊 **Transparency**: All activities are publicly tracked on-chain

## 🛠️ Contract Functions

### Public Functions

#### Membership & Registration
- `join-dao()` - Join the DAO as a member
- `register-contractor(name, specialization)` - Register as a maintenance contractor
- `contribute-to-treasury(amount)` - Contribute STX to the treasury

#### Issue Management
- `report-streetlight-issue(location, description, funding-requested)` - Report a streetlight issue
- `vote-on-report(report-id, vote-for)` - Vote on funding proposals
- `finalize-voting(report-id)` - Finalize voting after the voting period ends

#### Job Management
- `accept-job(report-id)` - Contractors can accept approved jobs
- `complete-job(report-id)` - Mark job as complete and receive payment

### Read-Only Functions

- `get-report(report-id)` - Get details of a specific report
- `get-member-info(member)` - Get member information
- `get-contractor-profile(contractor)` - Get contractor profile
- `get-treasury-balance()` - Get current treasury balance
- `get-total-members()` - Get total number of DAO members
- `get-voting-status(report-id)` - Get voting status for a report

## 📋 Usage Instructions

### 1. Join the DAO
```clarity
(contract-call? .brightdao join-dao)
```

### 2. Contribute to Treasury
```clarity
(contract-call? .brightdao contribute-to-treasury u1000000) ;; 1 STX
```

### 3. Report an Issue
```clarity
(contract-call? .brightdao report-streetlight-issue 
  "Main St & 5th Ave" 
  "Streetlight is flickering and needs bulb replacement" 
  u500000) ;; 0.5 STX requested
```

### 4. Vote on Reports
```clarity
(contract-call? .brightdao vote-on-report u1 true) ;; Vote in favor
```

### 5. Register as Contractor
```clarity
(contract-call? .brightdao register-contractor 
  "City Electric Co" 
  "LED streetlight installation and repair")
```

### 6. Accept and Complete Jobs
```clarity
(contract-call? .brightdao accept-job u1)
(contract-call? .brightdao complete-job u1)
```

## 🔧 Development Setup

1. Install Clarinet
2. Clone this repository
3. Run tests: `clarinet test`
4. Deploy locally: `clarinet console`

## 📊 Contract Constants

- **Voting Period**: 144 blocks (~24 hours)
- **Minimum Votes Required**: 3 votes
- **Status Codes**: Reported (0), Approved (1), In Progress (2), Completed (3), Rejected (4)

## 🏗️ Architecture

The contract uses several data structures:
- **streetlight-reports**: Main report storage
- **dao-members**: Member registry and permissions
- **contractor-profiles**: Contractor information and ratings
- **member-votes**: Voting records
- **member-contributions**: Treasury contribution tracking

## 🔒 Security Features

- Member-only voting and reporting
- Contractor verification for job acceptance
- Treasury balance validation
- Voting period enforcement
- Double-voting prevention

## 🤝 Contributing

1. Fork the repository
2. Create a feature branch
3. Make your changes# Brightdao

