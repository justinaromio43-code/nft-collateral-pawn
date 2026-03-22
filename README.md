
## Overview

This smart contract enables trustless collateralized lending using NFT assets. Borrowers deposit NFTs representing valuable items, request loans with specific terms, and lenders can fund these requests. The blockchain verifies ownership, manages repayment schedules, and handles liquidation if loans default.

## Core Features

### For Borrowers
- **Collateral Deposit**: Lock NFTs as security for loan requests
- **Loan Terms**: Set loan amount, interest rate, and duration
- **Repayment**: Pay back loans incrementally or in full
- **Collateral Release**: Retrieve NFTs after full repayment

### For Lenders
- **Browse Requests**: View available loan opportunities
- **Fund Loans**: Provide liquidity to approved borrowers
- **Interest Collection**: Earn returns on funded loans
- **Liquidation Rights**: Claim collateral on defaulted loans

### System Functions
- **Verification**: Blockchain-based ownership and transfer validation
- **Time Tracking**: Automated deadline enforcement
- **Dispute Resolution**: Admin oversight for edge cases
- **Status Management**: Complete loan lifecycle tracking

## Contract Architecture

### Data Structures
- **Loan Requests**: Tracks borrower proposals with collateral details
- **Active Loans**: Manages funded loans and repayment progress
- **Collateral Vault**: Securely holds deposited NFT references
- **User Profiles**: Maintains reputation and activity history

### Key Parameters
- Minimum loan amount: 100 STX
- Maximum loan duration: 180 days
- Interest rate range: 5% - 50%
- Liquidation grace period: 7 days

## Usage Workflow

1. Borrower deposits NFT collateral and creates loan request
2. Lender reviews request and funds the loan
3. Borrower receives loan amount and makes payments
4. Upon completion, borrower reclaims collateral
5. If default occurs, lender can liquidate collateral

## Security Considerations

- Collateral remains locked until repayment or liquidation
- All transfers are atomic and verified on-chain
- Time-based conditions prevent premature liquidation
- Admin functions limited to emergency interventions
- No external dependencies or cross-contract interactions

## Development

Built with Clarity smart contract language for Stacks blockchain. Tested and verified with Clarinet development tools.

## License

MIT
