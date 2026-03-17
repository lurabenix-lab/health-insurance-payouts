## Overview

This smart contract system manages health insurance policies, medical record verification, and automatic claim payouts. It provides a transparent, immutable, and efficient way to process health insurance claims without traditional intermediary delays.

## Core Features

### Policy Management
- Register new insurance policies with customizable coverage limits
- Define policy terms including deductibles, co-payment percentages, and maximum annual payouts
- Track policy status (active, suspended, expired)
- Premium payment tracking and policy renewal

### Medical Record Verification
- Submit medical records with encrypted data hashes
- Multi-party verification system (doctors, hospitals, insurance auditors)
- Verification threshold requirements before claims can be processed
- Immutable audit trail of all medical record submissions

### Claims Processing
- Automated claim submission with medical record references
- Real-time eligibility verification against policy terms
- Automatic payout calculation based on treatment costs and policy terms
- Claims status tracking (pending, approved, rejected, paid)

### Payment Distribution
- Automatic fund disbursement upon claim approval
- Support for direct payments to healthcare providers
- Escrow mechanism for disputed claims
- Transparent payment history

## Technical Details

### Data Structures

**Policy**: Contains policyholder information, coverage details, premium status, and claim history

**Medical Record**: Stores encrypted medical data references, treatment details, and verification status

**Claim**: Links policies to medical records with cost calculations and approval workflow

**Verifier**: Manages authorized parties who can verify medical records and approve claims

### Security Features

- Role-based access control (policyholders, verifiers, administrators)
- Multi-signature verification requirements
- Time-locked claim processing
- Emergency pause functionality
- Fraud detection mechanisms

## Usage

### For Policyholders
1. Register a new policy with required coverage details
2. Make premium payments to maintain active status
3. Submit claims with verified medical records
4. Receive automatic payouts upon approval

### For Healthcare Providers
1. Register as a verified medical provider
2. Submit medical records for patient treatments
3. Request direct payment for services rendered

### For Verifiers
1. Review submitted medical records
2. Validate treatment necessity and costs
3. Approve or reject claims based on policy terms

## Configuration

The contract includes configurable parameters:
- Minimum verification threshold
- Maximum claim processing time
- Premium payment grace periods
- Coverage limit ranges
- Deductible requirements

## Testing

Run contract validation:
```bash
clarinet check
```

Execute test suite:
```bash
npm test
```

## Deployment

1. Configure deployment settings in `Clarinet.toml`
2. Review contract parameters
3. Deploy to testnet for validation
4. Deploy to mainnet after thorough testing

## License

MIT License
