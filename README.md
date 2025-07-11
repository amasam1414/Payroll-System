# 💰 Payroll System Smart Contract

A decentralized payroll management system built on Stacks blockchain using Clarity smart contracts. This system enables automated salary disbursements with scheduled payments based on configurable frequencies.

## 🚀 Features

- 👨‍💼 **Employee Management**: Add, remove, and update employee information
- 💸 **Automated Payments**: Schedule-based salary disbursements
- 🏦 **Fund Management**: Deposit and withdraw company funds
- 📊 **Payment Tracking**: Monitor payment history and due dates
- 🔐 **Access Control**: Owner-only administrative functions
- 💳 **Self-Service**: Employees can claim their own payments when due

## 📋 Contract Functions

### 🔧 Administrative Functions (Owner Only)

#### `deposit-funds`
```clarity
(deposit-funds (amount uint))
```
Deposit STX tokens into the company payroll fund.

#### `add-employee`
```clarity
(add-employee (employee principal) (salary uint) (frequency uint))
```
Add a new employee with salary and payment frequency (in blocks).

#### `remove-employee`
```clarity
(remove-employee (employee principal))
```
Deactivate an employee from the payroll system.

#### `update-employee-salary`
```clarity
(update-employee-salary (employee principal) (new-salary uint))
```
Update an employee's salary amount.

#### `update-employee-frequency`
```clarity
(update-employee-frequency (employee principal) (new-frequency uint))
```
Update an employee's payment frequency.

#### `process-payroll`
```clarity
(process-payroll (employee principal))
```
Process payment for a specific employee (if payment is due).

#### `withdraw-funds`
```clarity
(withdraw-funds (amount uint))
```
Withdraw excess funds from the company account.

### 👤 Employee Functions

#### `employee-claim-payment`
```clarity
(employee-claim-payment)
```
Allows employees to claim their salary when payment is due.

### 📖 Read-Only Functions

#### `get-employee-info`
```clarity
(get-employee-info (employee principal))
```
Retrieve complete employee information.

#### `get-company-funds`
```clarity
(get-company-funds)
```
Get current company fund balance.

#### `check-payment-due`
```clarity
(check-payment-due (employee principal))
```
Check if payment is due for an employee.

#### `get-employee-payment-status`
```clarity
(get-employee-payment-status (employee principal))
```
Get comprehensive payment status for an employee.

## 🛠️ Usage Examples

### Setting Up Payroll

1. **Deploy the contract** and become the owner
2. **Deposit funds** for payroll:
   ```clarity
   (contract-call? .payroll-system deposit-funds u1000000) ;; 1 STX
   ```

3. **Add employees** with weekly payments (144 blocks ≈ 1 day):
   ```clarity
   (contract-call? .payroll-system add-employee 'ST1EMPLOYEE1 u100000 u1008) ;; ~1 week
   ```

### Processing Payments

**As Owner:**
```clarity
(contract-call? .payroll-system process-payroll 'ST1EMPLOYEE1)
```

**As Employee:**
```clarity
(contract-call? .payroll-system employee-claim-payment)
```

### Monitoring System

**Check if payment is due:**
```clarity
(contract-call? .payroll-system check-payment-due 'ST1EMPLOYEE1)
```

**View employee status:**
```clarity
(contract-call? .payroll-system get-employee-payment-status 'ST1EMPLOYEE1)
```

## ⚡ Payment Frequency Guide

- **Daily**: ~144 blocks
- **Weekly**: ~1008 blocks  
- **Bi-weekly**: ~2016 blocks
- **Monthly**: ~4320 blocks

## 🔒 Security Features

- ✅ Owner-only administrative functions
- ✅ Employee existence validation
- ✅ Sufficient funds verification
- ✅ Payment timing enforcement
- ✅ Active employee status checks

## 🚨 Error Codes

- `u100`: Unauthorized access
- `u101`: Employee not found
- `u102`: Employee already exists
- `u103`: Insufficient funds
- `u104`: Invalid amount
- `u105`: Payment not due yet
- `u106`: Invalid frequency
- `u107`: Employee inactive

## 🎯 Use Cases

- 🏢 **Corporate Payroll**: Automate employee salary payments
- 🎮 **Gaming Rewards**: Distribute periodic rewards to players
- 💰 **DeFi Yields**: Schedule yield distributions
- 🤝 **DAO Compensation**: Manage contributor payments
- 📱 **Subscription Services**: Handle recurring payments

## 🔮 Future Enhancements

- Multi-token support (SIP-010 tokens)
- Bulk payroll processing
- Payment history analytics
- Integration with time-tracking systems
- Advanced scheduling options

---

Built with ❤️ on Stacks blockchain using Clarity smart contracts
```

**Git Commit Message:**
```
feat: implement MVP payroll system with scheduled disbursements and employee management
```

**GitHub Pull Request Title:**
```
🚀 Add Payroll System Smart Contract MVP
```

**GitHub Pull Request Description:**
```
## 💰 Payroll System Smart Contract

This PR introduces a complete payroll management system built on Stacks blockchain with Clarity smart contracts.

### ✨ What's Added

- **Employee Management**: Add, remove, and update employee records with salary and payment frequency
- **Scheduled Payments**: Automated disbursement system based on configurable block-height intervals
- **Fund Management**: Deposit/withdraw functionality for company payroll funds
- **Self-Service Payments**: Employees can claim their own salaries when due
- **Payment Tracking**: Complete audit trail of all payments and employee status

### 🔧 Key Features

- Owner-controlled administrative functions
- Block-height based payment scheduling
- Comprehensive error handling and validation
- Read-only functions for monitoring an