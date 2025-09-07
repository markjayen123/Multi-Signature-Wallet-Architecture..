import { describe, it, expect, beforeEach } from 'vitest';
import { Cl } from '@stacks/transactions';

// Mock Clarinet testing framework
const mockClarinet = {
  deployContract: (name, path, deployer) => ({
    contract: name,
    deployer: deployer
  }),
  callReadOnlyFn: (contract, fn, args, sender) => ({
    result: Cl.ok(Cl.uint(1)) // Mock response
  }),
  callPublicFn: (contract, fn, args, sender) => ({
    result: Cl.ok(Cl.uint(1)),
    events: []
  }),
  mineBlock: (txs) => ({
    receipts: txs.map(tx => ({ result: Cl.ok(Cl.bool(true)) }))
  })
};

// Test accounts
const accounts = {
  deployer: 'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM',
  wallet1: 'ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5',
  wallet2: 'ST2CY5V39NHDPWSXMW9QDT3HC3GD6Q6XX4CFRK9AG',
  wallet3: 'ST2JHG361ZXG51QTKY2NQCVBPPRRE2KZB1HR05NNC'
};

describe('Multi-Signature Wallet Tests', () => {
  let chain;
  const contractName = 'multisig-wallet';

  beforeEach(() => {
    // Mock chain setup
    chain = {
      deployContract: mockClarinet.deployContract,
      callReadOnlyFn: mockClarinet.callReadOnlyFn,
      callPublicFn: mockClarinet.callPublicFn,
      mineBlock: mockClarinet.mineBlock
    };

    // Deploy the contract
    chain.deployContract(contractName, './contracts/MultiSign_Wallet.clar', accounts.deployer);
  });

  describe('Contract Initialization', () => {
    it('should initialize with deployer as first owner', () => {
      const result = chain.callReadOnlyFn(
        contractName,
        'is-owner',
        [Cl.principal(accounts.deployer)],
        accounts.deployer
      );

      expect(result.result).toEqual(Cl.bool(true));
    });

    it('should have initial owner count of 1', () => {
      const result = chain.callReadOnlyFn(
        contractName,
        'get-owner-count',
        [],
        accounts.deployer
      );

      expect(result.result).toEqual(Cl.uint(1));
    });

    it('should have default required confirmations of 2', () => {
      const result = chain.callReadOnlyFn(
        contractName,
        'get-required-confirmations',
        [],
        accounts.deployer
      );

      expect(result.result).toEqual(Cl.uint(2));
    });
  });

  describe('Owner Management', () => {
    it('should allow owner to propose adding new owner', () => {
      const block = chain.mineBlock([
        chain.callPublicFn(
          contractName,
          'propose-add-owner',
          [Cl.principal(accounts.wallet1)],
          accounts.deployer
        )
      ]);

      expect(block.receipts[0].result).toEqual(Cl.ok(Cl.uint(0))); // First proposal ID
    });

    it('should not allow non-owner to propose adding owner', () => {
      const block = chain.mineBlock([
        chain.callPublicFn(
          contractName,
          'propose-add-owner',
          [Cl.principal(accounts.wallet2)],
          accounts.wallet1 // Non-owner
        )
      ]);

      expect(block.receipts[0].result).toEqual(Cl.err(Cl.uint(101))); // ERR-NOT-OWNER
    });

    it('should not allow adding existing owner', () => {
      const block = chain.mineBlock([
        chain.callPublicFn(
          contractName,
          'propose-add-owner',
          [Cl.principal(accounts.deployer)], // Adding deployer again
          accounts.deployer
        )
      ]);

      expect(block.receipts[0].result).toEqual(Cl.err(Cl.uint(102))); // ERR-ALREADY-OWNER
    });
  });

  describe('Transaction Management', () => {
    beforeEach(() => {
      // Add a second owner for multi-sig testing
      const addOwnerBlock = chain.mineBlock([
        chain.callPublicFn(
          contractName,
          'propose-add-owner',
          [Cl.principal(accounts.wallet1)],
          accounts.deployer
        )
      ]);

      // Since we need 2 confirmations, we'd need to confirm and execute
      // This is simplified for the test
    });

    it('should allow owner to submit transaction', () => {
      const block = chain.mineBlock([
        chain.callPublicFn(
          contractName,
          'submit-transaction',
          [
            Cl.principal(accounts.wallet2),
            Cl.uint(1000000), // 1 STX
            Cl.some(Cl.stringAscii('Test transaction'))
          ],
          accounts.deployer
        )
      ]);

      expect(block.receipts[0].result).toEqual(Cl.ok(Cl.uint(0))); // First transaction ID
    });

    it('should not allow zero amount transaction', () => {
      const block = chain.mineBlock([
        chain.callPublicFn(
          contractName,
          'submit-transaction',
          [
            Cl.principal(accounts.wallet2),
            Cl.uint(0), // Zero amount
            Cl.none()
          ],
          accounts.deployer
        )
      ]);

      expect(block.receipts[0].result).toEqual(Cl.err(Cl.uint(113))); // ERR-INVALID-AMOUNT
    });

    it('should not allow non-owner to submit transaction', () => {
      const block = chain.mineBlock([
        chain.callPublicFn(
          contractName,
          'submit-transaction',
          [
            Cl.principal(accounts.wallet2),
            Cl.uint(1000000),
            Cl.none()
          ],
          accounts.wallet3 // Non-owner
        )
      ]);

      expect(block.receipts[0].result).toEqual(Cl.err(Cl.uint(101))); // ERR-NOT-OWNER
    });
  });

  describe('Transaction Confirmation', () => {
    it('should allow owner to confirm transaction', () => {
      // First submit a transaction
      const submitBlock = chain.mineBlock([
        chain.callPublicFn(
          contractName,
          'submit-transaction',
          [
            Cl.principal(accounts.wallet2),
            Cl.uint(1000000),
            Cl.none()
          ],
          accounts.deployer
        )
      ]);

      // Then confirm it with another owner
      const confirmBlock = chain.mineBlock([
        chain.callPublicFn(
          contractName,
          'confirm-transaction',
          [Cl.uint(0)], // Transaction ID
          accounts.wallet1
        )
      ]);

      expect(confirmBlock.receipts[0].result).toEqual(Cl.ok(Cl.bool(true)));
    });

    it('should not allow double confirmation by same owner', () => {
      // Submit transaction
      chain.mineBlock([
        chain.callPublicFn(
          contractName,
          'submit-transaction',
          [
            Cl.principal(accounts.wallet2),
            Cl.uint(1000000),
            Cl.none()
          ],
          accounts.deployer
        )
      ]);

      // Try to confirm again with same owner (deployer already auto-confirmed)
      const confirmBlock = chain.mineBlock([
        chain.callPublicFn(
          contractName,
          'confirm-transaction',
          [Cl.uint(0)],
          accounts.deployer
        )
      ]);

      expect(confirmBlock.receipts[0].result).toEqual(Cl.err(Cl.uint(108))); // ERR-ALREADY-CONFIRMED
    });
  });

  describe('Read-Only Functions', () => {
    it('should return correct wallet balance', () => {
      const result = chain.callReadOnlyFn(
        contractName,
        'get-wallet-balance',
        [],
        accounts.deployer
      );

      expect(result.result).toBeDefined();
      // Balance would depend on contract state
    });

    it('should return transaction details', () => {
      // First create a transaction
      chain.mineBlock([
        chain.callPublicFn(
          contractName,
          'submit-transaction',
          [
            Cl.principal(accounts.wallet2),
            Cl.uint(1000000),
            Cl.some(Cl.stringAscii('Test'))
          ],
          accounts.deployer
        )
      ]);

      const result = chain.callReadOnlyFn(
        contractName,
        'get-transaction-details',
        [Cl.uint(0)],
        accounts.deployer
      );

      expect(result.result).toBeDefined();
      // Would contain transaction details
    });

    it('should return daily limit information', () => {
      const limitResult = chain.callReadOnlyFn(
        contractName,
        'get-daily-limit',
        [],
        accounts.deployer
      );

      const remainingResult = chain.callReadOnlyFn(
        contractName,
        'get-remaining-daily-limit',
        [],
        accounts.deployer
      );

      expect(limitResult.result).toEqual(Cl.uint(10000000)); // 10 STX default
      expect(remainingResult.result).toBeDefined();
    });
  });

  describe('Configuration Changes', () => {
    it('should allow changing required confirmations', () => {
      const block = chain.mineBlock([
        chain.callPublicFn(
          contractName,
          'change-requirement',
          [Cl.uint(1)], // Change to 1 confirmation required
          accounts.deployer
        )
      ]);

      expect(block.receipts[0].result).toEqual(Cl.ok(Cl.uint(0))); // Transaction ID
    });

    it('should not allow invalid confirmation requirement', () => {
      const block = chain.mineBlock([
        chain.callPublicFn(
          contractName,
          'change-requirement',
          [Cl.uint(0)], // Invalid: less than minimum
          accounts.deployer
        )
      ]);

      expect(block.receipts[0].result).toEqual(Cl.err(Cl.uint(106))); // ERR-INVALID-CONFIRMATIONS
    });

    it('should allow setting daily limit', () => {
      const block = chain.mineBlock([
        chain.callPublicFn(
          contractName,
          'set-daily-limit',
          [Cl.uint(5000000)], // 5 STX daily limit
          accounts.deployer
        )
      ]);

      expect(block.receipts[0].result).toEqual(Cl.ok(Cl.uint(0))); // Transaction ID
    });
  });

  describe('Edge Cases', () => {
    it('should handle transaction not found error', () => {
      const result = chain.callReadOnlyFn(
        contractName,
        'get-transaction',
        [Cl.uint(999)], // Non-existent transaction
        accounts.deployer
      );

      expect(result.result).toEqual(Cl.none()); // Should return none
    });

    it('should validate same address restriction', () => {
      const block = chain.mineBlock([
        chain.callPublicFn(
          contractName,
          'submit-transaction',
          [
            Cl.contractPrincipal(accounts.deployer, contractName), // Same as contract
            Cl.uint(1000000),
            Cl.none()
          ],
          accounts.deployer
        )
      ]);

      expect(block.receipts[0].result).toEqual(Cl.err(Cl.uint(114))); // ERR-SAME-ADDRESS
    });
  });
});