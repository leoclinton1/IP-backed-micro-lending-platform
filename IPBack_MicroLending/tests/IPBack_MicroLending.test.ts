import { describe, it, expect, beforeEach } from "vitest";
import { Clarinet, Tx, Chain, Account, types } from "@hirosystems/clarinet-sdk";

// ----------------------------------------------------------------
// Helpers
// ----------------------------------------------------------------
const CONTRACT = "ip-lending";

const HASH_A = "0x0101010101010101010101010101010101010101010101010101010101010101";
const HASH_B = "0x0202020202020202020202020202020202020202020202020202020202020202";
const HASH_C = "0x0303030303030303030303030303030303030303030303030303030303030303";

const STX   = (n: number) => n * 1_000_000;   // convert STX -> uSTX
const APPRAISED_VALUE = STX(10);               // 10 STX appraisal
const LOAN_AMOUNT     = STX(6);               // 6 STX  (60% LTV, within 70% cap)
const INTEREST_BPS    = 1000;                  // 10% interest
const DURATION        = 10;                    // 10 epoch units

// ----------------------------------------------------------------
// 1. IP Registration
// ----------------------------------------------------------------
describe("register-ip", () => {
  it("registers a new IP and returns id u1", () => {
    const chain = new Chain();
    const [deployer, alice] = chain.accounts.values() as Account[];

    const block = chain.mineBlock([
      Tx.contractCall(CONTRACT, "register-ip", [
        types.utf8("My Novel"),
        types.uint(1),      // IP-COPYRIGHT
        types.buff(HASH_A),
      ], alice.address),
    ]);

    block.receipts[0].result.expectOk().expectUint(1);
  });

  it("rejects duplicate content hash", () => {
    const chain = new Chain();
    const [deployer, alice] = chain.accounts.values() as Account[];

    chain.mineBlock([
      Tx.contractCall(CONTRACT, "register-ip", [
        types.utf8("Original"), types.uint(1), types.buff(HASH_A),
      ], alice.address),
    ]);

    const block = chain.mineBlock([
      Tx.contractCall(CONTRACT, "register-ip", [
        types.utf8("Duplicate"), types.uint(1), types.buff(HASH_A),
      ], alice.address),
    ]);

    block.receipts[0].result.expectErr().expectUint(104); // ERR-ALREADY-EXISTS
  });

  it("rejects an invalid IP type", () => {
    const chain = new Chain();
    const [deployer, alice] = chain.accounts.values() as Account[];

    const block = chain.mineBlock([
      Tx.contractCall(CONTRACT, "register-ip", [
        types.utf8("Bad"), types.uint(9), types.buff(HASH_B),
      ], alice.address),
    ]);

    block.receipts[0].result.expectErr().expectUint(103); // ERR-INVALID-INPUT
  });
});

// ----------------------------------------------------------------
// 2. Appraisal
// ----------------------------------------------------------------
describe("appraise-ip", () => {
  it("stores appraisal and max-borrow returns 70% of value", () => {
    const chain = new Chain();
    const [deployer, alice] = chain.accounts.values() as Account[];

    chain.mineBlock([
      Tx.contractCall(CONTRACT, "register-ip", [
        types.utf8("Patent"), types.uint(2), types.buff(HASH_A),
      ], alice.address),
    ]);

    const block = chain.mineBlock([
      Tx.contractCall(CONTRACT, "appraise-ip", [
        types.uint(1), types.uint(APPRAISED_VALUE),
      ], deployer.address),
    ]);

    block.receipts[0].result.expectOk().expectBool(true);

    const maxBorrow = chain.callReadOnlyFn(CONTRACT, "max-borrow-for-ip", [types.uint(1)], alice.address);
    maxBorrow.result.expectOk().expectUint(STX(7)); // 70% of 10 STX
  });

  it("rejects zero value appraisal", () => {
    const chain = new Chain();
    const [deployer, alice] = chain.accounts.values() as Account[];

    chain.mineBlock([
      Tx.contractCall(CONTRACT, "register-ip", [
        types.utf8("Work"), types.uint(1), types.buff(HASH_A),
      ], alice.address),
    ]);

    const block = chain.mineBlock([
      Tx.contractCall(CONTRACT, "appraise-ip", [
        types.uint(1), types.uint(0),
      ], deployer.address),
    ]);

    block.receipts[0].result.expectErr().expectUint(103); // ERR-INVALID-INPUT
  });
});

// ----------------------------------------------------------------
// 3. Loan Request
// ----------------------------------------------------------------
describe("request-loan", () => {
  function setupRegisteredAppraisedIP(chain: Chain, owner: Account, appraiser: Account) {
    chain.mineBlock([
      Tx.contractCall(CONTRACT, "register-ip", [
        types.utf8("Trademark"), types.uint(3), types.buff(HASH_A),
      ], owner.address),
      Tx.contractCall(CONTRACT, "appraise-ip", [
        types.uint(1), types.uint(APPRAISED_VALUE),
      ], appraiser.address),
    ]);
  }

  it("creates a pending loan and locks collateral", () => {
    const chain = new Chain();
    const [deployer, alice] = chain.accounts.values() as Account[];

    setupRegisteredAppraisedIP(chain, alice, deployer);

    const block = chain.mineBlock([
      Tx.contractCall(CONTRACT, "request-loan", [
        types.uint(1),
        types.uint(LOAN_AMOUNT),
        types.uint(INTEREST_BPS),
        types.uint(DURATION),
      ], alice.address),
    ]);

    block.receipts[0].result.expectOk().expectUint(1);

    const ip = chain.callReadOnlyFn(CONTRACT, "get-ip", [types.uint(1)], alice.address);
    const ipData = ip.result.expectSome().expectTuple();
    expect(ipData["collateral-locked"]).toBe("true");
  });

  it("rejects loan exceeding 70% LTV", () => {
    const chain = new Chain();
    const [deployer, alice] = chain.accounts.values() as Account[];

    setupRegisteredAppraisedIP(chain, alice, deployer);

    const block = chain.mineBlock([
      Tx.contractCall(CONTRACT, "request-loan", [
        types.uint(1),
        types.uint(STX(8)),   // 80% LTV — over cap
        types.uint(INTEREST_BPS),
        types.uint(DURATION),
      ], alice.address),
    ]);

    block.receipts[0].result.expectErr().expectUint(111); // ERR-EXCEEDS-LTV
  });

  it("rejects loan below minimum (< 1 STX)", () => {
    const chain = new Chain();
    const [deployer, alice] = chain.accounts.values() as Account[];

    setupRegisteredAppraisedIP(chain, alice, deployer);

    const block = chain.mineBlock([
      Tx.contractCall(CONTRACT, "request-loan", [
        types.uint(1),
        types.uint(500_000),  // 0.5 STX
        types.uint(INTEREST_BPS),
        types.uint(DURATION),
      ], alice.address),
    ]);

    block.receipts[0].result.expectErr().expectUint(110); // ERR-BELOW-MIN-LOAN
  });

  it("rejects duplicate loan on same IP", () => {
    const chain = new Chain();
    const [deployer, alice] = chain.accounts.values() as Account[];

    setupRegisteredAppraisedIP(chain, alice, deployer);

    chain.mineBlock([
      Tx.contractCall(CONTRACT, "request-loan", [
        types.uint(1), types.uint(LOAN_AMOUNT),
        types.uint(INTEREST_BPS), types.uint(DURATION),
      ], alice.address),
    ]);

    const block = chain.mineBlock([
      Tx.contractCall(CONTRACT, "request-loan", [
        types.uint(1), types.uint(LOAN_AMOUNT),
        types.uint(INTEREST_BPS), types.uint(DURATION),
      ], alice.address),
    ]);

    block.receipts[0].result.expectErr().expectUint(104); // ERR-ALREADY-EXISTS
  });
});

// ----------------------------------------------------------------
// 4. Cancel Loan Request
// ----------------------------------------------------------------
describe("cancel-loan-request", () => {
  it("cancels pending loan and releases collateral", () => {
    const chain = new Chain();
    const [deployer, alice] = chain.accounts.values() as Account[];

    chain.mineBlock([
      Tx.contractCall(CONTRACT, "register-ip", [
        types.utf8("Work"), types.uint(1), types.buff(HASH_A),
      ], alice.address),
      Tx.contractCall(CONTRACT, "appraise-ip", [
        types.uint(1), types.uint(APPRAISED_VALUE),
      ], deployer.address),
      Tx.contractCall(CONTRACT, "request-loan", [
        types.uint(1), types.uint(LOAN_AMOUNT),
        types.uint(INTEREST_BPS), types.uint(DURATION),
      ], alice.address),
    ]);

    const block = chain.mineBlock([
      Tx.contractCall(CONTRACT, "cancel-loan-request", [
        types.uint(1),
      ], alice.address),
    ]);

    block.receipts[0].result.expectOk().expectBool(true);

    const ip = chain.callReadOnlyFn(CONTRACT, "get-ip", [types.uint(1)], alice.address);
    const ipData = ip.result.expectSome().expectTuple();
    expect(ipData["collateral-locked"]).toBe("false");
  });

  it("rejects cancel from non-borrower", () => {
    const chain = new Chain();
    const [deployer, alice, bob] = chain.accounts.values() as Account[];

    chain.mineBlock([
      Tx.contractCall(CONTRACT, "register-ip", [
        types.utf8("Work"), types.uint(1), types.buff(HASH_A),
      ], alice.address),
      Tx.contractCall(CONTRACT, "appraise-ip", [
        types.uint(1), types.uint(APPRAISED_VALUE),
      ], deployer.address),
      Tx.contractCall(CONTRACT, "request-loan", [
        types.uint(1), types.uint(LOAN_AMOUNT),
        types.uint(INTEREST_BPS), types.uint(DURATION),
      ], alice.address),
    ]);

    const block = chain.mineBlock([
      Tx.contractCall(CONTRACT, "cancel-loan-request", [
        types.uint(1),
      ], bob.address),
    ]);

    block.receipts[0].result.expectErr().expectUint(102); // ERR-UNAUTHORIZED
  });
});

// ----------------------------------------------------------------
// 5. Fund Loan
// ----------------------------------------------------------------
describe("fund-loan", () => {
  it("rejects self-deal (borrower cannot be lender)", () => {
    const chain = new Chain();
    const [deployer, alice] = chain.accounts.values() as Account[];

    chain.mineBlock([
      Tx.contractCall(CONTRACT, "register-ip", [
        types.utf8("Work"), types.uint(1), types.buff(HASH_A),
      ], alice.address),
      Tx.contractCall(CONTRACT, "appraise-ip", [
        types.uint(1), types.uint(APPRAISED_VALUE),
      ], deployer.address),
      Tx.contractCall(CONTRACT, "request-loan", [
        types.uint(1), types.uint(LOAN_AMOUNT),
        types.uint(INTEREST_BPS), types.uint(DURATION),
      ], alice.address),
    ]);

    const block = chain.mineBlock([
      Tx.contractCall(CONTRACT, "fund-loan", [
        types.uint(1),
      ], alice.address),  // alice funding her own loan
    ]);

    block.receipts[0].result.expectErr().expectUint(112); // ERR-SELF-DEAL
  });

  it("rejects funding a non-pending loan", () => {
    const chain = new Chain();
    const [deployer, alice, bob] = chain.accounts.values() as Account[];

    // loan-id 999 does not exist
    const block = chain.mineBlock([
      Tx.contractCall(CONTRACT, "fund-loan", [
        types.uint(999),
      ], bob.address),
    ]);

    block.receipts[0].result.expectErr().expectUint(101); // ERR-NOT-FOUND
  });
});

// ----------------------------------------------------------------
// 6. Admin — set-arbitrator
// ----------------------------------------------------------------
describe("set-arbitrator", () => {
  it("allows contract owner to change arbitrator", () => {
    const chain = new Chain();
    const [deployer, alice] = chain.accounts.values() as Account[];

    const block = chain.mineBlock([
      Tx.contractCall(CONTRACT, "set-arbitrator", [
        types.principal(alice.address),
      ], deployer.address),
    ]);

    block.receipts[0].result.expectOk().expectBool(true);

    const arb = chain.callReadOnlyFn(CONTRACT, "get-arbitrator", [], deployer.address);
    arb.result.expectPrincipal(alice.address);
  });

  it("rejects non-owner trying to set arbitrator", () => {
    const chain = new Chain();
    const [deployer, alice, bob] = chain.accounts.values() as Account[];

    const block = chain.mineBlock([
      Tx.contractCall(CONTRACT, "set-arbitrator", [
        types.principal(bob.address),
      ], alice.address),  // alice is not the owner
    ]);

    block.receipts[0].result.expectErr().expectUint(100); // ERR-NOT-OWNER
  });
});

// ----------------------------------------------------------------
// 7. Epoch counter
// ----------------------------------------------------------------
describe("epoch counter", () => {
  it("increments strictly after each state-changing call", () => {
    const chain = new Chain();
    const [deployer, alice] = chain.accounts.values() as Account[];

    const e1 = chain.callReadOnlyFn(CONTRACT, "get-epoch", [], deployer.address);
    const before = Number(e1.result.expectUint());

    chain.mineBlock([
      Tx.contractCall(CONTRACT, "register-ip", [
        types.utf8("Work"), types.uint(1), types.buff(HASH_A),
      ], alice.address),
    ]);

    const e2 = chain.callReadOnlyFn(CONTRACT, "get-epoch", [], deployer.address);
    const after = Number(e2.result.expectUint());

    expect(after).toBeGreaterThan(before);
  });
});

// ----------------------------------------------------------------
// 8. Read-only helpers
// ----------------------------------------------------------------
describe("read-only helpers", () => {
  it("get-ip returns none for non-existent id", () => {
    const chain = new Chain();
    const [deployer] = chain.accounts.values() as Account[];

    const result = chain.callReadOnlyFn(CONTRACT, "get-ip", [types.uint(999)], deployer.address);
    result.result.expectNone();
  });

  it("is-appraisal-valid returns false when no appraisal exists", () => {
    const chain = new Chain();
    const [deployer] = chain.accounts.values() as Account[];

    const result = chain.callReadOnlyFn(CONTRACT, "is-appraisal-valid", [types.uint(1)], deployer.address);
    expect(result.result).toBe("false");
  });

  it("get-borrower-loans returns empty list for new address", () => {
    const chain = new Chain();
    const [deployer, alice] = chain.accounts.values() as Account[];

    const result = chain.callReadOnlyFn(CONTRACT, "get-borrower-loans", [
      types.principal(alice.address),
    ], deployer.address);

    const data = result.result.expectTuple();
    expect(data["loan-ids"]).toBe("[]");
  });

  it("get-treasury starts at zero", () => {
    const chain = new Chain();
    const [deployer] = chain.accounts.values() as Account[];

    const result = chain.callReadOnlyFn(CONTRACT, "get-treasury", [], deployer.address);
    result.result.expectUint(0);
  });
});