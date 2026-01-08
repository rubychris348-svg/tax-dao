TaxDAO is a simple, single-contract Clarity project that manages a community treasury funded by tax-style contributions and governed by token-weighted proposals and voting. There are no cross-contract calls or trait usage.

## Core Features

- Treasury management with deposit and controlled spending
- Proposal lifecycle: create → vote → queue → execute → complete/cancel
- Token-weighted voting using a built-in internal ledger (no external token)
- Configurable governance parameters: quorum, proposal/voting durations, tax rate
- Role-gated administration: contract owner may tune parameters, pause, or emergency cancel
- Anti-spam limits: one active proposal per proposer; minimum stake to propose
- Transparent events for all state changes

## Design Principles

- Single .clar contract, no external dependencies
- Straightforward data model using maps and variables
- Deterministic, auditable state transitions
- Gas-friendly, minimal logic to achieve core governance

## Data Model

- variables: owner, paused, counters, parameters (quorum, periods, tax rate, etc.)
- maps: balances (treasury), voting power ledger, proposals, votes
- constants: enumerations for proposal status and error codes

## Lifecycle

1. Fund: Anyone can deposit STX to the treasury.
2. Mint/Grant voting power: Owner can allocate or revoke internal voting power.
3. Propose: A member with enough voting power stakes a small amount and opens a proposal.
4. Vote: Members vote for/against during the voting period.
5. Queue: If it passes quorum and threshold, it may be queued for execution after a timelock.
6. Execute: If timelock has elapsed and treasury has enough funds, execute the spend.
7. Complete/Cancel: Proposal is marked completed after execution or canceled by rules/admin.

## Commands (Clarinet)

- Initialize project: `echo "y" | clarinet new tax-dao`
- Create contract: `clarinet contract new tax-dao`
- Check contracts: `clarinet check`
- Test (if added): `npm test`

## Development

- Edit contract in `contracts/tax-dao.clar`
- Run `clarinet check` often to validate syntax and types
- Docs live in `docs/` for PR templates and commit scaffolding

## Security Notes

- Owner can pause all state-changing actions and adjust parameters within safe bounds
- No external calls; all logic contained within a single contract
- Always review proposals and parameters before use in production

## License

MIT