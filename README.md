
AIDao is a simple Clarity smart contract that enables a member-driven DAO to manage proposals and votes, with optional AI assistance to propose and evaluate motions. It avoids cross-contract calls and traits, focusing on core on-chain governance primitives.

## Key Features

- Membership registry managed by an admin
- Proposal lifecycle: submit, vote, finalize
- AI agent can submit proposals and publish evaluations (score + notes)
- Quorum and pass threshold enforcement on finalize
- Read-only views for proposals and members

## Roles

- Admin: Bootstraps the DAO (set once), manages members, configures AI agent, and finalizes proposals
- Members: Submit proposals and vote
- AI Agent: A designated principal allowed to publish AI evaluations and AI-originated proposals

## Safety Notes

- No cross-contract calls, no trait usage
- All state is stored within a single contract
- Admin must be set once using `set-admin` before using the system

## Proposal Flow

1. Admin calls `set-admin` once to lock in the admin principal
2. Admin adds members with `add-member`
3. A member submits a proposal with `submit-proposal` (sets a quorum requirement)
   - Alternatively, the AI agent can submit a proposal with `ai-submit-proposal`
4. Members cast votes with `vote` (yes/no/abstain)
5. Admin calls `finalize` when quorum is met; proposal passes if yes-vote ratio meets threshold

## Parameters

- Quorum: Per-proposal minimum number of total votes required
- Pass threshold: Global percentage (e.g., 60%) yes votes to pass; configured as a contract constant

## Building and Checking

- Contract lives in `contracts/ai-dao.clar`
- Run `clarinet check` in the project directory to validate syntax and type checks

## Development

- Project created with Clarinet
- Single-contract design to keep it simple and auditable

## Disclaimer

This contract is a minimal educational example. Review and test thoroughly before deploying to any network.
