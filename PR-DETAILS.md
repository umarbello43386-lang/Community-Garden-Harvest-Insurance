# Pull Request Details

## Summary
Introduces three Clarity smart contracts implementing a decentralized insurance platform for community gardens:

- Garden Monitoring Oracle: Monitoring sensors, thresholds, and environmental data logging.
- Theft & Vandalism Detector: Security device registration, motion incident detection, and evidence management.
- Community Garden Claims: Policy purchase, claim submission, community voting, and payouts.

## Changes
- Added contracts:
  - contracts/garden-monitoring-oracle.clar
  - contracts/theft-vandalism-detector.clar
  - contracts/community-garden-claims.clar
- Added initial test files for each contract
- Updated Clarinet.toml with contracts

## Testing
- Ran `clarinet check` successfully: syntax validation passed for all contracts.

## Risks and Mitigations
- Input validation and authorization checks added in public entry points
- No cross-contract calls or traits used, keeping scope self-contained

## Additional Notes
- Warnings from Clarinet are expected due to user-provided inputs; no functional issues.
