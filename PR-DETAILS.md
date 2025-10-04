# Pull Request Details

Title: Add contracts: sentiment detector and shill validator

Overview

This PR introduces two independent Clarity contracts and associated project updates on the development branch:

- reddit-sentiment-panic-detector
  Computes a weighted euphoria metric from user-submitted observations and exposes a trigger that can be recorded when a configurable threshold is met. Includes aggregation storage, threshold management, and read-only inspectors.

- influencer-shill-authenticity-validator
  Registers influencers and accepts attester proofs. An influencer is considered authentic when they have exactly three lambo-photo attestations. Includes per-attester proof tracking and aggregate counts.

Key Notes

- No cross-contract calls or traits
- Clean Clarity syntax with bounded inputs and deterministic state updates
- Contracts validated via clarinet check
- README on main explains system; development branch carries contract sources

Changes

- contracts/reddit-sentiment-panic-detector.clar
- contracts/influencer-shill-authenticity-validator.clar
- Clarinet.toml updated automatically by scaffold

Testing

- Run clarinet check to validate syntax and type checks
- Optional: write unit tests in tests/ using Clarinet + Vitest setup

Checklist

- [x] Passes clarinet check
- [x] No cross-contract calls
- [x] Proper markdown formatting
