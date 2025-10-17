# Smart Instrument Rental Platform

A peer-to-peer marketplace built on blockchain technology where musicians can rent instruments they're not currently using to others. This platform leverages smart contracts to handle deposits, rental agreements, and damage protection.

## Overview

The Smart Instrument Rental Platform provides a decentralized solution for:

- Musicians to rent out instruments they own but aren't currently using
- Students and other musicians to access professional instruments affordably
- Owners to earn passive income from their unused instruments
- Protection for both parties through escrow deposits and condition tracking

## Key Features

### Rental Agreement Management

- Create customized rental contracts with pricing, duration, and usage restrictions
- Handle security deposits through escrow
- Implement damage assessment protocols with independent verification
- Manage late return penalties and extension requests

### Instrument Condition Tracking

- Document instrument condition with detailed checklists before and after rentals
- Track maintenance history and service records for each instrument
- Implement quality standards for instrument listings
- Coordinate repairs when damage occurs with fair cost allocation

## Smart Contracts

This platform is built using Clarity smart contracts:

1. `rental-agreement-manager.clar`: Handles all aspects of rental agreements including deposits, terms, and dispute resolution
2. `instrument-condition-tracker.clar`: Manages instrument condition records and maintenance history

## Technical Implementation

The platform is built using:

- Clarity smart contracts for the business logic
- Stacks blockchain for decentralized trust and security
- Clarinet for development and testing

## Development

To run the project:

1. Install dependencies: `npm install`
2. Run tests: `npm test`
3. Check contracts: `clarinet check`

## License

This project is open source and available under the MIT License.