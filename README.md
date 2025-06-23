# 🎨 Curata - Crowd-Curated NFT Gallery

A decentralized platform where artists submit their work and the community votes to curate a permanent NFT gallery on the Stacks blockchain.

## ✨ Features

- 🖼️ **Artwork Submission**: Artists can submit their work with metadata
- 🗳️ **Community Voting**: Users vote on submitted artworks
- 🏆 **Automatic Minting**: Artworks with enough votes become NFTs
- 💰 **Gallery Fee**: Small fee to prevent spam submissions
- ⏰ **Time-Limited Voting**: Each artwork has a voting period

## 🚀 How It Works

1. **Submit Artwork** 📤
   - Artists pay a small gallery fee
   - Submit title, description, and image URI
   - Artwork enters voting period

2. **Community Votes** 🗳️
   - Users can vote once per artwork
   - Voting period lasts 1008 blocks (~1 week)
   - No voting fees required

3. **Minting** 🎯
   - Artworks need minimum 10 votes to qualify
   - After voting period ends, qualifying artworks can be minted
   - NFT is minted to the original artist

## 📋 Contract Functions

### Public Functions

- `submit-artwork(title, description, image-uri)` - Submit new artwork
- `vote-artwork(artwork-id)` - Vote for an artwork
- `mint-artwork(artwork-id)` - Mint qualifying artwork as NFT
- `transfer-artwork(artwork-id, recipient)` - Transfer NFT ownership
- `set-gallery-fee(new-fee)` - Update gallery fee (owner only)

### Read-Only Functions

- `get-artwork(artwork-id)` - Get artwork details
- `get-artwork-owner(artwork-id)` - Get NFT owner
- `has-user-voted(artwork-id, user)` - Check if user voted
- `get-user-submission-count(user)` - Get user's submission count
- `is-voting-active(artwork-id)` - Check if voting is still open
- `can-mint-artwork(artwork-id)` - Check if artwork can be minted
- `get-gallery-stats()` - Get platform statistics

## 🛠️ Usage Examples

### Submit an Artwork
```clarity
(contract-call? .Curata submit-artwork 
  "Sunset Dreams" 
  "A beautiful digital sunset painting" 
  "https://example.com/sunset.jpg")
```

### Vote for an Artwork
```clarity
(contract-call? .Curata vote-artwork u1)
```

### Mint Qualifying Artwork
```clarity
(contract-call? .Curata mint-artwork u1)
```

### Check Artwork Details
```clarity
(contract-call? .Curata get-artwork u1)
```

## ⚙️ Configuration

- **Gallery Fee**: 1 STX (prevents spam)
- **Voting Period**: 1008 blocks (~1 week)
- **Minimum Votes**: 10 votes required for minting
- **Max Title Length**: 64 characters
- **Max Description Length**: 256 characters

## 🔒 Security Features

- One vote per user per artwork
- Time-limited voting periods
- Spam prevention through gallery fees
- Owner-only administrative functions
- Comprehensive error handling

## 🎯 Error Codes

- `u100` - Not authorized
- `u101` - Artwork not found
- `u102` - Already voted
- `u103` - Voting period ended
- `u104` - Insufficient votes for minting
- `u105` - Artwork already minted
- `u106` - Not contract owner

## 🚀 Getting Started

1. Deploy the contract to Stacks blockchain
2. Artists submit their work with gallery fee
3. Community votes on submissions
4. Qualifying artworks automatically become mintable NFTs
5. Artists receive their NFTs and can trade them

Built with ❤️ on Stacks blockchain using Clarity smart contracts.