import { describe, it, expect, beforeEach } from 'vitest';

// Mock contract interface for testing
class GameAssetMarketplace {
  constructor() {
    this.tokens = new Map();
    this.listings = new Map();
    this.balances = new Map();
    this.approvals = new Map();
    this.lastTokenId = 0;
    this.marketplaceFee = 250; // 2.5%
    this.contractOwner = 'contract-owner';
  }

  mint(recipient, title, description, assetType, metadataUri, royaltyPercentage) {
    if (royaltyPercentage > 1000) throw new Error('err-invalid-price');
    
    const tokenId = ++this.lastTokenId;
    this.tokens.set(tokenId, {
      owner: recipient,
      title,
      description,
      assetType,
      metadataUri,
      royaltyPercentage,
      creator: 'tx-sender',
      mintedAt: Date.now()
    });
    
    this.balances.set(recipient, (this.balances.get(recipient) || 0) + 1);
    return { ok: tokenId };
  }

  getTokenInfo(tokenId) {
    return this.tokens.get(tokenId) || null;
  }

  getOwner(tokenId) {
    const token = this.tokens.get(tokenId);
    return token ? { ok: token.owner } : { error: 'err-token-not-found' };
  }

  listForSale(tokenId, price, seller) {
    const token = this.tokens.get(tokenId);
    if (!token) throw new Error('err-token-not-found');
    if (token.owner !== seller) throw new Error('err-not-token-owner');
    if (price <= 0) throw new Error('err-invalid-price');

    this.listings.set(tokenId, {
      seller,
      price,
      listedAt: Date.now(),
      active: true
    });
    return { ok: true };
  }

  getListing(tokenId) {
    return this.listings.get(tokenId) || null;
  }

  buy(tokenId, payment, buyer) {
    const listing = this.listings.get(tokenId);
    const token = this.tokens.get(tokenId);
    
    if (!listing) throw new Error('err-listing-not-found');
    if (!listing.active) throw new Error('err-token-not-for-sale');
    if (payment < listing.price) throw new Error('err-insufficient-payment');
    if (buyer === listing.seller) throw new Error('err-self-transfer');

    // Transfer token
    token.owner = buyer;
    this.tokens.set(tokenId, token);
    
    // Update balances
    this.balances.set(listing.seller, this.balances.get(listing.seller) - 1);
    this.balances.set(buyer, (this.balances.get(buyer) || 0) + 1);
    
    // Deactivate listing
    listing.active = false;
    this.listings.set(tokenId, listing);

    return { ok: true };
  }

  getBalanceOf(owner) {
    return { ok: this.balances.get(owner) || 0 };
  }
}

describe('Gaming Asset IP Marketplace', () => {
  let marketplace;
  const alice = 'alice';
  const bob = 'bob';
  const creator = 'creator';

  beforeEach(() => {
    marketplace = new GameAssetMarketplace();
  });

  describe('Minting', () => {
    it('should mint a new gaming asset NFT', () => {
      const result = marketplace.mint(
        alice, 
        'Epic Sword', 
        'A legendary weapon', 
        'weapon',
        'https://example.com/metadata/1', 
        500
      );

      expect(result.ok).toBe(1);
      
      const tokenInfo = marketplace.getTokenInfo(1);
      expect(tokenInfo.owner).toBe(alice);
      expect(tokenInfo.title).toBe('Epic Sword');
      expect(tokenInfo.assetType).toBe('weapon');
      expect(tokenInfo.royaltyPercentage).toBe(500);
    });

    it('should reject minting with invalid royalty percentage', () => {
      expect(() => {
        marketplace.mint(alice, 'Item', 'Description', 'weapon', 'uri', 1500);
      }).toThrow('err-invalid-price');
    });

    it('should update user balance after minting', () => {
      marketplace.mint(alice, 'Sword', 'Description', 'weapon', 'uri', 300);
      marketplace.mint(alice, 'Shield', 'Description', 'armor', 'uri', 200);

      const balance = marketplace.getBalanceOf(alice);
      expect(balance.ok).toBe(2);
    });
  });

  describe('Marketplace Operations', () => {
    beforeEach(() => {
      marketplace.mint(alice, 'Magic Staff', 'Powerful staff', 'weapon', 'uri', 400);
    });

    it('should list token for sale', () => {
      const result = marketplace.listForSale(1, 1000, alice);
      expect(result.ok).toBe(true);

      const listing = marketplace.getListing(1);
      expect(listing.seller).toBe(alice);
      expect(listing.price).toBe(1000);
      expect(listing.active).toBe(true);
    });

    it('should not allow non-owner to list token', () => {
      expect(() => {
        marketplace.listForSale(1, 1000, bob);
      }).toThrow('err-not-token-owner');
    });

    it('should not allow listing with zero price', () => {
      expect(() => {
        marketplace.listForSale(1, 0, alice);
      }).toThrow('err-invalid-price');
    });

    it('should allow buying listed token', () => {
      marketplace.listForSale(1, 1000, alice);
      
      const result = marketplace.buy(1, 1000, bob);
      expect(result.ok).toBe(true);

      const owner = marketplace.getOwner(1);
      expect(owner.ok).toBe(bob);

      const listing = marketplace.getListing(1);
      expect(listing.active).toBe(false);
    });

    it('should reject insufficient payment', () => {
      marketplace.listForSale(1, 1000, alice);

      expect(() => {
        marketplace.buy(1, 500, bob);
      }).toThrow('err-insufficient-payment');
    });

    it('should prevent self-purchase', () => {
      marketplace.listForSale(1, 1000, alice);

      expect(() => {
        marketplace.buy(1, 1000, alice);
      }).toThrow('err-self-transfer');
    });

    it('should update balances after purchase', () => {
      marketplace.listForSale(1, 1000, alice);
      marketplace.buy(1, 1000, bob);

      const aliceBalance = marketplace.getBalanceOf(alice);
      const bobBalance = marketplace.getBalanceOf(bob);

      expect(aliceBalance.ok).toBe(0);
      expect(bobBalance.ok).toBe(1);
    });
  });

  describe('Token Information', () => {
    it('should return correct token owner', () => {
      marketplace.mint(creator, 'Dragon', 'Fire dragon', 'character', 'uri', 600);
      
      const owner = marketplace.getOwner(1);
      expect(owner.ok).toBe(creator);
    });

    it('should return error for non-existent token', () => {
      const owner = marketplace.getOwner(999);
      expect(owner.error).toBe('err-token-not-found');
    });

    it('should return null for non-existent listing', () => {
      const listing = marketplace.getListing(999);
      expect(listing).toBeNull();
    });
  });
});