export const AAVE_RESERVES_TEMPLATE = [
  { symbol: 'WETH', name: 'Wrapped Ether Reserve', liq: '0.03', borrow: '0.045', chain: 'eth-v3', tags: ['collateral', 'eth', 'defi'] },
  { symbol: 'USDC', name: 'USD Coin Reserve', liq: '0.055', borrow: '0.07', chain: 'eth-v3', tags: ['stablecoin', 'collateral', 'defi'] },
  { symbol: 'WBTC', name: 'Wrapped Bitcoin Reserve', liq: '0.02', borrow: '0.035', chain: 'eth-v3', tags: ['collateral', 'btc', 'defi'] },
  { symbol: 'DAI', name: 'DAI Stablecoin Reserve', liq: '0.048', borrow: '0.065', chain: 'eth-v3', tags: ['stablecoin', 'collateral', 'defi'] },
  { symbol: 'AAVE', name: 'AAVE Governance Token', liq: '0.0', borrow: '0.0', chain: 'eth-v3', tags: ['governance', 'collateral', 'defi'] },
  { symbol: 'LINK', name: 'Chainlink Reserve', liq: '0.025', borrow: '0.04', chain: 'eth-v3', tags: ['oracle', 'collateral', 'defi'] },
  { symbol: 'MATIC', name: 'Polygon Reserve', liq: '0.03', borrow: '0.05', chain: 'polygon-v3', tags: ['l2', 'collateral', 'defi'] },
  { symbol: 'OP', name: 'Optimism Reserve', liq: '0.0', borrow: '0.0', chain: 'optimism-v3', tags: ['l2', 'governance', 'defi'] },
  { symbol: 'ARB', name: 'Arbitrum Reserve', liq: '0.0', borrow: '0.0', chain: 'arbitrum-v3', tags: ['l2', 'governance', 'defi'] },
  { symbol: 'GHO', name: 'GHO Stablecoin Reserve', liq: '0.05', borrow: '0.06', chain: 'eth-v3', tags: ['stablecoin', 'native', 'defi'] },
] as const;

export const AAVE_PROPOSALS_TEMPLATE = [
  { id: 'p-001', title: 'AIP-1: Add wstETH as Collateral', status: 'executed', votes_for: '802400', votes_against: '12000', tags: ['collateral', 'staking', 'eth'] },
  { id: 'p-002', title: 'AIP-2: Raise USDC Supply Cap to 1.5B', status: 'executed', votes_for: '650000', votes_against: '48000', tags: ['supply-cap', 'stablecoin'] },
  { id: 'p-003', title: 'AIP-3: GHO Interest Rate Update', status: 'active', votes_for: '320000', votes_against: '15000', tags: ['rates', 'gho', 'stablecoin'] },
  { id: 'p-004', title: 'AIP-4: Enable Isolation Mode for cbETH', status: 'pending', votes_for: '0', votes_against: '0', tags: ['isolation', 'eth', 'collateral'] },
  { id: 'p-005', title: 'AIP-5: Cross-Chain Governance Update', status: 'executed', votes_for: '714000', votes_against: '9000', tags: ['governance', 'cross-chain'] },
] as const;

