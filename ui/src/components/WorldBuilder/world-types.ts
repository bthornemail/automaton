export type WorldCategory =
  | 'nation'
  | 'faction'
  | 'governance'
  | 'law'
  | 'treaty'
  | 'citizen'
  | 'institution'
  | 'culture'
  | 'religion'
  | 'media'
  | 'market'
  | 'treasury'
  | 'trade'
  | 'resource'
  | 'corporation'
  | 'reserve'
  | 'protocol'
  | 'proposal'
  | 'vault'
  | 'liquidation'
  | 'territory'
  | 'network'
  | 'technology'
  | 'military';

export type WorldEntity = {
  id: string;
  cat: WorldCategory;
  name: string;
  desc: string;
  tags: string[];
  source: 'seed' | 'custom' | 'aave-subgraph' | 'aave-governance-subgraph';

  symbol?: string;
  liquidityRate?: string;
  borrowRate?: string;
  chain?: string;
  status?: string;
  votes_for?: string;
  votes_against?: string;
  aave_proposal_id?: string;
};

export type WorldLink = {
  id: string;
  fromId: string;
  toId: string;
  type: string;
  notes?: string;
};

