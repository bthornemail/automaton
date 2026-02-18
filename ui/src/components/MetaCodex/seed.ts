import type { FieldDef, TemplateDef, TemplateKind } from './meta-types';

function iso0() {
  return '1970-01-01T00:00:00Z';
}

function mkField(id: string, key: string, type: FieldDef['type'], required: boolean, def: string, desc: string, enum_values?: string): FieldDef {
  return { id, key, type, required, default: def, desc, enum_values };
}

function mkTemplate(id: string, name: string, kind: TemplateKind, fields: FieldDef[], inherits: string[] = []): TemplateDef {
  return {
    id,
    name,
    kind,
    fields,
    inherits,
    embeds: [],
    patches: [],
    compiled: true,
    resolved_fields: [],
    sha256: null,
    source: 'seed',
    created_at: iso0(),
  };
}

export const SEED_TEMPLATES: TemplateDef[] = (() => {
  const base = mkTemplate('BASE', 'meta.base', 'template.meta', [
    mkField('bf1', 'schema_version', 'number', true, '1', 'Schema version integer'),
    mkField('bf2', 'kind', 'string', true, '', 'Record kind identifier'),
    mkField('bf3', 'lane', 'string', false, '', 'Processing lane'),
    mkField('bf4', 'seq', 'number', true, '', 'Monotonic sequence number'),
    mkField('bf5', 'event', 'string', true, '', 'Event name'),
    mkField('bf6', 'run_id', 'sha256', false, '', 'Run identifier hash'),
    mkField('bf7', 'generated_at', 'timestamp', false, iso0(), 'ISO timestamp'),
  ]);

  const payload = mkTemplate('PAYLOAD', 'meta.payload', 'template.core', [
    mkField('pf1', 'payload', 'object', true, '{}', 'Payload object'),
    mkField('pf2', 'sha256', 'sha256', false, '', 'Content digest'),
  ]);

  const ndEvent = mkTemplate('NDEVENT', 'ndjson.event', 'template.derived', [mkField('nf1', 'version', 'string', false, '1.0', 'Protocol version')], ['BASE', 'PAYLOAD']);

  const entity = mkTemplate('ENTITY', 'entity.base', 'template.core', [
    mkField('ef1', 'entity_id', 'string', true, '', 'Unique entity identifier'),
    mkField('ef2', 'name', 'string', true, '', 'Display name'),
    mkField('ef3', 'cat', 'enum', true, '', 'Category', 'nation,faction,market,protocol,citizen'),
    mkField('ef4', 'desc', 'string', false, '', 'Description'),
    mkField('ef5', 'tags', 'array', false, '[]', 'Tag list'),
    mkField('ef6', 'source', 'string', false, 'user', 'Data source'),
  ]);

  const aaveRes = mkTemplate('AAVERES', 'aave.reserve', 'template.derived', [
    mkField('ar1', 'symbol', 'string', true, '', 'Token symbol'),
    mkField('ar2', 'liquidityRate', 'number', false, '0', 'APR in RAY units'),
    mkField('ar3', 'borrowRate', 'number', false, '0', 'Variable borrow rate RAY'),
    mkField('ar4', 'chain', 'string', true, 'eth-v3', 'Network identifier'),
    mkField('ar5', 'totalLiquidity', 'number', false, '0', 'Total liquidity snapshot'),
    mkField('ar6', 'usageAsCollateral', 'boolean', false, 'true', 'Can be used as collateral'),
    mkField('ar7', 'liquidationThreshold', 'number', false, '0.82', 'LTV liquidation threshold'),
  ], ['ENTITY']);

  const aaveProp = mkTemplate('AAVEPROP', 'aave.proposal', 'template.derived', [
    mkField('ap1', 'proposal_id', 'string', true, '', 'On-chain proposal ID'),
    mkField('ap2', 'status', 'enum', true, 'pending', 'Proposal status', 'pending,active,executed,cancelled,failed'),
    mkField('ap3', 'votes_for', 'number', false, '0', 'Votes in favour'),
    mkField('ap4', 'votes_against', 'number', false, '0', 'Votes against'),
    mkField('ap5', 'ipfs_hash', 'sha256', false, '', 'IPFS content hash of AIP'),
    mkField('ap6', 'executor', 'string', false, '', 'Executor contract address'),
  ], ['ENTITY']);

  const narr = mkTemplate('NARR', 'narrative.node', 'template.derived', [
    mkField('nn1', 'node_id', 'string', true, '', 'Canonical node ID'),
    mkField('nn2', 'series_path', 'string', true, '', 'Source canon file'),
    mkField('nn3', 'source_line', 'number', true, '', 'Line number in source'),
    mkField('nn4', 'text', 'string', false, '', 'Node text content (max 240 chars)'),
    mkField('nn5', 'tags', 'array', false, '[]', 'Semantic tags'),
  ], ['NDEVENT']);

  const avPart = mkTemplate('AVPART', 'avatar.part', 'template.derived', [
    mkField('av1', 'part_id', 'string', true, '', 'Part identifier'),
    mkField('av2', 'category', 'enum', true, 'head', 'Part category', 'head,eyes,mouth,body,aura,markings,accessories,background'),
    mkField('av3', 'palette', 'string', false, 'gold', 'Active palette name'),
    mkField('av4', 'z_index', 'number', false, '10', 'Layer z-order'),
    mkField('av5', 'svg_source', 'string', false, 'inline', 'SVG source type'),
  ], ['NDEVENT']);

  const meshNode = mkTemplate('MESHNODE', 'mesh.node', 'template.derived', [
    mkField('mn1', 'node_id', 'string', true, '', 'Canvas node id'),
    mkField('mn2', 'shape_id', 'string', true, '', 'Shape library id'),
    mkField('mn3', 'x', 'number', true, '0', 'Canvas X position'),
    mkField('mn4', 'y', 'number', true, '0', 'Canvas Y position'),
    mkField('mn5', 'label', 'string', false, '', 'Node label'),
    mkField('mn6', 'cat', 'enum', false, 'platonic', 'Shape category', 'platonic,archimedean,catalan,stellations,topological,graph'),
  ], ['NDEVENT']);

  const world = mkTemplate('WORLD', 'world.compose', 'template.composed', [
    mkField('wc1', 'world_name', 'string', true, '', 'World name'),
    mkField('wc2', 'era', 'string', false, '', 'Historical era / epoch'),
    mkField('wc3', 'entity_count', 'number', false, '0', 'Number of entities'),
    mkField('wc4', 'link_count', 'number', false, '0', 'Number of relations'),
    mkField('wc5', 'aave_subgraph_ref', 'url', false, 'https://github.com/aave/protocol-subgraphs', 'Aave subgraph reference'),
  ], ['NDEVENT']);
  world.embeds = [{ template_id: 'ENTITY', key: 'entities', cardinality: 'array' }];

  const metaMeta = mkTemplate('METAMETA', 'template.meta', 'template.meta', [
    mkField('mm1', 'template_id', 'string', true, '', 'Template identifier'),
    mkField('mm2', 'name', 'string', true, '', 'Template name'),
    mkField(
      'mm3',
      'kind',
      'enum',
      true,
      'template.core',
      'Template kind',
      'template.core,template.derived,template.composed,template.instance,template.patch,template.meta',
    ),
    mkField('mm4', 'fields', 'array', true, '[]', 'Field definitions'),
    mkField('mm5', 'inherits', 'array', false, '[]', 'Parent template ids'),
    mkField('mm6', 'embeds', 'array', false, '[]', 'Embedded template refs'),
    mkField('mm7', 'patches', 'array', false, '[]', 'Patch records'),
    mkField('mm8', 'compiled', 'boolean', false, 'false', 'Whether compiled'),
    mkField('mm9', 'sha256', 'sha256', false, '', 'Template content digest'),
    mkField('mm10', 'source', 'string', false, 'user', 'Origin of template'),
  ]);

  const dash = mkTemplate('DASH', 'dashboard.render', 'template.derived', [
    mkField('dr1', 'out_dir', 'string', true, '', 'Output directory path'),
    mkField('dr2', 'floorplan', 'string', false, 'world.floorplan.svg', 'SVG floorplan file'),
    mkField('dr3', 'entities', 'number', false, '0', 'Entity count rendered'),
    mkField('dr4', 'max_markers', 'number', false, '2000', 'Marker cap'),
  ], ['NDEVENT']);

  return [base, payload, ndEvent, entity, aaveRes, aaveProp, narr, avPart, meshNode, world, metaMeta, dash];
})();

