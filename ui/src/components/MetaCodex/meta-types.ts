export type FieldType =
  | 'string'
  | 'number'
  | 'boolean'
  | 'enum'
  | 'array'
  | 'object'
  | 'ref'
  | 'template'
  | 'sha256'
  | 'timestamp'
  | 'url'
  | 'ndjson';

export type TemplateKind =
  | 'template.core'
  | 'template.derived'
  | 'template.composed'
  | 'template.instance'
  | 'template.patch'
  | 'template.meta'
  | 'world.entity'
  | 'avatar.part'
  | 'mesh.node'
  | 'narrative.node'
  | 'canon.entry'
  | 'custom';

export type FieldDef = {
  id: string;
  key: string;
  type: FieldType;
  required: boolean;
  default: string;
  desc: string;
  enum_values?: string;
};

export type EmbedDef = {
  template_id: string;
  key: string;
  cardinality: 'single' | 'array' | 'optional';
};

export type PatchDef = {
  target_id: string;
  key: string;
  value: string;
  reason: string;
  sha256?: string;
};

export type ResolvedField = FieldDef & {
  source: string;
  embed?: boolean;
};

export type TemplateDef = {
  id: string;
  name: string;
  kind: TemplateKind;
  fields: FieldDef[];
  inherits: string[];
  embeds: EmbedDef[];
  patches: PatchDef[];
  compiled: boolean;
  resolved_fields: ResolvedField[];
  sha256: string | null;
  source: 'seed' | 'user';
  created_at: string;
};

