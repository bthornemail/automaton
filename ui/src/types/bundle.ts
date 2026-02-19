export type Sha256 = `sha256:${string}`;

export interface VerifiedFile {
  name: string;
  path: string;
  sha256: Sha256;
}

export interface LaneVerify {
  schema_version: number;
  kind: string;
  lane_id: string;
  pass: boolean;
  attached: boolean;
  verified: boolean;
  require: boolean;
  issues?: string[];
  failures?: string[];
  inputs?: {
    check?: { path: string; sha256: Sha256 } | null;
  };
  outputs?: {
    verified_count?: number;
    files?: VerifiedFile[];
  };
  run_id?: Sha256 | string;
}

export interface BundleVerify {
  schema_version: number;
  kind: 'bundle.verify' | string;
  pass: boolean;
  generated_at?: string;
  bundle_dir?: string;
  policy?: {
    require_waveform_render?: boolean;
    require_narrative?: boolean;
    require_dashboard?: boolean;
    require_graph?: boolean;
    require_scene?: boolean;
    require_mesh?: boolean;
    require_model?: boolean;
    [k: string]: unknown;
  };
  lanes?: {
    waveform_render?: LaneVerify;
    narrative?: LaneVerify;
    dashboard?: LaneVerify;
    graph?: LaneVerify;
    scene?: LaneVerify;
    mesh?: LaneVerify;
    model?: LaneVerify;
    [k: string]: any;
  };
  failures?: string[];
  run_id?: Sha256 | string;
}

export interface NarrativeTimelineNode {
  schema_version: number;
  kind: 'narrative.node' | string;
  lane: 'narrative' | string;
  run_id?: Sha256 | string;
  seq: number;
  node_id: string;
  series_path: string;
  source_line?: number;
  event: string;
  text?: string;
  tags?: string[];
}

export interface NarrativeSceneEntity {
  id: string;
  kind?: string;
  label?: string;
  meta?: Record<string, unknown> & { event?: string; series_path?: string; source_line?: number; spawn?: boolean };
  position?: { x?: number; y?: number; z?: number };
}

export interface NarrativeScenePatch {
  schema_version: number;
  kind: 'narrative.scene.patch' | string;
  lane_id: 'narrative' | string;
  run_id?: Sha256 | string;
  entities: NarrativeSceneEntity[];
  layout?: unknown;
  generated_at?: string;
}
