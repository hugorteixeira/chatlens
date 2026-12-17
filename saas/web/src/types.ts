export type Page<T> = { items: T[]; next_cursor?: string | null };
export type User = {
  id: string;
  name: string;
  email: string;
  email_verified: boolean;
  platform_admin: boolean;
};
export type Workspace = {
  id: string;
  name: string;
  purpose: string;
  role: "owner" | "member" | "viewer";
  timezone: string;
};
export type Me = { user: User; workspaces: Workspace[]; admin_access: boolean };
export type Profile = {
  id: string;
  name: string;
  kind: string;
  service: string;
  model: string;
  enabled: boolean;
  available: boolean;
  reason: string;
  credits_per_unit: number;
  context_chars: number;
};
export type Capabilities = {
  provider_mode: string;
  runtime_ready: boolean;
  models: Profile[];
  upload_limit_bytes: number;
  billing: { enabled: boolean; reason: string };
};
export type Snapshot = {
  id: string;
  conversation_id: string;
  import_id: string;
  parent_id: string | null;
  summary: { message_count: number; participants: string[] };
  pseudonymized: boolean;
  created_at: string;
};
export type Conversation = {
  id: string;
  title: string;
  purpose: string;
  contact_id: string | null;
  contact: ContactSummary | null;
  created_at: string;
  import_count: number;
  snapshot_count: number;
  latest_snapshot: Snapshot | null;
  snapshots?: Snapshot[];
};
export type Job = {
  id: string;
  kind: string;
  state: string;
  created_at: string;
  finished_at: string | null;
  attempt: number;
  progress: {
    stage?: string;
    completed?: number;
    total?: number;
    confirmed_credits?: number;
  };
  result: {
    conversation_id?: string;
    snapshot_id?: string;
    analysis_id?: string;
    runtime_id?: string;
  };
  error: { code?: string; message?: string };
  workspace_id?: string;
};
export type Version = {
  id: string;
  number: number;
  body: string;
  created_at: string;
};
export type Prompt = {
  id: string;
  name: string;
  category: string;
  kind: string;
  archived: boolean;
  versions: Version[];
};
export type Quote = {
  id: string;
  kind: string;
  max_credits: number;
  units: number;
  expires_at: string;
  notice: string;
  contact_context?: ContactSummary | null;
  steps: {
    action: string;
    period_key?: string;
    part?: number;
    credits: number;
  }[];
};
export type ContactSummary = {
  id: string;
  name: string;
  kind: string;
  notes: string;
};
export type ContactConversation = {
  id: string;
  title: string;
  purpose: string;
  created_at: string;
};
export type Contact = ContactSummary & {
  conversation_count: number;
  conversations: ContactConversation[];
};
export type Message = {
  id: string;
  ordinal: number;
  timestamp: string | null;
  sender: string;
  text: string;
  enriched: string;
  media: { filename: string; kind: string; status: string }[];
  attachments: {
    id: string;
    filename: string;
    kind: string;
    status: string;
    versions: unknown[];
    duration_seconds: number | null;
  }[];
};
export type Analysis = {
  id: string;
  snapshot_id: string;
  conversation_id: string;
  conversation_title: string;
  contact: ContactSummary | null;
  used_contact_context: boolean;
  contact_context?: ContactSummary | null;
  prompt_name: string;
  prompt_version: number;
  model: string;
  period: string;
  created_at: string;
  parts: number;
  fixture: boolean;
  partial: boolean;
  job_state: string;
  prompt?: string;
  results?: {
    period_key: string;
    part: number;
    text: string;
    citations: number[];
    invalid_citations: number[];
    evidence_warning: boolean;
    coverage: string;
    synthesis: boolean;
    final_synthesis: boolean;
  }[];
};
export type Plan = {
  id: string;
  name: string;
  credits: number;
  price_minor: number;
  currency: string;
  available?: boolean;
  stripe_price?: string;
};
export type Billing = {
  available_credits: number;
  reserved_credits: number;
  subscription_status: string;
  plan: string;
  billing_enabled: boolean;
  test_mode: boolean | null;
  plans: Plan[];
};
export type Usage = {
  id: string;
  kind: string;
  available_delta: number;
  reserved_delta: number;
  details: { charged_credits?: number };
  created_at: string;
  job_id: string | null;
};
export type Timeline = {
  days: { date: string; messages: number }[];
  participants: { name: string; messages: number }[];
  measurement: string;
  timezone: string;
};
export type Uploaded = {
  id: string;
  filename: string;
  size: number;
  candidates: { path: string; lines_detected: number; bytes: number }[];
  duplicate: boolean;
};
export type ImportItem = {
  id: string;
  conversation_id: string;
  filename: string;
  created_at: string;
  duplicate_of: string | null;
  job: Job | null;
};
