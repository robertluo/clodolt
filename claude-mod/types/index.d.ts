/** The change a session works in. */
export type SessionChange = {
  /** The project it is a change of. */
  project: string
  /** Its full change id. */
  id: string
  description: string
  /** Made by this session at its start: abandoned at its end if still empty. */
  isMade: boolean
}

/** The change a subagent isolated by the mod works in, by the name it was
 * isolated under. */
export type AgentChange = {
  project: string
  /** Its full change id. */
  id: string
  /** The change it was made on. */
  parent: string
  /** The agent it was made for. */
  agentId?: string
  /** Whether the agent was told which change is its own. */
  isTold: boolean
}

/** A file a change changed, as the pane shows it. */
export type PaneFile = {
  path: string
  status: 'added' | 'removed' | 'changed'
  added: number
  removed: number
  isBinary: boolean
  /** Unified hunks, cut to the pane's measure. */
  patch?: string
}

/** A conflict a change records. */
export type PaneConflict = {
  id: string
  kind: string
  /** What it is about, in words. */
  subject: string
  ours: string
  theirs: string
}

/** The run of a change's tests kept for its commit. */
export type PaneCounts = {
  passed: number
  failed: number
  /** Those not run yet for this code. */
  unknown: number
}

export type PaneTests = PaneCounts & {
  isRunning: boolean
  /** Absent while none failed and some are not run yet for this code. */
  isPassed?: boolean
  /** Counted on each, when they run on several platforms; else empty. */
  platforms: (PaneCounts & { name: string })[]
  /** The names of those that failed. */
  failures: string[]
}

/** A change the pane shows: the session's, or an agent's. */
export type PaneChange = {
  id: string
  /** `session`, or the name the agent was isolated under. */
  name: string
  description: string
  parent: string
  isImmutable: boolean
  isConflicted: boolean
  files: PaneFile[]
  conflicts: PaneConflict[]
  /** Uses written for what the used was before it changed elsewhere, in words. */
  stale: string[]
  /** What it adds that a decision of the project is against, in words. */
  against: string[]
  tests?: PaneTests
  /** It is no longer there (abandoned elsewhere). */
  isGone?: boolean
}

export type PaneOp = { id: string; kind: string; description: string; time: string }

/** What the pane draws, as the last refresh found it. */
export type PaneView = {
  project: string
  /** When it was read, ms since the epoch. */
  at: number
  changes: PaneChange[]
  ops: PaneOp[]
  /** Why there is nothing to show. */
  error?: string
}

/** What the person picked in the pane, and the outcome of their last press. */
export type PaneSelection = { change?: string; file?: string; message?: string }

declare module 'claude-code' {
  interface PluginState {
    clodolt: {
      change: Shaped<SessionChange | null>
      agents: Shaped<{ [name: string]: AgentChange }>
      view: Shaped<PaneView | null>
      selection: Shaped<PaneSelection>
      /** Whether the person keeps the pane open: false once they close it. */
      paneShown: Shaped<boolean>
    }
  }
}
