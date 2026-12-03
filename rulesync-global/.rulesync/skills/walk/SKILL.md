---
name: walk
description: >-
  Walks through a function or method phase by phase with focused, annotated code
  slices, causal explanations, and verified failure boundaries. Use when asked
  "$walk", "walk through this code", "detailed walkthrough", or "step by step
  walkthrough".
targets:
  - '*'
---

# Function Walkthrough

Walk a reader through how a function actually works from start to finish, pairing focused slices of its real implementation with the invariants and failure behavior each slice enforces. Ground every statement in the source code and its callers.

## Investigation

1. **Read the complete implementation:** Inspect the target function and any helpers that own state transitions.
2. **Inspect callers:** Trace callers across the workspace to confirm what contracts downstream code relies on.
3. **Group by meaningful phases:** Divide the body into 2–5 logical phases where ownership, validation, or state transitions actually shift—never split trivial variable declarations into their own sections.

## How to Structure the Walkthrough

Write in active voice with natural articles for type names (`the WriteAheadLog`, `a Checkpoint`), state operating constraints positively (contrasting a simpler approach only when it is genuinely tempting), use unnumbered domain-named headings, and omit meta signposting or `### Conclusion` recaps.

- **Opening summary:** Name the target function directly as the active subject (never `"This function..."`). State the problem it solves, the overall sequence of stages in plain words, and the contract callers rely on. When a function coordinates three or more interacting components or locks, a concise Mermaid `sequenceDiagram` (without `accTitle` or `accDescr`) may accompany the summary.
- **Phase sections (unnumbered, domain-named headings):** Name each `###` heading after the point of that phase—for example, `### Copying Live Records to a Temporary File` or `### Atomically Replacing the Active Log`—never numbered buckets like `### 1. Preflight Validation`. For each phase:
  - Open with a short paragraph stating what state this phase reads, stages, or mutates without re-arguing high-level motives already established in the opening.
  - Copy the relevant contiguous source lines verbatim, including indentation. Explain invariants, ordering constraints, and failure paths in the surrounding prose.
  - In Forge chat, use a linked fence for each source slice, such as `` ```rust src/lib.rs#L42-L48 ``. Verify the workspace-relative path and both inclusive, one-based source lines. Forge supplies declaration context and maps the cursor to the source character. Use a plain language fence when the range is unknown or the chat does not support linked fences.
  - Close with what the phase guarantees for the next stage or for callers when it succeeds or fails.
- **Failure and recovery boundary:** End with a concrete domain-named section (for example, `### Crashes Before and After the Rename`) grounded strictly in the code's real `?` returns, mutations, and cleanup paths. State honestly if a mid-function failure can leave side effects behind.

## Examples

The linked fences below use illustrative paths and line numbers. Use the actual source locations in a walkthrough.

### `WriteAheadLog::compact`

`WriteAheadLog::compact` reclaims disk space by copying live records into a temporary file before replacing the active log, so recovery sees either the complete pre-compaction log or the complete compacted file. Rewriting the log in place could corrupt persisted state if power drops halfway through stripping obsolete entries.

#### Copying Live Records to a Temporary File

`compact` opens a sibling temporary file beside the active log and streams only records newer than the latest durable checkpoint into it. Because the live log path stays untouched during the copy, concurrent readers and crash recovery continue seeing the original file if anything fails here.

```rust src/storage/write_ahead_log.rs#L84-L90
let temp_path = self.dir.join("wal.compact.tmp");
let mut temp = File::create(&temp_path)?;

for record in self.read_since(checkpoint)? {
  record.encode_into(&mut temp)?;
}
temp.sync_all()?;
```

Once `sync_all` returns, every surviving record is durable on disk inside `wal.compact.tmp`.

#### Atomically Replacing the Active Log

With the temporary file flushed, `compact` renames it over the active log path and syncs the parent directory so the directory entry survives power loss.

```rust src/storage/write_ahead_log.rs#L95-L97
let live_path = self.dir.join("wal.log");
fs::rename(&temp_path, &live_path)?;
self.sync_dir()?;
```

After `rename`, any new reader opening `wal.log` observes only the compacted snapshot.

#### Crashes Before and After the Rename

Any I/O error or crash before `fs::rename` leaves `wal.log` untouched. Startup deletes any leftover `wal.compact.tmp` before replaying records. If power fails between `fs::rename` and `sync_dir`, the file contents remain valid, though the filesystem may revert the directory entry back to the pre-compaction `wal.log`.

### `UploadRing::stage`

`UploadRing::stage` copies CPU data into a fixed-size staging buffer for the next GPU upload. Wrapping an allocation across the end of the ring would split one slice into two non-contiguous regions, so `stage` advances to offset zero whenever the tail cannot fit the request.

#### Checking Alignment and Tail Space

`stage` rounds the write cursor up to the required alignment and checks whether the remaining tail fits the payload. If not, it wraps the cursor to zero so the copy stays contiguous.

```rust src/upload_ring.rs#L61-L66
let aligned = align_up(self.write_cursor, alignment);
let start = if aligned + data.len() <= self.capacity {
  aligned
} else {
  0
};
```

If `start + data.len()` would cross `self.read_cursor`, the GPU has not finished reading that region yet and `stage` returns `RingFull` without copying.

#### Copying Bytes and Advancing the Cursor

Once the range is free, `stage` copies the slice into the mapped buffer and moves `write_cursor` past the new region.

```rust src/upload_ring.rs#L75-L77
self.mapped[start..start + data.len()].copy_from_slice(data);
self.write_cursor = start + data.len();
Ok(BufferSlice { offset: start, len: data.len() })
```

Callers receive an aligned `BufferSlice` ready for a GPU copy command.

#### Buffer Full and Oversized Requests

Requests larger than `self.capacity` or arrivals that collide with `read_cursor` return `RingFull` before modifying `self.mapped` or `self.write_cursor`. Callers must flush pending GPU work or wait for the frame fence to advance `read_cursor` before retrying.
