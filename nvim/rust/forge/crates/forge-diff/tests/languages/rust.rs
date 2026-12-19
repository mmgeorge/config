use forge_diff::comparison::{Diff, Location, Relationship, Span};
use forge_diff::source::{DocumentId, PairId};
use forge_diff::test_support::{ComparisonFixture, fixture, standalone};
use forge_syntax::source::SourceSide;

async fn compare(case: &str) -> (ComparisonFixture, Diff) {
    let input = fixture(case);
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    (input, diff)
}

/// Check which lines participate in raw edits even when a move spans several hunks.
fn assert_changed(diff: &Diff, input: &ComparisonFixture, old: &[&str], new: &[&str], stable: &[&str]) {
    let hunks = diff.document(PairId(0)).unwrap().hunks();
    for (source, changed, before) in [(&input.before, old, true), (&input.after, new, false)] {
        for &needle in changed.iter().chain(stable) {
            let mut positions = source.match_indices(needle).peekable();
            assert!(positions.peek().is_some(), "missing {needle}");
            for (start, _) in positions {
                let included = hunks.iter().any(|hunk| {
                    let bytes = if before { &hunk.old_bytes } else { &hunk.new_bytes };
                    bytes.contains(&start)
                });
                assert_eq!(included, changed.contains(&needle), "old={before} {needle} at {start}");
            }
        }
    }
}

#[tokio::test]
async fn ambiguous_helpers() {
    let (input, diff) = compare("rust/ambiguous_helpers").await;
    assert_changed(&diff, &input, &["let rounded", "rounded + 20"],
        &["cents + 20", "fn round_cash", "fn round_credit"], &["fn quote"]);
    assert!(!diff.relationships().iter().any(|link| matches!(link,
        Relationship::Extraction(..) | Relationship::Move(..))));
}

#[tokio::test]
async fn serde_alias() {
    let (input, diff) = compare("rust/serde_alias").await;
    let [Span::Retained(_, _), Span::Added(alias), Span::Retained(_, _)] = diff.spans()
        else { panic!("expected only the deserialization alias: {:?}", diff.spans()) };
    assert_eq!(&input.after[alias.bytes.clone()], r#", alias = "terminus""#);
}

#[tokio::test]
async fn builder_state() {
    let (input, diff) = compare("rust/builder_state").await;
    assert_changed(&diff, &input,
        &["address: Option<String>", "fn address(mut self", "expect(\"missing address\")"],
        &["address: A", "impl Envelope<()>", "-> Envelope<String>", "impl Envelope<String>",
          "(self.address, self.body)"],
        &["fn alert", ".address(to).finish()"]);
}

#[tokio::test]
async fn macro_separator() {
    let (input, diff) = compare("rust/macro_separator").await;
    let mut removed = Vec::new();
    let mut added = Vec::new();
    for span in diff.spans() {
        match span {
            Span::Removed(old, _) => removed.push(&input.before[old.bytes.clone()]),
            Span::Added(new) => added.push(input.after[new.bytes.clone()].trim()),
            _ => {}
        }
    }
    assert_eq!(removed, [":", ":", ":"]);
    assert_eq!(added, ["=>", "=>", "=>"]);
    assert_changed(&diff, &input, &["$name:ident", "gates!(NORTH"],
        &["$name:ident", "gates!(NORTH"], &["const $name", "fn entrance"]);
}

#[tokio::test]
async fn trace_reader() {
    let (input, diff) = compare("rust/trace_reader").await;
    let [attribute] = diff.document(PairId(0)).unwrap().hunks()
        else { panic!("expected one inserted attribute") };
    assert_eq!(attribute.old_lines, 3..3);
    assert_eq!(attribute.new_lines, 3..4);
    assert_eq!(&input.after[attribute.new_bytes.clone()], "    #[tracing::instrument(skip(self), ret)]\n");
    assert!(input.after[attribute.new_bytes.end..].starts_with("    fn read("));
}

/// Require a two-way match for the retained expression, whether linked by row or block.
fn assert_transfer(diff: &Diff, input: &ComparisonFixture, body: &str, owner: &str, next: &str) {
    let locate = |side, source: &str| {
        let start = source.find(body).unwrap();
        Location { side, document: DocumentId(0), bytes: start..start + body.len() }
    };
    let old = locate(SourceSide::Old, &input.before);
    let new = locate(SourceSide::New, &input.after);
    let destination = input.after.find(owner).unwrap()..input.after.find(next).unwrap();
    for (from, to) in [(&old, &new), (&new, &old)] {
        assert!(diff.counterparts(from).any(|other| {
            other.side == to.side && other.document == to.document
                && (to.side == SourceSide::Old || destination.contains(&other.bytes.start))
                && other.bytes.start <= to.bytes.start && other.bytes.end >= to.bytes.end
        }), "missing correspondence for {body} from {from:?} to {to:?}");
    }
    for link in diff.relationships() {
        if let Relationship::Move(source, target) = link
            && source.bytes.contains(&old.bytes.start)
        {
            assert!(destination.contains(&target.bytes.start));
            assert!(target.bytes.contains(&new.bytes.start));
        }
    }
}

#[tokio::test]
async fn trait_default() {
    let (input, diff) = compare("rust/trait_default").await;
    let body = "self.base() + stops * 15";
    assert_changed(&diff, &input, &[body], &["fn fare(&self, stops: u32) -> u32;", body],
        &["fn base(&self) -> u32;", "impl Ticket for DayPass", "fn fare(&self, _stops: u32)"]);
    assert_transfer(&diff, &input, body, "impl Ticket for Single", "impl Ticket for DayPass");
}

#[tokio::test]
async fn iterator_move() {
    let (input, diff) = compare("rust/iterator_move").await;
    let docs = "/// List upcoming departures";
    let body = ".filter(move |row| row.minute >= now)";
    assert_changed(&diff, &input,
        &[docs, "fn visible", body, ".take(4)", "board.visible(now)"],
        &[docs, "fn upcoming(&self, now: u16, limit: usize)", body, ".take(limit)", "board.upcoming(now, 4)"],
        &["fn next_at", "fn last_at", "fn panel", "fn due_count"]);
    assert_transfer(&diff, &input, body, "    /// List upcoming", "fn panel");
    assert_transfer(&diff, &input, docs, "    /// List upcoming", "fn panel");
}

/// Require one extraction covering this statement and pointing to its helper and call.
fn assert_extraction(
    diff: &Diff,
    input: &ComparisonFixture,
    statement: &str,
    helper: &str,
    call: &str,
) {
    let start = input.before.find(statement).unwrap();
    let mut claims = 0;
    for link in diff.relationships() {
        match link {
            Relationship::Extraction(source, destination, site) if source.bytes.contains(&start) => {
                assert!(input.after[destination.bytes.clone()].contains(helper), "{link:?}");
                assert!(input.after[site.bytes.clone()].contains(call), "{link:?}");
                claims += 1;
            }
            Relationship::Move(source, _) if source.bytes.contains(&start) => {
                panic!("separate move for extracted statement {statement}: {link:?}");
            }
            _ => {}
        }
    }
    assert_eq!(claims, 1, "{statement}: {:?}", diff.relationships());
}

/// Check the declaration and its sole reference, excluding same-spelled neighbors.
fn assert_rename(
    diff: &Diff,
    input: &ComparisonFixture,
    old: &str,
    new: &str,
    old_use: &str,
    new_use: &str,
) {
    let mut renames = diff.relationships().iter().filter_map(|link| match link {
        Relationship::Rename(from, to, uses) => Some((from, to, uses)),
        _ => None,
    });
    let (from, to, uses) = renames.next().expect("missing declaration rename");
    assert!(renames.next().is_none(), "{:?}", diff.relationships());
    let [(left, right)] = uses.as_ref() else { panic!("expected a single reference: {uses:?}") };
    for (source, name, reference, declaration, usage) in [
        (&input.before, old, old_use, from, left),
        (&input.after, new, new_use, to, right),
    ] {
        assert_eq!(declaration.bytes.start, source.find(name).unwrap());
        assert_eq!(&source[declaration.bytes.clone()], name);
        assert_eq!(usage.bytes.start, source.find(reference).unwrap());
        assert_eq!(&source[usage.bytes.clone()], name);
    }
}

/// Check that neighboring alignment changes leave a precise content edit.
fn assert_added(diff: &Diff, input: &ComparisonFixture, context: &str, addition: &str) {
    let start = input.after.find(context).unwrap();
    let expected = start..start + addition.len();
    assert!(diff.spans().iter().any(|span| matches!(span, Span::Added(new)
        if new.bytes == expected && &input.after[new.bytes.clone()] == addition)), "{:?}", diff.spans());
}

/// Reject a rename that would conceal swapped implementations under stable call sites.
#[tokio::test]
async fn swapped_curves() {
    let (input, diff) = compare("rust/swapped_curves").await;
    let changed = ["time.powi(2)", "time.sqrt()"];
    assert_changed(&diff, &input, &changed, &changed, &["fn attack", "fn release", "if rising"]);
    assert!(!diff.relationships().iter().any(|link| matches!(link, Relationship::Rename(..))));
}

/// Follow the displaced padding logic and keep the replacement trim independent.
#[tokio::test]
async fn replaced_slot() {
    let (input, diff) = compare("rust/replaced_slot").await;
    assert_transfer(&diff, &input, "input.trim_end_matches", "fn strip_padding", "fn display");
    assert_changed(&diff, &input, &["trim(input) =="], &["strip_padding(input) =="],
        &["fn separator", "input.find"]);
}

/// Reject an arbitrary rename to either channel when both inherited the same calculation.
#[tokio::test]
async fn diverging_channels() {
    let (input, diff) = compare("rust/diverging_channels").await;
    assert_changed(&diff, &input, &["fn clip(", "scaled.clamp(-128"],
        &["fn clip_left", "fn clip_right", "scaled.clamp(-120", "scaled.clamp(-110"], &["fn muted"]);
    assert!(diff.relationships().is_empty(), "{:?}", diff.relationships());
}

/// Preserve the original peak meter and add its minimum counterpart once.
#[tokio::test]
async fn copy_meter() {
    let (input, diff) = compare("rust/copy_meter").await;
    assert_changed(&diff, &input, &[], &["fn floor", ".min()"], &["fn peak", ".max()", "fn clipped"]);
    assert!(diff.relationships().is_empty(), "{:?}", diff.relationships());
}

/// Follow the parameter rename only as far as the shadowing closure.
#[tokio::test]
async fn shadowed_pan() {
    let (input, diff) = compare("rust/shadowed_pan").await;
    assert_rename(&diff, &input, "balance", "offset", "balance.clamp", "offset.clamp");
    assert_changed(&diff, &input, &["fn pan", "let fallback"],
        &["fn pan", "let fallback"], &["preset.map"]);
}

/// Leave a single generic counter unassigned when neither previous name remains.
#[tokio::test]
async fn missing_anchor() {
    let (input, diff) = compare("rust/missing_anchor").await;
    assert_changed(&diff, &input, &["fn guitar", "fn vocal"], &["fn track"], &["fn duration", "count / rate"]);
    assert!(diff.relationships().is_empty(), "{:?}", diff.relationships());
}

/// Reject a local rename when an equally plausible copy lies beyond unchanged functions.
#[tokio::test]
async fn late_competitor() {
    let (input, diff) = compare("rust/late_competitor").await;
    assert_changed(&diff, &input, &["fn gain"], &["fn input_gain", "fn output_gain"],
        &["fn sum", "fn balance", "fn stereo"]);
    assert!(diff.relationships().is_empty(), "{:?}", diff.relationships());
}

/// Expose a method changing owners at the same coordinate while dropping its attribute and comment.
#[tokio::test]
async fn meter_owner() {
    let (input, diff) = compare("rust/meter_owner").await;
    assert_transfer(&diff, &input, "fn channels", "impl Output", "fn muted");
    assert_changed(&diff, &input, &["/// Number", "#[inline]"], &[], &["fn live", "fn muted"]);
}

/// Associate the changed cutoff with the relocated analog bank despite matching digital method names.
#[tokio::test]
async fn relocated_bank() {
    let (input, diff) = compare("rust/relocated_bank").await;
    assert_transfer(&diff, &input, "fn resonance() -> u16 { 12 }", "mod analog", "fn default_cutoff");
    assert_changed(&diff, &input, &["{ 800 }"], &["{ 850 }"], &["{ 900 }", "{ 16 }", "{ 32 }"]);
}

/// Reject a body move when only the documentation found a new owner.
#[tokio::test]
async fn doc_only() {
    let (input, diff) = compare("rust/doc_only").await;
    let comment = "/// Scale a sample";
    assert_changed(&diff, &input, &[comment], &[comment], &["fn offset", "fn signed", "input as u16", "input ^ 0x8000"]);
    for link in diff.relationships() {
        if let Relationship::Move(old, new) = link {
            assert!(input.before[old.bytes.clone()].trim().starts_with("///"));
            assert!(input.after[new.bytes.clone()].trim().starts_with("///"));
        }
    }
}

/// Expose a moved closure that now captures the inner capped gain.
#[tokio::test]
async fn capture_gain() {
    let (input, diff) = compare("rust/capture_gain").await;
    let closure = "let amplify = |sample: i32| sample * gain";
    assert_changed(&diff, &input, &[closure], &[closure], &["let gain =", "tracks.iter()"]);
    assert_transfer(&diff, &input, closure, "let gain =", "tracks.iter()");
    assert!(!diff.relationships().iter().any(|link| matches!(link, Relationship::Rename(..))));
}

/// Trace the renamed absolute value into the helper and leave the cap at the caller.
#[tokio::test]
async fn extract_level() {
    let (input, diff) = compare("rust/extract_level").await;
    assert_extraction(&diff, &input, "sample.saturating_abs()", "fn quantize", "quantize(sample)");
    assert_changed(&diff, &input, &["let magnitude", "magnitude / 128"],
        &["let absolute", "absolute / 128"], &["bars.min(12)"]);
}

/// Follow both calculations to ratio despite the reversed parameter order.
#[tokio::test]
async fn extract_ratio() {
    let (input, diff) = compare("rust/extract_ratio").await;
    for step in ["frames.max(1)", "position.min(total)"] {
        assert_extraction(&diff, &input, step, "fn ratio", "ratio(frames, position)");
    }
    assert_changed(&diff, &input, &["let fraction = cursor"], &["let fraction = ratio"], &["fraction * 100"]);
}

/// Avoid assigning the common filter exclusively to both extractions or mixing their extrema.
#[tokio::test]
async fn shared_prefix() {
    let (input, diff) = compare("rust/shared_prefix").await;
    let filter = input.before.find("samples.iter()").unwrap();
    let mut claims = 0;
    for link in diff.relationships() {
        if let Relationship::Extraction(source, target, call) = link {
            if source.bytes.contains(&filter) { claims += 1; }
            let body = &input.after[target.bytes.clone()];
            let caller = &input.after[call.bytes.clone()];
            assert!(!(body.contains(".min()") && caller.contains("highest")), "{link:?}");
            assert!(!(body.contains(".max()") && caller.contains("lowest")), "{link:?}");
        }
    }
    assert!(claims <= 1);
    assert_changed(&diff, &input, &["active.clone().min", "active.max"],
        &["lowest(samples)", "highest(samples)"], &["(floor, peak)"]);
}

/// Retain the changed mask at the caller while extracting clipping.
#[tokio::test]
async fn extract_clip() {
    let (input, diff) = compare("rust/extract_clip").await;
    assert_extraction(&diff, &input, "raw.saturating_add", "fn unsigned", "unsigned(raw)");
    assert_changed(&diff, &input, &["& 0xf0"], &["& 0xfc"], &["fn encode"]);
    let mask = input.before.find("0xf0").unwrap();
    assert!(!diff.relationships().iter().any(|link| matches!(link,
        Relationship::Extraction(source, _, _) if source.bytes.contains(&mask))));
}

/// Preserve both products in one expression when inlining two helpers.
#[tokio::test]
async fn inline_envelope() {
    let (input, diff) = compare("rust/inline_envelope").await;
    for term in ["level * (1.0 - mix)", "filtered * mix"] {
        assert_transfer(&diff, &input, term, "fn blend", "fn silence");
    }
    assert_changed(&diff, &input, &["fn dry", "fn wet"], &[" + filtered * mix"], &["fn silence"]);
}

/// Follow the relocated adjustment and expose the new lower bound.
#[tokio::test]
async fn move_balance() {
    let (input, diff) = compare("rust/move_balance").await;
    assert_transfer(&diff, &input, "sample.saturating_add(128)", "fn to_byte", "fn render");
    assert_changed(&diff, &input, &["shifted.min", "bias(sample)"], &["shifted.clamp", "to_byte(sample)"],
        &["fn silence", "fn center", "fn peak"]);
}

/// Pair the original bounds with field accesses and leave the existing slice checks intact.
#[tokio::test]
async fn sample_window() {
    let (input, diff) = compare("rust/sample_window").await;
    for expr in ["saturating_add", "unwrap_or_default"] {
        assert_transfer(&diff, &input, expr, "fn cut", "fn head");
    }
    assert_changed(&diff, &input, &["cut(samples, 0"], &["Window { start: 0"], &["fn head"]);
}

/// Recognize the success path after guard inversion without crossing into length.
#[tokio::test]
async fn guard_exit() {
    let (input, diff) = compare("rust/guard_exit").await;
    assert_changed(&diff, &input, &["if index <", "else"], &["if index >=", "return None"], &["fn length"]);
    for expr in ["track[index]", "sample.saturating_mul"] {
        assert_transfer(&diff, &input, expr, "fn frame", "fn length");
    }
}

/// Show the new pause guard around encoding and flushing only.
#[tokio::test]
async fn gated_write() {
    let (input, diff) = compare("rust/gated_write").await;
    assert_changed(&diff, &input, &["track.encode", "track.flush"],
        &["if !track.paused()", "track.encode", "track.flush"], &["track.meter", "track.tick"]);
    for expr in ["track.encode", "track.flush"] {
        assert_transfer(&diff, &input, expr, "if !track.paused()", "track.tick");
    }
}

/// Show that seek and clock reset now run unconditionally while close stays outside.
#[tokio::test]
async fn ungated_reset() {
    let (input, diff) = compare("rust/ungated_reset").await;
    assert_changed(&diff, &input, &["if track.active()", "track.seek", "track.rewind_clock"],
        &["track.seek", "track.rewind_clock"], &["track.stop", "track.close"]);
    for expr in ["track.seek", "track.rewind_clock"] {
        assert_transfer(&diff, &input, expr, "track.stop", "track.close");
    }
}

/// Preserve the relocated compressor while exposing the inclusive boundary inside the new arm check.
#[tokio::test]
async fn compress_guard() {
    let (input, diff) = compare("rust/compress_guard").await;
    assert_transfer(&diff, &input, "track.compress", "if track.armed()", "track.finish");
    assert_changed(&diff, &input, &["if level >"], &["if level >=", "if track.armed()"], &["track.finish"]);
    let boundary = input.after.find("= 8").unwrap();
    assert!(diff.spans().iter().any(|span| matches!(span, Span::Added(new)
        if new.bytes.contains(&boundary))));
}

/// Locate the inclusive boundary after formatting both functions.
#[tokio::test]
async fn formatted_limit() {
    let (input, diff) = compare("rust/formatted_limit").await;
    assert_added(&diff, &input, "= limit", "=");
    assert_transfer(&diff, &input, "queued <", "fn permitted", "fn room");
    assert!(!diff.relationships().iter().any(|link| matches!(link, Relationship::Move(..))));
}

/// Keep both surviving arguments through wrapping without absorbing the neighboring device call.
#[tokio::test]
async fn wrap_arguments() {
    let (input, diff) = compare("rust/wrap_arguments").await;
    assert_changed(&diff, &input, &["session.buffer_size"], &["recorder.connect"], &["recorder.arm"]);
    for arg in ["session.device()", "session.sample_rate()"] {
        assert_transfer(&diff, &input, arg, "recorder.connect", "recorder.arm");
    }
}

/// Retain the slice bound in a new where clause while adding Send only to snapshot.
#[tokio::test]
async fn generic_wrap() {
    let (input, diff) = compare("rust/generic_wrap").await;
    assert_transfer(&diff, &input, "AsRef", "fn snapshot", "fn count");
    assert_changed(&diff, &input, &["fn snapshot"], &["+ Send"], &["fn count", "track.as_ref()"]);
}

/// Keep the changed lane distinct from removed alignment spaces.
#[tokio::test]
async fn wide_columns() {
    let (input, diff) = compare("rust/wide_columns").await;
    assert_added(&diff, &input, "6;", "6");
    assert!(diff.spans().iter().any(|span| matches!(span, Span::Removed(old, _)
        if &input.before[old.bytes.clone()] == "5")));
    assert_changed(&diff, &input, &["let treble"], &["let treble"], &["let monitor", "[bass,"]);
}

/// Expose the expanded invocation without moving the macro template or stealing the upper call.
#[tokio::test]
async fn explicit_gate() {
    let (input, diff) = compare("rust/explicit_gate").await;
    let [edit] = diff.document(PairId(0)).unwrap().hunks()
        else { panic!("expected one replaced invocation") };
    assert_eq!(edit.old_lines, 5..6);
    assert_eq!(edit.new_lines, 5..6);
    assert_eq!(&input.after[edit.new_bytes.clone()], "    signal.clamp(-128, 127)\n");
    assert!(diff.relationships().is_empty(), "{:?}", diff.relationships());
}

/// Rename the input variant without consuming the adjacent output variant.
#[tokio::test]
async fn qualified_state() {
    let (input, diff) = compare("rust/qualified_state").await;
    assert_rename(&diff, &input, "Ready", "Armed", "Ready, Output::", "Armed, Output::");
}
