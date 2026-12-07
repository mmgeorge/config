//! Immutable packed row pages preserve zero rows and every trailing empty row.

use std::borrow::Cow;
use std::ops::Range;
use std::sync::{Arc, OnceLock, Weak};

use serde::ser::SerializeSeq;
use serde::{Deserialize, Deserializer, Serialize, Serializer};

use crate::ContractError;

/// A text snapshot shares retained pages while a live owner replaces its tail.
#[derive(Debug, Clone, Default)]
pub struct BufferText {
    root: Option<Arc<RowNode>>,
    append: Option<Arc<TailAppend>>,
}

#[derive(Debug)]
struct TailAppend {
    base: Weak<RowNode>,
    text: BufferText,
}

#[derive(Debug, Default)]
struct TextStorage {
    text: String,
    row_offset: Vec<usize>,
}

#[derive(Debug)]
struct RowNode {
    part: RowPart,
    rows: usize,
    bytes: usize,
    allocated: usize,
    height: usize,
    whole_pages: bool,
}

#[derive(Debug)]
enum RowPart {
    Page {
        storage: Arc<TextStorage>,
        range: Range<usize>,
    },
    Slice {
        storage: Arc<TextStorage>,
        row: usize,
        bytes: Range<usize>,
    },
    Fragmented {
        parts: Arc<RowNode>,
        joined: OnceLock<String>,
    },
    Branch {
        earlier: Arc<RowNode>,
        later: Arc<RowNode>,
    },
}

impl BufferText {
    pub fn from_rows<Row: AsRef<str>>(
        rows: impl IntoIterator<Item = Row>,
    ) -> Result<Self, ContractError> {
        let mut storage = TextStorage::default();
        for row in rows {
            storage.push_row(&[row.as_ref()])?;
        }
        Ok(Self::from_storage(storage))
    }

    /// Pack adjacent row fragments without first concatenating each row into a temporary string.
    pub fn from_row_parts<'text, const PARTS: usize>(
        rows: impl IntoIterator<Item = [&'text str; PARTS]>,
    ) -> Result<Self, ContractError> {
        let mut storage = TextStorage::default();
        for row in rows {
            storage.push_row(&row)?;
        }
        Ok(Self::from_storage(storage))
    }

    fn from_storage(storage: TextStorage) -> Self {
        let count = storage.row_offset.len();
        Self {
            root: (count != 0).then(|| RowNode::page(Arc::new(storage), 0..count)),
            append: None,
        }
    }

    /// Preserve the first `start` rows and replace the remaining rows with a new tail.
    pub fn replace_tail(&self, start: usize, tail: Self) -> Result<Self, ContractError> {
        if start > self.row_count() {
            return Err(ContractError("replacement starts outside text"));
        }
        let prefix = self
            .root
            .as_ref()
            .and_then(|root| RowNode::prefix(root, start));
        let root = match (prefix, tail.root) {
            (Some(prefix), Some(tail)) => {
                prefix
                    .rows
                    .checked_add(tail.rows)
                    .ok_or(ContractError("text row count overflow"))?;
                prefix
                    .bytes
                    .checked_add(tail.bytes)
                    .ok_or(ContractError("text byte count overflow"))?;
                Some(RowNode::join(prefix, tail))
            }
            (prefix, tail) => prefix.or(tail),
        };
        Ok(Self { root, append: None })
    }

    /// Extend the final row with the first tail row, then append the other rows.
    pub fn append_to_last_row(&self, tail: Self) -> Result<Self, ContractError> {
        let base = self
            .root
            .as_ref()
            .ok_or(ContractError("append has no base row"))?;
        let suffix = tail
            .root
            .as_ref()
            .ok_or(ContractError("append has no tail row"))?;
        let (previous, offset) = base.leaf(base.rows - 1);
        let (first, first_offset) = suffix.leaf(0);
        let (RowPart::Page { storage, range }, 0) = (&first.part, first_offset) else {
            return Err(ContractError("append tail must start with a packed row"));
        };
        let appended = storage.row(range.start);
        if appended.is_empty() {
            return self.replace_tail(base.rows, tail.patch_rows(1..suffix.rows)?);
        }
        let parts = match &previous.part {
            RowPart::Page { storage, range } => {
                let row = range.start + offset;
                RowNode::page(Arc::clone(storage), row..row + 1)
            }
            RowPart::Fragmented { parts, .. } => Arc::clone(parts),
            RowPart::Slice {
                storage,
                row,
                bytes,
            } => RowNode::slice(Arc::clone(storage), *row, bytes.clone()),
            RowPart::Branch { .. } => unreachable!("leaf is not a branch"),
        };
        base.bytes
            .checked_add(suffix.bytes - 1)
            .ok_or(ContractError("text byte count overflow"))?;
        let extension = RowNode::page(Arc::clone(storage), range.start..range.start + 1);
        parts
            .bytes
            .checked_add(extension.bytes)
            .ok_or(ContractError("row fragment byte count overflow"))?;
        let changed = RowNode::fragmented(RowNode::join(parts, extension));
        let root = if suffix.rows == 1 {
            changed
        } else {
            RowNode::join(changed, RowNode::patch_rows(suffix, 1..suffix.rows)?)
        };
        let mut result = self.replace_tail(
            base.rows - 1,
            Self {
                root: Some(root),
                append: None,
            },
        )?;
        result.append = Some(Arc::new(TailAppend {
            base: Arc::downgrade(base),
            text: tail,
        }));
        Ok(result)
    }

    /// Get the previous last-row byte length and suffix for an append to this exact base.
    pub(crate) fn tail_append(&self, base: &Self) -> Option<(usize, &Self)> {
        let append = self.append.as_ref()?;
        let root = base.root.as_ref()?;
        if append.base.as_ptr() != Arc::as_ptr(root) {
            return None;
        }
        let (leaf, offset) = root.leaf(root.rows - 1);
        Some((leaf.row_byte_count(offset), &append.text))
    }

    pub fn row_count(&self) -> usize {
        self.root.as_ref().map_or(0, |root| root.rows)
    }

    pub fn byte_count(&self) -> usize {
        self.root.as_ref().map_or(0, |root| root.bytes)
    }

    /// Charge retained allocations even when immutable snapshots share them.
    pub fn allocated_bytes(&self) -> usize {
        self.root.as_ref().map_or(0, |root| root.allocated)
    }

    pub fn row(&self, row: usize) -> Option<&str> {
        let root = self.root.as_deref()?;
        if row >= root.rows {
            return None;
        }
        let (leaf, offset) = root.leaf(row);
        Some(leaf.row(offset))
    }

    /// Borrow the pieces of a logical row in text order.
    pub fn row_fragments(&self, row: usize) -> Option<impl Iterator<Item = &str>> {
        let root = self.root.as_deref().filter(|root| row < root.rows)?;
        let (leaf, offset) = root.leaf(row);
        let (packed, fragmented) = match &leaf.part {
            RowPart::Fragmented { parts, .. } => (None, Some(parts.as_ref())),
            _ => (Some(leaf.row(offset)), None),
        };
        let mut cursor = Cursor::at(fragmented, 0, false);
        Some(
            packed
                .into_iter()
                .chain(std::iter::from_fn(move || cursor.next_row())),
        )
    }

    /// Return the logical row length without joining its fragments.
    pub fn row_byte_count(&self, row: usize) -> Option<usize> {
        let root = self.root.as_deref().filter(|root| row < root.rows)?;
        let (leaf, offset) = root.leaf(row);
        Some(leaf.row_byte_count(offset))
    }

    /// Get a row's byte prefix without joining the fragments beyond it.
    pub fn row_prefix(&self, row: usize, bytes: usize) -> Option<Cow<'_, str>> {
        let root = self.root.as_deref().filter(|root| row < root.rows)?;
        let (leaf, offset) = root.leaf(row);
        let RowPart::Fragmented { parts, .. } = &leaf.part else {
            return leaf.row(offset).get(..bytes).map(Cow::Borrowed);
        };
        if !parts.fragment_boundary(bytes) {
            return None;
        }
        let mut text = String::with_capacity(bytes);
        let mut cursor = Cursor::at(Some(parts), 0, false);
        while text.len() < bytes {
            let part = cursor.next_row().expect("validated prefix");
            text.push_str(&part[..part.len().min(bytes - text.len())]);
        }
        Some(Cow::Owned(text))
    }

    /// Borrow or join only the bytes after a boundary within a logical row.
    pub fn row_suffix(&self, row: usize, column: usize) -> Option<Cow<'_, str>> {
        let root = self.root.as_deref().filter(|root| row < root.rows)?;
        let (leaf, offset) = root.leaf(row);
        let RowPart::Fragmented { parts, .. } = &leaf.part else {
            return leaf.row(offset).get(column..).map(Cow::Borrowed);
        };
        if column == leaf.bytes - 1 {
            return Some(Cow::Borrowed(""));
        }
        if !parts.fragment_boundary(column) {
            return None;
        }
        let (fragment, offset) = parts.fragment_position(column);
        let mut cursor = Cursor::at(Some(parts), fragment, false);
        let first = cursor.next_row()?.get(offset..)?;
        let Some(second) = cursor.next_row() else {
            return Some(Cow::Borrowed(first));
        };
        let mut suffix = String::with_capacity(leaf.bytes - 1 - column);
        suffix.push_str(first);
        suffix.push_str(second);
        while let Some(part) = cursor.next_row() {
            suffix.push_str(part);
        }
        Some(Cow::Owned(suffix))
    }

    /// Replace the end of the last row while sharing its unchanged UTF-8 prefix.
    pub fn replace_last_row_suffix(
        &self,
        column: usize,
        suffix: &str,
    ) -> Result<Self, ContractError> {
        let row = self
            .row_count()
            .checked_sub(1)
            .ok_or(ContractError("replacement has no base row"))?;
        let root = self.root.as_ref().expect("nonempty text");
        let (leaf, offset) = root.leaf(row);
        let tail = Self::from_rows([suffix])?;
        if column == leaf.row_byte_count(offset) {
            return self.append_to_last_row(tail);
        }
        if self.row_boundary(row, column) != Some(true) {
            return Err(ContractError(
                "replacement starts outside the row or splits UTF-8",
            ));
        }
        if column == 0 {
            return self.replace_tail(row, tail);
        }
        let prefix = match &leaf.part {
            RowPart::Page { storage, range } => {
                RowNode::slice(Arc::clone(storage), range.start + offset, 0..column)
            }
            RowPart::Slice {
                storage,
                row,
                bytes,
            } => RowNode::slice(Arc::clone(storage), *row, bytes.start..bytes.start + column),
            RowPart::Fragmented { parts, .. } => RowNode::fragment_prefix(parts, column),
            RowPart::Branch { .. } => unreachable!("leaf is not a branch"),
        };
        let parts = if suffix.is_empty() {
            prefix
        } else {
            let tail = tail.root.expect("replacement row");
            prefix
                .bytes
                .checked_add(tail.bytes)
                .ok_or(ContractError("row fragment byte count overflow"))?;
            RowNode::join(prefix, tail)
        };
        self.replace_tail(
            row,
            Self {
                root: Some(RowNode::fragmented(parts)),
                append: None,
            },
        )
    }

    /// Validate a UTF-8 boundary without materializing a fragmented row.
    pub(crate) fn row_boundary(&self, row: usize, column: usize) -> Option<bool> {
        let root = self.root.as_deref().filter(|root| row < root.rows)?;
        let (leaf, offset) = root.leaf(row);
        Some(match &leaf.part {
            RowPart::Fragmented { parts, .. } => parts.fragment_boundary(column),
            _ => leaf.row(offset).is_char_boundary(column),
        })
    }

    pub fn rows(&self) -> impl DoubleEndedIterator<Item = &str> + ExactSizeIterator {
        let root = self.root.as_deref();
        Rows {
            front: Cursor::at(root, 0, false),
            back: Cursor::at(root, 0, true),
            remaining: self.row_count(),
        }
    }

    pub fn slice(&self, rows: Range<usize>) -> Result<Vec<&str>, ContractError> {
        if rows.start > rows.end || rows.end > self.row_count() {
            return Err(ContractError("row slice is outside text"));
        }
        let mut cursor = Cursor::at(self.root.as_deref(), rows.start, false);
        Ok((0..rows.len())
            .map(|_| cursor.next_row().expect("validated row slice"))
            .collect())
    }

    /// Retain complete row pages for a patch and copy its partial boundary pages.
    pub(crate) fn patch_rows(&self, rows: Range<usize>) -> Result<Self, ContractError> {
        if rows.start > rows.end || rows.end > self.row_count() {
            return Err(ContractError("row slice is outside text"));
        }
        let root = if rows.is_empty() {
            None
        } else {
            let root = self.root.as_ref().expect("nonempty text has a root");
            Some(RowNode::patch_rows(root, rows)?)
        };
        Ok(Self { root, append: None })
    }

    pub fn wire_rows(&self) -> Vec<&str> {
        self.rows().collect()
    }

    /// Compare rows at either edge, skipping shared subtrees and packed page slices.
    pub(crate) fn common_rows(&self, other: &Self, limit: usize, reverse: bool) -> usize {
        let mut left = Cursor::at(self.root.as_deref(), 0, reverse);
        let mut right = Cursor::at(other.root.as_deref(), 0, reverse);
        let mut equal = 0;
        while equal < limit {
            let (Some(first), Some(second)) = (left.peek(), right.peek()) else {
                break;
            };
            let count = first.remaining().min(second.remaining()).min(limit - equal);
            if std::ptr::eq(first.node, second.node) && first.used == second.used {
                equal += count;
            } else if let (Some((before, first_row)), Some((after, second_row))) =
                (first.page(reverse), second.page(reverse))
            {
                if std::ptr::eq(before, after) && first_row == second_row {
                    equal += count;
                } else {
                    let same = (0..count)
                        .take_while(|&offset| {
                            before.row(row_at(first_row, offset, reverse))
                                == after.row(row_at(second_row, offset, reverse))
                        })
                        .count();
                    equal += same;
                    if same != count {
                        break;
                    }
                }
            } else if first.node.height == 1 && second.node.height == 1 {
                if first.node.row_byte_count(first.offset(reverse))
                    != second.node.row_byte_count(second.offset(reverse))
                    || first.node.row(first.offset(reverse))
                        != second.node.row(second.offset(reverse))
                {
                    break;
                }
                equal += 1;
                left.advance(1);
                right.advance(1);
                continue;
            } else {
                if matches!(first.node.part, RowPart::Branch { .. })
                    && (second.node.height == 1 || first.remaining() >= second.remaining())
                {
                    left.expand();
                } else {
                    right.expand();
                }
                continue;
            }
            if equal == limit {
                break;
            }
            left.advance(count);
            right.advance(count);
        }
        equal
    }
}

impl PartialEq for BufferText {
    fn eq(&self, other: &Self) -> bool {
        self.row_count() == other.row_count()
            && self.byte_count() == other.byte_count()
            && self.common_rows(other, self.row_count(), false) == self.row_count()
    }
}

impl Eq for BufferText {}

impl TextStorage {
    fn push_row(&mut self, parts: &[&str]) -> Result<(), ContractError> {
        let bytes = parts.iter().try_fold(1usize, |bytes, part| {
            if part.contains(['\n', '\0']) {
                return Err(ContractError("generated row contains a newline or NUL"));
            }
            bytes
                .checked_add(part.len())
                .ok_or(ContractError("text byte count overflow"))
        })?;
        self.text.reserve(bytes);
        self.row_offset.push(self.text.len());
        for part in parts {
            self.text.push_str(part);
        }
        self.text.push('\n');
        Ok(())
    }

    fn offset(&self, row: usize) -> usize {
        self.row_offset.get(row).copied().unwrap_or(self.text.len())
    }

    fn row(&self, row: usize) -> &str {
        &self.text[self.offset(row)..self.offset(row + 1) - 1]
    }
}

impl RowNode {
    fn page(storage: Arc<TextStorage>, range: Range<usize>) -> Arc<Self> {
        Arc::new(Self {
            rows: range.len(),
            bytes: storage.offset(range.end) - storage.offset(range.start),
            allocated: std::mem::size_of::<Self>()
                + storage.text.capacity()
                + storage.row_offset.capacity() * std::mem::size_of::<usize>(),
            whole_pages: range.start == 0 && range.end == storage.row_offset.len(),
            part: RowPart::Page { storage, range },
            height: 1,
        })
    }

    fn slice(storage: Arc<TextStorage>, row: usize, bytes: Range<usize>) -> Arc<Self> {
        Arc::new(Self {
            rows: 1,
            bytes: bytes.len() + 1,
            allocated: std::mem::size_of::<Self>()
                + storage.text.capacity()
                + storage.row_offset.capacity() * std::mem::size_of::<usize>(),
            whole_pages: true,
            part: RowPart::Slice {
                storage,
                row,
                bytes,
            },
            height: 1,
        })
    }

    fn fragmented(parts: Arc<Self>) -> Arc<Self> {
        Arc::new(Self {
            rows: 1,
            bytes: parts.bytes - parts.rows + 1,
            allocated: std::mem::size_of::<Self>()
                .saturating_add(parts.allocated)
                .saturating_add(parts.bytes - parts.rows),
            height: 1,
            whole_pages: true,
            part: RowPart::Fragmented {
                parts,
                joined: OnceLock::new(),
            },
        })
    }

    fn leaf(&self, mut row: usize) -> (&Self, usize) {
        let mut node = self;
        while let RowPart::Branch { earlier, later } = &node.part {
            if row < earlier.rows {
                node = earlier;
            } else {
                row -= earlier.rows;
                node = later;
            }
        }
        (node, row)
    }

    fn row(&self, offset: usize) -> &str {
        match &self.part {
            RowPart::Page { storage, range } => storage.row(range.start + offset),
            RowPart::Slice {
                storage,
                row,
                bytes,
            } => &storage.row(*row)[bytes.clone()],
            RowPart::Fragmented { parts, joined } => joined.get_or_init(|| {
                let mut text = String::with_capacity(self.bytes - 1);
                let mut cursor = Cursor::at(Some(parts), 0, false);
                while let Some(part) = cursor.next_row() {
                    text.push_str(part);
                }
                text
            }),
            RowPart::Branch { .. } => unreachable!("row access requires a leaf"),
        }
    }

    fn row_byte_count(&self, offset: usize) -> usize {
        match &self.part {
            RowPart::Fragmented { .. } => self.bytes - 1,
            _ => self.row(offset).len(),
        }
    }

    fn fragment_boundary(&self, mut column: usize) -> bool {
        let mut node = self;
        while let RowPart::Branch { earlier, later } = &node.part {
            let earlier_bytes = earlier.bytes - earlier.rows;
            if column <= earlier_bytes {
                node = earlier;
            } else {
                column -= earlier_bytes;
                node = later;
            }
        }
        node.row(0).is_char_boundary(column)
    }

    fn fragment_position(&self, mut column: usize) -> (usize, usize) {
        let mut node = self;
        let mut row = 0;
        while let RowPart::Branch { earlier, later } = &node.part {
            let earlier_bytes = earlier.bytes - earlier.rows;
            if column < earlier_bytes {
                node = earlier;
            } else {
                column -= earlier_bytes;
                row += earlier.rows;
                node = later;
            }
        }
        (row, column)
    }

    fn fragment_prefix(root: &Arc<Self>, bytes: usize) -> Arc<Self> {
        if bytes == root.bytes - root.rows {
            return Arc::clone(root);
        }
        match &root.part {
            RowPart::Page { storage, range } => {
                Self::slice(Arc::clone(storage), range.start, 0..bytes)
            }
            RowPart::Slice {
                storage,
                row,
                bytes: previous,
            } => Self::slice(
                Arc::clone(storage),
                *row,
                previous.start..previous.start + bytes,
            ),
            RowPart::Branch { earlier, later } => {
                let earlier_bytes = earlier.bytes - earlier.rows;
                if bytes <= earlier_bytes {
                    Self::fragment_prefix(earlier, bytes)
                } else {
                    Self::join(
                        Arc::clone(earlier),
                        Self::fragment_prefix(later, bytes - earlier_bytes),
                    )
                }
            }
            RowPart::Fragmented { .. } => unreachable!("row fragments contain packed text"),
        }
    }

    fn branch(earlier: Arc<Self>, later: Arc<Self>) -> Arc<Self> {
        Arc::new(Self {
            rows: earlier.rows + later.rows,
            bytes: earlier.bytes + later.bytes,
            allocated: std::mem::size_of::<Self>()
                .saturating_add(earlier.allocated)
                .saturating_add(later.allocated),
            height: 1 + earlier.height.max(later.height),
            whole_pages: earlier.whole_pages && later.whole_pages,
            part: RowPart::Branch { earlier, later },
        })
    }

    fn children(&self) -> (&Arc<Self>, &Arc<Self>) {
        let RowPart::Branch { earlier, later } = &self.part else {
            unreachable!("an unbalanced row node has child pages");
        };
        (earlier, later)
    }

    fn prefix(root: &Arc<Self>, count: usize) -> Option<Arc<Self>> {
        if count == 0 {
            return None;
        }
        if count == root.rows {
            return Some(Arc::clone(root));
        }
        match &root.part {
            RowPart::Page { storage, range } => Some(Self::page(
                Arc::clone(storage),
                range.start..range.start + count,
            )),
            RowPart::Fragmented { .. } | RowPart::Slice { .. } => {
                unreachable!("one row has no partial prefix")
            }
            RowPart::Branch { earlier, .. } if count <= earlier.rows => {
                Self::prefix(earlier, count)
            }
            RowPart::Branch { earlier, later } => Some(Self::join(
                Arc::clone(earlier),
                Self::prefix(later, count - earlier.rows).expect("nonempty later prefix"),
            )),
        }
    }

    fn patch_rows(root: &Arc<Self>, rows: Range<usize>) -> Result<Arc<Self>, ContractError> {
        if root.whole_pages && rows.start == 0 && rows.end == root.rows {
            return Ok(Arc::clone(root));
        }
        match &root.part {
            RowPart::Page { storage, range } => {
                let selection = range.start + rows.start..range.start + rows.end;
                Ok(
                    BufferText::from_rows(selection.map(|row| storage.row(row)))?
                        .root
                        .expect("patch page is nonempty"),
                )
            }
            RowPart::Fragmented { .. } | RowPart::Slice { .. } => {
                unreachable!("row is a complete page")
            }
            RowPart::Branch { earlier, later } if rows.start >= earlier.rows => {
                Self::patch_rows(later, rows.start - earlier.rows..rows.end - earlier.rows)
            }
            RowPart::Branch { earlier, .. } if rows.end <= earlier.rows => {
                Self::patch_rows(earlier, rows)
            }
            RowPart::Branch { earlier, later } => Ok(Self::join(
                Self::patch_rows(earlier, rows.start..earlier.rows)?,
                Self::patch_rows(later, 0..rows.end - earlier.rows)?,
            )),
        }
    }

    /// Join uneven ropes without moving their retained pages.
    fn join(earlier: Arc<Self>, later: Arc<Self>) -> Arc<Self> {
        if earlier.height > later.height + 1 {
            let (left, right) = earlier.children();
            Self::balance(Arc::clone(left), Self::join(Arc::clone(right), later))
        } else if later.height > earlier.height + 1 {
            let (left, right) = later.children();
            Self::balance(Self::join(earlier, Arc::clone(left)), Arc::clone(right))
        } else {
            Self::branch(earlier, later)
        }
    }

    fn balance(earlier: Arc<Self>, later: Arc<Self>) -> Arc<Self> {
        if earlier.height > later.height + 1 {
            let (outer, inner) = earlier.children();
            if inner.height > outer.height {
                let (left, right) = inner.children();
                Self::branch(
                    Self::branch(Arc::clone(outer), Arc::clone(left)),
                    Self::branch(Arc::clone(right), later),
                )
            } else {
                Self::branch(Arc::clone(outer), Self::branch(Arc::clone(inner), later))
            }
        } else if later.height > earlier.height + 1 {
            let (inner, outer) = later.children();
            if inner.height > outer.height {
                let (left, right) = inner.children();
                Self::branch(
                    Self::branch(earlier, Arc::clone(left)),
                    Self::branch(Arc::clone(right), Arc::clone(outer)),
                )
            } else {
                Self::branch(Self::branch(earlier, Arc::clone(inner)), Arc::clone(outer))
            }
        } else {
            Self::branch(earlier, later)
        }
    }
}

struct Rows<'text> {
    front: Cursor<'text>,
    back: Cursor<'text>,
    remaining: usize,
}

impl<'text> Iterator for Rows<'text> {
    type Item = &'text str;

    fn next(&mut self) -> Option<Self::Item> {
        self.remaining = self.remaining.checked_sub(1)?;
        self.front.next_row()
    }

    fn size_hint(&self) -> (usize, Option<usize>) {
        (self.remaining, Some(self.remaining))
    }
}

impl DoubleEndedIterator for Rows<'_> {
    fn next_back(&mut self) -> Option<Self::Item> {
        self.remaining = self.remaining.checked_sub(1)?;
        self.back.next_row()
    }
}

impl ExactSizeIterator for Rows<'_> {}

#[derive(Clone, Copy)]
struct Span<'text> {
    node: &'text RowNode,
    used: usize,
}

impl<'text> Span<'text> {
    fn remaining(self) -> usize {
        self.node.rows - self.used
    }

    fn page(self, reverse: bool) -> Option<(&'text TextStorage, usize)> {
        let RowPart::Page { storage, range } = &self.node.part else {
            return None;
        };
        let row = range.start + self.offset(reverse);
        Some((storage, row))
    }

    fn offset(self, reverse: bool) -> usize {
        if reverse {
            self.node.rows - self.used - 1
        } else {
            self.used
        }
    }
}

/// Walk only retained subtrees at the requested edge, expanding pages on demand.
struct Cursor<'text> {
    current: Option<Span<'text>>,
    pending: Vec<&'text RowNode>,
    reverse: bool,
}

impl<'text> Cursor<'text> {
    fn at(root: Option<&'text RowNode>, mut skip: usize, reverse: bool) -> Self {
        let mut cursor = Self {
            current: root.map(|node| Span { node, used: 0 }),
            pending: Vec::new(),
            reverse,
        };
        while skip != 0 {
            let Some(span) = cursor.peek() else { break };
            let available = span.remaining();
            if skip >= available {
                cursor.advance(available);
                skip -= available;
            } else if span.node.height == 1 {
                cursor.advance(skip);
                break;
            } else {
                cursor.expand();
            }
        }
        cursor
    }

    fn peek(&self) -> Option<Span<'text>> {
        self.current
    }

    fn expand(&mut self) {
        let span = self.current.expect("nonempty cursor");
        let (earlier, later) = span.node.children();
        let (next, deferred) = if self.reverse {
            (later, earlier)
        } else {
            (earlier, later)
        };
        self.current = Some(Span {
            node: next,
            used: 0,
        });
        self.pending.push(deferred);
    }

    fn advance(&mut self, rows: usize) {
        let span = self.current.as_mut().expect("nonempty cursor");
        span.used += rows;
        if span.used == span.node.rows {
            self.current = self.pending.pop().map(|node| Span { node, used: 0 });
        }
    }

    fn next_row(&mut self) -> Option<&'text str> {
        loop {
            let span = self.peek()?;
            if span.node.height == 1 {
                self.advance(1);
                return Some(span.node.row(span.offset(self.reverse)));
            }
            self.expand();
        }
    }
}

fn row_at(first: usize, offset: usize, reverse: bool) -> usize {
    if reverse {
        first - offset
    } else {
        first + offset
    }
}

impl Serialize for BufferText {
    fn serialize<SerializerType: Serializer>(
        &self,
        serializer: SerializerType,
    ) -> Result<SerializerType::Ok, SerializerType::Error> {
        let mut sequence = serializer.serialize_seq(Some(self.row_count()))?;
        for row in self.rows() {
            sequence.serialize_element(row)?;
        }
        sequence.end()
    }
}

impl<'de> Deserialize<'de> for BufferText {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        let rows = Vec::<String>::deserialize(deserializer)?;
        Self::from_rows(rows).map_err(serde::de::Error::custom)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn retained_fragments_do_not_join_on_append_or_boundary_checks() -> Result<(), ContractError> {
        let first = BufferText::from_rows(["preceding", "α"])?;
        let mut latest = first.clone();
        for _ in 0..100 {
            let previous = latest;
            let delta = BufferText::from_rows(["🦀"])?;
            latest = previous.append_to_last_row(delta.clone())?;
            let (offset, published) = latest.tail_append(&previous).expect("exact base");
            assert_eq!(published, &delta);
            assert_eq!(latest.row_boundary(1, offset + 1), Some(false));
            assert_eq!(latest.row_boundary(1, offset + 4), Some(true));
            assert_eq!(latest.row_prefix(1, 6).as_deref(), Some("α🦀"));
            let (row, _) = latest.root.as_ref().unwrap().leaf(1);
            let RowPart::Fragmented { parts, joined } = &row.part else {
                panic!("appended row lost its fragments");
            };
            assert!(joined.get().is_none());
            assert_balanced(parts);
        }
        assert_eq!(first.wire_rows(), ["preceding", "α"]);
        assert_eq!(
            latest.wire_rows(),
            ["preceding", &format!("α{}", "🦀".repeat(100))]
        );
        Ok(())
    }

    #[test]
    fn wrapped_unicode_preview_seals_without_joining_the_growing_row() -> Result<(), ContractError>
    {
        use crate::width::WidthProfile;

        let profile = WidthProfile {
            columns: 12,
            ..WidthProfile::default()
        };
        let mut source = "界".repeat(64);
        let mut text = BufferText::from_rows([&source])?;
        for delta in ["👩", "\u{200d}", "💻", "❤", "\u{fe0f}", "界"] {
            text = text.append_to_last_row(BufferText::from_rows([delta])?)?;
            source.push_str(delta);
            let preview = profile.wrapped_row_preview(&text, 0, 0, 3)?;
            assert_eq!(
                (preview.end, preview.rows),
                profile.wrapped_prefix(&source, 3, 0)?
            );
            assert!(preview.more && preview.stable);
            let (row, _) = text.root.as_ref().unwrap().leaf(0);
            let RowPart::Fragmented { joined, .. } = &row.part else {
                panic!("append lost its fragments");
            };
            assert!(joined.get().is_none());
        }
        Ok(())
    }

    #[test]
    fn patch_rows_copy_partial_pages_without_retaining_unrelated_text() -> Result<(), ContractError>
    {
        let original = BufferText::from_rows(["kept", &"discarded".repeat(100)])?;
        let text = original.replace_tail(1, BufferText::from_rows(["tail"])?)?;
        let patch = text.patch_rows(0..2)?;
        assert_eq!(patch.wire_rows(), ["kept", "tail"]);
        assert!(!std::ptr::eq(
            patch.row(0).unwrap(),
            original.row(0).unwrap()
        ));
        assert!(std::ptr::eq(patch.row(1).unwrap(), text.row(1).unwrap()));
        Ok(())
    }

    #[test]
    fn repeated_tail_replacements_preserve_snapshot_rows_and_wire_order()
    -> Result<(), ContractError> {
        let first = BufferText::from_rows(["start", "λ", ""])?;
        let mut text = first.clone();
        let mut expected = vec!["start".to_owned(), "λ".to_owned(), String::new()];
        for index in 0..512 {
            let retained = text.clone();
            let previous = expected.clone();
            let start = match index % 5 {
                0 => expected.len() - 1,
                1 => expected.len() - 2,
                _ => expected.len(),
            };
            let tail = [format!("row {index}"), String::new()];
            text = text.replace_tail(start, BufferText::from_rows(&tail)?)?;
            expected.truncate(start);
            expected.extend(tail);
            assert_eq!(text.row_count(), expected.len());
            assert_eq!(
                text.byte_count(),
                expected.iter().map(|row| row.len() + 1).sum::<usize>()
            );
            assert_eq!(
                text.rows().rev().collect::<Vec<_>>(),
                expected.iter().rev().collect::<Vec<_>>()
            );
            assert_eq!(text.slice(start..text.row_count())?, &expected[start..]);
            assert_eq!(retained.wire_rows(), previous);
            let limit = text.row_count().min(retained.row_count());
            for reverse in [false, true] {
                let index_from =
                    |length, offset| if reverse { length - 1 - offset } else { offset };
                let common = (0..limit)
                    .take_while(|&offset| {
                        expected[index_from(expected.len(), offset)]
                            == previous[index_from(previous.len(), offset)]
                    })
                    .count();
                assert_eq!(text.common_rows(&retained, limit, reverse), common);
            }
            assert_balanced(text.root.as_deref().unwrap());
        }
        let expanded = BufferText::from_rows(&expected)?;
        assert_eq!(expanded, text);
        assert_eq!(
            serde_json::to_string(&expanded).unwrap(),
            serde_json::to_string(&text).unwrap()
        );
        assert!(std::ptr::eq(first.row(0).unwrap(), text.row(0).unwrap()));
        assert_eq!(first.wire_rows(), ["start", "λ", ""]);
        assert!(
            text.replace_tail(text.row_count() + 1, BufferText::default())
                .is_err()
        );
        Ok(())
    }

    fn assert_balanced(node: &RowNode) {
        if let RowPart::Branch { earlier, later } = &node.part {
            assert!(earlier.height.abs_diff(later.height) <= 1);
            assert_balanced(earlier);
            assert_balanced(later);
        }
    }
}
