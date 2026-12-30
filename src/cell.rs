use std::sync::OnceLock;
use std::sync::atomic::{AtomicU32, Ordering};

use rustc_hash::FxHashSet;

#[derive(
    Debug, Copy, Clone, PartialEq, Eq, Hash, PartialOrd, Ord, serde::Serialize, serde::Deserialize,
)]
#[serde(transparent)]
pub struct Cell(u32);

impl Cell {
    pub(crate) fn new(index: u32) -> Self {
        Self(index)
    }

    pub(crate) fn index(self) -> u32 {
        self.0
    }
}

/// A set of cells, as returned by [Db::reachable_cells](crate::Db::reachable_cells) and given to
/// [Accumulate::extend_accumulated](crate::accumulate::Accumulate::extend_accumulated) and
/// [Storage::gc](crate::Storage::gc)
#[derive(Default)]
pub struct CellSet {
    /// Whether each cell is in the set, indexed by the cell
    contains: Vec<bool>,
}

impl CellSet {
    /// Returns true if the cell was not already in the set
    pub(crate) fn insert(&mut self, cell: Cell) -> bool {
        let index = cell.index() as usize;
        if index >= self.contains.len() {
            self.contains.resize(index + 1, false);
        }
        !std::mem::replace(&mut self.contains[index], true)
    }

    pub fn contains(&self, cell: Cell) -> bool {
        self.contains.get(cell.index() as usize) == Some(&true)
    }

    pub fn iter(&self) -> impl Iterator<Item = Cell> {
        let cells = self.contains.iter().enumerate();
        cells.filter_map(|(index, contained)| contained.then_some(Cell::new(index as u32)))
    }
}

impl FromIterator<Cell> for CellSet {
    fn from_iter<Cells: IntoIterator<Item = Cell>>(cells: Cells) -> Self {
        let mut set = Self::default();
        for cell in cells {
            set.insert(cell);
        }
        set
    }
}

pub(crate) struct CellData {
    pub(crate) computation_id: u32,
    last_updated_version: AtomicU32,
    last_run_version: AtomicU32,
    last_verified_version: AtomicU32,
    dependencies: parking_lot::Mutex<Dependencies>,

    /// Held while this cell's computation is running
    pub(crate) lock: parking_lot::Mutex<()>,
}

/// A cell with fewer dependencies than this finds repeats by searching them in order
const SMALL_DEPENDENCY_COUNT: usize = 16;

#[derive(Default)]
struct Dependencies {
    /// Each dependency in the order they were requested
    ordered: Vec<Cell>,

    /// Used for faster contains checks. Empty until `ordered` outgrows [SMALL_DEPENDENCY_COUNT].
    set: FxHashSet<Cell>,
}

impl Dependencies {
    fn new(ordered: Vec<Cell>) -> Self {
        Self {
            ordered,
            set: FxHashSet::default(),
        }
    }

    fn clear(&mut self) {
        self.ordered.clear();
        self.set.clear();
    }

    fn insert(&mut self, cell: Cell) {
        if self.ordered.len() < SMALL_DEPENDENCY_COUNT {
            if !self.ordered.contains(&cell) {
                self.ordered.push(cell);
            }
            return;
        }

        if self.set.is_empty() {
            self.set.extend(self.ordered.iter().copied());
        }
        if self.set.insert(cell) {
            self.ordered.push(cell);
        }
    }
}

impl CellData {
    pub(crate) fn new(computation_id: u32) -> Self {
        Self::with_versions(computation_id, 0, 0, 0, Vec::new())
    }

    pub(crate) fn with_versions(
        computation_id: u32,
        last_updated_version: u32,
        last_run_version: u32,
        last_verified_version: u32,
        dependencies: Vec<Cell>,
    ) -> Self {
        Self {
            computation_id,
            last_updated_version: AtomicU32::new(last_updated_version),
            last_run_version: AtomicU32::new(last_run_version),
            last_verified_version: AtomicU32::new(last_verified_version),
            dependencies: parking_lot::Mutex::new(Dependencies::new(dependencies)),
            lock: parking_lot::Mutex::new(()),
        }
    }

    // Acquire/Release so observing a new version also observes the output stored before it
    pub(crate) fn last_updated_version(&self) -> u32 {
        self.last_updated_version.load(Ordering::Acquire)
    }

    pub(crate) fn last_run_version(&self) -> u32 {
        self.last_run_version.load(Ordering::Acquire)
    }

    pub(crate) fn last_verified_version(&self) -> u32 {
        self.last_verified_version.load(Ordering::Acquire)
    }

    pub(crate) fn set_last_updated_version(&self, version: u32) {
        self.last_updated_version.store(version, Ordering::Release);
    }

    pub(crate) fn set_last_run_version(&self, version: u32) {
        self.last_run_version.store(version, Ordering::Release);
    }

    pub(crate) fn set_last_verified_version(&self, version: u32) {
        self.last_verified_version.store(version, Ordering::Release);
    }

    pub(crate) fn dependencies(&self) -> Vec<Cell> {
        self.dependencies.lock().ordered.clone()
    }

    pub(crate) fn has_dependencies(&self) -> bool {
        !self.dependencies.lock().ordered.is_empty()
    }

    pub(crate) fn for_each_dependency(&self, f: impl FnMut(&Cell)) {
        self.dependencies.lock().ordered.iter().for_each(f);
    }

    pub(crate) fn add_dependency(&self, dependency: Cell) {
        self.dependencies.lock().insert(dependency);
    }

    pub(crate) fn clear_dependencies(&self) {
        self.dependencies.lock().clear();
    }
}

/// Size of the first chunk in a [CellTable]. Each following chunk doubles in size.
const FIRST_CHUNK_SIZE: usize = 1024;

/// Enough chunks to hold every `u32` cell index
const CHUNK_COUNT: usize = 23;

/// Append-only table of [CellData] indexed by [Cell]s.
pub(crate) struct CellTable {
    chunks: [OnceLock<Box<[OnceLock<CellData>]>>; CHUNK_COUNT],
}

impl Default for CellTable {
    fn default() -> Self {
        Self {
            chunks: std::array::from_fn(|_| OnceLock::new()),
        }
    }
}

impl CellTable {
    /// Returns (chunk index, index within that chunk)
    fn position(cell: Cell) -> (usize, usize) {
        let index = cell.index() as usize;
        let chunk = (index / FIRST_CHUNK_SIZE + 1).ilog2() as usize;
        let chunk_start = FIRST_CHUNK_SIZE * ((1 << chunk) - 1);
        (chunk, index - chunk_start)
    }

    pub(crate) fn get(&self, cell: Cell) -> Option<&CellData> {
        let (chunk, offset) = Self::position(cell);
        self.chunks[chunk].get()?[offset].get()
    }

    fn chunk(&self, chunk: usize) -> &[OnceLock<CellData>] {
        self.chunks[chunk].get_or_init(|| {
            let size = FIRST_CHUNK_SIZE << chunk;
            (0..size).map(|_| OnceLock::new()).collect()
        })
    }

    /// Allocate the chunk holding `cell` ahead of time so `insert` doesn't have to
    pub(crate) fn reserve(&self, cell: Cell) {
        self.chunk(Self::position(cell).0);
    }

    /// Panics if `cell` was already inserted
    pub(crate) fn insert(&self, cell: Cell, data: CellData) {
        if self.try_insert(cell, data).is_err() {
            panic!("inc-complete internal error: {cell:?} was inserted twice");
        }
    }

    /// Gives the data back if `cell` was already inserted
    fn try_insert(&self, cell: Cell, data: CellData) -> Result<(), CellData> {
        let (chunk, offset) = Self::position(cell);
        self.chunk(chunk)[offset].set(data)
    }

    /// The given cell and each cell it depends on, directly or not
    pub(crate) fn reachable_from(&self, start: Cell) -> CellSet {
        let mut cells = CellSet::default();
        cells.insert(start);

        let mut queue = vec![start];
        while let Some(cell) = queue.pop() {
            let Some(data) = self.get(cell) else { continue };
            data.for_each_dependency(|dependency| {
                if cells.insert(*dependency) {
                    queue.push(*dependency);
                }
            });
        }
        cells
    }

    /// Encode every cell as a format byte, the number of cells as 4 little-endian bytes, then
    /// each cell as LEB128 integers
    pub(crate) fn encode(&self) -> Vec<u8> {
        // The count is filled in after the cells are written, so they are only walked once
        let mut bytes = vec![ENCODING_FORMAT, 0, 0, 0, 0];
        let mut count = 0u32;

        for (cell, data) in self.iter() {
            count += 1;
            write_u32(&mut bytes, cell.index());
            write_u32(&mut bytes, data.computation_id);
            write_u32(&mut bytes, data.last_updated_version());
            write_u32(&mut bytes, data.last_run_version());
            write_u32(&mut bytes, data.last_verified_version());

            let dependencies = data.dependencies.lock();
            write_u32(&mut bytes, dependencies.ordered.len() as u32);
            for dependency in &dependencies.ordered {
                write_u32(&mut bytes, dependency.index());
            }
        }
        bytes[1..5].copy_from_slice(&count.to_le_bytes());
        bytes
    }

    /// Decode the output of [CellTable::encode], returning `None` if `bytes` is anything else
    pub(crate) fn decode(bytes: &[u8]) -> Option<Self> {
        let bytes = bytes.strip_prefix(&[ENCODING_FORMAT])?;
        let (count, mut bytes) = bytes.split_first_chunk::<4>()?;

        let table = Self::default();
        for _ in 0..u32::from_le_bytes(*count) {
            let cell = Cell::new(read_u32(&mut bytes)?);
            let computation_id = read_u32(&mut bytes)?;
            let last_updated = read_u32(&mut bytes)?;
            let last_run = read_u32(&mut bytes)?;
            let last_verified = read_u32(&mut bytes)?;

            // Each dependency takes at least a byte, so a corrupt count can't reserve too much
            let count = read_u32(&mut bytes)? as usize;
            let mut dependencies = Vec::with_capacity(count.min(bytes.len()));
            for _ in 0..count {
                dependencies.push(Cell::new(read_u32(&mut bytes)?));
            }

            let data = CellData::with_versions(
                computation_id,
                last_updated,
                last_run,
                last_verified,
                dependencies,
            );
            table.try_insert(cell, data).ok()?;
        }
        bytes.is_empty().then_some(table)
    }

    pub(crate) fn iter(&self) -> impl Iterator<Item = (Cell, &CellData)> {
        self.chunks
            .iter()
            .enumerate()
            .flat_map(|(chunk_index, chunk)| {
                let chunk_start = FIRST_CHUNK_SIZE * ((1 << chunk_index) - 1);
                let slots = chunk.get().map(|chunk| chunk.iter()).into_iter().flatten();
                slots.enumerate().filter_map(move |(offset, slot)| {
                    let cell = Cell::new((chunk_start + offset) as u32);
                    slot.get().map(|data| (cell, data))
                })
            })
    }
}

/// Changed whenever [CellTable::encode]'s output does, so older data is rejected
const ENCODING_FORMAT: u8 = 1;

fn write_u32(bytes: &mut Vec<u8>, mut value: u32) {
    while value >= 0x80 {
        bytes.push(value as u8 | 0x80);
        value >>= 7;
    }
    bytes.push(value as u8);
}

/// Reads an integer from the front of `bytes`, or `None` if it is cut short or too large
fn read_u32(bytes: &mut &[u8]) -> Option<u32> {
    let mut value = 0u32;
    let mut shift = 0;
    while shift < 35 {
        let (byte, rest) = bytes.split_first()?;
        *bytes = rest;
        let bits = (*byte & 0x7f) as u32;
        if shift == 28 && bits > 0xf {
            return None;
        }
        value |= bits << shift;
        if *byte < 0x80 {
            return Some(value);
        }
        shift += 7;
    }
    None
}

#[cfg(test)]
mod tests {
    use super::{CHUNK_COUNT, Cell, CellData, CellTable, FIRST_CHUNK_SIZE, read_u32, write_u32};

    #[test]
    fn positions_are_contiguous() {
        let mut expected = (0, 0);
        for index in 0..(FIRST_CHUNK_SIZE * 16) as u32 {
            let position = CellTable::position(Cell::new(index));
            if position != expected {
                assert_eq!(position, (expected.0 + 1, 0), "at index {index}");
            }
            expected = (position.0, position.1 + 1);
        }
        assert_eq!(CellTable::position(Cell::new(u32::MAX)).0, CHUNK_COUNT - 1);
    }

    #[test]
    fn insert_and_iterate() {
        let table = CellTable::default();
        let cells = [0, 5, 1023, 1024, 3071, 3072, 100_000];
        for index in cells {
            table.insert(Cell::new(index), CellData::new(index));
        }
        for index in cells {
            assert_eq!(table.get(Cell::new(index)).unwrap().computation_id, index);
        }
        assert!(table.get(Cell::new(2)).is_none());
        let found: Vec<_> = table.iter().map(|(cell, _)| cell.index()).collect();
        assert_eq!(found, cells);
    }

    #[test]
    fn reachable_cells() {
        let table = CellTable::default();
        let dependencies = [
            (0, vec![1, 2]),
            (1, vec![2, 3]),
            (2, vec![]),
            (3, vec![1]),
            (4, vec![0]),
        ];
        for (index, dependencies) in dependencies {
            let dependencies = dependencies.into_iter().map(Cell::new).collect();
            table.insert(
                Cell::new(index),
                CellData::with_versions(0, 0, 0, 0, dependencies),
            );
        }

        let reachable = |start| {
            let cells = table.reachable_from(Cell::new(start));
            cells.iter().map(Cell::index).collect::<Vec<_>>()
        };
        assert_eq!(reachable(0), [0, 1, 2, 3]);
        assert_eq!(reachable(2), [2]);
        assert_eq!(reachable(4), [0, 1, 2, 3, 4]);

        let cells = table.reachable_from(Cell::new(3));
        assert!(cells.contains(Cell::new(2)));
        assert!(!cells.contains(Cell::new(0)));
        assert!(!cells.contains(Cell::new(100)));
    }

    #[test]
    fn integers_round_trip() {
        for value in [0, 1, 127, 128, 16_383, 16_384, 0x5432_5243, u32::MAX] {
            let mut bytes = Vec::new();
            write_u32(&mut bytes, value);
            let mut rest = bytes.as_slice();
            assert_eq!(read_u32(&mut rest), Some(value));
            assert!(rest.is_empty());
        }
        // Six bytes, and a fifth byte with bits past the 32nd
        assert_eq!(
            read_u32(&mut [0x80, 0x80, 0x80, 0x80, 0x80, 0].as_slice()),
            None
        );
        assert_eq!(
            read_u32(&mut [0xff, 0xff, 0xff, 0xff, 0x1f].as_slice()),
            None
        );
        assert_eq!(read_u32(&mut [0x80].as_slice()), None);
    }

    #[test]
    fn encode_and_decode() {
        let table = CellTable::default();
        let cells = [0, 5, 1024, 100_000];
        for index in cells {
            let dependencies = (0..index % 40).map(Cell::new).collect();
            let data = CellData::with_versions(u32::MAX - index, 1, 2, index, dependencies);
            table.insert(Cell::new(index), data);
        }

        let bytes = table.encode();
        let decoded = CellTable::decode(&bytes).unwrap();
        for (cell, data) in table.iter() {
            let other = decoded.get(cell).unwrap();
            assert_eq!(other.computation_id, data.computation_id);
            assert_eq!(other.last_updated_version(), 1);
            assert_eq!(other.last_run_version(), 2);
            assert_eq!(other.last_verified_version(), cell.index());
            assert_eq!(other.dependencies(), data.dependencies());
        }
        assert_eq!(decoded.iter().count(), cells.len());

        assert!(CellTable::decode(&bytes[..bytes.len() - 1]).is_none());
        assert!(CellTable::decode(&[]).is_none());
        assert!(CellTable::decode(&[0, 0]).is_none());

        // Cut short between two cells, where only the count shows that one is missing
        let shorter = CellTable::default();
        shorter.insert(
            Cell::new(0),
            CellData::with_versions(u32::MAX, 1, 2, 0, vec![]),
        );
        let first_cell_end = shorter.encode().len();
        assert!(CellTable::decode(&bytes[..first_cell_end]).is_none());
    }

    #[test]
    fn repeated_dependencies_are_kept_once() {
        let data = CellData::new(0);
        for round in 0..2 {
            for index in 0..100 {
                data.add_dependency(Cell::new(index));
                data.add_dependency(Cell::new(index / 2));
            }
            let expected: Vec<_> = (0..100).map(Cell::new).collect();
            assert_eq!(data.dependencies(), expected, "round {round}");
        }

        // Dependencies read from a file have no set built for them yet
        let loaded = CellData::with_versions(0, 0, 0, 0, (0..40).map(Cell::new).collect());
        loaded.add_dependency(Cell::new(3));
        loaded.add_dependency(Cell::new(40));
        assert_eq!(loaded.dependencies().len(), 41);
    }
}
