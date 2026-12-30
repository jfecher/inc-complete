use scc::{TreeIndex, ebr::Guard};
use serde::ser::SerializeSeq;

use crate::{Cell, CellSet, storage::StorageFor};

use super::Computation;

/// TreeIndexStorage is backed internally by a `scc::TreeIndex`,
/// a type optimized for read-heavy workloads. See [scc's documentation](https://docs.rs/scc/2.3.4/scc/#treeindex)
/// for performance details.
pub struct TreeIndexStorage<K: Computation> {
    key_to_cell: TreeIndex<K, Cell>,
    cell_to_key: TreeIndex<Cell, (K, Option<K::Output>)>,

    insert_lock: parking_lot::Mutex<()>,
}

impl<K: Computation> Default for TreeIndexStorage<K> {
    fn default() -> Self {
        Self {
            key_to_cell: Default::default(),
            cell_to_key: Default::default(),
            insert_lock: Default::default(),
        }
    }
}

impl<K> StorageFor<K> for TreeIndexStorage<K>
where
    K: Clone + Ord + Computation + 'static,
    K::Output: Clone + Eq,
{
    fn get_cell_for_computation(&self, key: &K) -> Option<Cell> {
        self.key_to_cell.peek_with(key, |_, v| *v)
    }

    fn insert_new_cell(&self, cell: Cell, key: K) {
        // key_to_cell must be written last to avoid data races
        self.cell_to_key.insert(cell, (key.clone(), None)).ok();
        self.key_to_cell.insert(key, cell).ok();
    }

    fn get_or_insert_cell(&self, key: K, new_cell: impl FnOnce() -> Cell) -> Cell {
        if let Some(cell) = self.get_cell_for_computation(&key) {
            return cell;
        }

        let _guard = self.insert_lock.lock();
        if let Some(cell) = self.get_cell_for_computation(&key) {
            return cell;
        }

        let cell = new_cell();
        self.insert_new_cell(cell, key);
        cell
    }

    fn try_get_input(&self, cell: Cell) -> Option<K> {
        self.cell_to_key.peek_with(&cell, |_, (k, _)| k.clone())
    }

    fn get_output(&self, cell: Cell) -> Option<K::Output> {
        self.cell_to_key
            .peek_with(&cell, |_, (_, v)| v.clone())
            .unwrap()
    }

    fn has_output(&self, cell: Cell) -> bool {
        self.cell_to_key
            .peek_with(&cell, |_, (_, v)| v.is_some())
            .unwrap()
    }

    fn update_output(&self, cell: Cell, new_value: K::Output) -> bool {
        let changed = K::ASSUME_CHANGED
            || self
                .cell_to_key
                .peek_with(&cell, |_, old_value| {
                    old_value.1.as_ref().is_none_or(|value| *value != new_value)
                })
                .unwrap();

        // TreeIndex is read-optimized so this write will be slow
        if changed {
            let key = self
                .cell_to_key
                .peek_with(&cell, |_, (k, _)| k.clone())
                .unwrap();
            self.cell_to_key.remove(&cell);
            self.cell_to_key.insert(cell, (key, Some(new_value))).ok();
        }

        changed
    }

    fn gc(&mut self, used_cells: &CellSet) {
        let guard = Guard::new();
        for cell in self.cell_to_key.iter(&guard) {
            if !used_cells.contains(*cell.0) {
                self.cell_to_key.remove(cell.0);
            }
        }
        for cell in self.key_to_cell.iter(&guard) {
            if !used_cells.contains(*cell.1) {
                self.key_to_cell.remove(cell.0);
            }
        }
    }
}

impl<K> serde::Serialize for TreeIndexStorage<K>
where
    K: serde::Serialize + Computation + Eq + Clone + 'static,
    K::Output: serde::Serialize + Clone + 'static,
{
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: serde::Serializer,
    {
        let mut seq = serializer.serialize_seq(Some(self.cell_to_key.len()))?;
        let guard = Guard::new();
        for entry in self.cell_to_key.iter(&guard) {
            seq.serialize_element(&entry)?;
        }
        seq.end()
    }
}

impl<'de, K> serde::Deserialize<'de> for TreeIndexStorage<K>
where
    K: serde::Deserialize<'de> + Ord + Computation + Clone + 'static,
    K::Output: serde::Deserialize<'de> + Clone,
{
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        let cell_to_key_vec: Vec<(Cell, (K, Option<K::Output>))> =
            serde::Deserialize::deserialize(deserializer)?;

        let key_to_cell = TreeIndex::new();
        let cell_to_key = TreeIndex::new();

        for (cell, (key, value)) in cell_to_key_vec {
            key_to_cell.insert(key.clone(), cell).ok();
            cell_to_key.insert(cell, (key, value)).ok();
        }

        Ok(TreeIndexStorage {
            cell_to_key,
            key_to_cell,
            insert_lock: Default::default(),
        })
    }
}
