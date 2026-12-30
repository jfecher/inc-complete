use serde::{Deserialize, ser::SerializeStruct};

use super::{Computation, StorageFor};
use crate::{Cell, CellSet};

/// Helper to store a simple computation type which has no fields and thus
/// does not require a map to cache each possible value.
///
/// Examples include `struct SourceFile;` or `struct Time;`
pub struct SingletonStorage<K: Computation> {
    cell: std::sync::OnceLock<Cell>,
    key: std::sync::OnceLock<K>,
    value: std::sync::Mutex<Option<K::Output>>,
}

impl<K: Computation> Default for SingletonStorage<K> {
    fn default() -> Self {
        Self {
            cell: Default::default(),
            value: Default::default(),
            key: Default::default(),
        }
    }
}

impl<K> StorageFor<K> for SingletonStorage<K>
where
    K: Computation + Clone,
    K::Output: Eq + Clone,
{
    fn get_cell_for_computation(&self, _: &K) -> Option<Cell> {
        self.cell.get().copied()
    }

    fn insert_new_cell(&self, cell: Cell, key: K) {
        // self.cell must be written last to avoid data races
        let result = self.key.set(key);
        result.unwrap_or_else(|_| panic!("insert_new_cell: cell already initialized"));
        assert!(
            self.cell.set(cell).is_ok(),
            "Overwriting previous singleton value - are you using SingleStorage<{}> with a non-singleton type?",
            std::any::type_name::<K>()
        );
    }

    fn get_or_insert_cell(&self, key: K, new_cell: impl FnOnce() -> Cell) -> Cell {
        *self.cell.get_or_init(|| {
            // self.key must be set before self.cell is visible to other threads
            let result = self.key.set(key);
            result.unwrap_or_else(|_| panic!("get_or_insert_cell: key already initialized"));
            new_cell()
        })
    }

    fn try_get_input(&self, cell: Cell) -> Option<K> {
        if cell == self.cell.get().cloned()? {
            self.key.get().cloned()
        } else {
            None
        }
    }

    fn get_input(&self, _: Cell) -> K {
        self.key.get().cloned().unwrap()
    }

    fn get_output(&self, _: Cell) -> Option<K::Output> {
        self.value.lock().unwrap().clone()
    }

    fn has_output(&self, _: Cell) -> bool {
        self.value.lock().unwrap().is_some()
    }

    fn update_output(&self, _: Cell, new_value: K::Output) -> bool {
        let mut guard = self.value.lock().unwrap();
        let changed = K::ASSUME_CHANGED || guard.as_ref().is_none_or(|value| *value != new_value);
        *guard = Some(new_value);
        changed
    }

    fn gc(&mut self, used_cells: &CellSet) {
        if let Some(this_cell) = self.cell.get() {
            if !used_cells.contains(*this_cell) {
                if let Ok(val) = self.value.get_mut() {
                    *val = None;
                }
            }
        }
    }
}

impl<K> serde::Serialize for SingletonStorage<K>
where
    K: serde::Serialize + Computation,
    K::Output: serde::Serialize,
{
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: serde::Serializer,
    {
        let mut s = serializer.serialize_struct("SingletonStorage", 3)?;
        s.serialize_field("cell", &self.cell.get())?;
        s.serialize_field("key", &self.key.get())?;
        let guard = self.value.lock().unwrap();

        // When users store unit values in a singleton, this leads to `self.value`
        // being `Some(())` or `None` which tagless encodings can't differentiate.
        // So we wrap in a single element tuple to tell them apart.
        s.serialize_field("value", &guard.as_ref().map(|value| (value,)))?;
        s.end()
    }
}

impl<'de, K> serde::Deserialize<'de> for SingletonStorage<K>
where
    K: serde::Deserialize<'de> + Computation,
    K::Output: serde::Deserialize<'de>,
{
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        let wrapper: SerializeWrapper<K> = Deserialize::deserialize(deserializer)?;
        Ok(wrapper.into_storage())
    }
}

#[derive(Deserialize)]
struct SerializeWrapper<K: Computation> {
    #[serde(default)]
    cell: Option<Cell>,

    // Serde complains we need a `K: Default` without this, but that shouldn't be necessary.
    #[serde(default = "none")]
    key: Option<K>,

    #[serde(default)]
    #[serde(bound = "K::Output: Deserialize<'de>")]
    value: Option<(K::Output,)>,
}

fn none<T>() -> Option<T> {
    None
}

impl<K: Computation> SerializeWrapper<K> {
    fn into_storage(self) -> SingletonStorage<K> {
        let cell = match self.cell {
            Some(cell) => std::sync::OnceLock::from(cell),
            None => std::sync::OnceLock::new(),
        };
        let key = match self.key {
            Some(key) => std::sync::OnceLock::from(key),
            None => std::sync::OnceLock::new(),
        };
        let value = std::sync::Mutex::new(self.value.map(|(value,)| value));
        SingletonStorage { cell, key, value }
    }
}
