use std::{collections::BTreeSet, marker::PhantomData};

use dashmap::DashMap;
use serde::{Deserialize, Serialize, ser::SerializeSeq};

use crate::{Cell, CellSet, Computation, Run, Storage, StorageFor};

/// An accumulator is a collection which can accumulate a given cell key associated with multiple
/// values of a given type. `Accumulator<MyItem>` is an example of such a type.
///
/// This is most often a hashmap or similar map
pub trait Accumulate<Item> {
    /// Push an item to the context of the given cell
    fn accumulate(&self, cell: Cell, item: Item);

    /// Retrieve all items associated with the given cell.
    /// Note that this should only include the exact cell given, not any
    /// values accumulated from dependencies.
    fn get_accumulated<Items>(&self, cell: Cell) -> Items
    where
        Items: FromIterator<Item>;

    /// Add the items of every cell in `cells` to `items`, in no particular order.
    ///
    /// The default implementation calls [Accumulate::get_accumulated] on each cell. A collection
    /// holding items for few cells should go through those instead.
    fn extend_accumulated<Items>(&self, cells: &CellSet, items: &mut Items)
    where
        Items: Extend<Item>,
    {
        for cell in cells.iter() {
            items.extend(self.get_accumulated::<Vec<Item>>(cell));
        }
    }
}

pub struct Accumulator<Item> {
    map: DashMap<Cell, Vec<Item>, rustc_hash::FxBuildHasher>,
}

impl<Item> Default for Accumulator<Item> {
    fn default() -> Self {
        Self {
            map: Default::default(),
        }
    }
}

impl<Item> Accumulator<Item> {
    pub fn clear(&self, cell: Cell) {
        // Avoid `remove`'s lock in the common case when nothing was accumulated in this cell
        if self.map.contains_key(&cell) {
            self.map.remove(&cell);
        }
    }
}

impl<Item: Clone> Accumulate<Item> for Accumulator<Item> {
    fn accumulate(&self, cell: Cell, item: Item) {
        self.map.entry(cell).or_default().push(item);
    }

    fn get_accumulated<Items>(&self, cell: Cell) -> Items
    where
        Items: FromIterator<Item>,
    {
        if let Some(items) = self.map.get(&cell) {
            FromIterator::from_iter(items.iter().cloned())
        } else {
            FromIterator::from_iter(std::iter::empty())
        }
    }

    fn extend_accumulated<Items>(&self, cells: &CellSet, items: &mut Items)
    where
        Items: Extend<Item>,
    {
        for entry in self.map.iter() {
            if cells.contains(*entry.key()) {
                items.extend(entry.value().iter().cloned());
            }
        }
    }
}

#[derive(Serialize, Deserialize, Debug, Copy, Clone, PartialEq, Eq, Hash, PartialOrd, Ord)]
#[serde(transparent)]
pub struct Accumulated<Item> {
    cell: Cell,
    _item: std::marker::PhantomData<Item>,
}

impl<Item> Accumulated<Item> {
    pub(crate) fn new(cell: Cell) -> Self {
        Self {
            cell,
            _item: PhantomData,
        }
    }
}

// Arbitrary semi-random value meant to not be easily accidentally used for ids in user code.
// Must be unique across all computation IDs.
pub(crate) const ACCUMULATED_COMPUTATION_ID: u32 = 0x54325243;

impl<Item: 'static> Computation for Accumulated<Item> {
    type Output = BTreeSet<Item>;
    const ASSUME_CHANGED: bool = false;

    fn computation_id() -> u32 {
        ACCUMULATED_COMPUTATION_ID
    }
}

impl<S, Item> Run<S> for Accumulated<Item>
where
    Item: 'static + Ord,
    S: Storage + StorageFor<Accumulated<Item>> + Accumulate<Item>,
{
    fn run(&self, db: &crate::DbHandle<S>) -> Self::Output {
        db.get_accumulated_with_cell(self.cell)
    }
}

impl<Item: Serialize + Clone> Serialize for Accumulator<Item> {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: serde::Serializer,
    {
        // This should be faster than serializing a `Vec<(Cell, Vec<Item>)>`
        let mut seq = serializer.serialize_seq(Some(self.map.len()))?;
        for entry in self.map.iter() {
            seq.serialize_element(&(entry.key(), entry.value()))?;
        }
        seq.end()
    }
}

impl<'de, Item: Deserialize<'de>> Deserialize<'de> for Accumulator<Item> {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        let vec: Vec<(Cell, Vec<Item>)> = Deserialize::deserialize(deserializer)?;
        let map = vec.into_iter().collect();
        Ok(Accumulator { map })
    }
}

#[cfg(test)]
mod tests {
    use std::collections::BTreeSet;

    use super::{Accumulate, Accumulator};
    use crate::{Cell, CellSet};

    /// An accumulator which leaves `extend_accumulated` to its default
    struct PerCell(Accumulator<u32>);

    impl Accumulate<u32> for PerCell {
        fn accumulate(&self, cell: Cell, item: u32) {
            self.0.accumulate(cell, item)
        }

        fn get_accumulated<Items: FromIterator<u32>>(&self, cell: Cell) -> Items {
            self.0.get_accumulated(cell)
        }
    }

    #[test]
    fn extend_accumulated_takes_only_the_given_cells() {
        let cells: CellSet = [0, 2, 3].into_iter().map(Cell::new).collect();

        let accumulator = PerCell(Accumulator::default());
        for index in 0..4 {
            accumulator.accumulate(Cell::new(index), index * 10);
            accumulator.accumulate(Cell::new(index), index * 10 + 1);
        }

        let expected = BTreeSet::from([0, 1, 20, 21, 30, 31]);

        let mut items = BTreeSet::new();
        accumulator.extend_accumulated(&cells, &mut items);
        assert_eq!(items, expected);

        let mut items = BTreeSet::new();
        accumulator.0.extend_accumulated(&cells, &mut items);
        assert_eq!(items, expected);
    }
}
