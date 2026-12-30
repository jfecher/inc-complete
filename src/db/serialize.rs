use std::sync::atomic::{AtomicU32, Ordering};

use serde::{
    Deserialize,
    de::{Error, value::SeqAccessDeserializer},
    ser::SerializeStruct,
};

use crate::cell::CellTable;

use super::Db;

impl<Storage> serde::Serialize for Db<Storage>
where
    Storage: serde::Serialize,
{
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: serde::Serializer,
    {
        let version = self.version.load(Ordering::SeqCst);
        let next_cell = self.next_cell.load(Ordering::SeqCst);

        let mut s = serializer.serialize_struct("Db", 4)?;
        s.serialize_field("version", &version)?;
        s.serialize_field("next_cell", &next_cell)?;
        s.serialize_field("cells", &self.cells)?;
        s.serialize_field("storage", &self.storage)?;
        s.end()
    }
}

#[derive(Deserialize)]
#[serde(rename = "Db")]
struct DbDeserialize<Storage> {
    version: u32,
    next_cell: u32,
    cells: CellTable,
    storage: Storage,
}

/// The cells are written as one byte string. Decoding it needs none of the deserializer's
/// generic code, which is slow when the crate using inc-complete is built without optimizations.
impl serde::Serialize for CellTable {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: serde::Serializer,
    {
        serializer.serialize_bytes(&self.encode())
    }
}

impl<'de> serde::Deserialize<'de> for CellTable {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        deserializer.deserialize_bytes(CellsVisitor)
    }
}

struct CellsVisitor;

impl<'de> serde::de::Visitor<'de> for CellsVisitor {
    type Value = CellTable;

    fn expecting(&self, formatter: &mut std::fmt::Formatter) -> std::fmt::Result {
        formatter.write_str("the cells of an inc-complete Db as bytes")
    }

    fn visit_bytes<E: Error>(self, bytes: &[u8]) -> Result<Self::Value, E> {
        let cells = CellTable::decode(bytes);
        cells.ok_or_else(|| E::custom("cells are corrupt or from another version"))
    }

    /// Formats without byte strings, such as JSON, write a sequence of integers instead
    fn visit_seq<A>(self, seq: A) -> Result<Self::Value, A::Error>
    where
        A: serde::de::SeqAccess<'de>,
    {
        let bytes = Vec::<u8>::deserialize(SeqAccessDeserializer::new(seq))?;
        self.visit_bytes(&bytes)
    }
}

impl<'de, Storage> serde::Deserialize<'de> for Db<Storage>
where
    Storage: serde::Deserialize<'de>,
{
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        let db = DbDeserialize::deserialize(deserializer)?;

        Ok(Db {
            cells: db.cells,
            version: AtomicU32::new(db.version),
            next_cell: AtomicU32::new(db.next_cell),
            storage: db.storage,
        })
    }
}
