//! Immutable bytes are build artifacts, separate from runtime types and values.
use super::DataId;
#[derive(Clone, Debug, Default)]
pub struct StaticData {
    entries: Vec<Vec<u8>>,
}
impl StaticData {
    /// Lengths use the source StaticBytes i32 contract. Preserve embedded NULs.
    pub fn insert(&mut self, bytes: Vec<u8>) -> Option<DataId> {
        i32::try_from(bytes.len()).ok()?;
        if let Some(index) = self.entries.iter().position(|e| *e == bytes) {
            return Some(DataId(index));
        }
        let id = DataId(self.entries.len());
        self.entries.push(bytes);
        Some(id)
    }
    pub fn get(&self, id: DataId) -> Option<&[u8]> {
        self.entries.get(id.0).map(Vec::as_slice)
    }
    pub fn entries(&self) -> &[Vec<u8>] {
        &self.entries
    }
}
