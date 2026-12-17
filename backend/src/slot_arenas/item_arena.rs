use data::item::{Item, ItemCountType};

use crate::chests::ChestBackendID;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SingleItemSlotIndex(u32);

impl SingleItemSlotIndex {
    pub fn invalid() -> Self {
        Self(u32::MAX)
    }

    pub fn for_pure_chest(_item: Item, id: ChestBackendID) -> Self {
        Self(id.0)
    }
}

pub struct SingleItemSlice<'a> {
    pub current: &'a mut [ItemCountType],
    pub max: &'a [ItemCountType],
    pub inserter_wait_list: &'a mut [!],
}
