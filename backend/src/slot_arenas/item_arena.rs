use std::num::NonZero;

use data::item::{Item, ItemCountType, ItemStack};

use crate::{
    chests::ChestBackendID,
    inserter::generic::{
        ItemDestProvider, ItemDestTrait, ItemSourceDestProvider, ItemSourceProvider,
        ItemSourceTrait,
    },
};

#[derive(Debug, Clone, Copy)]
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

impl<'a> ItemSourceDestProvider for SingleItemSlice<'a> {
    type SourceIndex = SingleItemSlotIndex;
    type SourceSingle<'b>
        = (&'b mut ItemCountType, &'b ItemCountType)
    where
        'a: 'b;

    type DestIndex = SingleItemSlotIndex;
    type DestSingle<'b>
        = (&'b mut ItemCountType, &'b ItemCountType)
    where
        'a: 'b;

    fn get_source(&mut self, index: Self::SourceIndex) -> Self::SourceSingle<'_> {
        (
            &mut self.current[index.0 as usize],
            &self.max[index.0 as usize],
        )
    }

    fn get_dest(&mut self, index: Self::DestIndex) -> Self::DestSingle<'_> {
        (
            &mut self.current[index.0 as usize],
            &self.max[index.0 as usize],
        )
    }
}

impl<'a> ItemSourceTrait for (&'a mut ItemCountType, &'a ItemCountType) {
    fn take_single_item(
        &mut self,
        item: Item,
        max_count: NonZero<ItemCountType>,
    ) -> Result<NonZero<ItemCountType>, ()> {
        todo!()
    }

    fn take_one_of_many_items(
        &mut self,
        items: &data::item::item_set::ItemSet,
        max_count: NonZero<ItemCountType>,
    ) -> Option<ItemStack> {
        todo!()
    }
}

impl<'a> ItemDestTrait for (&'a mut ItemCountType, &'a ItemCountType) {
    fn try_put_item_stack(&mut self, stack: ItemStack) -> Result<(), ItemStack> {
        todo!()
    }
}

impl<'a> ItemSourceProvider for SingleItemSlice<'a> {
    type Index = SingleItemSlotIndex;
    type Single<'b>
        = (&'b mut ItemCountType, &'b ItemCountType)
    where
        'a: 'b;

    fn get_source(&mut self, index: Self::Index) -> Self::Single<'_> {
        (
            &mut self.current[index.0 as usize],
            &self.max[index.0 as usize],
        )
    }
}

impl<'a> ItemDestProvider for SingleItemSlice<'a> {
    type Index = SingleItemSlotIndex;
    type Single<'b>
        = (&'b mut ItemCountType, &'b ItemCountType)
    where
        'a: 'b;

    fn get_dest(&mut self, index: Self::Index) -> Self::Single<'_> {
        (
            &mut self.current[index.0 as usize],
            &self.max[index.0 as usize],
        )
    }
}
