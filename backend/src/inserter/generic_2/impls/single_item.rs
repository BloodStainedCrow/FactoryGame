use crate::{
    inserter::generic_2::{
        ItemDest, ItemSource,
        filters::InserterFilter,
        generic_2::{
            InserterItemDest, InserterItemDestKind, InserterItemSource, InserterItemSourceKind,
        },
    },
    slot_arenas::item_arena::{SingleItemSlice, SingleItemSlotIndex},
};

#[derive(Debug, Clone, Copy)]
pub struct SingleItem;

impl InserterItemSourceKind for SingleItem {
    type Index = SingleItemSlotIndex;

    fn matches(source: ItemSource) -> bool {
        match source {
            // FIXME: Do I need to match the item?
            ItemSource::Single(_, _) => true,

            _ => false,
        }
    }
}

impl InserterItemDestKind for SingleItem {
    type Index = SingleItemSlotIndex;

    fn matches(dest: ItemDest) -> bool {
        match dest {
            // FIXME: Do I need to match the item?
            ItemDest::Single(_, _) => true,

            _ => false,
        }
    }
}

impl TryFrom<ItemSource> for SingleItemSlotIndex {
    type Error = ();

    fn try_from(value: ItemSource) -> Result<Self, Self::Error> {
        match value {
            ItemSource::Single(_, single_item_slot_index) => Ok(single_item_slot_index),
            _ => Err(()),
        }
    }
}

impl TryFrom<ItemDest> for SingleItemSlotIndex {
    type Error = ();

    fn try_from(value: ItemDest) -> Result<Self, Self::Error> {
        match value {
            ItemDest::Single(_, single_item_slot_index) => Ok(single_item_slot_index),
            _ => Err(()),
        }
    }
}

impl<F: InserterFilter> InserterItemSource<F> for SingleItemSlice<'_> {
    type Kind = SingleItem;

    fn try_take_all_or_wait(
        &mut self,
        index: <Self::Kind as InserterItemSourceKind>::Index,
        count: std::num::NonZero<data::item::ItemCountType>,
        filter: &F,
    ) -> Result<F::ItemIdent, bool> {
        debug_assert!(filter.test(todo!("self.item")));
        todo!()
    }
}

impl<F: InserterFilter> InserterItemDest<F> for SingleItemSlice<'_> {
    type Kind = SingleItem;

    fn try_insert_all_or_wait(
        &mut self,
        index: <Self::Kind as InserterItemDestKind>::Index,
        count: std::num::NonZero<data::item::ItemCountType>,
        content: <F as InserterFilter>::ItemIdent,
    ) -> Result<(), bool> {
        todo!()
    }
}
