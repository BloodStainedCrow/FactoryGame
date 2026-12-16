use crate::{
    inserter::generic_2::{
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
}

impl InserterItemDestKind for SingleItem {
    type Index = SingleItemSlotIndex;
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
