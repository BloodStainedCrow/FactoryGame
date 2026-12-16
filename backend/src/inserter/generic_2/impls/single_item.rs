use crate::{
    inserter::generic_2::{
        filters::InserterFilter,
        generic_2::{InserterItemDest, InserterItemSource},
    },
    slot_arenas::item_arena::{SingleItemSlice, SingleItemSlotIndex},
};

impl<F: InserterFilter> InserterItemSource<F> for SingleItemSlice<'_> {
    type Index = SingleItemSlotIndex;

    fn try_take_all_or_wait(
        &mut self,
        index: Self::Index,
        count: std::num::NonZero<data::item::ItemCountType>,
        filter: &F,
    ) -> Result<F::ItemIdent, bool> {
        debug_assert!(filter.test(todo!("self.item")));
        todo!()
    }
}

impl<F: InserterFilter> InserterItemDest<F> for SingleItemSlice<'_> {
    type Index = SingleItemSlotIndex;

    fn try_insert_all_or_wait(
        &mut self,
        index: Self::Index,
        count: std::num::NonZero<data::item::ItemCountType>,
        content: <F as InserterFilter>::ItemIdent,
    ) -> Result<(), bool> {
        todo!()
    }
}
