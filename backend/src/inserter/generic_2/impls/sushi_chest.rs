use std::marker::PhantomData;

use crate::inserter::generic_2::{
    ItemDest, ItemSource,
    filters::InserterFilter,
    generic_2::{
        InserterItemDest, InserterItemDestKind, InserterItemSource, InserterItemSourceKind,
    },
};

struct SushiChests<'a> {
    data: PhantomData<&'a ()>,
}

#[derive(Debug, Clone, Copy)]
pub struct SushiChest;

impl InserterItemSourceKind for SushiChest {
    type Index = u32;

    fn matches(source: ItemSource) -> bool {
        match source {
            ItemSource::SushiLine(_, _) => true,

            _ => false,
        }
    }
}

impl InserterItemDestKind for SushiChest {
    type Index = u32;

    fn matches(dest: ItemDest) -> bool {
        match dest {
            ItemDest::SushiLine(_, _) => true,

            _ => false,
        }
    }
}

impl TryFrom<ItemSource> for u32 {
    type Error = ();

    fn try_from(value: ItemSource) -> Result<Self, Self::Error> {
        match value {
            ItemSource::SushiChest(idx) => Ok(idx),
            _ => Err(()),
        }
    }
}

impl TryFrom<ItemDest> for u32 {
    type Error = ();

    fn try_from(value: ItemDest) -> Result<Self, Self::Error> {
        match value {
            ItemDest::SushiChest(idx) => Ok(idx),
            _ => Err(()),
        }
    }
}

impl<F: InserterFilter> InserterItemSource<F> for SushiChests<'_> {
    type Kind = SushiChest;

    fn try_take_all_or_wait(
        &mut self,
        idx: <Self::Kind as InserterItemSourceKind>::Index,
        count: std::num::NonZero<data::item::ItemCountType>,
        filter: &F,
    ) -> Result<F::ItemIdent, bool> {
        todo!()
    }
}

impl<F: InserterFilter> InserterItemDest<F> for SushiChests<'_> {
    type Kind = SushiChest;

    fn try_insert_all_or_wait(
        &mut self,
        idx: <Self::Kind as InserterItemDestKind>::Index,
        count: std::num::NonZero<data::item::ItemCountType>,
        content: <F as InserterFilter>::ItemIdent,
    ) -> Result<(), bool> {
        todo!()
    }
}
