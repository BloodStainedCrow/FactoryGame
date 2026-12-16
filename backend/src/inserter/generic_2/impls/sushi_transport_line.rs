use stable_vec::StableVec;

use crate::{
    inserter::generic_2::{
        filters::InserterFilter,
        generic_2::{
            InserterItemDest, InserterItemDestKind, InserterItemSource, InserterItemSourceKind,
        },
    },
    transport_lines::{BeltLenType, SushiTransportLine},
};

struct SushiTransportLines<'a> {
    // TODO: Currently still Sushi here
    lines: &'a mut StableVec<SushiTransportLine>,
}

#[derive(Debug, Clone, Copy)]
pub struct SushiTL;

impl InserterItemSourceKind for SushiTL {
    type Index = (u32, BeltLenType);
}

impl InserterItemDestKind for SushiTL {
    type Index = (u32, BeltLenType);
}

impl<F: InserterFilter> InserterItemSource<F> for SushiTransportLines<'_> {
    type Kind = SushiTL;

    fn try_take_all_or_wait(
        &mut self,
        (line, pos): <Self::Kind as InserterItemSourceKind>::Index,
        count: std::num::NonZero<data::item::ItemCountType>,
        filter: &F,
    ) -> Result<F::ItemIdent, bool> {
        let line = &mut self.lines[line as usize];

        todo!()
    }
}

impl<F: InserterFilter> InserterItemDest<F> for SushiTransportLines<'_> {
    type Kind = SushiTL;

    fn try_insert_all_or_wait(
        &mut self,
        (line, pos): <Self::Kind as InserterItemDestKind>::Index,
        count: std::num::NonZero<data::item::ItemCountType>,
        content: <F as InserterFilter>::ItemIdent,
    ) -> Result<(), bool> {
        let line = &mut self.lines[line as usize];

        todo!()
    }
}
