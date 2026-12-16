use stable_vec::StableVec;

use crate::{
    inserter::generic_2::{
        filters::InserterFilter,
        generic_2::{InserterItemDest, InserterItemSource},
    },
    transport_lines::{BeltLenType, SushiTransportLine},
};

struct SushiTransportLines<'a> {
    // TODO: Currently still Sushi here
    lines: &'a mut StableVec<SushiTransportLine>,
}

impl<F: InserterFilter> InserterItemSource<F> for SushiTransportLines<'_> {
    type Index = (u32, BeltLenType);

    fn try_take_all_or_wait(
        &mut self,
        (line, pos): Self::Index,
        count: std::num::NonZero<data::item::ItemCountType>,
        filter: &F,
    ) -> Result<F::ItemIdent, bool> {
        let line = &mut self.lines[line as usize];

        todo!()
    }
}

impl<F: InserterFilter> InserterItemDest<F> for SushiTransportLines<'_> {
    type Index = (u32, BeltLenType);

    fn try_insert_all_or_wait(
        &mut self,
        (line, pos): Self::Index,
        count: std::num::NonZero<data::item::ItemCountType>,
        content: <F as InserterFilter>::ItemIdent,
    ) -> Result<(), bool> {
        let line = &mut self.lines[line as usize];

        todo!()
    }
}
