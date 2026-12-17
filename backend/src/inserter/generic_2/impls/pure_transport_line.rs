use stable_vec::StableVec;

use crate::{
    inserter::generic_2::{
        ItemDest, ItemSource,
        filters::InserterFilter,
        generic_2::{
            InserterItemDest, InserterItemDestKind, InserterItemSource, InserterItemSourceKind,
        },
    },
    transport_lines::{BeltLenType, SushiTransportLine, TransportLineBackendID},
};

struct PureTransportLines<'a> {
    // TODO: Currently still Sushi here
    lines: &'a mut StableVec<SushiTransportLine>,
}

#[derive(Debug, Clone, Copy)]
pub struct PureTL;

impl InserterItemSourceKind for PureTL {
    type Index = (TransportLineBackendID, BeltLenType);

    fn matches(source: ItemSource) -> bool {
        match source {
            // FIXME: Do I need to match the item?
            ItemSource::PureLine(_, _, _) => true,

            _ => false,
        }
    }
}

impl InserterItemDestKind for PureTL {
    type Index = (TransportLineBackendID, BeltLenType);

    fn matches(dest: ItemDest) -> bool {
        match dest {
            // FIXME: Do I need to match the item?
            ItemDest::PureLine(_, _, _) => true,

            _ => false,
        }
    }
}

impl<F: InserterFilter> InserterItemSource<F> for PureTransportLines<'_> {
    type Kind = PureTL;

    fn try_take_all_or_wait(
        &mut self,
        (line, pos): <Self::Kind as InserterItemSourceKind>::Index,
        count: std::num::NonZero<data::item::ItemCountType>,
        filter: &F,
    ) -> Result<F::ItemIdent, bool> {
        let line = &mut self.lines[line.0 as usize];

        todo!()
    }
}

impl<F: InserterFilter> InserterItemDest<F> for PureTransportLines<'_> {
    type Kind = PureTL;

    fn try_insert_all_or_wait(
        &mut self,
        (line, pos): <Self::Kind as InserterItemDestKind>::Index,
        count: std::num::NonZero<data::item::ItemCountType>,
        content: <F as InserterFilter>::ItemIdent,
    ) -> Result<(), bool> {
        let line = &mut self.lines[line.0 as usize];

        todo!()
    }
}
