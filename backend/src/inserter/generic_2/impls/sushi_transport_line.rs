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

struct SushiTransportLines<'a> {
    // TODO: Currently still Sushi here
    lines: &'a mut StableVec<SushiTransportLine>,
}

#[derive(Debug, Clone, Copy)]
pub struct SushiTL;

impl InserterItemSourceKind for SushiTL {
    type Index = (TransportLineBackendID, BeltLenType);

    fn matches(source: ItemSource) -> bool {
        match source {
            ItemSource::SushiLine(_, _) => true,

            _ => false,
        }
    }
}

impl InserterItemDestKind for SushiTL {
    type Index = (TransportLineBackendID, BeltLenType);

    fn matches(dest: ItemDest) -> bool {
        match dest {
            ItemDest::SushiLine(_, _) => true,

            _ => false,
        }
    }
}

impl TryFrom<ItemSource> for (TransportLineBackendID, BeltLenType) {
    type Error = ();

    fn try_from(value: ItemSource) -> Result<Self, Self::Error> {
        match value {
            // FIXME: This should only be a single option, but since pure lines are currently all sushi this is weird like thi
            ItemSource::PureLine(_item, idx, pos) => Ok((idx, pos)),
            ItemSource::SushiLine(idx, pos) => Ok((idx, pos)),
            _ => Err(()),
        }
    }
}

impl TryFrom<ItemDest> for (TransportLineBackendID, BeltLenType) {
    type Error = ();

    fn try_from(value: ItemDest) -> Result<Self, Self::Error> {
        match value {
            // FIXME: This should only be a single option, but since pure lines are currently all sushi this is weird like thi
            ItemDest::PureLine(_item, idx, pos) => Ok((idx, pos)),
            ItemDest::SushiLine(idx, pos) => Ok((idx, pos)),
            _ => Err(()),
        }
    }
}

impl<F: InserterFilter> InserterItemSource<F> for SushiTransportLines<'_> {
    type Kind = SushiTL;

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

impl<F: InserterFilter> InserterItemDest<F> for SushiTransportLines<'_> {
    type Kind = SushiTL;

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
