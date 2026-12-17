use data::item::item_set::ItemSet;
use middle_indices::TransportLineMiddleID;
use stable_vec::StableVec;

use crate::{AdditionResult, Backend};

mod pure;
mod sushi;

pub type BeltLenType = u32;

pub(crate) use sushi::SushiTransportLine;

#[derive(Debug, Clone)]
pub(super) struct TransportLineStore {
    sushi: StableVec<SushiTransportLine>,
}

pub struct TransportLineAdditionInfo {
    pub length: BeltLenType,
    pub items: ItemSet,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub struct FullTransportLineIdentifier<'a> {
    pub id: TransportLineBackendID,
    pub items: &'a ItemSet,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub struct TransportLineBackendID(pub(crate) u32);

#[derive(Debug, Clone, Copy)]
pub enum TransportLineEnd {
    Front,
    Back,
}

impl TransportLineStore {
    pub fn new() -> Self {
        Self {
            sushi: vec![].into(),
        }
    }

    fn add_transport_line(&mut self, info: &TransportLineAdditionInfo) -> TransportLineBackendID {
        self.add_transport_line_internal(SushiTransportLine::new(info.length))
    }

    fn add_transport_line_internal(&mut self, sushi: SushiTransportLine) -> TransportLineBackendID {
        let index = self.sushi.push(sushi);

        TransportLineBackendID(
            index
                .try_into()
                .expect("More than u32::MAX transport lines"),
        )
    }

    fn remove_transport_line(&mut self, ident: FullTransportLineIdentifier) -> SushiTransportLine {
        self.sushi
            .remove(ident.id.0 as usize)
            .expect("Tried to remove non-existant transport line")
    }

    fn make_circular(&mut self, ident: FullTransportLineIdentifier) {
        self.sushi[ident.id.0 as usize].make_circular();
    }

    fn merge_transport_lines(
        &mut self,
        front: FullTransportLineIdentifier,
        removed_back: FullTransportLineIdentifier,
    ) {
        let removed = self.remove_transport_line(removed_back);
        self.sushi[front.id.0 as usize].merge(removed);
    }

    pub fn extend_transport_line(
        &mut self,
        ident: FullTransportLineIdentifier,
        side: TransportLineEnd,
        amount: BeltLenType,
    ) {
        self.sushi[ident.id.0 as usize].extend(side, amount);
    }
}

impl Backend {
    pub fn add_transport_line(
        &mut self,
        info: &TransportLineAdditionInfo,
    ) -> AdditionResult<TransportLineMiddleID, TransportLineBackendID> {
        let id = self.transport_lines.add_transport_line(info);

        AdditionResult::Added {
            new_id: id,
            relocations: vec![],
        }
    }

    pub fn make_circular(&mut self, ident: FullTransportLineIdentifier) {
        self.transport_lines.make_circular(ident);
    }

    pub(crate) fn add_transport_line_internal(
        &mut self,
        state: SushiTransportLine,
    ) -> AdditionResult<TransportLineMiddleID, TransportLineBackendID> {
        let id = self.transport_lines.add_transport_line_internal(state);

        AdditionResult::Added {
            new_id: id,
            relocations: vec![],
        }
    }

    pub(crate) fn remove_transport_line_internal(
        &mut self,
        ident: FullTransportLineIdentifier,
    ) -> SushiTransportLine {
        self.transport_lines.remove_transport_line(ident)
    }

    /// CORRECTNESS: The caller is responsible for moving all inserters from the `removed_back` line!
    pub fn merge_transport_lines(
        &mut self,
        front: FullTransportLineIdentifier,
        removed_back: FullTransportLineIdentifier,
    ) {
        self.transport_lines
            .merge_transport_lines(front, removed_back);
    }

    /// CORRECTNESS: The caller is responsible for moving all inserters from the `removed_back` line!
    pub fn extend_transport_line(
        &mut self,
        ident: FullTransportLineIdentifier,
        side: TransportLineEnd,
        amount: BeltLenType,
    ) {
        self.transport_lines
            .extend_transport_line(ident, side, amount);
    }
}
