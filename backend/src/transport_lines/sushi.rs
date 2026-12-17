use std::collections::VecDeque;

use data::item::Item;
use itertools::repeat_n;

use crate::transport_lines::{BeltLenType, TransportLineEnd};

#[derive(Debug, Clone, serde::Deserialize, serde::Serialize)]
pub struct SushiTransportLine {
    is_circular: bool,
    locs: VecDeque<Option<Item>>,
}

impl SushiTransportLine {
    pub(super) fn new(length: BeltLenType) -> Self {
        Self {
            is_circular: false,
            locs: vec![None; length as usize].into(),
        }
    }

    pub(super) fn make_circular(&mut self) {
        self.is_circular = true;
    }

    pub(super) fn merge(&mut self, back: Self) {
        assert!(!self.is_circular);
        assert!(!back.is_circular);

        self.locs.extend(back.locs);
    }

    pub(super) fn extend(&mut self, side: TransportLineEnd, amount: BeltLenType) {
        assert!(!self.is_circular);

        match side {
            TransportLineEnd::Front => {
                self.locs.extend_front(repeat_n(None, amount as usize));
            },
            TransportLineEnd::Back => {
                self.locs.extend(repeat_n(None, amount as usize));
            },
        }
    }
}
