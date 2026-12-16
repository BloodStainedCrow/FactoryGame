use std::num::NonZero;

use data::item::{Item, ItemCountType, ItemStack};
use middle_indices::InserterMiddleID;

pub(crate) use generic_2::InserterStore;

use crate::power_grid::inserter::InserterBackendID;

pub(crate) mod filters;
mod generic_2;
pub(crate) mod impls;

#[derive(Debug, Clone)]
pub struct CanonicalInserter {
    pub middle_id: InserterMiddleID,
    pub movetime: u16,
    pub hand: Option<ItemStack>,
    pub hand_size: NonZero<ItemCountType>,
}

pub enum InserterRenderState<Hand> {
    WaitingForItems(Hand),
    FullAndMovingOut(Hand, f32),
    WaitingForSpaceInDestination(Hand),
    EmptyAndMovingBack(f32),
}

struct ReinsertionToken {
    item: Item,
    dir: WaitlistDir,
    inserter_id: InserterBackendID,
    hand_size: NonZero<ItemCountType>,
}

enum WaitlistDir {
    WaitingForItems,
    WaitingForSpace,
}
