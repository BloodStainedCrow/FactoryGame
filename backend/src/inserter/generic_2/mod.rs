use std::num::NonZero;

use data::item::item_set::ItemSet;
use data::item::{Item, ItemCountType, ItemStack};
use middle_indices::InserterMiddleID;

pub(crate) use generic_2::InserterStore;
pub(crate) use generic_2::InserterStoreTrait;
pub(crate) use generic_2::{InserterItemDestKind, InserterItemSourceKind};

use crate::{
    power_grid::inserter::InserterBackendID,
    slot_arenas::item_arena::SingleItemSlotIndex,
    transport_lines::{BeltLenType, TransportLineBackendID},
};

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

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum ItemSource {
    Single(Item, SingleItemSlotIndex),
    SushiChest(u32),
    SushiLine(TransportLineBackendID, BeltLenType),
    PureLine(Item, TransportLineBackendID, BeltLenType),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum ItemDest {
    Single(Item, SingleItemSlotIndex),
    SushiChest(u32),
    SushiLine(TransportLineBackendID, BeltLenType),
    PureLine(Item, TransportLineBackendID, BeltLenType),
}

#[derive(Debug, PartialEq, Eq)]
pub(crate) enum ItemFilter {
    Single(Item),
    Multi(ItemSet),
}
