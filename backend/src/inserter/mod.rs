use data::item::ItemCountType;

pub mod bucket;
pub mod generic;
mod generic_2;
pub mod kinds;
mod power_tick;
mod pure;

struct AssemblerWaitlistToken {
    kind: u16,
    hand_or_waiting: ItemCountType,
    index: u32,
}
