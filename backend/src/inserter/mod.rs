use data::item::ItemCountType;

pub use generic_2 as generic;

pub mod bucket;
pub mod generic_2;
mod power_tick;
mod pure;

struct AssemblerWaitlistToken {
    kind: u16,
    hand_or_waiting: ItemCountType,
    index: u32,
}
