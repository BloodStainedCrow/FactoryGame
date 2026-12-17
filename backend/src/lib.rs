#![feature(int_roundings)]
#![feature(deque_extend_front)]
#![feature(min_adt_const_params)]

use stable_vec::StableVec;

use crate::{
    chests::sushi::SushiChest, power_grid::PowerGrid, transport_lines::TransportLineStore,
};

pub mod chests;
pub mod graph_changes;
mod inserter;
pub mod liquid;
pub mod power_grid;
pub mod slot_arenas;
pub mod train;
pub mod transport_lines;

#[derive(Debug, Clone)]
pub struct Backend {
    power_grids: StableVec<PowerGrid>,
    sushi_chests: StableVec<SushiChest>,
    transport_lines: TransportLineStore,
}

#[derive(Debug)]
pub struct RelocationInfo<MiddleID, BackendID> {
    pub middle: MiddleID,
    pub new_backend: BackendID,
}

#[derive(Debug)]
pub enum AdditionResult<MiddleID, BackendID> {
    Added {
        new_id: BackendID,
        relocations: Vec<RelocationInfo<MiddleID, BackendID>>,
    },
    Failed {
        info: !,
    },
}

impl Backend {
    #[must_use]
    pub fn new() -> Self {
        Self {
            power_grids: StableVec::new(),
            sushi_chests: StableVec::new(),
            transport_lines: TransportLineStore::new(),
        }
    }
}

impl Default for Backend {
    fn default() -> Self {
        Self::new()
    }
}

#[cfg(test)]
mod tests {}
