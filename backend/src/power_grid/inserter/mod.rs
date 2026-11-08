use std::num::NonZero;

use data::item::{Item, ItemCountType, ItemStack, item_set::ItemSet};
use itertools::Itertools;
use middle_indices::InserterMiddleID;

use crate::{
    AdditionResult, Backend,
    inserter::generic::{CanonicalInserter, InserterRenderState},
    power_grid::{
        PowerGridBackendID,
        inserter::conn::{BackendInserterConnection, InserterConnection},
    },
    slot_arenas::item_arena::SingleItemSlotIndex,
    transport_lines::{BeltLenType, TransportLineBackendID},
};

pub mod conn;
pub(crate) mod store;

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct InserterBackendID(pub(crate) u32);

#[derive(Debug)]
pub struct InserterAdditionInfo<'a> {
    pub power_grid: PowerGridBackendID,
    pub middle_id: InserterMiddleID,

    pub source: Vec<BackendInserterConnection<'a>>,
    pub dest: Option<BackendInserterConnection<'a>>,
    pub items: ItemSet,
    // TODO: Stats
    pub movetime: u16,
    pub hand_size: NonZero<ItemCountType>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub struct FullInserterIdentifier<'a> {
    pub grid: PowerGridBackendID,
    pub inserter_id: InserterBackendID,
    pub inferred_items: &'a ItemSet,
    pub source: [Option<BackendInserterConnection<'a>>; 2],
    pub dest: Option<BackendInserterConnection<'a>>,
    pub movetime: u16,
}

impl Backend {
    pub fn add_inserter(
        &mut self,
        info: &InserterAdditionInfo,
    ) -> AdditionResult<InserterMiddleID, InserterBackendID> {
        self.add_inserter_internal(
            info.power_grid,
            &InserterKind::from_addition(info),
            CanonicalInserter {
                middle_id: info.middle_id,
                movetime: info.movetime,
                hand: None,
                hand_size: info.hand_size,
            },
        )
    }

    pub(crate) fn add_inserter_internal(
        &mut self,
        grid: PowerGridBackendID,
        kind: &InserterKind,
        data: CanonicalInserter,
    ) -> AdditionResult<InserterMiddleID, InserterBackendID> {
        let power_grid = &mut self.power_grids[grid.0 as usize];

        let new_id = power_grid.inserters.add_inserter(kind, data);

        AdditionResult::Added {
            new_id,
            relocations: vec![],
        }
    }

    pub fn remove_inserter(&mut self, inserter: FullInserterIdentifier) {
        let (state, _kind) = self.remove_inserter_internal(inserter);

        // FIXME: return state info
    }

    pub(crate) fn remove_inserter_internal(
        &mut self,
        inserter: FullInserterIdentifier,
    ) -> (CanonicalInserter, InserterKind) {
        let grid = &mut self.power_grids[inserter.grid.0 as usize];

        let kind = InserterKind::from_ident(inserter);
        let state = grid.inserters.remove_inserter(inserter.inserter_id, &kind);

        (state, kind)
    }

    pub fn move_inserter_into_new_grid(
        &mut self,
        inserter: FullInserterIdentifier,
        new_grid: PowerGridBackendID,
    ) -> AdditionResult<InserterMiddleID, InserterBackendID> {
        let (state, kind) = self.remove_inserter_internal(inserter);

        self.add_inserter_internal(new_grid, &kind, state)
    }

    pub(super) fn move_inserter_into_new_grid_internal(
        &mut self,
        inserter: FullInserterIdentifier,
        new_grid: PowerGridBackendID,
    ) -> (
        InserterMiddleID,
        AdditionResult<InserterMiddleID, InserterBackendID>,
    ) {
        let (state, kind) = self.remove_inserter_internal(inserter);

        (
            state.middle_id,
            self.add_inserter_internal(new_grid, &kind, state),
        )
    }

    #[must_use]
    pub fn get_inserter_state(
        &self,
        inserter: FullInserterIdentifier,
    ) -> InserterRenderState<Option<ItemStack>> {
        let grid = &self.power_grids[inserter.grid.0 as usize];

        grid.inserters
            .get_inserter_state(inserter.inserter_id, &InserterKind::from_ident(inserter))
    }

    pub fn change_inserter_conn(
        &mut self,
        ident: FullInserterIdentifier,
        new_info: &InserterAdditionInfo,
    ) -> AdditionResult<InserterMiddleID, InserterBackendID> {
        let (info, _old_kind) = self.remove_inserter_internal(ident);

        self.add_inserter_internal(
            new_info.power_grid,
            &InserterKind::from_addition(new_info),
            info,
        )
    }
}

// TODO: Move this
#[derive(Debug)]
pub enum InserterKind {
    EmptyInserter {},

    OneToOneSingleItem {
        item: Item,
        source: SingleItemSlotIndex,
        dest: SingleItemSlotIndex,
        movetime: u16,
    },

    SushiToSushiSingleItem {
        item: Item,
        source: TransportLineBackendID,
        source_pos: BeltLenType,
        dest: TransportLineBackendID,
        dest_pos: BeltLenType,
        movetime: u16,
    },

    PureBeltToOneSingleItem {
        item: Item,
        source: u32,
        dest: u32,
        movetime: u16,
    },

    OneToPureBeltSingleItem {
        item: Item,
        source: u32,
        dest: u32,
        movetime: u16,
    },

    SushiBeltToSushiChestSingleItem {
        item: Item,
        source_belt: TransportLineBackendID,
        dest_chest: u32,
    },
    SushiChestToSushiBeltSingleItem {
        item: Item,
        source_chest: u32,
        dest_belt: TransportLineBackendID,
    },
    // SushiBeltToPureChestSingleItem {
    //     item: Item,
    //     source_belt: TransportLineBackendID,
    //     dest_chest: SingleItemSlotIndex,
    // },
    // PureChestToSushiBeltSingleItem {
    //     item: Item,
    //     source_chest: SingleItemSlotIndex,
    //     dest_belt: TransportLineBackendID,
    // },
}

impl InserterKind {
    #[must_use]
    pub fn from_ident(ident: FullInserterIdentifier) -> Self {
        Self::from_data((
            ident.movetime,
            ident.inferred_items,
            &ident.source.into_iter().flatten().collect_vec(),
            ident.dest,
        ))
    }

    fn from_addition(info: &InserterAdditionInfo) -> Self {
        Self::from_data((info.movetime, &info.items, &info.source, info.dest))
    }

    fn from_data(
        (movetime, inferred_items, source, dest): (
            u16,
            &ItemSet,
            &[BackendInserterConnection],
            Option<BackendInserterConnection>,
        ),
    ) -> Self {
        match inferred_items.is_pure() {
            Ok(item) => match (
                BackendInserterConnection::get_list_entries(source, inferred_items)
                    .collect_vec()
                    .as_slice(),
                dest.map(|dest| dest.get_list_entry(inferred_items)),
            ) {
                ([], _) => unreachable!(),
                ([source_conn], dest_conn) => match (source_conn, dest_conn) {
                    (_, None) => Self::EmptyInserter {},

                    (
                        InserterConnection::PureChest {
                            item: source_item,
                            index: source_index,
                        },
                        Some(InserterConnection::PureChest {
                            item: dest_item,
                            index: dest_index,
                        }),
                    ) => {
                        assert_eq!(*source_item, item);
                        assert_eq!(dest_item, item);

                        Self::OneToOneSingleItem {
                            item,
                            source: *source_index,
                            dest: dest_index,
                            movetime,
                        }
                    },
                    (
                        InserterConnection::PureChest { .. },
                        Some(InserterConnection::SushiChest { .. }),
                    ) => todo!(),
                    (
                        InserterConnection::SushiChest { .. },
                        Some(InserterConnection::PureChest { .. }),
                    ) => todo!(),
                    (
                        InserterConnection::SushiChest { .. },
                        Some(InserterConnection::SushiChest { .. }),
                    ) => todo!(),
                    (
                        InserterConnection::SushiBelt {
                            id: source,
                            pos: source_pos,
                        },
                        Some(InserterConnection::SushiBelt {
                            id: dest,
                            pos: dest_pos,
                        }),
                    ) => Self::SushiToSushiSingleItem {
                        item,
                        source: *source,
                        source_pos: *source_pos,
                        dest,
                        dest_pos,
                        movetime,
                    },
                    (
                        InserterConnection::SushiBelt { id, .. },
                        Some(InserterConnection::SushiChest { index }),
                    ) => Self::SushiBeltToSushiChestSingleItem {
                        item,
                        source_belt: *id,
                        dest_chest: index,
                    },
                    (
                        InserterConnection::SushiChest { index, .. },
                        Some(InserterConnection::SushiBelt { id, .. }),
                    ) => Self::SushiChestToSushiBeltSingleItem {
                        item,
                        source_chest: *index,
                        dest_belt: id,
                    },

                    c => todo!("{c:?}"),
                },

                _ => todo!(),
            },
            Err(None) => Self::EmptyInserter {},
            Err(_) => todo!("Sushi"),
        }
    }
}
