use std::num::NonZero;

use data::item::{ItemCountType, ItemStack, item_set::ItemSet};
use itertools::Itertools;
use middle_indices::InserterMiddleID;

use crate::{
    AdditionResult, Backend,
    inserter::{
        generic::{CanonicalInserter, InserterRenderState},
        generic_2::{ItemDest, ItemFilter, ItemSource},
    },
    power_grid::{
        PowerGridBackendID,
        inserter::conn::{BackendInserterConnection, InserterConnection},
    },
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

        // TODO: Reenable
        // if let InserterKind::Other {
        //     source: ItemSource::Single(_item, v),
        //     ..
        // } = kind
        // {
        //     assert_ne!(*v, SingleItemSlotIndex::invalid())
        // }

        AdditionResult::Added {
            new_id,
            relocations: vec![],
        }
    }

    pub fn remove_inserter(&mut self, inserter: FullInserterIdentifier) -> CanonicalInserter {
        let (state, _kind) = self.remove_inserter_internal(inserter);

        state
    }

    pub(crate) fn remove_inserter_internal(
        &mut self,
        inserter: FullInserterIdentifier,
    ) -> (CanonicalInserter, InserterKind) {
        let kind = InserterKind::from_ident(inserter);
        log::trace!(
            "remove_inserter_internal: id={:?} kind={kind:?} grid={:?}",
            inserter.inserter_id,
            inserter.grid
        );
        let grid = &mut self.power_grids[inserter.grid.0 as usize];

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

    // pub fn change_inserter_conn(
    //     &mut self,
    //     ident: FullInserterIdentifier,
    //     new_info: &InserterAdditionInfo,
    // ) -> AdditionResult<InserterMiddleID, InserterBackendID> {
    //     let old_kind = InserterKind::from_ident(ident);
    //     let new_kind = InserterKind::from_addition(new_info);
    //     log::trace!(
    //         "change_inserter_conn: id={:?} old_kind={old_kind:?} new_kind={new_kind:?}",
    //         ident.inserter_id
    //     );
    //     log::trace!(
    //         "change_inserter_conn: old source={:?} dest={:?} inferred={:?}",
    //         ident.source,
    //         ident.dest,
    //         ident.inferred_items
    //     );

    //     let (info, _old_kind) = self.remove_inserter_internal(ident);

    //     let res = self.add_inserter_internal(new_info.power_grid, &new_kind, info);
    //     log::trace!(
    //         "change_inserter_conn: result for id={:?}: {res:?}",
    //         ident.inserter_id
    //     );
    //     res
    // }
}

// TODO: Move this
#[derive(Debug, PartialEq, Eq)]
pub(crate) enum InserterKind {
    EmptyInserter {},
    Other {
        filter: ItemFilter,
        source: ItemSource,
        dest: ItemDest,
        movetime: u16,
    },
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

    pub(crate) fn from_data(
        (movetime, inferred_items, source, dest): (
            u16,
            &ItemSet,
            &[BackendInserterConnection],
            Option<BackendInserterConnection>,
        ),
    ) -> Self {
        let Some(dest) = dest else {
            return Self::EmptyInserter {};
        };

        let filter = match inferred_items.is_pure() {
            Ok(item) => ItemFilter::Single(item),
            Err(Some(_)) => ItemFilter::Multi(inferred_items.clone()),
            Err(None) => return Self::EmptyInserter {},
        };

        let source = match BackendInserterConnection::get_list_entries(source, inferred_items)
            .collect_vec()
            .as_slice()
        {
            [] => unreachable!(),
            [single_source] => match single_source {
                InserterConnection::PureChest { item, index } => ItemSource::Single(*item, *index),
                InserterConnection::SushiChest { index } => ItemSource::SushiChest(*index),
                InserterConnection::SushiBelt { id, pos } => ItemSource::SushiLine(*id, *pos),
            },

            _ => todo!("Multi Source"),
        };

        let dest = match dest.get_list_entry(inferred_items) {
            InserterConnection::PureChest { item, index } => ItemDest::Single(item, index),
            InserterConnection::SushiChest { index } => ItemDest::SushiChest(index),
            InserterConnection::SushiBelt { id, pos } => ItemDest::SushiLine(id, pos),
        };

        Self::Other {
            filter,
            source,
            dest,
            movetime,
        }
    }
}
