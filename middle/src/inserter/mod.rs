use std::{iter, num::NonZero};

use backend::{
    Backend,
    power_grid::inserter::{FullInserterIdentifier, InserterBackendID},
};
use data::item::item_set::{ItemSet, LimitedItemSet};
use itertools::Itertools;
use middle_indices::{InserterMiddleID, PowerGridMiddleID, PowerPoleMiddleID};

pub mod conn;

use crate::{
    Middle, UNATTACHED_POWER_GRID_ID, assembler::InserterTransfer, inserter::conn::Conn,
    power_pole::PowerPoleConnectedThing,
};

pub const MAX_CONN_COUNT: usize = 2;
static_assertions::const_assert!(std::mem::size_of::<Option<Conn>>() <= 8);

#[derive(Debug, Clone)]
pub(crate) struct InserterInfo {
    pub(crate) backend_id: InserterBackendID,

    // NOTE: Each inserter belonges to a power grid. There will be a special power grid that holds all the actually unconnected entities
    pub(crate) power_grid_id: PowerGridMiddleID,

    pub(crate) sources: [Option<Conn>; MAX_CONN_COUNT],
    pub(crate) dest: Option<Conn>,
    pub(crate) inferred_items: ItemSet,
    pub(crate) movetime: u16,
    pub(crate) hand_size: NonZero<u16>,

    pub(crate) user_filter: LimitedItemSet,
}

#[derive(Debug)]
pub struct InserterAdditionInfo {
    pub power_pole: Option<PowerPoleMiddleID>,

    pub sources: Vec<Conn>,
    pub dest: Option<Conn>,
    pub item_filter: LimitedItemSet,
    pub movetime: u16,
    pub hand_size: NonZero<u16>,
}

impl Middle {
    pub(crate) fn get_inserter_identifier(
        &self,
        id: InserterMiddleID,
    ) -> FullInserterIdentifier<'_> {
        let inserter = &self.inserter_list[id.0 as usize];
        let grid = self.power_grid_list[inserter.power_grid_id.0 as usize].backend_id;

        let source = inserter
            .sources
            .map(|slot| slot.map(|conn| self.get_backend_conn(conn)));
        let dest = inserter.dest.map(|dest| self.get_backend_conn(dest));

        FullInserterIdentifier {
            grid,
            inserter_id: inserter.backend_id,
            inferred_items: &inserter.inferred_items,
            source,
            dest,
            movetime: inserter.movetime,
        }
    }

    #[must_use]
    pub fn get_inserter_power_grid(&self, id: InserterMiddleID) -> PowerGridMiddleID {
        self.inserter_list[id.0 as usize].power_grid_id
    }

    pub fn add_inserter(
        &mut self,
        info: InserterAdditionInfo,
        backend: &mut Backend,
    ) -> InserterMiddleID {
        let next_index = self
            .inserter_list
            .next_push_index()
            .try_into()
            .expect("More than u32::MAX inserters");

        assert!(
            info.sources.len() <= 1,
            "Multi source inserter not supported yet"
        );

        let source_items = info
            .sources
            .iter()
            .map(|source| self.get_items_takeable_from(*source))
            .reduce(|mut a, b| {
                a.union(&b);
                a
            })
            .unwrap_or(ItemSet::empty());

        let dest_items = info.dest.map(|dest| self.get_items_placeable_into(dest));

        let mut items = source_items;
        items.intersection(&info.item_filter);
        if let Some(dest_items) = &dest_items {
            items.intersection(dest_items);
        }

        if let Some(dest) = &info.dest {
            for &source in &info.sources {
                self.apply_effect_of_new_edge(source, *dest, &items, backend);
            }
        }

        let power_grid_id = info.power_pole.map_or(UNATTACHED_POWER_GRID_ID, |pole| {
            self.get_pole_power_grid(pole)
        });

        let backend_id =
            match backend.add_inserter(&backend::power_grid::inserter::InserterAdditionInfo {
                power_grid: self.power_grid_list[power_grid_id.0 as usize].backend_id,
                middle_id: InserterMiddleID(next_index),
                source: info
                    .sources
                    .iter()
                    .map(|conn| self.get_backend_conn(*conn))
                    .collect(),
                dest: info.dest.map(|dest| self.get_backend_conn(dest)),
                movetime: info.movetime,
                items: items.clone(),
                hand_size: info.hand_size,
            }) {
                backend::AdditionResult::Added {
                    new_id,
                    relocations,
                } => {
                    if !relocations.is_empty() {
                        todo!("Handle relocations");
                    }
                    new_id
                },
                backend::AdditionResult::Failed { info: _ } => todo!(),
            };

        let sources = info
            .sources
            .iter()
            .copied()
            .map(Option::Some)
            .chain(iter::repeat(None))
            .take(MAX_CONN_COUNT)
            .collect_array()
            .expect("Take ensures len");

        let index = self.inserter_list.push(InserterInfo {
            power_grid_id,
            backend_id,

            sources,
            dest: info.dest,
            inferred_items: items,

            movetime: info.movetime,

            user_filter: info.item_filter,
            hand_size: info.hand_size,
        });

        self.register_inserter_conns(InserterMiddleID(next_index), &sources, info.dest);

        if let Some(pole) = info.power_pole {
            self.power_pole_list[pole.0 as usize].connected_things.push(
                PowerPoleConnectedThing::Inserter(InserterMiddleID(next_index)),
            );
        }

        assert_eq!(next_index, index as u32);

        InserterMiddleID(next_index)
    }

    pub fn remove_inserter(
        &mut self,
        id: InserterMiddleID,
        pole: Option<PowerPoleMiddleID>,
        backend: &mut Backend,
    ) {
        let info = self
            .inserter_list
            .remove(id.0 as usize)
            .expect("Tried to remove non-existant inserter");

        self.deregister_inserter_conns(id, &info.sources, info.dest);

        if let Some(pole) = pole {
            let things = &mut self.power_pole_list[pole.0 as usize].connected_things;
            assert!(things.contains(&&PowerPoleConnectedThing::Inserter(id)));
            things.retain(|v| *v != PowerPoleConnectedThing::Inserter(id));
        } else {
            assert!(info.power_grid_id == UNATTACHED_POWER_GRID_ID);
        }

        let grid = self.power_grid_list[info.power_grid_id.0 as usize].backend_id;

        let sources = info
            .sources
            .map(|slot| slot.map(|conn| self.get_backend_conn(conn)));
        let dest = info.dest.map(|dest| self.get_backend_conn(dest));

        backend.remove_inserter(FullInserterIdentifier {
            grid,
            inserter_id: info.backend_id,
            inferred_items: &info.inferred_items,
            source: sources,
            dest,
            movetime: info.movetime,
        });

        // TODO: We currently do not apply the effect of this removed edge. This will overestimate the amount of items everywhere which is safe
        //       Just bad for performance
    }

    pub(crate) fn handle_inserter_transfer(
        &mut self,
        transfers: impl IntoIterator<Item = InserterTransfer>,
        backend: &mut Backend,
    ) {
        // TODO: Support changes without disrupting the backend as much (i.e. keep swing)
        for transfer in transfers {
            assert!(transfer.sources.is_some() || transfer.dest.is_some());
            let info = self.inserter_list.remove(transfer.id.0 as usize).unwrap();

            self.deregister_inserter_conns(transfer.id, &info.sources, info.dest);

            log::trace!(
                "handle_inserter_transfer: id={:?} backend_id={:?} old_sources={:?} old_dest={:?} inferred={:?}",
                transfer.id,
                info.backend_id,
                info.sources,
                info.dest,
                info.inferred_items
            );

            let new_source = transfer
                .sources
                .unwrap_or_else(|| info.sources.into_iter().flatten().collect());
            let new_dest = transfer.dest.unwrap_or(info.dest);

            let grid = self.power_grid_list[info.power_grid_id.0 as usize].backend_id;

            let source_items = new_source
                .iter()
                .map(|source| self.get_items_takeable_from(*source))
                .reduce(|mut a, b| {
                    a.union(&b);
                    a
                })
                .unwrap_or(ItemSet::empty());

            let dest_items = new_dest.map(|dest| self.get_items_placeable_into(dest));

            let mut items = source_items;
            items.intersection(&info.user_filter);
            if let Some(dest_items) = &dest_items {
                items.intersection(dest_items);
            }

            // The connections of the old identifier must be resolved BEFORE the edge
            // effects below change any container's item set: the backend placement of
            // this inserter still matches the pre-change state, so the removal must
            // derive its kind from that state too.
            // Remove the inserter from the backend using the OLD identifier, resolved
            // from the graph state BEFORE the edge effects below change any container's
            // item set: the backend placement of this inserter still matches that
            // pre-change state, so the identifier is what the backend has stored.
            let _canonical = backend.remove_inserter(FullInserterIdentifier {
                grid,
                inserter_id: info.backend_id,
                inferred_items: &info.inferred_items,
                source: info
                    .sources
                    .map(|slot| slot.map(|conn| self.get_backend_conn(conn))),
                dest: info.dest.map(|dest| self.get_backend_conn(dest)),
                movetime: info.movetime,
            });

            if let Some(dest) = &new_dest {
                for &source in &new_source {
                    self.apply_effect_of_new_edge(source, *dest, &items, backend);
                }
            }

            let new_sources = new_source
                .iter()
                .copied()
                .map(Option::Some)
                .chain(iter::repeat(None))
                .take(MAX_CONN_COUNT)
                .collect_array()
                .expect("Take ensures len");

            let new_backend_sources = new_source
                .into_iter()
                .map(|conn| self.get_backend_conn(conn))
                .collect();

            let new_info = backend::power_grid::inserter::InserterAdditionInfo {
                power_grid: grid,
                middle_id: transfer.id,
                source: new_backend_sources,
                dest: new_dest.map(|dest| self.get_backend_conn(dest)),
                items: items.clone(),
                movetime: info.movetime,
                hand_size: info.hand_size,
            };

            let new_id = match backend.add_inserter(&new_info) {
                backend::AdditionResult::Added {
                    new_id,
                    relocations,
                } => {
                    if !relocations.is_empty() {
                        todo!("Handle relocations");
                    }
                    new_id
                },
                backend::AdditionResult::Failed { info: _ } => todo!(),
            };

            self.inserter_list.insert(
                transfer.id.0 as usize,
                InserterInfo {
                    backend_id: new_id,
                    power_grid_id: info.power_grid_id,
                    sources: new_sources,
                    dest: new_dest,
                    inferred_items: items,
                    movetime: info.movetime,
                    user_filter: info.user_filter,
                    hand_size: info.hand_size,
                },
            );

            self.register_inserter_conns(transfer.id, &new_sources, new_dest);
        }
    }
}

impl Middle {
    /// Adds the inserter to the `connected_inserters` lists of every container it touches.
    pub(crate) fn register_inserter_conns(
        &mut self,
        inserter: InserterMiddleID,
        sources: &[Option<Conn>; MAX_CONN_COUNT],
        dest: Option<Conn>,
    ) {
        for conn in sources.iter().flatten().copied().chain(dest) {
            match conn {
                Conn::Assembler { .. } => {},
                Conn::Chest { id } => {
                    self.chest_list[id.0 as usize]
                        .connected_inserters
                        .push(inserter);
                },
                Conn::BeltTile { id } => {
                    let line = self.belt_tile_list[id.0 as usize].transport_line;

                    self.transport_line_list[line.0 as usize]
                        .connected_inserters
                        .push((id, inserter));
                },
            }
        }
    }

    /// Removes the inserter from the `connected_inserters` lists of every container it
    /// currently touches. Must be called with the conns the inserter is registered with.
    pub(crate) fn deregister_inserter_conns(
        &mut self,
        inserter: InserterMiddleID,
        sources: &[Option<Conn>; MAX_CONN_COUNT],
        dest: Option<Conn>,
    ) {
        for conn in sources.iter().flatten().copied().chain(dest) {
            match conn {
                Conn::Assembler { .. } => {},
                Conn::Chest { id } => {
                    let list = &mut self.chest_list[id.0 as usize].connected_inserters;

                    let pos = list.iter().position(|&v| v == inserter).unwrap_or_else(|| {
                        panic!("Inserter {inserter:?} not registered with chest {id:?}")
                    });

                    list.remove(pos);
                },
                Conn::BeltTile { id } => {
                    let line = self.belt_tile_list[id.0 as usize].transport_line;
                    let list = &mut self.transport_line_list[line.0 as usize].connected_inserters;

                    let pos = list
                        .iter()
                        .position(|&(tile, v)| v == inserter && tile == id)
                        .unwrap_or_else(|| {
                            panic!("Inserter {inserter:?} not registered with belt tile {id:?}")
                        });

                    list.remove(pos);
                },
            }
        }
    }

    /// Removes and re-adds the inserter in the backend so that its cached connection
    /// data (e.g. its position on a belt or the belt it is connected to) is resolved
    /// freshly from the current middle state. The inserter's middle state is unchanged.
    pub(crate) fn refresh_inserter_backend_conn(
        &mut self,
        id: InserterMiddleID,
        backend: &mut Backend,
    ) {
        // Remove with the identifier resolved from the current graph state (which by
        // invariant is what the backend has stored), then re-add with fresh conns.
        let identifier = self.get_inserter_identifier(id);
        let _canonical = backend.remove_inserter(identifier);

        let info = &self.inserter_list[id.0 as usize];

        let new_info = backend::power_grid::inserter::InserterAdditionInfo {
            power_grid: self.power_grid_list[info.power_grid_id.0 as usize].backend_id,
            middle_id: id,
            source: info
                .sources
                .iter()
                .flatten()
                .map(|conn| self.get_backend_conn(*conn))
                .collect(),
            dest: info.dest.map(|dest| self.get_backend_conn(dest)),
            items: info.inferred_items.clone(),
            movetime: info.movetime,
            hand_size: info.hand_size,
        };

        let new_id = match backend.add_inserter(&new_info) {
            backend::AdditionResult::Added {
                new_id,
                relocations,
            } => {
                if !relocations.is_empty() {
                    todo!("Handle relocations");
                }
                new_id
            },
            backend::AdditionResult::Failed { info: _ } => todo!(),
        };

        self.inserter_list[id.0 as usize].backend_id = new_id;
    }
}
