use backend::{
    Backend,
    transport_lines::{
        BeltLenType, FullTransportLineIdentifier, TransportLineBackendID, TransportLineEnd,
    },
};
use data::item::item_set::ItemSet;
use middle_indices::{BeltTileMiddleID, InserterMiddleID, TransportLineMiddleID};

use crate::{Middle, inserter::InserterInfo, inserter::conn::Container};

#[derive(Debug, Clone)]
pub struct TransportLineInfo {
    pub length: BeltLenType,
    pub backend_id: TransportLineBackendID,
    pub inferred_items: ItemSet,

    pub connected_tiles: Vec<BeltTileMiddleID>,
    pub connected_inserters: Vec<(BeltTileMiddleID, InserterMiddleID)>,
}

#[derive(Debug)]
pub(super) struct TransportLineAdditionInfo {
    pub tiles: Vec<BeltTileMiddleID>,
    pub length: u32,
}

impl Middle {
    pub(super) fn add_transport_line(
        &mut self,
        info: TransportLineAdditionInfo,
        backend: &mut Backend,
    ) -> TransportLineMiddleID {
        let TransportLineAdditionInfo { tiles, length } = info;

        let next_index = self.transport_line_list.next_push_index();

        let result =
            backend.add_transport_line(&backend::transport_lines::TransportLineAdditionInfo {
                length,
                items: ItemSet::empty(),
            });

        let backend_id = match result {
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

        let index = self.transport_line_list.push(TransportLineInfo {
            length,
            connected_tiles: tiles,
            backend_id,
            inferred_items: ItemSet::empty(),
            // TODO
            connected_inserters: vec![],
        });

        // dbg!(index);
        // let count = dbg!(self.transport_line_list.iter().count());
        // dbg!(
        //     self.transport_line_list
        //         .values()
        //         .map(|v| v.length)
        //         .sum::<u32>()
        // );
        // dbg!(
        //     self.transport_line_list
        //         .values()
        //         .map(|v| v.length as f64)
        //         .sum::<f64>()
        //         / count as f64
        // );

        assert_eq!(next_index, index);

        TransportLineMiddleID(index.try_into().expect("More than u32::MAX belts"))
    }

    pub(super) fn get_transport_line_length(&self, id: TransportLineMiddleID) -> BeltLenType {
        self.transport_line_list[id.0 as usize].length
    }

    pub(super) fn extend_transport_line(
        &mut self,
        id: TransportLineMiddleID,
        end: TransportLineEnd,
        amount: BeltLenType,
        new_tiles: impl IntoIterator<Item = BeltTileMiddleID>,
        backend: &mut Backend,
    ) {
        let line = &mut self.transport_line_list[id.0 as usize];

        line.length += amount;

        let affected_inserters = match end {
            TransportLineEnd::Front => {
                for tile in &line.connected_tiles {
                    self.belt_tile_list[tile.0 as usize].belt_pos += amount;
                }

                // The inserters connected to the shifted tiles now have stale backend
                // connections (their position on the belt moved). Refresh them after
                // the backend extension below.
                line.connected_inserters.clone()
            },
            TransportLineEnd::Back => {
                // No need to update belt pos of anything
                Vec::new()
            },
        };

        line.connected_tiles.extend(new_tiles);

        // Apply backend length change
        backend.extend_transport_line(
            FullTransportLineIdentifier {
                id: line.backend_id,
                items: &line.inferred_items,
            },
            end,
            amount,
        );

        for (_tile, inserter) in affected_inserters {
            self.refresh_inserter_backend_conn(inserter, backend);
        }
    }

    pub(super) fn merge_transport_lines(
        &mut self,
        front: TransportLineMiddleID,
        back: TransportLineMiddleID,
        new_tiles: impl IntoIterator<Item = BeltTileMiddleID>,
        backend: &mut Backend,
    ) -> TransportLineMiddleID {
        if front == back {
            let line = &self.transport_line_list[front.0 as usize];
            backend.make_circular(FullTransportLineIdentifier {
                id: line.backend_id,
                items: &line.inferred_items,
            });
            return front;
        }

        let front_len = self.get_transport_line_length(front);

        // TODO: Instead of taking the inserters out of the graph and backend here,
        //       express the merge as a single atomic graph changes batch: remove the
        //       affected inserters with their PRE-FLIP identifiers as removal keys and
        //       re-add them with connections resolved against `front`, with the batch
        //       remapping the dissolved back line's backend id to the front line (like
        //       the chest remap already does). That would remove the window in which
        //       the inserters are absent from both the graph and the backend, and let
        //       them stay in the inserter list throughout. It requires extending the
        //       backend batch protocol with line merge support.

        let connected_inserters = self.transport_line_list[back.0 as usize]
            .connected_inserters
            .clone();
        let mut taken_inserters = Vec::new();
        for inserter in connected_inserters
            .iter()
            .map(|(_tile, inserter)| *inserter)
            // Technically an inserter can be connected to the line through multiple tiles
            .collect::<std::collections::BTreeSet<_>>()
        {
            log::trace!("merge take: inserter={inserter:?} front={front:?} back={back:?}");
            // The removal must happen before any graph mutation: the identifier is
            // resolved against the state the backend currently holds.
            let canonical = backend.remove_inserter(self.get_inserter_identifier(inserter));

            let info = self
                .inserter_list
                .remove(inserter.0 as usize)
                .expect("Tried to take non existant inserter");

            self.deregister_inserter_conns(inserter, &info.sources, info.dest);

            taken_inserters.push((inserter, info, canonical));
        }

        let TransportLineInfo {
            length: _,
            backend_id,
            inferred_items,
            connected_tiles,
            connected_inserters: _,
        } = self
            .transport_line_list
            .remove(back.0 as usize)
            .expect("Tried to merge non existant transport line");

        for tile in &connected_tiles {
            self.belt_tile_list[tile.0 as usize].transport_line = front;
            self.belt_tile_list[tile.0 as usize].belt_pos += front_len;
        }

        self.transport_line_list[front.0 as usize]
            .connected_tiles
            .extend(new_tiles);

        self.transport_line_list[front.0 as usize]
            .connected_tiles
            .extend(connected_tiles);

        self.transport_line_list[front.0 as usize]
            .connected_inserters
            .extend(connected_inserters);

        // Re-add the taken inserters with connections resolved against `front` (the
        // tiles they are registered on are now part of the front line).
        for (inserter, info, canonical) in taken_inserters {
            // FIXME: Explicit Remove->Readd should not be required. This is why the canonical inserter data is ignored for now.
            let new_backend_id =
                match backend.add_inserter(&backend::power_grid::inserter::InserterAdditionInfo {
                    power_grid: self.power_grid_list[info.power_grid_id.0 as usize].backend_id,
                    middle_id: inserter,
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

            self.inserter_list.insert(
                inserter.0 as usize,
                InserterInfo {
                    backend_id: new_backend_id,
                    power_grid_id: info.power_grid_id,
                    sources: info.sources,
                    dest: info.dest,
                    inferred_items: info.inferred_items,
                    movetime: info.movetime,
                    user_filter: info.user_filter,
                    hand_size: info.hand_size,
                },
            );

            self.register_inserter_conns(inserter, &info.sources, info.dest);
        }

        let old_front_items = self.transport_line_list[front.0 as usize]
            .inferred_items
            .clone();
        let old_back_items = inferred_items;
        let mut new_front_items = old_front_items.clone();
        new_front_items.union(&old_back_items);

        if old_front_items != old_back_items {
            self.apply_effect_of_new_content(
                Container::TransportLine { id: front },
                new_front_items.clone(),
                backend,
            );
        }

        // Backend merge
        backend.merge_transport_lines(
            FullTransportLineIdentifier {
                id: self.transport_line_list[front.0 as usize].backend_id,
                items: &new_front_items,
            },
            FullTransportLineIdentifier {
                id: backend_id,
                items: &old_back_items,
            },
        );

        front
    }

    #[expect(clippy::needless_pass_by_ref_mut)]
    pub(super) fn remove_transport_line(
        &mut self,
        id: TransportLineMiddleID,
        backend: &mut Backend,
    ) -> TransportLineMiddleID {
        let middle = self
            .transport_line_list
            .remove(id.0 as usize)
            .expect("Tried to remove non existant transport line");

        todo!()
    }
}
