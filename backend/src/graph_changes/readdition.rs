use std::collections::BTreeMap;

use data::item::item_set::ItemSet;
use middle_indices::{ChestMiddleID, InserterMiddleID, TransportLineMiddleID};

use crate::{
    AdditionResult, Backend,
    chests::{ChestBackendID, FullChestIdentifier, FullChestState},
    graph_changes::{NewChestState, NewInserterState, NewTransportLineState},
    inserter::generic::CanonicalInserter,
    power_grid::inserter::{
        FullInserterIdentifier, InserterBackendID, InserterKind, conn::BackendInserterConnection,
    },
    transport_lines::{FullTransportLineIdentifier, SushiTransportLine, TransportLineBackendID},
};

impl BackendInserterConnection<'_> {
    /// Re-resolves the connection against the containers re-added in the same graph
    /// changes batch: the backend id is remapped and the item set (and with it the
    /// pure/sushi kind) is replaced by the container's new state.
    pub(crate) fn remap_containers<'new>(
        &self,
        chest_remap: &'new BTreeMap<ChestBackendID, (ChestBackendID, ItemSet)>,
        transport_line_remap: &'new BTreeMap<
            TransportLineBackendID,
            (TransportLineBackendID, ItemSet),
        >,
    ) -> BackendInserterConnection<'new>
    where
        Self: 'new,
    {
        let conn: BackendInserterConnection<'new> = match self {
            BackendInserterConnection::Assembler { .. } => *self,
            BackendInserterConnection::Chest {
                ident: FullChestIdentifier { items: _, id },
            } => match chest_remap.get(id) {
                Some((new_id, new_items)) => BackendInserterConnection::Chest {
                    ident: FullChestIdentifier {
                        items: new_items,
                        id: *new_id,
                    },
                },
                None => *self,
            },
            BackendInserterConnection::TransportLine {
                ident: FullTransportLineIdentifier { items: _, id },
                belt_pos,
            } => match transport_line_remap.get(id) {
                Some((new_id, new_items)) => BackendInserterConnection::TransportLine {
                    ident: FullTransportLineIdentifier {
                        items: new_items,
                        id: *new_id,
                    },
                    belt_pos: *belt_pos,
                },
                None => *self,
            },
        };

        conn
    }
}

impl Backend {
    pub(super) fn add_all_inserters<'a>(
        &mut self,
        inserters: impl IntoIterator<
            Item = (
                FullInserterIdentifier<'a>,
                (CanonicalInserter, InserterKind),
                NewInserterState,
            ),
        >,
        chest_remap: &BTreeMap<ChestBackendID, (ChestBackendID, ItemSet)>,
        transport_line_remap: &BTreeMap<TransportLineBackendID, (TransportLineBackendID, ItemSet)>,
    ) -> BTreeMap<
        FullInserterIdentifier<'a>,
        (
            AdditionResult<InserterMiddleID, InserterBackendID>,
            NewInserterState,
        ),
    > {
        inserters
            .into_iter()
            .map(|(ident, (state, _old_kind), changes)| {
                // The re-add must resolve its connections against the *new* container
                // state: the containers were just re-added with new backend ids and
                // possibly a different pure/sushi kind, which decides which store the
                // inserter is placed into.
                let remapped_source: Vec<_> = ident
                    .source
                    .iter()
                    .flatten()
                    .map(|conn| conn.remap_containers(chest_remap, transport_line_remap))
                    .collect();
                let remapped_dest = ident
                    .dest
                    .map(|conn| conn.remap_containers(chest_remap, transport_line_remap));

                let new_kind = InserterKind::from_data((
                    ident.movetime,
                    &changes.inferred_items,
                    &remapped_source,
                    remapped_dest,
                ));

                (
                    ident,
                    (
                        self.add_inserter_internal(ident.grid, &new_kind, state),
                        changes,
                    ),
                )
            })
            .collect()
    }

    pub(super) fn add_all_chests<'a>(
        &mut self,
        chests: impl IntoIterator<Item = (FullChestIdentifier<'a>, FullChestState, NewChestState)>,
    ) -> BTreeMap<
        FullChestIdentifier<'a>,
        (AdditionResult<ChestMiddleID, ChestBackendID>, NewChestState),
    > {
        chests
            .into_iter()
            .map(|(ident, state, changes)| {
                (
                    ident,
                    (
                        self.add_chest_internal(&changes.inferred_items, state),
                        changes,
                    ),
                )
            })
            .collect()
    }

    pub(super) fn add_all_transport_lines<'a>(
        &mut self,
        transport_lines: impl IntoIterator<
            Item = (
                FullTransportLineIdentifier<'a>,
                SushiTransportLine,
                NewTransportLineState,
            ),
        >,
    ) -> BTreeMap<
        FullTransportLineIdentifier<'a>,
        (
            AdditionResult<TransportLineMiddleID, TransportLineBackendID>,
            NewTransportLineState,
        ),
    > {
        transport_lines
            .into_iter()
            .map(|(ident, state, changes)| {
                (ident, (self.add_transport_line_internal(state), changes))
            })
            .collect()
    }
}
