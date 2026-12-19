use std::collections::BTreeMap;

use data::item::item_set::ItemSet;
use middle_indices::{ChestMiddleID, InserterMiddleID, TransportLineMiddleID};

use crate::{
    AdditionResult, Backend,
    chests::{ChestBackendID, FullChestIdentifier},
    power_grid::inserter::{FullInserterIdentifier, InserterBackendID},
    transport_lines::{FullTransportLineIdentifier, TransportLineBackendID},
};

mod readdition;
mod removal;

// TODO: This will need to include everything that has references to the changed stuff too.
// I.e. Inserters that do not change but need to have the references to the stuff in here updated
#[derive(Debug)]
pub struct GraphChanges<'a> {
    pub inserter_changes: BTreeMap<FullInserterIdentifier<'a>, NewInserterState>,
    pub chest_changes: BTreeMap<FullChestIdentifier<'a>, NewChestState>,
    pub transport_line_changes: BTreeMap<FullTransportLineIdentifier<'a>, NewTransportLineState>,
}

#[derive(Debug, Clone)]
pub struct NewInserterState {
    pub middle_id: InserterMiddleID,
    pub inferred_items: ItemSet,
}

#[derive(Debug, Clone)]
pub struct NewChestState {
    pub middle_id: ChestMiddleID,
    pub inferred_items: ItemSet,
}

#[derive(Debug, Clone)]
pub struct NewTransportLineState {
    pub middle_id: TransportLineMiddleID,
    pub inferred_items: ItemSet,
}

pub struct GraphChangesResult {
    pub inserter_updates: Vec<(
        AdditionResult<InserterMiddleID, InserterBackendID>,
        NewInserterState,
    )>,
    pub chest_updates: Vec<(AdditionResult<ChestMiddleID, ChestBackendID>, NewChestState)>,
    pub transport_lines_updates: Vec<(
        AdditionResult<TransportLineMiddleID, TransportLineBackendID>,
        NewTransportLineState,
    )>,
}

impl Backend {
    #[must_use]
    pub fn apply_graph_changes(&mut self, changes: GraphChanges<'_>) -> GraphChangesResult {
        let inserters = self.remove_all_inserters(changes.inserter_changes);
        let chests = self.remove_all_chests(changes.chest_changes);
        let transport_lines = self.remove_all_transport_lines(changes.transport_line_changes);

        let chest_updates = self.add_all_chests(
            chests
                .into_iter()
                .map(|(ident, (state, changes))| (ident, state, changes)),
        );
        let transport_lines_updates = self.add_all_transport_lines(
            transport_lines
                .into_iter()
                .map(|(ident, (state, changes))| (ident, state, changes)),
        );

        // Containers were just re-added with new backend ids and possibly a new
        // pure/sushi kind. Inserters re-added in this batch must reference the new
        // container state, otherwise their cached connections dangle.
        let chest_remap = chest_updates
            .iter()
            .filter_map(|(ident, (result, new_state))| match result {
                AdditionResult::Added { new_id, .. } => Some((
                    ident.id,
                    (*new_id, new_state.inferred_items.clone()),
                )),
                AdditionResult::Failed { .. } => None,
            })
            .collect();
        let transport_line_remap = transport_lines_updates
            .iter()
            .filter_map(|(ident, (result, new_state))| match result {
                AdditionResult::Added { new_id, .. } => Some((
                    ident.id,
                    (*new_id, new_state.inferred_items.clone()),
                )),
                AdditionResult::Failed { .. } => None,
            })
            .collect();

        let inserter_updates = self.add_all_inserters(
            inserters
                .into_iter()
                .map(|(ident, (state, changes))| (ident, state, changes)),
            &chest_remap,
            &transport_line_remap,
        );

        GraphChangesResult {
            inserter_updates: inserter_updates.into_values().collect(),
            chest_updates: chest_updates.into_values().collect(),
            transport_lines_updates: transport_lines_updates.into_values().collect(),
        }
    }
}
