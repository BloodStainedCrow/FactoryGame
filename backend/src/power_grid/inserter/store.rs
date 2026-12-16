use std::collections::{BTreeMap, HashMap};

use data::item::{Item, ItemStack};
use middle_indices::InserterMiddleID;
use stable_vec::StableVec;

use crate::{
    RelocationInfo,
    inserter::{
        generic::{self, CanonicalInserter, InserterRenderState},
        generic_2::{
            filters::SingleItemFilter,
            impls::{SingleItem, SushiTL},
        },
    },
    power_grid::{
        PowerGridBackendID,
        inserter::{FullInserterIdentifier, InserterBackendID, InserterKind},
    },
};

#[derive(Debug, Clone, Default)]
pub struct InserterStore {
    empty_inserters: StableVec<CanonicalInserter>,

    pure_to_pure: BTreeMap<
        Item,
        BTreeMap<u16, generic::InserterStore<SingleItemFilter, SingleItem, SingleItem>>,
    >,
    pure_to_sushi_single_item: BTreeMap<
        Item,
        BTreeMap<u16, generic::InserterStore<SingleItemFilter, SingleItem, SushiTL>>,
    >,
}

impl InserterStore {
    pub fn add_inserter(
        &mut self,
        kind: &InserterKind,
        inserter: CanonicalInserter,
    ) -> InserterBackendID {
        match kind {
            InserterKind::EmptyInserter {} => {
                let index = self.empty_inserters.push(inserter);
                InserterBackendID(index.try_into().expect("More than u32::MAX inserters"))
            },
            InserterKind::OneToOneSingleItem {
                item,
                source,
                dest,
                movetime: _,
            } => {
                let item_list = self.pure_to_pure.entry(*item).or_default();
                let movetime_list = item_list.entry(inserter.movetime).or_insert_with(|| {
                    generic::InserterStore::new(SingleItemFilter::new(*item), inserter.movetime)
                });

                let id = movetime_list.add_inserter(inserter, *source, *dest);

                id
            },
            InserterKind::SushiBeltToSushiChestSingleItem { .. } => todo!(),
            InserterKind::SushiChestToSushiBeltSingleItem { .. } => todo!(),
            InserterKind::SushiToSushiSingleItem { .. } => todo!(),
            InserterKind::PureBeltToOneSingleItem { .. } => todo!(),
            InserterKind::OneToPureBeltSingleItem { .. } => todo!(),
        }
    }

    pub(crate) fn get_inserter_state(
        &self,
        id: InserterBackendID,
        kind: &InserterKind,
    ) -> InserterRenderState<Option<ItemStack>> {
        match kind {
            InserterKind::OneToOneSingleItem {
                item,
                source: _,
                dest: _,
                movetime,
            } => {
                // FIXME: Check source waitlist
                // FIXME: Check dest waitlist

                // CORRECTNESS: We checked waitlist before
                self.pure_to_pure[&item][&movetime].get_state_after_checking_waitlist(id)
            },
            InserterKind::SushiBeltToSushiChestSingleItem { .. } => todo!(),
            InserterKind::SushiChestToSushiBeltSingleItem { .. } => todo!(),
            InserterKind::SushiToSushiSingleItem { .. } => todo!(),
            InserterKind::PureBeltToOneSingleItem { .. } => todo!(),
            InserterKind::OneToPureBeltSingleItem { .. } => todo!(),

            InserterKind::EmptyInserter {} => InserterRenderState::WaitingForItems(None),
        }
    }

    pub(crate) fn remove_inserter(
        &mut self,
        id: InserterBackendID,
        inserter: &InserterKind,
    ) -> CanonicalInserter {
        match inserter {
            InserterKind::OneToOneSingleItem {
                item,
                source: _,
                dest: _,
                movetime,
            } => {
                // FIXME: Check source waitlist
                // FIXME: Check dest waitlist

                // CORRECTNESS: We checked waitlist before
                let ins = self
                    .pure_to_pure
                    .get_mut(item)
                    .expect("Tried to remove inserter with item that did not exist")
                    .get_mut(movetime)
                    .expect("Tried to remove inserter with movetime that did not exist")
                    .remove_inserter(id, None);

                ins
            },
            InserterKind::SushiBeltToSushiChestSingleItem { .. } => todo!(),
            InserterKind::SushiChestToSushiBeltSingleItem { .. } => todo!(),
            InserterKind::SushiToSushiSingleItem { .. } => todo!(),
            InserterKind::PureBeltToOneSingleItem { .. } => todo!(),
            InserterKind::OneToPureBeltSingleItem { .. } => todo!(),

            InserterKind::EmptyInserter {} => self
                .empty_inserters
                .remove(id.0 as usize)
                .expect("Tried to remove missing inserter"),
        }
    }

    pub(crate) fn merge(
        &mut self,
        removed: Self,
    ) -> Vec<RelocationInfo<InserterMiddleID, InserterBackendID>> {
        let Self {
            empty_inserters,
            pure_to_pure,
            pure_to_sushi_single_item,
        } = removed;

        let mut relocation = vec![];

        for (_old_index, value) in empty_inserters {
            let middle_id = value.middle_id;
            let new_index = self.empty_inserters.push(value);

            relocation.push(RelocationInfo {
                middle: middle_id,
                new_backend: InserterBackendID(
                    new_index.try_into().expect("More than u32::MAX inserters"),
                ),
            });
        }

        for (_item, _value) in pure_to_pure {
            todo!()
        }

        for (_item, _value) in pure_to_sushi_single_item {
            todo!()
        }

        relocation
    }

    #[expect(clippy::needless_pass_by_ref_mut)]
    pub(crate) fn split(
        &mut self,
        old_grid_id: PowerGridBackendID,
        new_count: usize,
        inserter_map: &HashMap<FullInserterIdentifier<'_>, u8>,
        grid_id_map: &[PowerGridBackendID],
    ) -> ! {
        todo!()
    }
}
