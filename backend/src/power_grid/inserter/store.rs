use std::collections::{BTreeMap, HashMap, btree_map::Entry};

use data::item::{ItemStack, item_set::ItemSet};
use middle_indices::InserterMiddleID;
use stable_vec::StableVec;

use crate::{
    RelocationInfo,
    inserter::{
        generic::{CanonicalInserter, InserterRenderState},
        generic_2::{
            self, InserterItemDestKind, InserterItemSourceKind, InserterStoreTrait,
            filters::{InserterFilter, SingleItemFilter},
            impls::{PureTL, SingleItem, SushiChest, SushiTL},
        },
    },
    power_grid::{
        PowerGridBackendID,
        inserter::{
            FullInserterIdentifier, InserterBackendID, InserterKind, ItemDest, ItemFilter,
            ItemSource,
        },
    },
};

#[derive(Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
struct SourceDestIndex(usize);

impl SourceDestIndex {
    fn new(source: ItemSource, dest: ItemDest) -> Self {
        // FIXME: Do this more intelligently
        let idx = match (source, dest) {
            (ItemSource::Single(_, _), ItemDest::Single(_, _)) => 0,
            (ItemSource::Single(_, _), ItemDest::SushiChest(_)) => 1,
            (ItemSource::Single(_, _), ItemDest::SushiLine(_, _)) => 2,
            (ItemSource::Single(_, _), ItemDest::PureLine(_, _, _)) => 3,
            (ItemSource::SushiChest(_), ItemDest::Single(_, _)) => 4,
            (ItemSource::SushiChest(_), ItemDest::SushiChest(_)) => 5,
            (ItemSource::SushiChest(_), ItemDest::SushiLine(_, _)) => 6,
            (ItemSource::SushiChest(_), ItemDest::PureLine(_, _, _)) => 7,
            (ItemSource::SushiLine(_, _), ItemDest::Single(_, _)) => 8,
            (ItemSource::SushiLine(_, _), ItemDest::SushiChest(_)) => 9,
            (ItemSource::SushiLine(_, _), ItemDest::SushiLine(_, _)) => 10,
            (ItemSource::SushiLine(_, _), ItemDest::PureLine(_, _, _)) => 11,
            (ItemSource::PureLine(_, _, _), ItemDest::Single(_, _)) => 12,
            (ItemSource::PureLine(_, _, _), ItemDest::SushiChest(_)) => 13,
            (ItemSource::PureLine(_, _, _), ItemDest::SushiLine(_, _)) => 14,
            (ItemSource::PureLine(_, _, _), ItemDest::PureLine(_, _, _)) => 15,
        };

        Self(idx)
    }
}

#[derive(Debug, Default)]
pub struct InserterStore {
    empty_inserters: StableVec<CanonicalInserter>,

    store_map: BTreeMap<ItemSet, BTreeMap<u16, BTreeMap<SourceDestIndex, usize>>>,

    stores: Vec<Box<dyn InserterStoreTrait>>,
}

impl Clone for InserterStore {
    fn clone(&self) -> Self {
        Self {
            empty_inserters: self.empty_inserters.clone(),
            store_map: BTreeMap::new(),
            stores: self.stores.iter().map(|v| v.clone_erased()).collect(),
        }
    }
}

fn create(
    filter: &ItemFilter,
    movetime: u16,
    source: ItemSource,
    dest: ItemDest,
) -> Box<dyn InserterStoreTrait> {
    match filter {
        ItemFilter::Single(item) => create_with_filter::<SingleItemFilter>(
            SingleItemFilter::new(*item),
            movetime,
            source,
            dest,
        ),

        ItemFilter::Multi(item_set) => {
            create_with_filter::<ItemSet>(item_set.clone(), movetime, source, dest)
        },
    }
}

fn create_with_filter<F: InserterFilter + 'static>(
    filter: F,
    movetime: u16,
    source: ItemSource,
    dest: ItemDest,
) -> Box<dyn InserterStoreTrait> {
    match source {
        ItemSource::Single(..) => match dest {
            ItemDest::Single(..) => create_store::<F, SingleItem, SingleItem>(filter, movetime),
            ItemDest::SushiChest(..) => create_store::<F, SingleItem, SushiChest>(filter, movetime),
            ItemDest::SushiLine(..) => create_store::<F, SingleItem, SushiTL>(filter, movetime),
            ItemDest::PureLine(..) => create_store::<F, SingleItem, PureTL>(filter, movetime),
        },
        ItemSource::SushiChest(..) => match dest {
            ItemDest::Single(..) => create_store::<F, SushiChest, SingleItem>(filter, movetime),
            ItemDest::SushiChest(..) => create_store::<F, SushiChest, SushiChest>(filter, movetime),
            ItemDest::SushiLine(..) => create_store::<F, SushiChest, SushiTL>(filter, movetime),
            ItemDest::PureLine(..) => create_store::<F, SushiChest, PureTL>(filter, movetime),
        },
        ItemSource::SushiLine(..) => match dest {
            ItemDest::Single(..) => create_store::<F, SushiTL, SingleItem>(filter, movetime),
            ItemDest::SushiChest(..) => create_store::<F, SushiTL, SushiChest>(filter, movetime),
            ItemDest::SushiLine(..) => create_store::<F, SushiTL, SushiTL>(filter, movetime),
            ItemDest::PureLine(..) => create_store::<F, SushiTL, PureTL>(filter, movetime),
        },
        ItemSource::PureLine(..) => match dest {
            ItemDest::Single(..) => create_store::<F, PureTL, SingleItem>(filter, movetime),
            ItemDest::SushiChest(..) => create_store::<F, PureTL, SushiChest>(filter, movetime),
            ItemDest::SushiLine(..) => create_store::<F, PureTL, SushiTL>(filter, movetime),
            ItemDest::PureLine(..) => create_store::<F, PureTL, PureTL>(filter, movetime),
        },
    }
}

fn create_store<
    F: InserterFilter + 'static,
    SK: InserterItemSourceKind + 'static,
    DK: InserterItemDestKind + 'static,
>(
    filter: F,
    movetime: u16,
) -> Box<dyn InserterStoreTrait>
where
    generic_2::InserterStore<F, SK, DK>: InserterStoreTrait + 'static,
{
    Box::new(generic_2::InserterStore::<F, SK, DK>::new(filter, movetime))
}

impl InserterStore {
    fn get_mut_or_insert(
        &mut self,
        filter: &ItemFilter,
        movetime: u16,
        source: ItemSource,
        dest: ItemDest,
    ) -> &mut dyn InserterStoreTrait {
        let item = match filter {
            ItemFilter::Single(item) => self
                .store_map
                .entry(ItemSet::single_item(*item))
                .or_default(),
            ItemFilter::Multi(item_set) => self.store_map.entry(item_set.clone()).or_default(),
        };

        let idx = item
            .entry(movetime)
            .or_default()
            .entry(SourceDestIndex::new(source, dest));

        match idx {
            Entry::Vacant(vacant_entry) => {
                let new_idx = self.stores.len();
                log::trace!(
                    "get_mut_or_insert: VACANT, creating new store {new_idx} for filter={filter:?} movetime={movetime} source={source:?} dest={dest:?}"
                );
                vacant_entry.insert_entry(new_idx);

                self.stores.push(create(filter, movetime, source, dest));

                &mut *self.stores[new_idx]
            },
            Entry::Occupied(idx) => {
                log::trace!(
                    "get_mut_or_insert: OCCUPIED store {} for filter={filter:?} movetime={movetime} source={source:?} dest={dest:?}",
                    idx.get()
                );
                &mut *self.stores[*idx.get()]
            },
        }
    }

    fn get(
        &self,
        filter: &ItemFilter,
        movetime: u16,
        source: ItemSource,
        dest: ItemDest,
    ) -> &dyn InserterStoreTrait {
        let item = match filter {
            ItemFilter::Single(item) => self.store_map.get(&ItemSet::single_item(*item)).unwrap(),
            ItemFilter::Multi(item_set) => self.store_map.get(item_set).unwrap(),
        };

        let idx = item
            .get(&movetime)
            .unwrap()
            .get(&SourceDestIndex::new(source, dest))
            .unwrap();

        &*self.stores[*idx]
    }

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
            InserterKind::Other {
                filter,
                source,
                dest,
                movetime,
            } => self
                .get_mut_or_insert(filter, *movetime, *source, *dest)
                .add_inserter_erased(inserter, *source, *dest),
        }
    }

    pub(crate) fn get_inserter_state(
        &self,
        id: InserterBackendID,
        kind: &InserterKind,
    ) -> InserterRenderState<Option<ItemStack>> {
        match kind {
            InserterKind::Other {
                filter,
                source,
                dest,
                movetime,
            } => {
                // FIXME: Check waitlists

                self.get(filter, *movetime, *source, *dest)
                    .get_inserter_state_erased(id)
            },

            InserterKind::EmptyInserter {} => InserterRenderState::WaitingForItems(None),
        }
    }

    pub(crate) fn remove_inserter(
        &mut self,
        id: InserterBackendID,
        inserter: &InserterKind,
    ) -> CanonicalInserter {
        match inserter {
            InserterKind::Other {
                filter,
                source,
                dest,
                movetime,
            } => {
                // FIXME: Check waitlists

                self.get_mut_or_insert(filter, *movetime, *source, *dest)
                    .remove_inserter_erased(id, None)
            },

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
            store_map,
            stores,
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

        let mut removed_stuff: Vec<_> = stores.into_iter().map(|v| Some(v)).collect();

        for (item, value) in store_map {
            let our_item = self.store_map.entry(item).or_default();
            for (movetime, map) in value {
                let our_movetime = our_item.entry(movetime).or_default();
                for (kind, removed_idx) in map {
                    let our_idx = match our_movetime.entry(kind) {
                        Entry::Vacant(vacant_entry) => todo!("INSERT DURING MERGE"),
                        Entry::Occupied(idx) => *idx.get(),
                    };

                    relocation.extend(
                        self.stores[our_idx]
                            .merge_erased(removed_stuff[removed_idx].take().unwrap()),
                    );
                }
            }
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
