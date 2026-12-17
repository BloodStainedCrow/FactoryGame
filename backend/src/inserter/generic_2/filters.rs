use std::fmt::Debug;

use data::item::{
    Item,
    item_set::{ItemSet, ItemSetTrait},
};

use crate::inserter::generic_2::ItemFilter;

pub(crate) trait InserterFilter: Debug + Clone + Send + Sync + 'static {
    type ItemIdent: Debug + Clone + Copy + Send + Sync;

    fn test(&self, item: Item) -> bool;
    fn into_data(&self, item: Item) -> Self::ItemIdent;
    fn from_data(&self, data: Self::ItemIdent) -> Item;

    fn matches(&self, filter: &ItemFilter) -> bool;
}

#[derive(Debug, Clone, Copy)]
pub(crate) struct SingleItemFilter(Item);

impl SingleItemFilter {
    pub fn new(item: Item) -> Self {
        Self(item)
    }
}

impl InserterFilter for SingleItemFilter {
    type ItemIdent = ();

    fn test(&self, item: Item) -> bool {
        item == self.0
    }

    fn into_data(&self, item: Item) -> Self::ItemIdent {
        debug_assert_eq!(item, self.0);
        ()
    }

    fn from_data(&self, (): Self::ItemIdent) -> Item {
        self.0
    }

    fn matches(&self, filter: &ItemFilter) -> bool {
        *filter == ItemFilter::Single(self.0)
    }
}

impl InserterFilter for ItemSet {
    type ItemIdent = Item;

    fn test(&self, item: Item) -> bool {
        self.contains(item)
    }

    fn into_data(&self, item: Item) -> Self::ItemIdent {
        item
    }

    fn from_data(&self, data: Self::ItemIdent) -> Item {
        data
    }

    fn matches(&self, filter: &ItemFilter) -> bool {
        match filter {
            ItemFilter::Single(_) => false,
            ItemFilter::Multi(item_set) => item_set == self,
        }
    }
}
