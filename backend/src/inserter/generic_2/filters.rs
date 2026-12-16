use std::fmt::Debug;

use data::item::{
    Item,
    item_set::{ItemSet, ItemSetTrait},
};

pub(crate) trait InserterFilter: Debug + Clone {
    type ItemIdent: Debug + Clone + Copy;

    fn test(&self, item: Item) -> bool;
    fn into_data(&self, item: Item) -> Self::ItemIdent;
    fn from_data(&self, data: Self::ItemIdent) -> Item;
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
}
