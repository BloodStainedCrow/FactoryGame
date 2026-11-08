use std::num::NonZero;

use data::item::{Item, ItemCountType, ItemStack};
use itertools::Either;
use middle_indices::InserterMiddleID;

use crate::{
    inserter::generic::{
        BucketInfo, CanonicalInserter, InserterKindTrait, ItemDestTrait, ItemSourceDestProvider,
        ItemSourceTrait, State, WaitlistToken,
    },
    power_grid::inserter::InserterBackendID,
    slot_arenas::item_arena::{SingleItemSlice, SingleItemSlotIndex},
};

#[derive(Debug, Clone, Copy)]
pub(crate) struct PureToPure(pub(crate) Item);

impl InserterKindTrait for PureToPure {
    type ItemProvider<'a> = SingleItemSlice<'a>;

    type Hand = ItemCountType;

    type EmptyAndMovingBack = BucketEntry;

    type FullAndGoingOut = BucketEntry;

    type WaitingForItems = WaitlistEntry;

    type WaitingForSpaceInDestination = WaitlistEntry;

    fn try_take_item(
        &self,
        items: &mut Self::ItemProvider<'_>,
        arrived: Self::EmptyAndMovingBack,
    ) -> Result<(Self::FullAndGoingOut, Self::Hand), Option<Self::EmptyAndMovingBack>> {
        // FIXME: Actually do work

        Err(Some(arrived))
    }

    fn try_insert_item(
        &self,
        items: &mut Self::ItemProvider<'_>,
        arrived: Self::FullAndGoingOut,
    ) -> Result<Self::EmptyAndMovingBack, Option<Self::FullAndGoingOut>> {
        // FIXME: Actually do work

        Err(Some(arrived))
    }

    fn get_full_from_token(
        &self,
        middle_id: InserterMiddleID,
        movetime: u16,
        token: Either<Self::WaitingForItems, Self::WaitingForSpaceInDestination>,
    ) -> CanonicalInserter {
        let (hand, hand_size) = match token {
            Either::Left(WaitlistEntry {
                hand_size,
                count_wanted,
                ..
            }) => match NonZero::new(
                ItemCountType::from(hand_size) - ItemCountType::from(count_wanted),
            ) {
                Some(count) => (
                    Some(ItemStack {
                        item: self.0,
                        count,
                    }),
                    hand_size,
                ),
                None => (None, hand_size),
            },
            Either::Right(WaitlistEntry {
                count_wanted,
                hand_size,
                ..
            }) => (
                Some(ItemStack {
                    item: self.0,
                    count: count_wanted,
                }),
                hand_size,
            ),
        };

        CanonicalInserter {
            middle_id,
            hand,
            movetime,
            hand_size,
        }
    }

    fn get_full_from_bucket(
        &self,
        middle_id: InserterMiddleID,
        movetime: u16,
        bucket: Either<Self::EmptyAndMovingBack, Self::FullAndGoingOut>,
    ) -> CanonicalInserter {
        let (hand, hand_size) = match bucket {
            Either::Left(BucketEntry { hand_size, .. }) => (None, hand_size),
            Either::Right(BucketEntry { hand_size, .. }) => (
                Some(ItemStack {
                    item: self.0,
                    count: hand_size,
                }),
                hand_size,
            ),
        };

        CanonicalInserter {
            middle_id,
            hand,
            movetime,
            hand_size,
        }
    }

    fn get_state(
        &self,
        inserter: CanonicalInserter,
        id: InserterBackendID,
        source: <Self::ItemProvider<'_> as ItemSourceDestProvider>::SourceIndex,
        dest: <Self::ItemProvider<'_> as ItemSourceDestProvider>::DestIndex,
    ) -> (
        State<Self::Hand>,
        Either<Self::FullAndGoingOut, Self::EmptyAndMovingBack>,
        u16,
    ) {
        (
            State::Incoming,
            Either::Right(BucketEntry {
                inserter_id: id,
                source,
                dest,
                hand_size: inserter.hand_size,
            }),
            0,
        )
    }

    fn get_canonical_hand(&self, hand: Self::Hand) -> Option<ItemStack> {
        NonZero::new(hand).map(|count| ItemStack {
            item: self.0,
            count,
        })
    }
}

#[derive(Debug, Clone, Copy)]
pub struct BucketEntry {
    inserter_id: InserterBackendID,
    source: SingleItemSlotIndex,
    dest: SingleItemSlotIndex,
    hand_size: NonZero<ItemCountType>,
}

impl BucketInfo for BucketEntry {
    fn get_id(&self) -> InserterBackendID {
        self.inserter_id
    }
}

#[derive(Debug, Clone, Copy)]
pub struct WaitlistEntry {
    /// This is either the amount of space left in the hand or the amount of items left in hand
    count_wanted: NonZero<ItemCountType>,
    hand_size: NonZero<ItemCountType>,

    inserter_id: InserterBackendID,
    other: SingleItemSlotIndex,
}

impl WaitlistToken for WaitlistEntry {
    fn get_kind(&self) -> ! {
        todo!()
    }

    fn get_id(&self) -> InserterBackendID {
        self.inserter_id
    }
}

impl ItemSourceDestProvider for ! {
    type SourceIndex = !;

    type SourceSingle<'a> = !;

    type DestIndex = !;

    type DestSingle<'a> = !;

    fn get_source(&mut self, _index: Self::SourceIndex) -> Self::SourceSingle<'_> {
        *self
    }

    fn get_dest(&mut self, _index: Self::DestIndex) -> Self::DestSingle<'_> {
        *self
    }
}

impl ItemSourceTrait for ! {
    fn take_single_item(
        &mut self,
        _item: Item,
        _max_count: NonZero<ItemCountType>,
    ) -> Result<NonZero<ItemCountType>, ()> {
        *self
    }

    fn take_one_of_many_items(
        &mut self,
        _items: &data::item::item_set::ItemSet,
        _max_count: NonZero<ItemCountType>,
    ) -> Option<ItemStack> {
        *self
    }
}

impl ItemDestTrait for ! {
    fn try_put_item_stack(&mut self, _stack: ItemStack) -> Result<(), ItemStack> {
        *self
    }
}
