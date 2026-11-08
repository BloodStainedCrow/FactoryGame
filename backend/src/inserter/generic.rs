use std::{fmt::Debug, num::NonZero};

use data::item::{
    Item, ItemCountType, ItemStack,
    item_set::{ItemSet, ItemSetTrait},
};
use itertools::{Either, Itertools};
use middle_indices::InserterMiddleID;
use stable_vec::StableVec;

use crate::{
    chests::sushi::SushiChest,
    inserter::{
        bucket::Bucket,
        power_tick::{MonotonicPowerTick, NoTick, PowerMult, RealTick, Tick},
    },
    power_grid::inserter::InserterBackendID,
};

#[derive(Debug, Clone)]
pub(crate) struct InserterStore<I: InserterKindTrait> {
    /// The inserter movetime in real_ticks
    // FIXME: Typing
    movetime: u16,

    power_timer: MonotonicPowerTick,

    inserters: StableVec<InserterState<I::Hand>>,
    middle_ids: StableVec<InserterMiddleID>,

    incoming_buckets: Bucket<I::EmptyAndMovingBack>,
    outgoing_buckets: Bucket<I::FullAndGoingOut>,

    kind: I,
}

#[derive(Debug, Clone, Copy)]
struct InserterState<H: Copy> {
    /// This is used to calculate how far the inserter has moved (implicitly)
    /// Since the maximum inserter move time is `u16::MAX` we can use a u16 here
    /// After an inserter is done moving, its information is added to the waitlist and MUST be read first from there. The info here WILL become incorrect after `movetime`
    time_updated: RealTick,

    state: State<H>,
}

#[derive(Debug, Clone, Copy)]
pub(super) enum State<H: Copy> {
    Outgoing(H),
    Incoming,
}

impl<I: InserterKindTrait> From<(&I, InserterRenderState<I::Hand>)>
    for InserterRenderState<Option<ItemStack>>
{
    fn from((kind, state): (&I, InserterRenderState<I::Hand>)) -> Self {
        match state {
            InserterRenderState::WaitingForItems(hand) => {
                InserterRenderState::WaitingForItems(kind.get_canonical_hand(hand))
            },
            InserterRenderState::FullAndMovingOut(hand, t) => {
                InserterRenderState::FullAndMovingOut(kind.get_canonical_hand(hand), t)
            },
            InserterRenderState::WaitingForSpaceInDestination(hand) => {
                InserterRenderState::WaitingForSpaceInDestination(kind.get_canonical_hand(hand))
            },
            InserterRenderState::EmptyAndMovingBack(t) => {
                InserterRenderState::EmptyAndMovingBack(t)
            },
        }
    }
}

pub enum InserterRenderState<H> {
    WaitingForItems(H),
    FullAndMovingOut(H, f32),
    WaitingForSpaceInDestination(H),
    EmptyAndMovingBack(f32),
}

impl<H: Copy> From<(InserterState<H>, &MonotonicPowerTick, u16)> for InserterRenderState<H> {
    fn from((state, current_time, movetime): (InserterState<H>, &MonotonicPowerTick, u16)) -> Self {
        let time_passed = current_time.time_since(state.time_updated);

        debug_assert!(time_passed <= movetime);

        let move_perc = f32::from(time_passed) / f32::from(movetime);

        match state.state {
            State::Outgoing(hand) => Self::FullAndMovingOut(hand.into(), move_perc),
            State::Incoming => Self::EmptyAndMovingBack(move_perc),
        }
    }
}

#[derive(Debug, Clone)]
pub struct CanonicalInserter {
    pub middle_id: InserterMiddleID,
    pub movetime: u16,
    pub hand: Option<ItemStack>,
    pub hand_size: NonZero<ItemCountType>,
}

impl<I: InserterKindTrait> InserterStore<I> {
    pub fn new(kind: I, movetime: u16) -> Self {
        Self {
            movetime,
            power_timer: MonotonicPowerTick::default(),
            inserters: StableVec::new(),
            middle_ids: StableVec::new(),
            incoming_buckets: Bucket::new(movetime.into()),
            outgoing_buckets: Bucket::new(movetime.into()),
            kind,
        }
    }

    // FIXME: Allow the sort of optimizations I did for Belt-Storage inserters to work!
    pub fn update(&mut self, power_mult: PowerMult, items: &mut I::ItemProvider<'_>) {
        match self.power_timer.advance(power_mult) {
            Ok(Tick) => {},
            Err(NoTick) => {
                return;
            },
        }

        // FIXME: Avoid allocating here
        let now_waiting_for_items = self.incoming_buckets.advance().collect_vec();

        for arrived in now_waiting_for_items {
            let id = arrived.get_id();
            match self.kind.try_take_item(items, arrived) {
                Ok((going_out, new_hand)) => {
                    self.outgoing_buckets.add(going_out);

                    // TODO: These writes could be non-temporal. This data will not get read or written until the game state update is complete (either for rendering or for actions)
                    // TODO: Profile if that is even worth the trouble
                    self.inserters[id.0 as usize].state = State::Outgoing(new_hand);
                    self.inserters[id.0 as usize].time_updated =
                        self.power_timer.get_current_real();
                },
                Err(None) => {
                    // Was added to waitlist
                },
                Err(Some(busy_waiting)) => {
                    self.incoming_buckets.retry_next_tick(busy_waiting);
                },
            }
        }

        // FIXME: Avoid allocating here
        let now_going_back = self.outgoing_buckets.advance().collect_vec();

        for arrived in now_going_back {
            let id = arrived.get_id();
            match self.kind.try_insert_item(items, arrived) {
                Ok(going_out) => {
                    self.incoming_buckets.add(going_out);

                    // TODO: These writes could be non-temporal. This data will not get read or written until the game state update is complete (either for rendering or for actions)
                    // TODO: Profile if that is even worth the trouble
                    self.inserters[id.0 as usize].state = State::Incoming;
                    self.inserters[id.0 as usize].time_updated =
                        self.power_timer.get_current_real();
                },
                Err(None) => {
                    // Was added to waitlist
                },
                Err(Some(busy_waiting)) => {
                    self.outgoing_buckets.retry_next_tick(busy_waiting);
                },
            }
        }
    }

    /// The caller must first check the waitlists this inserter is attached to, to prevent long waiting inserters from misreporting!
    pub fn get_state_after_checking_waitlist(
        &self,
        id: InserterBackendID,
    ) -> InserterRenderState<Option<ItemStack>> {
        let ins = self.inserters[id.0 as usize];

        let state = (ins, &self.power_timer, self.movetime).into();

        (&self.kind, state).into()
    }

    pub fn add_inserter(
        &mut self,
        inserter: CanonicalInserter,
        source: <I::ItemProvider<'_> as ItemSourceDestProvider>::SourceIndex,
        dest: <I::ItemProvider<'_> as ItemSourceDestProvider>::DestIndex,
    ) -> InserterBackendID {
        let middle_id_index = self.middle_ids.push(inserter.middle_id);

        let id = InserterBackendID(
            middle_id_index
                .try_into()
                .expect("More than u32::MAX inserters"),
        );

        let (state, bucket, progress_along) = self.kind.get_state(inserter, id, source, dest);
        match &state {
            State::Outgoing(_) => {
                let Either::Left(bucket) = bucket else {
                    unreachable!()
                };
                self.outgoing_buckets.add_at(bucket, progress_along.into());
            },
            State::Incoming => {
                let Either::Right(bucket) = bucket else {
                    unreachable!()
                };
                self.incoming_buckets.add_at(bucket, progress_along.into());
            },
        }

        let index = self.inserters.push(InserterState {
            time_updated: self
                .power_timer
                .get_current_real()
                .move_back_in_time(progress_along),
            state,
        });

        assert_eq!(index, middle_id_index);

        id
    }

    pub fn remove_inserter(
        &mut self,
        id: InserterBackendID,
        token_already_removed: Option<Either<I::WaitingForItems, I::WaitingForSpaceInDestination>>,
    ) -> CanonicalInserter {
        let state = self.get_state_after_checking_waitlist(id);
        let _inserter = self
            .inserters
            .remove(id.0 as usize)
            .expect("Tried to remove inserter that did not exist");
        let middle_id = self
            .middle_ids
            .remove(id.0 as usize)
            .expect("Tried to remove inserter that did not exist");

        if let Some(waitlist_token) = token_already_removed {
            self.kind
                .get_full_from_token(middle_id, self.movetime, waitlist_token)
        } else {
            match state {
                // TODO: We should be able to calculate the bucket to avoid searching
                InserterRenderState::FullAndMovingOut(_, _) => {
                    let bucket = self
                        .outgoing_buckets
                        .remove_first(|b| b.get_id() == id)
                        .expect("Where else would it be?");

                    self.kind
                        .get_full_from_bucket(middle_id, self.movetime, Either::Right(bucket))
                },
                InserterRenderState::EmptyAndMovingBack(_) => {
                    let bucket = self
                        .incoming_buckets
                        .remove_first(|b| b.get_id() == id)
                        .expect("Where else would it be?");

                    self.kind
                        .get_full_from_bucket(middle_id, self.movetime, Either::Left(bucket))
                },
                _ => unreachable!(),
            }
        }
    }
}

pub trait InserterKindTrait {
    type ItemProvider<'a>: ItemSourceDestProvider;

    type Hand: Copy;

    type EmptyAndMovingBack: BucketInfo + Debug + Clone + Copy;
    type FullAndGoingOut: BucketInfo + Debug + Clone + Copy;
    type WaitingForItems: WaitlistToken + Debug + Clone + Copy;
    type WaitingForSpaceInDestination: WaitlistToken + Debug + Clone + Copy;

    // TODO: What if something does not have a waitlist?
    fn try_take_item(
        &self,
        items: &mut Self::ItemProvider<'_>,
        arrived: Self::EmptyAndMovingBack,
    ) -> Result<(Self::FullAndGoingOut, Self::Hand), Option<Self::EmptyAndMovingBack>>;
    // TODO: What if something does not have a waitlist?
    fn try_insert_item(
        &self,
        items: &mut Self::ItemProvider<'_>,
        arrived: Self::FullAndGoingOut,
    ) -> Result<Self::EmptyAndMovingBack, Option<Self::FullAndGoingOut>>;

    fn get_full_from_token(
        &self,
        middle_id: InserterMiddleID,
        movetime: u16,
        token: Either<Self::WaitingForItems, Self::WaitingForSpaceInDestination>,
    ) -> CanonicalInserter;

    fn get_full_from_bucket(
        &self,
        middle_id: InserterMiddleID,
        movetime: u16,
        bucket: Either<Self::EmptyAndMovingBack, Self::FullAndGoingOut>,
    ) -> CanonicalInserter;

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
    );

    fn get_canonical_hand(&self, hand: Self::Hand) -> Option<ItemStack>;
}

pub(super) trait WaitlistToken {
    fn get_kind(&self) -> !;
    fn get_id(&self) -> InserterBackendID;
}

pub(super) trait BucketInfo {
    fn get_id(&self) -> InserterBackendID;
}

pub trait ItemSourceDestProvider {
    type SourceIndex;
    type SourceSingle<'s>: ItemSourceTrait
    where
        Self: 's;
    type DestIndex;
    type DestSingle<'s>: ItemDestTrait
    where
        Self: 's;

    fn get_source(&mut self, index: Self::SourceIndex) -> Self::SourceSingle<'_>;
    fn get_dest(&mut self, index: Self::DestIndex) -> Self::DestSingle<'_>;
}

impl<'a, A, B> ItemSourceDestProvider for (A, B)
where
    A: ItemSourceProvider + 'a,
    B: ItemDestProvider + 'a,
{
    type SourceIndex = A::Index;
    type SourceSingle<'b>
        = A::Single<'b>
    where
        (A, B): 'b;

    type DestIndex = B::Index;
    type DestSingle<'b>
        = B::Single<'b>
    where
        (A, B): 'b;

    fn get_source(&mut self, index: Self::SourceIndex) -> Self::SourceSingle<'_> {
        self.0.get_source(index)
    }

    fn get_dest(&mut self, index: Self::DestIndex) -> Self::DestSingle<'_> {
        self.1.get_dest(index)
    }
}

pub trait ItemSourceProvider {
    type Index;
    type Single<'s>: ItemSourceTrait
    where
        Self: 's;

    fn get_source(&mut self, index: Self::Index) -> Self::Single<'_>;
}

pub trait ItemDestProvider {
    type Index;
    type Single<'s>: ItemDestTrait
    where
        Self: 's;

    fn get_dest(&mut self, index: Self::Index) -> Self::Single<'_>;
}

pub trait ItemSourceTrait {
    fn take_single_item(
        &mut self,
        item: Item,
        max_count: NonZero<ItemCountType>,
    ) -> Result<NonZero<ItemCountType>, ()>;
    fn take_one_of_many_items(
        &mut self,
        items: &ItemSet,
        max_count: NonZero<ItemCountType>,
    ) -> Option<ItemStack>;
}

impl<T: ItemSourceTrait> ItemSourceTrait for [T] {
    fn take_single_item(
        &mut self,
        item: Item,
        mut max_count: NonZero<ItemCountType>,
    ) -> Result<NonZero<ItemCountType>, ()> {
        let mut taken = 0;
        for source in self {
            let new_taken = source
                .take_single_item(item, max_count)
                .map_or(0, Into::into);
            taken += new_taken;
            max_count = match NonZero::new(ItemCountType::from(max_count) - taken) {
                Some(new_max) => new_max,
                None => {
                    debug_assert_eq!(ItemCountType::from(max_count), new_taken);
                    return Ok(NonZero::new(taken).unwrap());
                },
            };
        }

        match NonZero::new(taken) {
            Some(v) => Ok(v),
            None => Err(()),
        }
    }

    fn take_one_of_many_items(
        &mut self,
        items: &ItemSet,
        max_count: NonZero<ItemCountType>,
    ) -> Option<ItemStack> {
        for i in 0..self.len() {
            let source = &mut self[i];
            let new_taken = source.take_one_of_many_items(items, max_count);
            match new_taken {
                Some(stack) => {
                    let new_max = match NonZero::new(
                        ItemCountType::from(max_count) - ItemCountType::from(stack.count),
                    ) {
                        Some(new_max) => new_max,
                        None => return Some(stack),
                    };

                    return self[(i + 1)..]
                        .take_single_item(stack.item, new_max)
                        .map_or(Some(stack), |add_count| {
                            Some(stack.increase_count(add_count.into()))
                        });
                },
                None => {},
            }
        }

        None
    }
}

pub trait ItemDestTrait {
    fn try_put_item_stack(&mut self, stack: ItemStack) -> Result<(), ItemStack>;
}

impl<T: ItemDestTrait> ItemDestTrait for [T] {
    fn try_put_item_stack(&mut self, mut stack: ItemStack) -> Result<(), ItemStack> {
        for dest in self {
            match dest.try_put_item_stack(stack) {
                Ok(()) => return Ok(()),
                Err(remaining) => stack = remaining,
            }
        }

        Err(stack)
    }
}

// Sushi Chest
impl ItemSourceTrait for SushiChest {
    fn take_single_item(
        &mut self,
        item: Item,
        count: NonZero<ItemCountType>,
    ) -> Result<NonZero<ItemCountType>, ()> {
        self.try_remove_item(count, |i| i == item)
            .ok_or(())
            .map(|stack| stack.count.into())
    }

    fn take_one_of_many_items(
        &mut self,
        items: &ItemSet,
        count: NonZero<ItemCountType>,
    ) -> Option<ItemStack> {
        self.try_remove_item(count, |i| items.contains(i))
    }
}
impl ItemDestTrait for SushiChest {
    fn try_put_item_stack(&mut self, stack: ItemStack) -> Result<(), ItemStack> {
        self.try_add_item_stack(stack)
    }
}
