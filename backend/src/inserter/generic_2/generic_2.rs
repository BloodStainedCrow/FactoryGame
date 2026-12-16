use std::{fmt::Debug, num::NonZero};

use data::item::{ItemCountType, ItemStack};
use itertools::Itertools;
use middle_indices::InserterMiddleID;
use stable_vec::StableVec;

use crate::{
    inserter::{
        bucket::Bucket,
        generic_2::filters::InserterFilter,
        power_tick::{MonotonicPowerTick, NoTick, PowerMult, RealTick, Tick},
    },
    power_grid::inserter::InserterBackendID,
};

pub(super) trait InserterItemSource<F: InserterFilter> {
    type Index: Debug + Clone + Copy;

    fn try_take_all_or_wait(
        &mut self,
        index: Self::Index,
        count: NonZero<ItemCountType>,
        filter: &F,
    ) -> Result<F::ItemIdent, bool>;
}

// impl<F: InserterFilter, A: InserterItemSource<F>, B: InserterItemSource<F>> InserterItemSource<F>
//     for (A, B)
// {
//     type Index = (A::Index, B::Index);

//     fn try_take_all_or_wait(
//         &mut self,
//         index: Self::Index,
//         count: NonZero<ItemCountType>,
//     ) -> Result<<F as InserterFilter>::Data, bool> {
//     }
// }

pub(super) trait InserterItemDest<F: InserterFilter> {
    type Index: Debug + Clone + Copy;

    fn try_insert_all_or_wait(
        &mut self,
        index: Self::Index,
        count: NonZero<ItemCountType>,
        content: F::ItemIdent,
    ) -> Result<(), bool>;
}

#[derive(Debug, Clone)]
struct InserterStore<F: InserterFilter, S: InserterItemSource<F>, D: InserterItemDest<F>> {
    /// The inserter movetime in real_ticks
    // FIXME: Typing
    movetime: u16,

    power_timer: MonotonicPowerTick,

    hand_size: StableVec<NonZero<ItemCountType>>,
    inserters: StableVec<InserterState<F::ItemIdent>>,
    middle_ids: StableVec<InserterMiddleID>,

    incoming_buckets: Bucket<EmptyAndMovingBack<S::Index, D::Index>>,
    outgoing_buckets: Bucket<FullAndGoingOut<S::Index, D::Index, F::ItemIdent>>,

    filter: F,
}

#[derive(Debug, Clone, Copy)]
struct EmptyAndMovingBack<S, D> {
    inserter_id: InserterBackendID,
    source: S,
    dest: D,
    hand_size: NonZero<ItemCountType>,
}

#[derive(Debug, Clone, Copy)]
struct FullAndGoingOut<S, D, H> {
    inserter_id: InserterBackendID,
    source: S,
    dest: D,
    hand_size: NonZero<ItemCountType>,
    content: H,
}

impl<F: InserterFilter, S: InserterItemSource<F>, D: InserterItemDest<F>> InserterStore<F, S, D> {
    pub fn new(filter: F, movetime: u16) -> Self {
        Self {
            movetime,
            power_timer: MonotonicPowerTick::default(),
            inserters: StableVec::new(),
            hand_size: StableVec::new(),
            middle_ids: StableVec::new(),
            incoming_buckets: Bucket::new(movetime.into()),
            outgoing_buckets: Bucket::new(movetime.into()),

            filter,
        }
    }

    // Note: This is more conceptual than inteded to be used, since if S == D this signature will not work!
    fn update(&mut self, power_mult: PowerMult, source: &mut S, dest: &mut D) {
        match self.power_timer.advance(power_mult) {
            Ok(Tick) => {},
            Err(NoTick) => {
                return;
            },
        }

        let now_waiting_for_items = self.incoming_buckets.advance().collect_vec();

        for arrived in now_waiting_for_items {
            let id = arrived.inserter_id;
            match source.try_take_all_or_wait(arrived.source, arrived.hand_size, &self.filter) {
                Ok(content) => {
                    self.outgoing_buckets.add(FullAndGoingOut {
                        inserter_id: id,
                        source: arrived.source,
                        dest: arrived.dest,
                        hand_size: arrived.hand_size,
                        content,
                    });

                    // TODO: These writes could be non-temporal. This data will not get read or written until the game state update is complete (either for rendering or for actions)
                    // TODO: Profile if that is even worth the trouble
                    self.inserters[id.0 as usize].state = State::Outgoing(content);
                    self.inserters[id.0 as usize].time_updated =
                        self.power_timer.get_current_real();
                },
                Err(added_to_waitlist) => {
                    if !added_to_waitlist {
                        self.incoming_buckets.retry_next_tick(arrived);
                    }
                },
            }
        }

        // FIXME: Avoid allocating here
        let now_going_back = self.outgoing_buckets.advance().collect_vec();

        for arrived in now_going_back {
            let id = arrived.inserter_id;
            match dest.try_insert_all_or_wait(arrived.dest, arrived.hand_size, arrived.content) {
                Ok(()) => {
                    self.incoming_buckets.add(EmptyAndMovingBack {
                        inserter_id: id,
                        source: arrived.source,
                        dest: arrived.dest,
                        hand_size: arrived.hand_size,
                    });

                    // TODO: These writes could be non-temporal. This data will not get read or written until the game state update is complete (either for rendering or for actions)
                    // TODO: Profile if that is even worth the trouble
                    self.inserters[id.0 as usize].state = State::Incoming;
                    self.inserters[id.0 as usize].time_updated =
                        self.power_timer.get_current_real();
                },
                Err(added_to_waitlist) => {
                    if !added_to_waitlist {
                        self.outgoing_buckets.retry_next_tick(arrived);
                    }
                },
            }
        }
    }

    /// The caller must first check the waitlists this inserter is attached to, to prevent long waiting inserters from misreporting!
    pub fn get_state_after_checking_waitlist(
        &self,
        id: InserterBackendID,
    ) -> InserterRenderState<ItemStack> {
        let ins = self.inserters[id.0 as usize];
        let hand_size = self.hand_size[id.0 as usize];

        let state: InserterRenderState<F::ItemIdent> =
            (ins, &self.power_timer, self.movetime).into();

        match state {
            InserterRenderState::FullAndMovingOut(h, t) => InserterRenderState::FullAndMovingOut(
                ItemStack {
                    item: self.filter.from_data(h),
                    count: hand_size,
                },
                t,
            ),
            InserterRenderState::EmptyAndMovingBack(t) => {
                InserterRenderState::EmptyAndMovingBack(t)
            },

            _ => unreachable!(),
        }
    }

    pub fn add_inserter(
        &mut self,
        inserter: CanonicalInserter,
        source: S::Index,
        dest: D::Index,
    ) -> InserterBackendID {
        let middle_id_index = self.middle_ids.push(inserter.middle_id);

        let id = InserterBackendID(
            middle_id_index
                .try_into()
                .expect("More than u32::MAX inserters"),
        );

        // TODO: Add in the correct place instead of discarding items and movement
        let progress_along = 0;
        self.incoming_buckets.add_at(
            EmptyAndMovingBack {
                inserter_id: id,
                source,
                dest,
                hand_size: inserter.hand_size,
            },
            progress_along.into(),
        );

        let index = self.inserters.push(InserterState {
            time_updated: self
                .power_timer
                .get_current_real()
                .move_back_in_time(progress_along),
            state: State::Incoming,
        });
        let hand_size_index = self.hand_size.push(inserter.hand_size);

        assert_eq!(index, middle_id_index);
        assert_eq!(index, hand_size_index);

        id
    }

    pub fn remove_inserter(
        &mut self,
        id: InserterBackendID,
        // token_already_removed: Option<Either<WaitingForItems, WaitingForSpaceInDestination>>,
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

        todo!()
        // if let Some(waitlist_token) = token_already_removed {
        //     self.kind
        //         .get_full_from_token(middle_id, self.movetime, waitlist_token)
        // } else {
        //     match state {
        //         // TODO: We should be able to calculate the bucket to avoid searching
        //         InserterRenderState::FullAndMovingOut(_, _) => {
        //             let bucket = self
        //                 .outgoing_buckets
        //                 .remove_first(|b| b.inserter_id == id)
        //                 .expect("Where else would it be?");

        //             self.kind
        //                 .get_full_from_bucket(middle_id, self.movetime, Either::Right(bucket))
        //         },
        //         InserterRenderState::EmptyAndMovingBack(_) => {
        //             let bucket = self
        //                 .incoming_buckets
        //                 .remove_first(|b| b.inserter_id == id)
        //                 .expect("Where else would it be?");

        //             self.kind
        //                 .get_full_from_bucket(middle_id, self.movetime, Either::Left(bucket))
        //         },
        //         _ => unreachable!(),
        //     }
        // }
    }
}

pub enum InserterRenderState<Hand> {
    WaitingForItems(Hand),
    FullAndMovingOut(Hand, f32),
    WaitingForSpaceInDestination(Hand),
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

#[derive(Debug, Clone)]
pub struct CanonicalInserter {
    pub middle_id: InserterMiddleID,
    pub movetime: u16,
    pub hand: Option<ItemStack>,
    pub hand_size: NonZero<ItemCountType>,
}
