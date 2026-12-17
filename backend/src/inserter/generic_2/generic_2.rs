use std::{fmt::Debug, num::NonZero};

use data::item::{ItemCountType, ItemStack};
use itertools::Itertools;
use middle_indices::InserterMiddleID;
use stable_vec::StableVec;

use crate::{
    RelocationInfo,
    inserter::{
        bucket::Bucket,
        generic_2::{
            CanonicalInserter, InserterRenderState, ItemDest, ItemFilter, ItemSource,
            ReinsertionToken, filters::InserterFilter,
        },
        power_tick::{MonotonicPowerTick, NoTick, PowerMult, RealTick, Tick},
    },
    power_grid::inserter::InserterBackendID,
};

pub(super) trait InserterItemSource<F: InserterFilter> {
    type Kind: InserterItemSourceKind;

    fn try_take_all_or_wait(
        &mut self,
        index: <Self::Kind as InserterItemSourceKind>::Index,
        count: NonZero<ItemCountType>,
        filter: &F,
    ) -> Result<F::ItemIdent, bool>;
}

pub(crate) trait InserterItemSourceKind: 'static + Debug + Clone {
    type Index: Debug + Clone + Copy + TryFrom<ItemSource, Error: Debug> + Send + Sync + 'static;

    fn matches(source: ItemSource) -> bool;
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
    type Kind: InserterItemDestKind;

    fn try_insert_all_or_wait(
        &mut self,
        index: <Self::Kind as InserterItemDestKind>::Index,
        count: NonZero<ItemCountType>,
        content: F::ItemIdent,
    ) -> Result<(), bool>;
}

pub(crate) trait InserterItemDestKind: 'static + Debug + Clone {
    type Index: Debug + Clone + Copy + TryFrom<ItemDest, Error: Debug> + Send + Sync + 'static;

    fn matches(dest: ItemDest) -> bool;
}

#[derive(Debug, Clone)]
pub(crate) struct InserterStore<
    F: InserterFilter,
    S: InserterItemSourceKind,
    D: InserterItemDestKind,
> {
    /// The inserter movetime in real_ticks
    // FIXME: Typing
    movetime: u16,

    power_timer: MonotonicPowerTick,

    cold_data: StableVec<ColdData>,
    lukewarm_data: StableVec<LukewarmData<F::ItemIdent, S::Index, D::Index>>,

    incoming_buckets: Bucket<EmptyAndMovingBack>,
    outgoing_buckets: Bucket<FullAndGoingOut<F::ItemIdent>>,

    filter: F,
}

#[derive(Debug, Clone)]
struct ColdData {
    middle_id: InserterMiddleID,
}

#[derive(Debug, Clone)]
struct LukewarmData<Ident: Copy, SI: Copy, DI: Copy> {
    state: InserterState<Ident>,
    hand_size: NonZero<ItemCountType>,
    source: SI,
    dest: DI,
}

#[derive(Debug, Clone, Copy)]
struct EmptyAndMovingBack {
    inserter_id: InserterBackendID,
}

#[derive(Debug, Clone, Copy)]
struct FullAndGoingOut<H> {
    inserter_id: InserterBackendID,
    content: H,
}

impl<F: InserterFilter, SK: InserterItemSourceKind, DK: InserterItemDestKind>
    InserterStore<F, SK, DK>
{
    pub fn new(filter: F, movetime: u16) -> Self {
        Self {
            movetime,
            power_timer: MonotonicPowerTick::default(),
            cold_data: StableVec::new(),
            lukewarm_data: StableVec::new(),
            incoming_buckets: Bucket::new(movetime.into()),
            outgoing_buckets: Bucket::new(movetime.into()),

            filter,
        }
    }

    // Note: This is more conceptual than inteded to be used, since if S == D this signature will not work!
    fn update<S, D>(&mut self, power_mult: PowerMult, source: &mut S, dest: &mut D)
    where
        S: InserterItemSource<F, Kind = SK>,
        D: InserterItemDest<F, Kind = DK>,
    {
        match self.power_timer.advance(power_mult) {
            Ok(Tick) => {},
            Err(NoTick) => {
                return;
            },
        }

        let now_waiting_for_items = self.incoming_buckets.advance().collect_vec();

        for arrived in now_waiting_for_items {
            let id = arrived.inserter_id;
            let data = &mut self.lukewarm_data[id.0 as usize];
            match source.try_take_all_or_wait(data.source, data.hand_size, &self.filter) {
                Ok(content) => {
                    self.outgoing_buckets.add(FullAndGoingOut {
                        inserter_id: id,
                        content,
                    });

                    // TODO: These writes could be non-temporal. This data will not get read or written until the game state update is complete (either for rendering or for actions)
                    // TODO: Profile if that is even worth the trouble
                    data.state.state = State::Outgoing(content);
                    data.state.time_updated = self.power_timer.get_current_real();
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
            let data = &mut self.lukewarm_data[id.0 as usize];
            match dest.try_insert_all_or_wait(data.dest, data.hand_size, arrived.content) {
                Ok(()) => {
                    self.incoming_buckets
                        .add(EmptyAndMovingBack { inserter_id: id });

                    // TODO: These writes could be non-temporal. This data will not get read or written until the game state update is complete (either for rendering or for actions)
                    // TODO: Profile if that is even worth the trouble
                    data.state.state = State::Incoming;
                    data.state.time_updated = self.power_timer.get_current_real();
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
    ) -> InserterRenderState<Option<ItemStack>> {
        let data = &self.lukewarm_data[id.0 as usize];
        let ins = data.state;
        let hand_size = data.hand_size;

        let state: InserterRenderState<F::ItemIdent> =
            (ins, &self.power_timer, self.movetime).into();

        match state {
            InserterRenderState::FullAndMovingOut(h, t) => InserterRenderState::FullAndMovingOut(
                Some(ItemStack {
                    item: self.filter.from_data(h),
                    count: hand_size,
                }),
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
        source: SK::Index,
        dest: DK::Index,
    ) -> InserterBackendID {
        let middle_id_index = self.cold_data.push(ColdData {
            middle_id: inserter.middle_id,
        });

        let id = InserterBackendID(
            middle_id_index
                .try_into()
                .expect("More than u32::MAX inserters"),
        );

        // TODO: Add in the correct place instead of discarding items and movement
        let progress_along = 0;
        self.incoming_buckets.add_at(
            EmptyAndMovingBack { inserter_id: id },
            progress_along.into(),
        );

        let index = self.lukewarm_data.push(LukewarmData {
            state: InserterState {
                time_updated: self
                    .power_timer
                    .get_current_real()
                    .move_back_in_time(progress_along),
                state: State::Incoming,
            },
            hand_size: inserter.hand_size,
            source,
            dest,
        });

        assert_eq!(index, middle_id_index);

        id
    }

    pub fn remove_inserter(
        &mut self,
        id: InserterBackendID,
        token_already_removed: Option<!>,
    ) -> CanonicalInserter {
        log::trace!(
            "generic_2::remove_inserter: id={id:?} lukewarm_len={} cold_len={}",
            self.lukewarm_data.num_elements(),
            self.cold_data.num_elements()
        );
        let state = self.get_state_after_checking_waitlist(id);
        let LukewarmData {
            state: _,
            hand_size,
            source: _,
            dest: _,
        } = self
            .lukewarm_data
            .remove(id.0 as usize)
            .expect("Tried to remove inserter that did not exist");

        let ColdData { middle_id } = self
            .cold_data
            .remove(id.0 as usize)
            .expect("Tried to remove inserter that did not exist");

        let hand = if let Some(waitlist_token) = token_already_removed {
            waitlist_token
        } else {
            match state {
                // TODO: We should be able to calculate the bucket to avoid searching
                InserterRenderState::FullAndMovingOut(_, _) => {
                    let bucket = self
                        .outgoing_buckets
                        .remove_first(|b| b.inserter_id == id)
                        .expect("Where else would it be?");

                    Some(ItemStack {
                        item: self.filter.from_data(bucket.content),
                        count: hand_size,
                    })
                },
                InserterRenderState::EmptyAndMovingBack(_) => {
                    let _bucket = self
                        .incoming_buckets
                        .remove_first(|b| b.inserter_id == id)
                        .expect("Where else would it be?");

                    None
                },
                _ => unreachable!(),
            }
        };

        CanonicalInserter {
            middle_id,
            movetime: self.movetime,
            hand,
            hand_size,
        }
    }

    fn reinsert_waitlist_token(&mut self, token: ReinsertionToken) {
        match token.dir {
            super::WaitlistDir::WaitingForItems => {
                // This is now full
                self.outgoing_buckets.add(FullAndGoingOut {
                    inserter_id: token.inserter_id,
                    content: self.filter.into_data(token.item),
                });
            },
            super::WaitlistDir::WaitingForSpace => {
                // This is now empty
                self.incoming_buckets.add(EmptyAndMovingBack {
                    inserter_id: token.inserter_id,
                });
            },
        }
    }
}

impl<F: InserterFilter, S: InserterItemSourceKind, D: InserterItemDestKind> InserterStoreTrait
    for InserterStore<F, S, D>
{
    fn add_inserter_erased(
        &mut self,
        inserter: CanonicalInserter,
        source: ItemSource,
        dest: ItemDest,
    ) -> InserterBackendID {
        self.add_inserter(
            inserter,
            source
                .try_into()
                .expect("Failed to convert item conn to correct index"),
            dest.try_into()
                .expect("Failed to convert item conn to correct index"),
        )
    }

    fn get_inserter_state_erased(
        &self,
        id: InserterBackendID,
    ) -> InserterRenderState<Option<ItemStack>> {
        self.get_state_after_checking_waitlist(id)
    }

    fn remove_inserter_erased(
        &mut self,
        id: InserterBackendID,
        token_already_removed: Option<!>,
    ) -> CanonicalInserter {
        self.remove_inserter(id, token_already_removed)
    }

    fn matches(
        &self,
        movetime: u16,
        filter: &ItemFilter,
        source: ItemSource,
        dest: ItemDest,
    ) -> bool {
        self.movetime == movetime
            && self.filter.matches(filter)
            && S::matches(source)
            && D::matches(dest)
    }

    fn clone_erased(&self) -> Box<dyn InserterStoreTrait> {
        Box::new(self.clone())
    }

    fn merge_erased(
        &mut self,
        other: Box<dyn InserterStoreTrait>,
    ) -> Vec<RelocationInfo<InserterMiddleID, InserterBackendID>> {
        todo!("MERGE")
    }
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

pub(crate) trait InserterStoreTrait: Debug + Send + Sync {
    fn add_inserter_erased(
        &mut self,
        inserter: CanonicalInserter,
        source: ItemSource,
        dest: ItemDest,
    ) -> InserterBackendID;

    fn get_inserter_state_erased(
        &self,
        id: InserterBackendID,
    ) -> InserterRenderState<Option<ItemStack>>;

    fn remove_inserter_erased(
        &mut self,
        id: InserterBackendID,
        token_already_removed: Option<!>,
    ) -> CanonicalInserter;

    fn matches(
        &self,
        movetime: u16,
        filter: &ItemFilter,
        source: ItemSource,
        dest: ItemDest,
    ) -> bool;

    fn clone_erased(&self) -> Box<dyn InserterStoreTrait>;

    #[must_use]
    fn merge_erased(
        &mut self,
        other: Box<dyn InserterStoreTrait>,
    ) -> Vec<RelocationInfo<InserterMiddleID, InserterBackendID>>;
}
