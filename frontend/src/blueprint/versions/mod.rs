mod graphical;
mod old;
mod v0;

use std::cmp::Ordering::{Equal, Greater, Less};

use itertools::Itertools;
use log::error;
pub use v0::Blueprint;

use crate::{
    GameState,
    action::{self, ActionKind, ApplyActionError},
    blueprint::string::{BlueprintString, BlueprintStringCorrupt, RawBlueprintStringData},
};

type CurrentBlueprint = Blueprint;

pub trait VersionedBlueprint: Into<CurrentBlueprint> + for<'a> TryFrom<&'a [u8]> {
    fn get_version() -> u32;
}

impl TryFrom<&BlueprintString> for CurrentBlueprint {
    type Error = BlueprintStringCorrupt;

    fn try_from(value: &BlueprintString) -> Result<Self, Self::Error> {
        let raw: RawBlueprintStringData = value.clone().try_into()?;

        let versioned = raw.get_versioned()?;

        let current = match versioned.version {
            0 => {
                let v0: v0::Blueprint = v0::Blueprint::try_from(versioned.data)
                    .map_err(|_e| BlueprintStringCorrupt::CannotDeserialize)?;

                v0.into()
            },

            u32::MAX => {
                let old: old::Blueprint = old::Blueprint::try_from(versioned.data)?;

                old.into()
            },

            graphical::VERSION => {
                let graphical: graphical::GraphicalBlueprint =
                    graphical::GraphicalBlueprint::try_from(versioned.data)?;

                graphical.into()
            },

            x => {
                error!("FIXME: Unknown blueprint version {x}. Using OLD as a stopgap!");

                let old: old::Blueprint = old::Blueprint::try_from(value.0.as_bytes())?;

                old.into()
            },

            _ => return Err(BlueprintStringCorrupt::UnknownVersion(versioned.version)),
        };

        Ok(current)
    }
}

impl CurrentBlueprint {
    pub fn get_actions(&self) -> impl Iterator<Item = ActionKind> + ExactSizeIterator {
        self.actions
            .iter()
            .sorted_unstable_by(|a, b| {
                (match (a, b) {
                    (
                        ActionKind::PlaceBuilding {
                            building_info: a, ..
                        },
                        ActionKind::PlaceBuilding {
                            building_info: b, ..
                        },
                    ) => match (&a.kind, &b.kind) {
                        (action::BuildingKind::PowerPole { .. }, _) => Less,
                        (_, action::BuildingKind::PowerPole { .. }) => Greater,
                        (action::BuildingKind::Inserter { .. }, _) => Greater,
                        (_, action::BuildingKind::Inserter { .. }) => Less,
                        (_, _) => Equal,
                    },
                    (_, ActionKind::PlaceBuilding { .. }) => Greater,
                    (ActionKind::PlaceBuilding { .. }, _) => Less,
                    (_, _) => Equal,
                })
                .then(
                    match (a.get_building_position(), b.get_building_position()) {
                        (Some(a), Some(b)) => a.cmp(&b),
                        _ => Equal,
                    },
                )
            })
            .cloned()
    }

    pub fn apply_to(&self, state: &mut GameState) -> Result<(), ApplyActionError> {
        for action in self.get_actions() {
            state.apply_action(&action)?;
        }

        Ok(())
    }
}
