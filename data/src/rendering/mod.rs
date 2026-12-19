use tilelib::types::Sprite;

use crate::{
    DATA_STORE,
    entity::GlobalTy,
    spacial::{Flipped, Rotation},
};

pub fn get_sprite_for_entity(
    ty: GlobalTy,
    _rotation: Rotation,
    _flipped: Flipped,
) -> &'static Sprite {
    &DATA_STORE.entities[usize::from(ty)].sprite
}
