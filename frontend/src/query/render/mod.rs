use data::{
    entity::extent,
    rendering::get_sprite_for_entity,
    spacial::{BoundingBox, Extent, Position},
};
use tilelib::types::Sprite;

use crate::{GameState, SurfaceId};

#[derive(Debug)]
pub struct EntityRenderInfo<'a> {
    pub sprite: &'a Sprite,
    pub size: Extent,
    pub position: Position,
}

pub trait WorldRenderQueryEngine {
    fn get_entity_render_infos_for_area(
        &self,
        surface: SurfaceId,
        area: BoundingBox,
    ) -> impl Iterator<Item = EntityRenderInfo<'_>>;
}

impl WorldRenderQueryEngine for GameState {
    fn get_entity_render_infos_for_area(
        &self,
        surface: SurfaceId,
        area: BoundingBox,
    ) -> impl Iterator<Item = EntityRenderInfo<'_>> {
        let surface = &self.surfaces[surface.0 as usize];

        surface
            .get_entity_states_in_area(area)
            .map(|info| EntityRenderInfo {
                sprite: get_sprite_for_entity(info.global_ty(), info.rotation, info.flipped),
                // TODO: Not everything will be same size as the ground footprint
                size: extent(info.global_ty(), info.rotation, info.flipped),
                position: info.position,
            })
    }
}
