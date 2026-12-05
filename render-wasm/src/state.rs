use skia_safe::{self as skia, textlayout::FontCollection, Matrix, Path, Point};
use std::collections::HashMap;

pub(crate) mod id_hash;
mod shapes_pool;
mod text_editor;
mod ui;
use id_hash::IdSet;
pub use shapes_pool::{ShapesPool, ShapesPoolMutRef, ShapesPoolRef};
pub use text_editor::*;
pub use ui::RulerState;
pub use ui::UIState;

use crate::error::{Error, Result};
use crate::render::raster::RasterFormat;
use crate::render::FrameType;
use crate::shapes::{grid_layout::grid_cell_data, BoardLink, FontFamily, Shape, Type};
use crate::uuid::Uuid;
use crate::{get_render_state, get_resources, has_render_state, tiles};

/// This struct holds the state of the Rust application between JS calls.
///
/// It is created by [init] and passed to the other exported functions.
/// Note that rust-skia data structures are not thread safe, so a state
/// must not be shared between different Web Workers.
pub(crate) struct State {
    pub current_id: Option<Uuid>,
    pub current_browser: u8,
    pub shapes: ShapesPool,
    pub saved_shapes: Option<ShapesPool>,
    /// True while the first bulk load of shapes is in progress.
    pub loading: bool,
    /// True when shapes store their geometry in the space of their
    /// nearest board, so each one draws through its board matrix.
    pub board_space: bool,
    /// Progressive multi-page PDF export (begin / add-page / finish).
    pub pdf_export: Option<crate::render::pdf::PdfExportSession>,
}

impl State {
    pub fn new() -> Self {
        Self {
            current_id: None,
            current_browser: 0,
            shapes: ShapesPool::new(),
            saved_shapes: None,
            loading: false,
            board_space: false,
            pdf_export: None,
        }
    }

    // Creates a new temporary shapes pool.
    // Will panic if a previous temporary pool exists.
    pub fn start_temp_objects(&mut self) -> Result<()> {
        if self.saved_shapes.is_some() {
            return Err(Error::CriticalError(
                "Tried to start a temp objects while the previous have not been restored"
                    .to_string(),
            ));
        }
        self.saved_shapes = Some(std::mem::take(&mut self.shapes));
        Ok(())
    }

    // Disposes of the temporary shapes pool restoring the normal pool
    // Will panic if a there is no temporary pool.
    pub fn end_temp_objects(&mut self) -> Result<()> {
        self.shapes = self.saved_shapes.take().ok_or(Error::CriticalError(
            "Tried to end temp objects but not content to be restored is present".to_string(),
        ))?;
        Ok(())
    }

    pub fn render_from_cache(&mut self) {
        get_render_state().render_from_cache(&self.shapes);
    }

    pub fn present_frame(&mut self) {
        get_render_state().present_frame(&self.shapes);
    }

    pub fn render_ui_only(&mut self) {
        get_render_state().render_ui_only(&self.shapes);
    }

    pub fn render_blurred_snapshot(&mut self, blur_radius: f32) {
        get_render_state().render_blurred_snapshot(&self.shapes, blur_radius);
    }

    pub fn render_sync(&mut self, timestamp: i32) -> Result<FrameType> {
        get_render_state().start_render_loop(None, &self.shapes, timestamp, true)
    }

    pub fn render_sync_shape(&mut self, id: &Uuid, timestamp: i32) -> Result<FrameType> {
        let render_state = get_render_state();
        render_state.prepare_sync_shape_render();
        render_state.start_render_loop(Some(id), &self.shapes, timestamp, true)
    }

    pub fn render_shape_pixels(
        &mut self,
        id: &Uuid,
        scale: f32,
        timestamp: i32,
        format: RasterFormat,
        export: bool,
    ) -> Result<(Vec<u8>, i32, i32)> {
        let render = |tree: &ShapesPool| {
            get_render_state().render_shape_pixels(id, tree, scale, timestamp, format)
        };
        if export {
            self.shapes.with_export_root(id, render)
        } else {
            render(&self.shapes)
        }
    }

    pub fn render_shape_pdf(&mut self, id: &Uuid) -> Result<Vec<u8>> {
        crate::render::pdf::render_to_pdf(get_resources(), id, &mut self.shapes)
    }

    pub fn render_shapes_pdf(&mut self, ids: &[Uuid]) -> Result<Vec<u8>> {
        crate::render::pdf::render_to_pdf_multi(get_resources(), ids, &mut self.shapes)
    }

    pub fn pdf_export_begin(&mut self) -> Result<()> {
        crate::render::pdf::export_begin(&mut self.pdf_export)
    }

    pub fn pdf_export_add_page(&mut self, id: &Uuid) -> Result<()> {
        let session = &mut self.pdf_export;
        self.shapes.with_export_root(id, |tree| {
            crate::render::pdf::export_add_page(session, get_resources(), id, tree)
        })
    }

    pub fn pdf_export_finish(&mut self) -> Result<Vec<u8>> {
        crate::render::pdf::export_finish(&mut self.pdf_export, &self.shapes)
    }

    pub fn pdf_export_abort(&mut self) {
        crate::render::pdf::export_abort(&mut self.pdf_export)
    }

    pub fn render_shape_svg(&mut self, id: &Uuid, scale: f32) -> Result<Vec<u8>> {
        self.shapes.with_export_root(id, |tree| {
            crate::render::svg::render_to_svg(get_resources(), id, tree, scale)
        })
    }

    pub fn render_shapes_svg(&mut self, ids: &[Uuid], scale: f32) -> Result<Vec<u8>> {
        crate::render::svg::render_to_svg_multi(get_resources(), ids, &self.shapes, scale)
    }

    /// GPU-free counterpart of [`State::render_shape_pixels`]: encodes to
    /// `format` on a CPU raster surface, no GPU/WebGL.
    pub fn render_shape_raster(
        &mut self,
        id: &Uuid,
        scale: f32,
        format: RasterFormat,
    ) -> Result<(Vec<u8>, i32, i32)> {
        self.shapes.with_export_root(id, |tree| {
            crate::render::raster::render_to_raster(get_resources(), id, tree, scale, format)
        })
    }

    /// Distinct font families used by the (visible) subtree rooted at `id`, in
    /// first-seen order — the on-demand set the headless exporter provisions.
    pub fn fonts_used_by_shape(&self, id: &Uuid) -> Vec<FontFamily> {
        let Some(root) = self.shapes.get(id) else {
            return Vec::new();
        };

        let mut result: Vec<FontFamily> = Vec::new();
        for child_id in root.all_children_iter(&self.shapes, false, true) {
            if let Some(shape) = self.shapes.get(&child_id) {
                for family in shape.font_families() {
                    if !result.contains(&family) {
                        result.push(family);
                    }
                }
            }
        }
        result
    }

    pub fn start_render_loop(&mut self, timestamp: i32) -> Result<FrameType> {
        let render_state = get_render_state();
        // If zoom changed (e.g. interrupted zoom render followed by pan), the
        // tile index may be stale for the new viewport position. Rebuild the
        // index so shapes are mapped to the correct tiles. We use
        // rebuild_tile_index (NOT rebuild_tiles_shallow) to preserve the tile
        // texture cache — otherwise cached tiles with shadows/blur would be
        // cleared and re-rendered in fast mode without effects.
        if render_state.zoom_changed() {
            render_state.rebuild_tile_index(&self.shapes);
        }
        render_state.start_render_loop(None, &self.shapes, timestamp, false)
    }

    pub fn continue_render_loop(&mut self, timestamp: i32) -> Result<FrameType> {
        let allow_stop = true;
        get_render_state().continue_render_loop(None, &self.shapes, timestamp, allow_stop)
    }

    pub fn clear_focus_mode(&mut self) {
        get_render_state().clear_focus_mode();
    }

    pub fn set_focus_mode(&mut self, shapes: Vec<Uuid>) {
        get_render_state().set_focus_mode(shapes);
    }

    pub fn clear_include_filter(&mut self) {
        get_render_state().clear_include_filter();
    }

    pub fn set_include_filter(&mut self, shapes: Vec<Uuid>) {
        get_render_state().set_include_filter(shapes);
    }

    pub fn init_shapes_pool(&mut self, capacity: usize) {
        self.shapes.initialize(capacity);
    }

    pub fn use_shape(&mut self, id: Uuid) {
        if !self.shapes.has(&id) {
            self.shapes.add_shape(id);
        }
        self.current_id = Some(id);
    }

    pub fn has_shape(&mut self, id: Uuid) -> bool {
        self.shapes.has(&id)
    }

    pub fn delete_shape_children(&mut self, parent_id: Uuid, id: Uuid) {
        // We don't really do a self.shapes.remove so that redo/undo keep working
        let Some(shape) = self.shapes.get(&id) else {
            return;
        };

        // Only remove the children when is being deleted from the owner
        if shape.parent_id.is_none() || shape.parent_id == Some(parent_id) {
            // Tile invalidation only applies to the on-screen render state; the
            // headless export path has none, so skip it there.
            if has_render_state() {
                let render_state = get_render_state();
                // Do NOT use `get_tiles_for_shape` (interest-clipped). Evict by
                // document coverage so cached tiles outside the interest area
                // cannot keep pixels of the deleted shape.
                let indexed_tiles: Vec<tiles::Tile> = render_state
                    .tiles
                    .get_tiles_of(shape.id)
                    .map(|t| t.iter().copied().collect())
                    .unwrap_or_default();
                let scale = render_state.get_scale();
                let dirty = indexed_tiles
                    .iter()
                    .fold(shape.extrect(&self.shapes, 1.0), |acc, tile| {
                        tiles::join_nonempty(acc, tiles::get_tile_rect(*tile, scale))
                    });
                render_state
                    .surfaces
                    .invalidate_cached_tiles_intersecting(dirty);
                for tile in indexed_tiles {
                    render_state.tiles.remove_shape_at(tile, shape.id);
                }
            }

            if let Some(shape_to_delete) = self.shapes.get(&id) {
                let to_delete = shape_to_delete.all_children(&self.shapes, true, true);
                for shape_id in to_delete {
                    if let Some(shape_to_delete) = self.shapes.get_mut(&shape_id) {
                        shape_to_delete.set_deleted(true);
                    }
                    if has_render_state() && get_render_state().show_grid == Some(shape_id) {
                        get_render_state().show_grid = None;
                    }
                }
            }
        }
    }

    pub fn current_shape_mut(&mut self) -> Option<&mut Shape> {
        self.shapes.get_mut(&self.current_id?)
    }

    pub fn current_shape(&self) -> Option<&Shape> {
        self.shapes.get(&self.current_id?)
    }

    pub fn set_background_color(&mut self, color: skia::Color) {
        get_render_state().set_background_color(color);
    }

    pub fn set_browser(&mut self, browser: u8) {
        self.current_browser = browser;
    }

    /// Sets the parent for the current shape and updates the parent's extended rectangle
    ///
    /// When a shape is assigned a new parent, the parent's extended rectangle needs to be
    /// invalidated and recalculated to include the new child. This ensures that frames
    /// and groups properly encompass their children.
    pub fn set_parent_for_current_shape(&mut self, id: Uuid) {
        // Reparent preview during drag is handled by structure modifiers only.
        // Headless export has no render state and never runs interactive drags.
        if has_render_state() && get_render_state().options.is_interactive_transform() {
            return;
        }

        let Some(shape) = self.current_shape_mut() else {
            panic!("Invalid current shape")
        };

        // If the shape already has the same parent, do nothing
        if shape.parent_id == Some(id) {
            return;
        }

        shape.set_parent(id);
        let current_id = shape.id;

        // Note: We don't call parent.add_child() here because we are
        // asuming the parent is updating its children list via set_children() calls.
        // Calling add_child here would create duplicates.

        // Invalidate parent's extrect so it gets recalculated to include the new child
        if let Some(parent) = self.shapes.get_mut(&id) {
            parent.invalidate_extrect();
        }

        // The subtree now lives in the space of its new parent
        if self.board_space && !self.loading {
            for id in self.subtree_ids(&current_id) {
                self.touch_shape(id);
            }
            self.refresh_board_matrices_from(&current_id);
        }
    }

    /// Turns board-space geometry on or off. Turning it on links every
    /// shape to the space of its board, so call it once the shapes are
    /// loaded.
    pub fn set_board_space(&mut self, enabled: bool) {
        self.board_space = enabled;
        if enabled {
            self.refresh_board_matrices(&Uuid::nil(), BoardLink::Page);
        } else {
            for shape in self.shapes.iter_mut() {
                shape.unlink_board();
            }
        }
    }

    /// `id` and all its descendants.
    fn subtree_ids(&self, id: &Uuid) -> Vec<Uuid> {
        let mut result = Vec::new();
        let mut seen = IdSet::default();
        let mut pending = vec![*id];
        while let Some(id) = pending.pop() {
            if !seen.insert(id) {
                continue;
            }
            result.push(id);
            if let Some(shape) = self.shapes.get_raw(&id) {
                pending.extend(shape.children.iter().copied());
            }
        }
        result
    }

    /// Links `id` and its descendants to the spaces of their boards,
    /// starting from the space its parent gives its children.
    pub fn refresh_board_matrices_from(&mut self, id: &Uuid) {
        let link = self
            .shapes
            .get_raw(id)
            .and_then(|shape| shape.parent_id)
            .and_then(|parent_id| self.shapes.get_mut(&parent_id))
            .map(|parent| parent.children_link())
            .unwrap_or_default();
        self.refresh_board_matrices(id, link);
    }

    fn refresh_board_matrices(&mut self, id: &Uuid, link: BoardLink) {
        let mut seen = IdSet::default();
        let mut pending = vec![(*id, link)];
        while let Some((id, link)) = pending.pop() {
            if !seen.insert(id) {
                continue;
            }
            let Some(shape) = self.shapes.get_mut(&id) else {
                continue;
            };
            if !id.is_nil() {
                shape.link_board(link);
            }
            let children_link = shape.children_link();
            pending.extend(
                shape
                    .children
                    .iter()
                    .map(|child| (*child, children_link.clone())),
            );
        }
    }

    /// Called before the selrect or transform of the current shape
    /// changes. When it is a board with contents and `next_space`, its
    /// space after the change, differs from the current one, touches the
    /// board while its contents are still in place and returns true. The
    /// caller calls `refresh_current_board_contents` after the change.
    pub fn touch_board_contents(&mut self, next_space: impl Fn(&Shape) -> Matrix) -> bool {
        if !self.board_space || self.loading {
            return false;
        }
        let Some(shape) = self.current_shape() else {
            return false;
        };
        if !matches!(shape.shape_type, Type::Frame(_))
            || shape.children.is_empty()
            || next_space(shape) == shape.space_matrix()
        {
            return false;
        }
        let id = shape.id;
        // The board's extents cover what its contents paint, so touching
        // the board evicts their tiles. The contents keep their entries in
        // the tile index: drawing takes only the root shapes from it, and
        // a stale entry only widens what its shape evicts when it changes.
        self.touch_shape(id);
        true
    }

    /// Lets the contents of the current shape follow a change of its
    /// selrect or transform: a board moves the space they link to, so
    /// none of them is visited.
    pub fn refresh_current_board_contents(&mut self) {
        if !self.board_space || self.loading {
            return;
        }
        if let Some(shape) = self.current_shape() {
            shape.sync_space();
        }
    }

    pub fn rebuild_tiles_shallow(&mut self) {
        get_render_state().rebuild_tiles_shallow(&self.shapes);
    }

    pub fn rebuild_tiles(&mut self) {
        get_render_state().rebuild_tiles_from(&self.shapes, None);
    }

    pub fn rebuild_tiles_from(&mut self, base_id: Option<&Uuid>) {
        get_render_state().rebuild_tiles_from(&self.shapes, base_id);
    }

    pub fn rebuild_touched_tiles(&mut self) {
        get_render_state().rebuild_touched_tiles(&self.shapes);
    }

    pub fn render_preview(&mut self, timestamp: i32) {
        let _ = get_render_state().render_preview(&self.shapes, timestamp);
    }

    pub fn rebuild_modifier_tiles(&mut self, ids: &[Uuid]) -> Result<()> {
        get_render_state().rebuild_modifier_tiles(&mut self.shapes, ids)
    }

    pub fn font_collection(&self) -> &FontCollection {
        get_resources().fonts.font_collection()
    }

    pub fn get_grid_coords(&self, pos_x: f32, pos_y: f32) -> Option<(i32, i32)> {
        let shape = self.current_shape()?;
        let bounds = shape.bounds();
        let position = Point::new(pos_x, pos_y);

        let cells = grid_cell_data(shape, &self.shapes, true);

        for cell in cells {
            let points = &[
                cell.anchor,
                cell.anchor + bounds.hv(cell.width),
                cell.anchor + bounds.hv(cell.width) + bounds.vv(cell.height),
                cell.anchor + bounds.vv(cell.height),
            ];

            let polygon = Path::polygon(points, true, None, None);

            if polygon.contains(position) {
                return Some((cell.row as i32 + 1, cell.column as i32 + 1));
            }
        }

        None
    }

    pub fn set_modifiers(&mut self, modifiers: HashMap<Uuid, skia::Matrix>) {
        self.shapes.set_modifiers(modifiers);
    }

    /// Replace the current shape's children list (same semantics as `_set_children`).
    pub fn set_current_shape_children(&mut self, entries: Vec<Uuid>) -> Result<()> {
        let (parent_id, deleted) = {
            let Some(shape) = self.current_shape_mut() else {
                return Err(Error::RecoverableError(
                    "set_current_shape_children: no current shape".to_string(),
                ));
            };

            let id = shape.id;
            let (_, deleted) = shape.compute_children_differences(&entries);
            shape.children = entries.clone();
            (id, deleted)
        };

        for id in &entries {
            self.touch_shape(*id);
            if let Some(children_shape) = self.shapes.get_mut(id) {
                children_shape.set_deleted(false);
            }
        }

        for id in deleted {
            self.delete_shape_children(parent_id, id);
            self.touch_shape(id);
        }

        Ok(())
    }

    pub fn touch_current(&mut self) {
        if let Some(current_id) = self.current_id {
            self.touch_shape(current_id);
        }
    }

    pub fn touch_shape(&mut self, id: Uuid) {
        self.shapes.invalidate_ancestors_extrect(&id);
        if self.loading || !has_render_state() {
            return;
        }
        let prev = self
            .shapes
            .get(&id)
            .map(|shape| shape.extrect(&self.shapes, 1.0));
        get_render_state().mark_touched_with_prev(id, prev);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::math::Rect;
    use crate::shapes::{
        modifier_changes_text_layout, Bool, Fill, Frame, Group, Path, SolidColor, TextContent,
        ToPath,
    };
    use std::rc::Rc;

    const TOLERANCE: f32 = 1e-3;

    fn rect_close(a: Rect, b: Rect) -> bool {
        (a.left - b.left).abs() < TOLERANCE
            && (a.top - b.top).abs() < TOLERANCE
            && (a.right - b.right).abs() < TOLERANCE
            && (a.bottom - b.bottom).abs() < TOLERANCE
    }

    fn add_shape(
        state: &mut State,
        id: Uuid,
        parent: Uuid,
        board: bool,
        xywh: (f32, f32, f32, f32),
    ) {
        let (x, y, w, h) = xywh;
        let shape = state.shapes.add_shape(id);
        if board {
            shape.set_shape_type(Type::Frame(Frame::default()));
        }
        shape.set_selrect(x, y, x + w, y + h);
        shape.set_parent(parent);
        state.shapes.get_mut(&parent).expect("parent").add_child(id);
    }

    /// The root, a board at (100, 50) holding a rect at local (10, 20) and
    /// a nested board at local (40, 0) holding a rect at local (1, 2).
    fn nested_state() -> (State, [Uuid; 4]) {
        let mut state = State::new();
        state.init_shapes_pool(5);
        let ids = [
            Uuid::new_v4(),
            Uuid::new_v4(),
            Uuid::new_v4(),
            Uuid::new_v4(),
        ];
        let [board, rect, nested, inner] = ids;
        state
            .shapes
            .add_shape(Uuid::nil())
            .set_shape_type(Type::Frame(Frame::default()));
        add_shape(
            &mut state,
            board,
            Uuid::nil(),
            true,
            (100.0, 50.0, 200.0, 100.0),
        );
        add_shape(&mut state, rect, board, false, (10.0, 20.0, 30.0, 40.0));
        add_shape(&mut state, nested, board, true, (40.0, 0.0, 50.0, 50.0));
        add_shape(&mut state, inner, nested, false, (1.0, 2.0, 3.0, 4.0));
        (state, ids)
    }

    fn world(state: &State, id: &Uuid) -> Rect {
        state.shapes.get(id).expect("shape").bounds().to_rect()
    }

    #[test]
    fn without_board_space_geometry_is_on_the_page() {
        let (state, [_, rect, _, _]) = nested_state();
        assert!(rect_close(
            world(&state, &rect),
            Rect::from_xywh(10.0, 20.0, 30.0, 40.0)
        ));
    }

    #[test]
    fn board_space_composes_nested_boards() {
        let (mut state, [board, rect, nested, inner]) = nested_state();
        state.set_board_space(true);
        assert!(rect_close(
            world(&state, &board),
            Rect::from_xywh(100.0, 50.0, 200.0, 100.0)
        ));
        assert!(rect_close(
            world(&state, &rect),
            Rect::from_xywh(110.0, 70.0, 30.0, 40.0)
        ));
        assert!(rect_close(
            world(&state, &nested),
            Rect::from_xywh(140.0, 50.0, 50.0, 50.0)
        ));
        assert!(rect_close(
            world(&state, &inner),
            Rect::from_xywh(141.0, 52.0, 3.0, 4.0)
        ));
        let extrect = state
            .shapes
            .get(&inner)
            .expect("inner")
            .extrect(&state.shapes, 1.0);
        assert!(rect_close(extrect, Rect::from_xywh(141.0, 52.0, 3.0, 4.0)));
    }

    #[test]
    fn a_rotated_board_rotates_its_contents() {
        // Board (100, 100, 200, 100) rotated 90° about its centre: local
        // (10, 10, 20, 20) lands on x in [220, 240], y in [60, 80].
        let mut state = State::new();
        state.init_shapes_pool(3);
        let board = Uuid::new_v4();
        let rect = Uuid::new_v4();
        state
            .shapes
            .add_shape(Uuid::nil())
            .set_shape_type(Type::Frame(Frame::default()));
        add_shape(
            &mut state,
            board,
            Uuid::nil(),
            true,
            (100.0, 100.0, 200.0, 100.0),
        );
        state
            .shapes
            .get_mut(&board)
            .expect("board")
            .set_transform(0.0, 1.0, -1.0, 0.0, 0.0, 0.0);
        add_shape(&mut state, rect, board, false, (10.0, 10.0, 20.0, 20.0));
        state.set_board_space(true);
        assert!(rect_close(
            world(&state, &rect),
            Rect::from_ltrb(220.0, 60.0, 240.0, 80.0)
        ));
    }

    #[test]
    fn moving_a_board_moves_its_contents() {
        let (mut state, [board, rect, _, inner]) = nested_state();
        state.set_board_space(true);
        state.use_shape(board);
        let next = Rect::from_xywh(150.0, 50.0, 200.0, 100.0);
        assert!(
            state.touch_board_contents(|shape| Shape::space_matrix_for(&next, &shape.transform))
        );
        state.current_shape_mut().expect("board").set_selrect(
            next.left,
            next.top,
            next.right,
            next.bottom,
        );
        state.refresh_current_board_contents();
        assert!(rect_close(
            world(&state, &rect),
            Rect::from_xywh(160.0, 70.0, 30.0, 40.0)
        ));
        assert!(rect_close(
            world(&state, &inner),
            Rect::from_xywh(191.0, 52.0, 3.0, 4.0)
        ));
    }

    fn cached_extrect(state: &State, id: &Uuid) -> Option<Rect> {
        state
            .shapes
            .get(id)
            .expect("shape")
            .extrect_cache
            .borrow()
            .map(|cached| cached.rect)
    }

    /// Replaces the cached extrect of `id` with `rect`, so a later read
    /// tells a moved cache from one computed again.
    fn plant_extrect(state: &State, id: &Uuid, rect: Rect) {
        let shape = state.shapes.get(id).expect("shape");
        shape.extrect(&state.shapes, 1.0);
        shape
            .extrect_cache
            .borrow_mut()
            .as_mut()
            .expect("cached")
            .rect = rect;
    }

    /// The extrect of `id` computed again, with every cache dropped.
    fn fresh_extrect(state: &State, id: &Uuid) -> Rect {
        let mut fresh = State::new();
        fresh.init_shapes_pool(8);
        for shape_id in state.subtree_ids(&Uuid::nil()) {
            let mut shape = state.shapes.get_raw(&shape_id).expect("shape").clone();
            shape.invalidate_extrect();
            *fresh.shapes.add_shape(shape_id) = shape;
        }
        fresh
            .shapes
            .get(id)
            .expect("shape")
            .extrect(&fresh.shapes, 1.0)
    }

    /// `nested_state` in board space, with the outer board clipping its
    /// contents.
    fn clipping_board_state() -> (State, [Uuid; 4]) {
        let (mut state, ids) = nested_state();
        state.shapes.get_mut(&ids[0]).expect("board").clip_content = true;
        state.set_board_space(true);
        (state, ids)
    }

    #[test]
    fn a_move_of_a_clipping_board_moves_its_contents_through_its_space() {
        let (mut state, [board, rect, nested, inner]) = clipping_board_state();
        let translate = skia::Matrix::translate((5.0, 7.0));
        state
            .shapes
            .set_modifiers(HashMap::from([(board, translate)]));

        for id in [rect, nested, inner] {
            assert_eq!(state.shapes.get_modifier(&id), None);
        }
        assert!(rect_close(
            world(&state, &board),
            Rect::from_xywh(105.0, 57.0, 200.0, 100.0)
        ));
        assert!(rect_close(
            world(&state, &rect),
            Rect::from_xywh(115.0, 77.0, 30.0, 40.0)
        ));
        assert!(rect_close(
            world(&state, &inner),
            Rect::from_xywh(146.0, 59.0, 3.0, 4.0)
        ));

        state.shapes.clean_all();
        assert!(rect_close(
            world(&state, &rect),
            Rect::from_xywh(110.0, 70.0, 30.0, 40.0)
        ));
        assert!(rect_close(
            world(&state, &inner),
            Rect::from_xywh(141.0, 52.0, 3.0, 4.0)
        ));
    }

    #[test]
    fn a_snapped_move_of_a_clipping_board_keeps_only_the_board_modifier() {
        let (mut state, [board, rect, nested, inner]) = clipping_board_state();
        let translate = skia::Matrix::translate((5.0, 7.0));
        state.shapes.set_modifiers(HashMap::from_iter(
            [board, rect, nested, inner].map(|id| (id, translate)),
        ));

        assert_eq!(state.shapes.modifier_ids(), &[board]);
        for id in [rect, nested, inner] {
            assert_eq!(state.shapes.get_modifier(&id), None);
        }
        assert!(rect_close(
            world(&state, &inner),
            Rect::from_xywh(146.0, 59.0, 3.0, 4.0)
        ));
    }

    #[test]
    fn a_move_of_a_board_that_shows_its_contents_gives_them_modifiers() {
        let (mut state, [board, rect, _, inner]) = nested_state();
        state.shapes.get_mut(&board).expect("board").clip_content = false;
        state.set_board_space(true);
        let translate = skia::Matrix::translate((5.0, 7.0));
        state
            .shapes
            .set_modifiers(HashMap::from([(board, translate)]));

        assert_eq!(state.shapes.get_modifier(&rect), Some(&translate));
        assert!(rect_close(
            world(&state, &inner),
            Rect::from_xywh(146.0, 59.0, 3.0, 4.0)
        ));
    }

    #[test]
    fn clearing_a_board_move_takes_it_back_until_the_next_move() {
        let (mut state, [board, rect, _, _]) = clipping_board_state();
        state.shapes.set_modifiers(HashMap::from([(
            board,
            skia::Matrix::translate((5.0, 7.0)),
        )]));

        // A snapped drag propagates each move from the shapes as stored
        state.shapes.clear_transform_modifiers();
        assert!(rect_close(
            world(&state, &rect),
            Rect::from_xywh(110.0, 70.0, 30.0, 40.0)
        ));

        state.shapes.set_modifiers(HashMap::from([(
            board,
            skia::Matrix::translate((-10.0, 2.0)),
        )]));
        assert!(rect_close(
            world(&state, &rect),
            Rect::from_xywh(100.0, 72.0, 30.0, 40.0)
        ));
    }

    #[test]
    fn a_root_inside_a_moved_board_leaves_the_move_to_the_modifiers() {
        let (mut state, [board, rect, nested, inner]) = clipping_board_state();
        let translate = skia::Matrix::translate((5.0, 7.0));
        state
            .shapes
            .set_modifiers(HashMap::from([(board, translate), (inner, translate)]));

        assert_eq!(state.shapes.get_modifier(&rect), Some(&translate));
        assert_eq!(state.shapes.get_modifier(&nested), Some(&translate));
        assert!(rect_close(
            world(&state, &inner),
            Rect::from_xywh(146.0, 59.0, 3.0, 4.0)
        ));
    }

    #[test]
    fn a_move_in_a_subtree_leaves_the_board_spaces_it_shares() {
        let (state, [board, rect, _, _]) = clipping_board_state();
        let mut subtree = state.shapes.subtree(&Uuid::nil());
        let translate = skia::Matrix::translate((5.0, 7.0));

        subtree.set_modifiers(HashMap::from([(board, translate)]));

        let moved = subtree.get(&rect).expect("rect").bounds().to_rect();
        assert!(rect_close(moved, Rect::from_xywh(115.0, 77.0, 30.0, 40.0)));
        assert!(rect_close(
            world(&state, &rect),
            Rect::from_xywh(110.0, 70.0, 30.0, 40.0)
        ));
        drop(subtree);
        assert!(rect_close(
            world(&state, &rect),
            Rect::from_xywh(110.0, 70.0, 30.0, 40.0)
        ));
    }

    #[test]
    fn a_move_of_other_shapes_takes_back_the_board_move() {
        let (mut state, [board, rect, _, inner]) = clipping_board_state();
        state.shapes.set_modifiers(HashMap::from([(
            board,
            skia::Matrix::translate((5.0, 7.0)),
        )]));

        state.shapes.set_modifiers(HashMap::from([(
            inner,
            skia::Matrix::translate((1.0, 1.0)),
        )]));
        assert!(rect_close(
            world(&state, &rect),
            Rect::from_xywh(110.0, 70.0, 30.0, 40.0)
        ));
        assert!(rect_close(
            world(&state, &inner),
            Rect::from_xywh(142.0, 53.0, 3.0, 4.0)
        ));
    }

    fn move_board(state: &mut State, board: Uuid, next: Rect) {
        state.use_shape(board);
        state.touch_board_contents(|shape| Shape::space_matrix_for(&next, &shape.transform));
        state.current_shape_mut().expect("board").set_selrect(
            next.left,
            next.top,
            next.right,
            next.bottom,
        );
        state.refresh_current_board_contents();
    }

    #[test]
    fn moving_a_board_moves_the_cached_extrects_of_its_contents() {
        let (mut state, [board, rect, nested, inner]) = nested_state();
        state.set_board_space(true);
        for id in [rect, nested, inner] {
            state
                .shapes
                .get(&id)
                .expect("shape")
                .extrect(&state.shapes, 1.0);
        }
        move_board(
            &mut state,
            board,
            Rect::from_xywh(150.0, 80.0, 200.0, 100.0),
        );
        for id in [rect, nested, inner] {
            let extrect = state
                .shapes
                .get(&id)
                .expect("shape")
                .extrect(&state.shapes, 1.0);
            assert!(rect_close(extrect, fresh_extrect(&state, &id)));
        }
        assert!(rect_close(
            cached_extrect(&state, &inner).expect("inner"),
            Rect::from_xywh(191.0, 82.0, 3.0, 4.0)
        ));
    }

    #[test]
    fn moving_a_board_offsets_the_cached_extrects_instead_of_computing_them() {
        let (mut state, [board, _, _, inner]) = nested_state();
        state.set_board_space(true);
        let planted = Rect::from_xywh(0.0, 0.0, 1.0, 1.0);
        plant_extrect(&state, &inner, planted);
        move_board(
            &mut state,
            board,
            Rect::from_xywh(150.0, 80.0, 200.0, 100.0),
        );
        let extrect = state
            .shapes
            .get(&inner)
            .expect("inner")
            .extrect(&state.shapes, 1.0);
        assert!(rect_close(extrect, Rect::from_xywh(50.0, 30.0, 1.0, 1.0)));
    }

    #[test]
    fn moving_a_board_leaves_its_contents_as_they_are() {
        let (mut state, [board, rect, nested, inner]) = nested_state();
        state.set_board_space(true);
        let before: Vec<_> = [rect, nested, inner]
            .iter()
            .map(|id| state.shapes.get_raw(id).expect("shape").selrect)
            .collect();
        move_board(
            &mut state,
            board,
            Rect::from_xywh(150.0, 80.0, 200.0, 100.0),
        );
        let after: Vec<_> = [rect, nested, inner]
            .iter()
            .map(|id| state.shapes.get_raw(id).expect("shape").selrect)
            .collect();
        assert_eq!(before, after);
        let board_space = state
            .shapes
            .get_raw(&board)
            .expect("board")
            .clone()
            .children_link();
        let rect_space = state.shapes.get_raw(&rect).expect("rect").board_link();
        assert!(Rc::ptr_eq(
            board_space.space().expect("board space"),
            rect_space.space().expect("rect space")
        ));
    }

    #[test]
    fn a_board_moved_before_it_had_contents_gives_them_its_new_space() {
        let (mut state, [board, _, _, _]) = nested_state();
        state.set_board_space(true);
        let empty = Uuid::new_v4();
        add_shape(&mut state, empty, board, true, (0.0, 0.0, 10.0, 10.0));
        state.use_shape(empty);
        state.shapes.get_mut(&empty).expect("empty").parent_id = None;
        state.set_parent_for_current_shape(board);
        move_board(&mut state, empty, Rect::from_xywh(5.0, 5.0, 10.0, 10.0));
        let child = Uuid::new_v4();
        add_shape(&mut state, child, empty, false, (1.0, 1.0, 2.0, 2.0));
        state.use_shape(child);
        state.shapes.get_mut(&child).expect("child").parent_id = None;
        state.set_parent_for_current_shape(empty);
        assert!(rect_close(
            world(&state, &child),
            Rect::from_xywh(106.0, 56.0, 2.0, 2.0)
        ));
    }

    #[test]
    fn moving_a_nested_board_to_another_board_brings_its_contents() {
        let (mut state, [board, _, nested, inner]) = nested_state();
        state.set_board_space(true);
        let other = Uuid::new_v4();
        add_shape(
            &mut state,
            other,
            Uuid::nil(),
            true,
            (500.0, 500.0, 100.0, 100.0),
        );
        state.use_shape(other);
        state.set_parent_for_current_shape(Uuid::nil());
        state.use_shape(nested);
        state.set_parent_for_current_shape(other);
        state
            .shapes
            .get_mut(&board)
            .expect("board")
            .children
            .retain(|id| *id != nested);
        state
            .shapes
            .get_mut(&other)
            .expect("other")
            .add_child(nested);
        assert!(rect_close(
            world(&state, &inner),
            Rect::from_xywh(541.0, 502.0, 3.0, 4.0)
        ));
    }

    #[test]
    fn turning_board_space_off_puts_every_shape_on_the_page() {
        let (mut state, [_, rect, _, inner]) = nested_state();
        state.set_board_space(true);
        state.set_board_space(false);
        assert!(rect_close(
            world(&state, &rect),
            Rect::from_xywh(10.0, 20.0, 30.0, 40.0)
        ));
        assert!(rect_close(
            world(&state, &inner),
            Rect::from_xywh(1.0, 2.0, 3.0, 4.0)
        ));
    }

    #[test]
    fn rotating_a_board_computes_the_extrects_of_its_contents_again() {
        let (mut state, [board, rect, _, _]) = nested_state();
        state.set_board_space(true);
        plant_extrect(&state, &rect, Rect::from_xywh(0.0, 0.0, 1.0, 1.0));
        state.use_shape(board);
        let rotation = Matrix::new_all(0.0, -1.0, 0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 1.0);
        let board_selrect = state.shapes.get(&board).expect("board").selrect;
        assert!(state.touch_board_contents(|_| Shape::space_matrix_for(&board_selrect, &rotation)));
        state
            .current_shape_mut()
            .expect("board")
            .set_transform(0.0, 1.0, -1.0, 0.0, 0.0, 0.0);
        state.refresh_current_board_contents();
        let extrect = state
            .shapes
            .get(&rect)
            .expect("rect")
            .extrect(&state.shapes, 1.0);
        assert!(rect_close(extrect, fresh_extrect(&state, &rect)));
    }

    #[test]
    fn a_move_modifier_moves_the_cached_extrect() {
        let (mut state, [_, rect, _, _]) = nested_state();
        state.set_board_space(true);
        let shape = state.shapes.get(&rect).expect("rect").clone();
        shape.extrect(&state.shapes, 1.0);
        let moved = shape.transformed(Some(&Matrix::translate((5.0, 3.0))), None);
        assert!(rect_close(
            moved.extrect(&state.shapes, 1.0),
            Rect::from_xywh(115.0, 73.0, 30.0, 40.0)
        ));
    }

    #[test]
    fn growing_a_board_from_its_far_corner_keeps_its_contents() {
        let (mut state, [board, _, _, _]) = nested_state();
        state.set_board_space(true);
        state.use_shape(board);
        let next = Rect::from_xywh(100.0, 50.0, 300.0, 150.0);
        assert!(
            !state.touch_board_contents(|shape| Shape::space_matrix_for(&next, &shape.transform))
        );
    }

    #[test]
    fn reparenting_moves_a_shape_to_the_space_of_its_new_board() {
        let (mut state, [_, rect, nested, _]) = nested_state();
        state.set_board_space(true);
        state.use_shape(rect);
        state.set_parent_for_current_shape(nested);
        // Its stored geometry is now read in the nested board's space.
        assert!(rect_close(
            world(&state, &rect),
            Rect::from_xywh(150.0, 70.0, 30.0, 40.0)
        ));
    }

    #[test]
    fn a_move_modifier_moves_the_board_matrix_only() {
        let (mut state, [_, rect, _, _]) = nested_state();
        state.set_board_space(true);
        let shape = state.shapes.get(&rect).expect("rect").clone();
        let moved = shape.transformed(Some(&Matrix::translate((5.0, 0.0))), None);
        assert_eq!(moved.selrect, shape.selrect);
        assert!(rect_close(
            moved.bounds().to_rect(),
            Rect::from_xywh(115.0, 70.0, 30.0, 40.0)
        ));
    }

    #[test]
    fn a_scale_modifier_applies_in_the_board_space() {
        let (mut state, [_, rect, _, _]) = nested_state();
        state.set_board_space(true);
        let shape = state.shapes.get(&rect).expect("rect").clone();
        // Scale by 2 about the rect's page corner (110, 70).
        let mut scale = Matrix::scale((2.0, 2.0));
        scale.pre_translate((-110.0, -70.0));
        scale.post_translate((110.0, 70.0));
        let scaled = shape.transformed(Some(&scale), None);
        assert!(rect_close(
            scaled.bounds().to_rect(),
            Rect::from_xywh(110.0, 70.0, 60.0, 80.0)
        ));
        assert!(rect_close(
            scaled.selrect,
            Rect::from_xywh(10.0, 20.0, 60.0, 80.0)
        ));
    }

    #[test]
    fn strokes_snap_where_the_contents_of_a_board_land() {
        let (mut state, [_, rect, nested, inner]) = nested_state();
        state.set_board_space(true);
        let shape = |id: &Uuid| state.shapes.get(id).expect("shape");
        assert_eq!(shape(&rect).pixel_snap_offset(), Point::new(100.0, 50.0));
        assert_eq!(shape(&nested).pixel_snap_offset(), Point::new(100.0, 50.0));
        assert_eq!(shape(&inner).pixel_snap_offset(), Point::new(140.0, 50.0));
    }

    #[test]
    fn the_page_selrect_keeps_its_size_under_a_rotated_board() {
        // The board of a_rotated_board_rotates_its_contents with a 40 x 20
        // rect whose centre lands on (230, 80).
        let mut state = State::new();
        state.init_shapes_pool(3);
        let board = Uuid::new_v4();
        let rect = Uuid::new_v4();
        state
            .shapes
            .add_shape(Uuid::nil())
            .set_shape_type(Type::Frame(Frame::default()));
        add_shape(
            &mut state,
            board,
            Uuid::nil(),
            true,
            (100.0, 100.0, 200.0, 100.0),
        );
        state
            .shapes
            .get_mut(&board)
            .expect("board")
            .set_transform(0.0, 1.0, -1.0, 0.0, 0.0, 0.0);
        add_shape(&mut state, rect, board, false, (10.0, 10.0, 40.0, 20.0));
        state.set_board_space(true);
        let shape = state.shapes.get(&rect).expect("rect");
        assert!(rect_close(
            shape.page_selrect(),
            Rect::from_ltrb(210.0, 70.0, 250.0, 90.0)
        ));
        assert!(rect_close(
            shape.world_selrect(),
            Rect::from_ltrb(220.0, 60.0, 240.0, 100.0)
        ));
    }

    #[test]
    fn a_filled_board_finds_its_contents_inside_it_for_its_shadow() {
        let (mut state, [board, ..]) = nested_state();
        {
            let shape = state.shapes.get_mut(&board).expect("board");
            shape.add_fill(Fill::Solid(SolidColor(skia::Color::WHITE)));
            shape.set_clip(false);
        }
        state.set_board_space(true);
        let shape = state.shapes.get(&board).expect("board");
        assert!(shape.uses_direct_container_drop_shadow(&state.shapes));
        assert!(shape.container_fill_covers_shadow_descendants(&state.shapes));
    }

    /// The board of a_rotated_board_rotates_its_contents, turned 90°, with
    /// a child of `shape_type` at local (10, 10), 40 x 20: on the page it
    /// is 20 wide and 40 tall, centred on (230, 80).
    fn rotated_state(shape_type: Type) -> (State, Uuid) {
        let mut state = State::new();
        state.init_shapes_pool(3);
        let board = Uuid::new_v4();
        let child = Uuid::new_v4();
        state
            .shapes
            .add_shape(Uuid::nil())
            .set_shape_type(Type::Frame(Frame::default()));
        add_shape(
            &mut state,
            board,
            Uuid::nil(),
            true,
            (100.0, 100.0, 200.0, 100.0),
        );
        state
            .shapes
            .get_mut(&board)
            .expect("board")
            .set_transform(0.0, 1.0, -1.0, 0.0, 0.0, 0.0);
        add_shape(&mut state, child, board, false, (10.0, 10.0, 40.0, 20.0));
        state
            .shapes
            .get_mut(&child)
            .expect("child")
            .set_shape_type(shape_type);
        state.set_board_space(true);
        (state, child)
    }

    /// Scales the page by `sx`, `sy` about (230, 80).
    fn page_scale(sx: f32, sy: f32) -> Matrix {
        let mut scale = Matrix::scale((sx, sy));
        scale.pre_translate((-230.0, -80.0));
        scale.post_translate((230.0, 80.0));
        scale
    }

    #[test]
    fn a_scale_modifier_follows_the_page_axes_in_a_rotated_board() {
        let (state, rect) = rotated_state(Type::Rect(Default::default()));
        let shape = state.shapes.get(&rect).expect("rect");
        // Twice as tall on the page is twice as wide in the board.
        let scaled = shape.transformed(Some(&page_scale(1.0, 2.0)), None);
        assert!(crate::math::identitish(&scaled.transform));
        assert!(rect_close(
            scaled.selrect,
            Rect::from_ltrb(-10.0, 10.0, 70.0, 30.0)
        ));
        assert!(rect_close(
            scaled.bounds().to_rect(),
            Rect::from_ltrb(220.0, 40.0, 240.0, 120.0)
        ));
    }

    #[test]
    fn a_group_flattens_when_it_is_upright_on_the_page() {
        let (mut state, group) = rotated_state(Type::Group(Group::default()));
        state.shapes.get_mut(&group).expect("group").set_clip(false);
        // It turns with the board.
        assert!(!state.shapes.get(&group).expect("group").can_flatten());
        // It turns back, to stand upright on the page.
        state
            .shapes
            .get_mut(&group)
            .expect("group")
            .set_transform(0.0, -1.0, 1.0, 0.0, 0.0, 0.0);
        assert!(state.shapes.get(&group).expect("group").can_flatten());

        let (mut state, [_, rect, _, _]) = nested_state();
        {
            let shape = state.shapes.get_mut(&rect).expect("rect");
            shape.set_shape_type(Type::Group(Group::default()));
            shape.set_clip(false);
        }
        state.set_board_space(true);
        assert!(state.shapes.get(&rect).expect("group").can_flatten());
    }

    #[test]
    fn a_text_in_a_rotated_board_lays_out_again_when_its_page_width_changes() {
        let (state, text) = rotated_state(Type::Text(TextContent::default()));
        let shape = state.shapes.get(&text).expect("text");
        // Its width runs down the page.
        assert!(modifier_changes_text_layout(shape, &page_scale(1.0, 2.0)));
        assert!(!modifier_changes_text_layout(shape, &page_scale(2.0, 1.0)));
    }

    #[test]
    fn the_text_box_matrix_takes_the_box_to_the_page() {
        let (mut state, [_, rect, _, _]) = nested_state();
        state.set_board_space(true);
        let matrix = state.shapes.get(&rect).expect("rect").get_page_matrix();
        assert_eq!(matrix.map_point((0.0, 0.0)), Point::new(110.0, 70.0));
    }

    #[test]
    fn the_path_of_a_board_holds_its_contents_where_they_are() {
        let (mut state, [_, _, nested, _]) = nested_state();
        state.set_board_space(true);
        // The nested board is stored at (40, 0) in the space of its parent
        // and its rect at (1, 2) in its own: (41, 2) in the parent's.
        let path = state
            .shapes
            .get(&nested)
            .expect("nested")
            .to_path(&state.shapes);
        assert!(rect_close(
            path.bounds().to_rect(),
            Rect::from_ltrb(40.0, 0.0, 90.0, 50.0)
        ));
        assert!(path
            .segments()
            .contains(&crate::shapes::Segment::MoveTo((41.0, 2.0))));
    }

    /// The root and a board at (100, 50) holding a union of two rects,
    /// side by side at local (10, 10) and (40, 10), 20 x 20.
    fn bool_state() -> (State, Uuid, Uuid) {
        let mut state = State::new();
        state.init_shapes_pool(5);
        let [board, union, left, right] = [
            Uuid::new_v4(),
            Uuid::new_v4(),
            Uuid::new_v4(),
            Uuid::new_v4(),
        ];
        state
            .shapes
            .add_shape(Uuid::nil())
            .set_shape_type(Type::Frame(Frame::default()));
        add_shape(
            &mut state,
            board,
            Uuid::nil(),
            true,
            (100.0, 50.0, 200.0, 100.0),
        );
        add_shape(&mut state, union, board, false, (10.0, 10.0, 50.0, 20.0));
        add_shape(&mut state, left, union, false, (10.0, 10.0, 20.0, 20.0));
        add_shape(&mut state, right, union, false, (40.0, 10.0, 20.0, 20.0));
        for id in [left, right] {
            state
                .shapes
                .get_mut(&id)
                .expect("operand")
                .set_shape_type(Type::Rect(Default::default()));
        }
        state
            .shapes
            .get_mut(&union)
            .expect("union")
            .set_shape_type(Type::Bool(Bool::default()));
        state.set_board_space(true);
        (state, union, right)
    }

    fn bool_path(state: &State, id: &Uuid) -> Path {
        match &state.shapes.get(id).expect("bool").shape_type {
            Type::Bool(bool_data) => bool_data.path.clone(),
            _ => unreachable!(),
        }
    }

    #[test]
    fn moving_an_operand_of_a_bool_in_a_board_moves_the_bool_path() {
        let (mut state, union, right) = bool_state();
        state
            .shapes
            .set_modifiers(HashMap::from([(right, Matrix::translate((40.0, 0.0)))]));
        // The bool path stays in the board: the right rect ends at 100.
        let path = bool_path(&state, &union);
        assert!(rect_close(
            path.bounds().to_rect(),
            Rect::from_ltrb(10.0, 10.0, 100.0, 30.0)
        ));
    }

    #[test]
    fn a_bool_built_on_the_page_lands_where_its_operands_do() {
        let (state, union, right) = bool_state();
        let path = crate::math::bools::bool_from_shapes(
            crate::shapes::BoolType::Union,
            &[right],
            &state.shapes,
            None,
        );
        assert!(rect_close(
            path.bounds().to_rect(),
            Rect::from_ltrb(140.0, 60.0, 160.0, 80.0)
        ));
        let local = crate::math::bools::bool_from_shapes(
            crate::shapes::BoolType::Union,
            &[right],
            &state.shapes,
            state.shapes.get(&union).expect("union").board_matrix(),
        );
        assert!(rect_close(
            local.bounds().to_rect(),
            Rect::from_ltrb(40.0, 10.0, 60.0, 30.0)
        ));
    }
}
