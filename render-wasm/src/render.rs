mod debug;
mod fills;
pub mod filters;
mod fonts;
pub mod gpu_state;
pub mod grid_layout;
mod images;
mod options;
pub mod pdf;
pub mod raster;
mod resources;
mod shadows;
pub mod shape_renderer;
mod strokes;
mod surfaces;
pub mod svg;
pub mod text;
pub mod text_editor;
mod ui;
mod vector;

use skia_safe::{self as skia, Matrix, RRect, Rect};
use std::borrow::Cow;
use std::collections::hash_map::DefaultHasher;
use std::collections::{HashMap, HashSet};
use std::hash::{Hash, Hasher};

use options::RenderOptions;
pub(crate) use strokes::per_side_stroke_outline;
pub use surfaces::{SurfaceId, Surfaces};

use crate::error::{Error, Result};
use crate::globals::get_text_editor_state;
use crate::math;
use crate::shapes::{
    all_with_ancestors, modifier_changes_text_layout, radius_to_sigma, Blur, BlurType, Corners,
    Fill, Shadow, Shape, SolidColor, Stroke, StrokeKind, Type,
};
use crate::state::{ShapesPoolMutRef, ShapesPoolRef};
use crate::tiles::{self, PendingTiles, TileRect};
use crate::uuid::Uuid;
use crate::view::{self, Viewbox};
use crate::wapi;
use crate::{get_gpu_state, get_resources, performance};

pub use fonts::*;
pub use images::*;
pub(crate) use resources::RenderResources;

type ClipStack = Vec<(Rect, Option<Corners>, Matrix)>;

#[repr(u8)]
pub enum FrameType {
    None = 0,
    Partial = 1,
    Full = 2,
    /// Viewport tiles are presented; interest-ring work may still be pending.
    /// Frontend should keep requesting frames (like Partial) but may treat the
    /// Target as freshly composited (like Full) for overlays.
    ViewportReady = 3,
}

#[allow(dead_code)]
#[repr(u8)]
pub enum RenderFlag {
    None = 0,
    Partial = 1,
    /// Rebuilds the tile index without leaving fast mode.
    SyncTiles = 4,
}

#[derive(Debug)]
pub struct NodeRenderState {
    pub id: Uuid,
    // We use this bool to keep that we've traversed all the children inside this node.
    visited_children: bool,
    // This is used to clip the content of frames.
    clip_bounds: Option<ClipStack>,
    // This is a flag to indicate that we've already drawn the mask of a masked group.
    visited_mask: bool,
    // This bool indicates that we're drawing the mask shape.
    mask: bool,
    // True when this container was flattened (enter/exit skipped).
    flattened: bool,
}

/// Which image filter a layer gets. Rendering builds the Skia filter from the
/// shape as it is then, for the scale and render mode of the moment, so the
/// display list itself holds none of those.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum LayerFilter {
    None,
    /// The layer blur of this clipping frame.
    FrameBlur(Uuid),
    /// The shadows and layer blur of this masked group.
    MaskedGroup(Uuid),
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub enum DisplayListItem {
    /// Starts a shape's items. Rendering skips the next `len` items when the
    /// shape is hidden, filtered out, outside the tile or too small to see.
    /// A mask is only skipped when hidden or filtered out.
    Cull {
        id: Uuid,
        len: u32,
        mask: bool,
    },
    Shape {
        id: Uuid,
    },
    Open {
        id: Uuid,
    },
    Close,
    SaveClip(Uuid),
    SaveLayer {
        alpha: f32,
        blend: skia::BlendMode,
        filter: LayerFilter,
    },
    Restore,
    /// Not drawn in fast mode or when no shadow is big enough to see.
    DropShadow {
        id: Uuid,
    },
    BackgroundBlur {
        id: Uuid,
    },
    Stroke {
        id: Uuid,
    },
}

/// The parts of a drop-shadow silhouette walk that stay the same at every
/// level. Only the clip stack changes as the walk descends.
#[derive(Clone, Copy)]
struct SilhouettePass<'a> {
    tree: ShapesPoolRef<'a>,
    scale: f32,
    extra_layer_blur: Option<Blur>,
    target_surface: SurfaceId,
}

/// Get simplified children of a container, flattening nested flattened containers
fn get_simplified_children<'a>(tree: ShapesPoolRef<'a>, shape: &'a Shape) -> Vec<Uuid> {
    let mut result = Vec::new();

    for child_id in shape.children_ids_iter(false) {
        if let Some(child) = tree.get(child_id) {
            if child.can_flatten() {
                // Child is flattened: recursively get its simplified children
                result.extend(get_simplified_children(tree, child));
            } else {
                // Child is not flattened: add it directly
                result.push(*child_id);
            }
        }
    }

    result
}

impl NodeRenderState {
    pub fn is_root(&self) -> bool {
        self.id.is_nil()
    }

    /// Calculates the clip bounds for child elements of a given shape.
    ///
    /// This function determines the clipping region that should be applied to child elements
    /// when rendering. It takes into account the element's selection rectangle, transform.
    ///
    /// # Parameters
    ///
    /// * `element` - The shape element for which to calculate clip bounds
    /// * `offset` - Optional offset (x, y) to adjust the bounds position. When provided,
    ///   the bounds are translated by the negative of this offset, effectively moving
    ///   the clipping region to compensate for coordinate system transformations.
    ///   This is useful for nested coordinate systems or when elements are grouped
    ///   and need relative positioning adjustments.
    fn append_clip(
        clip_stack: Option<ClipStack>,
        clip: (Rect, Option<Corners>, Matrix),
    ) -> Option<ClipStack> {
        match clip_stack {
            Some(mut stack) => {
                stack.push(clip);
                Some(stack)
            }
            None => Some(vec![clip]),
        }
    }

    pub fn get_children_clip_bounds(
        &self,
        element: &Shape,
        offset: Option<(f32, f32)>,
        clip_inset: Option<f32>,
    ) -> Option<ClipStack> {
        if self.id.is_nil() {
            return self.clip_bounds.clone();
        }

        Self::append_child_clip(element, self.clip_bounds.clone(), offset, clip_inset)
    }

    /// Appends `element`'s own clip to `clip_bounds`, for walks that carry a
    /// bare [`ClipStack`] instead of a [`NodeRenderState`] (the drop-shadow
    /// silhouette recursion). Returns the stack untouched when `element` does
    /// not clip its content.
    fn append_child_clip(
        element: &Shape,
        clip_bounds: Option<ClipStack>,
        offset: Option<(f32, f32)>,
        clip_inset: Option<f32>,
    ) -> Option<ClipStack> {
        if !element.clip() {
            return clip_bounds;
        }

        let mut bounds = element.selrect();
        if let Some(offset) = offset {
            let x = bounds.x() - offset.0;
            let y = bounds.y() - offset.1;
            let width = bounds.width();
            let height = bounds.height();
            bounds.set_xywh(x, y, width, height);
        }
        let mut transform = element.transform;
        transform.post_translate(bounds.center());
        transform.pre_translate(-bounds.center());

        let corners = match &element.shape_type {
            Type::Rect(data) => data.corners,
            Type::Frame(data) => data.corners,
            _ => None,
        };

        if let Some(clip_inset) = clip_inset.filter(|&e| e > 0.0) {
            bounds.inset((clip_inset, clip_inset));
        }

        Self::append_clip(clip_bounds, (bounds, corners, transform))
    }

    /// Appends the clip for the child silhouettes in `element`'s drop shadow
    /// to `clip_bounds`, the clips of `element`'s ancestors. Like
    /// [`Self::append_child_clip`], it takes a bare [`ClipStack`], so callers
    /// need no [`NodeRenderState`].
    ///
    /// For a frame, the clip is its selrect moved by the shadow offset and
    /// shrunk by the blur, so the children's part of the shadow stops where
    /// the frame's own shadow does. A group returns the stack untouched:
    /// groups should not constrain nested shadows to their selrect.
    fn append_nested_shadow_clip(
        element: &Shape,
        clip_bounds: Option<ClipStack>,
        shadow: &Shadow,
    ) -> Option<ClipStack> {
        // Assert that the shape is either a Frame or Group
        assert!(
            matches!(element.shape_type, Type::Frame(_) | Type::Group(_)),
            "Shape must be a Frame or Group for nested shadow clip bounds calculation"
        );

        match &element.shape_type {
            Type::Frame(_) => {
                let mut bounds = element.get_selrect_shadow_bounds(shadow);
                let blur_inset = (shadow.blur * 2.).max(0.0);
                if blur_inset > 0.0 {
                    let max_inset_x = (bounds.width() * 0.5).max(0.0);
                    let max_inset_y = (bounds.height() * 0.5).max(0.0);
                    // Clamp the inset so we never shrink more than half of the width/height;
                    // otherwise the rect could end up inverted on small frames.
                    let inset_x = blur_inset.min(max_inset_x);
                    let inset_y = blur_inset.min(max_inset_y);
                    if inset_x > 0.0 || inset_y > 0.0 {
                        bounds.inset((inset_x, inset_y));
                    }
                }

                let mut transform = element.transform;
                transform.post_translate(element.center());
                transform.pre_translate(-element.center());

                let corners = match &element.shape_type {
                    Type::Frame(data) => data.corners,
                    _ => None,
                };

                Self::append_clip(clip_bounds, (bounds, corners, transform))
            }
            _ => clip_bounds,
        }
    }
}

/// Represents the "focus mode" state used during rendering.
///
/// Focus mode allows selectively highlighting or isolating specific shapes (UUIDs)
/// during the render pass. It maintains a list of shapes to focus and tracks
/// whether the current rendering context is inside a focused element.
///
/// # Focus Propagation
/// If a shape is in focus, all its nested content
/// is also considered to be in focus for the duration of the render traversal. Focus
/// state propagates *downward* through the tree while rendering.
///
/// # Usage
/// - `set_shapes(...)` to activate focus mode for specific elements and their anidated content.
/// - `clear()` to disable focus mode.
/// - `reset()` should be called at the beginning of the render loop.
/// - `enter(...)` / `exit(...)` should be called when entering and leaving shape
///   render contexts.
/// - `is_active()` returns whether the current shape is being rendered in focus.
#[derive(Clone)]
pub struct FocusMode {
    shapes: Vec<Uuid>,
    depth: u32,
}

impl FocusMode {
    pub fn new() -> Self {
        FocusMode {
            shapes: Vec::new(),
            depth: 0,
        }
    }

    pub fn clear(&mut self) {
        self.shapes.clear();
        self.depth = 0;
    }

    pub fn set_shapes(&mut self, shapes: Vec<Uuid>) {
        self.shapes = shapes;
    }

    /// Returns `true` if the given shape ID should be focused.
    /// If the `shapes` list is empty, focus applies to all shapes.
    pub fn should_focus(&self, id: &Uuid) -> bool {
        self.shapes.is_empty() || self.shapes.contains(id)
    }

    pub fn enter(&mut self, id: &Uuid) {
        if self.should_focus(id) {
            self.depth += 1;
        }
    }

    pub fn exit(&mut self, id: &Uuid) {
        if self.should_focus(id) && self.depth > 0 {
            self.depth -= 1;
        }
    }

    pub fn is_active(&self) -> bool {
        self.depth > 0
    }

    pub fn reset(&mut self) {
        self.depth = 0;
    }
}

fn text_layout_cache_rotation_only(tree: ShapesPoolRef, shape: &Shape) -> bool {
    tree.get_raw(&shape.id)
        .zip(tree.get_layout_modifier(&shape.id))
        .is_some_and(|(base, modifier)| !modifier_changes_text_layout(base, &modifier))
}

/*
 * Sort by z_index descending (higher z renders on top).
 * The sort is stable so if the values are equal the index for the children
 * has preference.
 * When changing this method check the benchmark
 */
fn sort_z_index(tree: ShapesPoolRef, element: &Shape, children_ids: Vec<Uuid>) -> Vec<Uuid> {
    if element.has_layout() {
        let mut ids = children_ids;

        if element.is_flex() && !element.is_flex_reverse() {
            ids.reverse();
        }
        ids.sort_by(|id1, id2| {
            let z1 = tree.get(id1).map(|s| s.z_index()).unwrap_or(0);
            let z2 = tree.get(id2).map(|s| s.z_index()).unwrap_or(0);
            z2.cmp(&z1)
        });
        ids
    } else {
        children_ids
    }
}

/// Children bottom to top, in the same order the GPU renderer paints them.
pub(crate) fn children_paint_order(tree: ShapesPoolRef, element: &Shape) -> Vec<Uuid> {
    let mut ids = sort_z_index(tree, element, element.children_ids(false));
    ids.reverse();
    ids
}

/// Whether a shape, and so its whole subtree, paints nothing inside `area` at
/// `scale`. This is the tree walk's test for each node.
///
/// A hidden shape never paints. A container, or a shape whose effects extend
/// its bounds, is tested by its extrect because its content can reach beyond
/// its selrect. Any other shape is tested by its selrect. A shape too small to
/// see is culled too.
///
/// A mask is the alpha silhouette of its whole group, so only `hidden` culls
/// it.
fn shape_is_culled(shape: &Shape, tree: ShapesPoolRef, mask: bool, area: Rect, scale: f32) -> bool {
    if shape.hidden {
        return true;
    }
    if mask {
        return false;
    }
    let is_container = matches!(shape.shape_type, Type::Frame(_) | Type::Group(_));
    let bounds = if is_container || shape.has_effects_that_extend_bounds() {
        shape.extrect(tree, scale)
    } else {
        shape.selrect()
    };
    !bounds.intersects(area) || shape.visually_insignificant(scale, tree)
}

/// A shape's items in a display list: its `Cull` header and what follows it.
type ItemRange = std::ops::Range<usize>;

/// `changed` plus every ancestor of its shapes: the shapes a rebuild walks.
fn dirty_with_ancestors(tree: ShapesPoolRef, changed: &HashSet<Uuid>) -> HashSet<Uuid> {
    let mut dirty = HashSet::with_capacity(changed.len() * 2);
    for id in changed {
        let mut current = Some(*id);
        while let Some(id) = current.filter(|id| !id.is_nil()) {
            if !dirty.insert(id) {
                // Its ancestors went in with it.
                break;
            }
            current = tree.get_raw(&id).and_then(|shape| shape.parent_id);
        }
    }
    dirty
}

/// The first header in `list[from..end]`, with its range. The items before it
/// belong to the enclosing container and are stepped over.
fn next_header(list: &[DisplayListItem], from: usize, end: usize) -> Option<(Uuid, ItemRange)> {
    (from..end).find_map(|i| match list[i] {
        DisplayListItem::Cull { id, len, .. } => Some((id, i..i + 1 + len as usize)),
        _ => None,
    })
}

/// Finds, in an old display list, the ranges of the shapes listed directly
/// inside one span: a container's children and mask, or the roots.
///
/// Children mostly keep their order between builds, so `take` first tries the
/// next header in the span. Only on a miss does it index all of them.
struct OldRanges<'a> {
    old: &'a [DisplayListItem],
    span: ItemRange,
    /// Where the next header is expected.
    next: usize,
    index: Option<HashMap<Uuid, ItemRange>>,
}

impl<'a> OldRanges<'a> {
    fn new(old: &'a [DisplayListItem], span: ItemRange) -> Self {
        let next = span.start;
        Self {
            old,
            span,
            next,
            index: None,
        }
    }

    /// The first header at or after `from`, with its range.
    fn header_from(&self, from: usize) -> Option<(Uuid, ItemRange)> {
        next_header(self.old, from, self.span.end)
    }

    /// The old range of `id`, if it was listed directly inside the span.
    fn take(&mut self, id: Uuid) -> Option<ItemRange> {
        if self.index.is_none() {
            let (next_id, range) = self.header_from(self.next)?;
            if next_id == id {
                self.next = range.end;
                return Some(range);
            }
            let mut index = HashMap::new();
            let mut from = self.span.start;
            while let Some((id, range)) = self.header_from(from) {
                from = range.end;
                index.insert(id, range);
            }
            self.index = Some(index);
        }
        self.index.as_ref()?.get(&id).cloned()
    }
}

/// The range of `id` among the shapes listed directly inside `span`.
fn child_range(list: &[DisplayListItem], span: ItemRange, id: Uuid) -> Option<ItemRange> {
    let mut from = span.start;
    while let Some((child, range)) = next_header(list, from, span.end) {
        if child == id {
            return Some(range);
        }
        from = range.end;
    }
    None
}

/// The range around everything an interactive transform moves, cut where
/// slices may start: see `slice_cut`.
#[derive(Clone, Debug, PartialEq)]
struct SliceCut {
    /// The items of the shape that holds everything being transformed.
    range: ItemRange,
    /// The headers of that shape's ancestors, outermost first. A slice that
    /// starts inside them enters each one again: its state and its clip.
    ancestors: Vec<usize>,
}

/// The parent of `id` as the display list has it, so a reparent preview
/// counts. None for a root.
fn listed_parent(tree: ShapesPoolRef, id: &Uuid) -> Option<Uuid> {
    tree.structure_parent(id)
        .or_else(|| tree.get_raw(id)?.parent_id)
        .filter(|parent| !parent.is_nil())
}

/// The shapes from a root down to `id`, `id` included.
fn path_from_root(tree: ShapesPoolRef, id: Uuid) -> Vec<Uuid> {
    // Deeper than any real tree: only a cycle in the parents gets this far.
    const MAX_DEPTH: usize = 1024;
    let mut path = vec![id];
    while let Some(parent) = listed_parent(tree, &path[path.len() - 1]) {
        if path.len() == MAX_DEPTH {
            break;
        }
        path.push(parent);
    }
    path.reverse();
    path
}

/// Whether the items of `shape` itself draw what its descendants look like,
/// so that a change under it changes them too: a layer, a bool's path, or,
/// when `shadows` are drawn, a drop shadow cast by the children.
fn paints_descendants(shape: &Shape, tree: ShapesPoolRef, shadows: bool) -> bool {
    if shape.needs_layer() || shape.is_bool() {
        return true;
    }
    // A filled frame that holds its children casts the shadow of its own
    // geometry alone. Any other container casts the shadow of its children.
    shadows
        && matches!(shape.shape_type, Type::Frame(_) | Type::Group(_))
        && shape.drop_shadows_visible().next().is_some()
        && !shape.uses_direct_container_drop_shadow(tree)
}

/// Finds where to cut the list for a transform of `ids`. `shadows` tells
/// whether the render draws drop shadows.
///
/// Everything that moves sits under the nearest common ancestor of `ids`. The
/// cut goes around that shape, or around the outermost of its ancestors whose
/// own items draw their descendants: a layer cannot be entered by a slice
/// halfway, and a bool's path or a group's shadow would stay behind in the
/// slice below.
///
/// None when the shapes share no ancestor but the page, or when the list does
/// not hold them.
fn slice_cut(
    tree: ShapesPoolRef,
    list: &[DisplayListItem],
    ids: &[Uuid],
    shadows: bool,
) -> Option<SliceCut> {
    let (first, rest) = ids.split_first()?;
    let mut path = path_from_root(tree, *first);
    for id in rest {
        let other = path_from_root(tree, *id);
        let common = path.iter().zip(&other).take_while(|(a, b)| a == b).count();
        path.truncate(common);
    }
    let outermost = path.iter().position(|id| {
        tree.get(id)
            .is_some_and(|shape| paints_descendants(shape, tree, shadows))
    });
    if let Some(index) = outermost {
        path.truncate(index + 1);
    }

    let (root, above_root) = path.split_last()?;
    let mut span = 0..list.len();
    let mut ancestors = Vec::with_capacity(above_root.len());
    for id in above_root {
        let range = child_range(list, span, *id)?;
        ancestors.push(range.start);
        span = range.start + 1..range.end;
    }
    let range = child_range(list, span, *root)?;
    Some(SliceCut { range, ancestors })
}

/// The items in `list` that read the pixels drawn under them, each with the
/// shape whose items hold it: every background blur and every layer that
/// blends with its backdrop, while no other layer is open. Such items come
/// out differently when what lies under them changes. Inside a layer they
/// read that layer alone, which holds only what its shape draws.
fn backdrop_readers(list: &[DisplayListItem]) -> Vec<(usize, Uuid)> {
    let mut readers = Vec::new();
    // The headers whose ranges are open, with where each one ends.
    let mut headers: Vec<(Uuid, usize)> = Vec::new();
    // One entry for each open save: whether it is a layer.
    let mut open: Vec<bool> = Vec::new();
    for (index, item) in list.iter().enumerate() {
        while headers.last().is_some_and(|(_, end)| *end <= index) {
            headers.pop();
        }
        match *item {
            DisplayListItem::Cull { id, len, .. } => headers.push((id, index + 1 + len as usize)),
            DisplayListItem::BackgroundBlur { id } => {
                if !open.contains(&true) {
                    readers.push((index, id));
                }
            }
            DisplayListItem::SaveClip(_) => open.push(false),
            DisplayListItem::SaveLayer { blend, .. } => {
                if blend != skia::BlendMode::SrcOver && !open.contains(&true) {
                    if let Some((id, _)) = headers.last() {
                        readers.push((index, *id));
                    }
                }
                open.push(true);
            }
            DisplayListItem::Restore => {
                open.pop();
            }
            _ => {}
        }
    }
    readers
}

/// The shapes in `items` that draw a background blur, with the mask flag of
/// their header. A blur reads the pixels already drawn under it.
fn background_blurs(items: &[DisplayListItem]) -> Vec<(Uuid, bool)> {
    let mut header = None;
    let mut blurs = Vec::new();
    for item in items {
        match *item {
            DisplayListItem::Cull { id, mask, .. } => header = Some((id, mask)),
            DisplayListItem::BackgroundBlur { id } => {
                let mask = header
                    .filter(|(listed, _)| *listed == id)
                    .is_some_and(|h| h.1);
                blurs.push((id, mask));
            }
            _ => {}
        }
    }
    blurs
}

/// Whether `items` paint anything, rather than only open and close the state
/// of the containers they are in.
fn paints_items(items: &[DisplayListItem]) -> bool {
    items.iter().any(|item| {
        !matches!(
            item,
            DisplayListItem::Cull { .. }
                | DisplayListItem::Open { .. }
                | DisplayListItem::Close
                | DisplayListItem::SaveClip(_)
                | DisplayListItem::SaveLayer { .. }
                | DisplayListItem::Restore
        )
    })
}

/// Pixels kept around a tile in each slice image.
const SLICE_BORDER: i32 = 2;

/// How many tiles' slice images are kept beyond the tiles in view.
const SLICED_TILES_SPARE: usize = 8;

/// The most bytes slice images may hold, whatever the view.
const MAX_SLICE_BYTES: usize = 384 * 1024 * 1024;

/// Most moved shapes that get slices of their own. Past it, as when a layout
/// moves many siblings, everything moved is drawn live in one slice around
/// their common ancestor.
const MAX_MOVED_SLICES: usize = 8;

/// Most live runs among the slices around moved shapes, and inside each
/// moving slice. Past it, the nearest are joined: see `join_nearest`.
const MAX_LIVE_RUNS: usize = 4;

/// How a slice of the display list is drawn while an interactive transform
/// lasts.
#[derive(Clone, Copy, Debug, PartialEq)]
enum SliceKind {
    /// Nothing in it changes: drawn once on each tile and kept as an image.
    Static,
    /// Drawn from the list on every frame, as the shapes stand now: what
    /// moves other than as one piece, and what reads the pixels under it
    /// inside a moving slice, cut out of it.
    Live,
    /// Stays put, but reads the pixels under it, which something under it
    /// moves. A tile where nothing it reads changes draws it from images:
    /// one of it alone, and one of the tile drawn without what changes, from
    /// which the areas its readers draw over are copied (see
    /// `still_readings`). Other tiles draw it live.
    Reading,
    /// Moved as one piece by `root`'s translation: drawn once on each tile of
    /// its own space, kept as images, and laid down at the current
    /// translation. Its first `fixed` ancestors stay where they are, so their
    /// clips apply where it is laid down, not where it is drawn.
    Moving { root: Uuid, fixed: usize },
}

/// A run of the display list drawn on its own while an interactive transform
/// lasts.
#[derive(Clone, Debug, PartialEq)]
struct Slice {
    range: ItemRange,
    /// The headers of the containers `range` starts inside, outermost first.
    ancestors: Vec<usize>,
    kind: SliceKind,
}

/// The headers whose ranges hold the item at `index`, outermost first. A
/// header at `index` itself is not one of them.
fn ancestors_at(list: &[DisplayListItem], index: usize) -> Vec<usize> {
    let mut ancestors = Vec::new();
    let mut span = 0..list.len();
    'descend: loop {
        let mut from = span.start;
        while let Some((_, range)) = next_header(list, from, span.end) {
            if range.start >= index {
                break 'descend;
            }
            if index < range.end {
                ancestors.push(range.start);
                span = range.start + 1..range.end;
                continue 'descend;
            }
            from = range.end;
        }
        break;
    }
    ancestors
}

/// The shape a slice for `id` goes around, with its range: `id` itself, or
/// the outermost of its ancestors whose own items draw their descendants. A
/// slice cannot enter a layer halfway, and a bool's path or a group's shadow
/// would stay behind in another slice.
fn slice_root(
    tree: ShapesPoolRef,
    list: &[DisplayListItem],
    id: Uuid,
    shadows: bool,
) -> Option<(Uuid, ItemRange)> {
    let mut path = path_from_root(tree, id);
    let outermost = path.iter().position(|id| {
        tree.get(id)
            .is_some_and(|shape| paints_descendants(shape, tree, shadows))
    });
    if let Some(index) = outermost {
        path.truncate(index + 1);
    }
    let (root, above_root) = path.split_last()?;
    let mut span = 0..list.len();
    for id in above_root {
        let range = child_range(list, span, *id)?;
        span = range.start + 1..range.end;
    }
    Some((*root, child_range(list, span, *root)?))
}

/// How far past what `owner` draws over its backdrop reader `item` reads,
/// in document units: for a background blur, as far as the blur reaches at
/// `scale`, capped by the tile `margin` in device pixels as tiles draw it;
/// otherwise the device pixel its edge shares.
fn reader_reach(item: &DisplayListItem, owner: &Shape, scale: f32, margin: f32) -> f32 {
    let blur = match item {
        DisplayListItem::BackgroundBlur { .. } => owner.visible_background_blur(),
        _ => None,
    };
    let device = blur.map_or(1.0, |blur| {
        let sigma = RenderState::background_blur_sigma(blur, scale, Some(margin));
        (3.0 * sigma + 1.0).min(margin)
    });
    device / scale
}

/// Whether `board` hides what lies under it across `area`, in document
/// units: a board that clips its children and has an opaque fill there, away
/// from its rounded corners and the device pixel its edge shares with what
/// lies under it. What reads the backdrop inside it over `area` reads only
/// what the board and its children draw.
fn hides_backdrop(board: &Shape, area: Rect, scale: f32) -> bool {
    if !matches!(board.shape_type, Type::Frame(_))
        || !board.clip()
        || !board.transform.is_identity()
    {
        return false;
    }
    // An image may have transparent pixels of its own.
    let opaque = board.fills.iter().any(|fill| {
        matches!(
            fill,
            Fill::Solid(_) | Fill::LinearGradient(_) | Fill::RadialGradient(_)
        ) && fill.is_opaque()
    });
    if !opaque {
        return false;
    }
    let radius = board.shape_type.corners().map_or(0.0, |corners| {
        corners
            .iter()
            .fold(0.0f32, |radius, corner| radius.max(corner.x).max(corner.y))
    });
    let inset = radius + 1.0 / scale;
    let inner = board.selrect().with_inset((inset, inset));
    inner.left <= area.left
        && inner.top <= area.top
        && area.right <= inner.right
        && area.bottom <= inner.bottom
}

/// Whether what the backdrop reader at `index` of `owner` reads lies in a
/// board inside `span` that hides what lies under it (see `hides_backdrop`),
/// with no live slice cut out of the span between that board's start and the
/// reader. Then the reader reads only what is drawn in its own moving slice,
/// and moves with it.
fn reads_inside_moving_board(
    tree: ShapesPoolRef,
    list: &[DisplayListItem],
    span: &MovedSpan,
    (index, owner): (usize, Uuid),
    scale: f32,
    margin: f32,
) -> bool {
    let Some(shape) = tree.get(&owner) else {
        return false;
    };
    let reach = reader_reach(&list[index], shape, scale, margin);
    let area = shape.extrect(tree, scale).with_outset((reach, reach));
    for header in ancestors_at(list, index).into_iter().rev() {
        if header < span.range.start
            || span
                .live
                .iter()
                .any(|live| live.start < index && live.end > header)
        {
            break;
        }
        let DisplayListItem::Cull { id, .. } = list[header] else {
            continue;
        };
        if id != owner
            && tree
                .get(&id)
                .is_some_and(|board| hides_backdrop(board, area, scale))
        {
            return true;
        }
    }
    false
}

/// The translation of a modifier that only moves, in document units.
fn translation_of(modifier: &Matrix) -> Option<(f32, f32)> {
    math::is_move_only_matrix(modifier).then(|| (modifier.translate_x(), modifier.translate_y()))
}

/// What a moved shape's slice covers while an interactive transform lasts.
struct MovedSpan {
    range: ItemRange,
    root: Uuid,
    /// Whether everything in it moves as one piece by `root`'s translation.
    rigid: bool,
    /// The ranges inside it drawn live: what reads the pixels under it.
    live: Vec<ItemRange>,
}

/// Cuts `list` into the slices an interactive transform of `moved` draws it
/// in, in paint order. None when nothing moved is listed.
///
/// Each moved shape gets a slice around it (see `slice_root`), moved as one
/// piece when its modifier only moves it and nothing inside moves another
/// way. Once anything moves, what comes after it in paint order and reads the
/// pixels under it is drawn live: inside a moving slice, in a live slice cut
/// out of it, which moves with it; outside, in a reading slice of its own. A
/// reader inside a moving board that hides what lies under it reads only what
/// moves with it, and stays in the moving slice. The rest is static. Runs
/// that paint nothing get no slice. `scale` and the tile `margin`, in device
/// pixels, tell how far a background blur reads.
fn partition_slices(
    tree: ShapesPoolRef,
    list: &[DisplayListItem],
    moved: &[Uuid],
    shadows: bool,
    scale: f32,
    margin: f32,
) -> Option<Vec<Slice>> {
    let mut spans: Vec<MovedSpan> = Vec::new();
    if moved.len() > MAX_MOVED_SLICES {
        // Too many to keep one by one: draw them live, in one span around
        // their common ancestor, or from the first to the last of them.
        let range = match slice_cut(tree, list, moved, shadows) {
            Some(cut) => cut.range,
            None => {
                let ranges: Vec<ItemRange> = moved
                    .iter()
                    .filter_map(|id| slice_root(tree, list, *id, shadows))
                    .map(|(_, range)| range)
                    .collect();
                let start = ranges.iter().map(|range| range.start).min()?;
                let end = ranges.iter().map(|range| range.end).max()?;
                start..end
            }
        };
        spans.push(MovedSpan {
            range,
            root: Uuid::nil(),
            rigid: false,
            live: Vec::new(),
        });
    } else {
        for id in moved {
            let Some((root, range)) = slice_root(tree, list, *id, shadows) else {
                continue;
            };
            let rigid = root == *id && tree.get_modifier(id).and_then(translation_of).is_some();
            spans.push(MovedSpan {
                range,
                root,
                rigid,
                live: Vec::new(),
            });
        }
    }
    // Ranges are disjoint or nested. A moved shape inside another one moves
    // some other way: the outer one is drawn live.
    spans.sort_by_key(|span| (span.range.start, std::cmp::Reverse(span.range.end)));
    let mut merged: Vec<MovedSpan> = Vec::new();
    for span in spans {
        match merged.last_mut() {
            Some(last) if span.range.start < last.range.end => last.rigid = false,
            _ => merged.push(span),
        }
    }
    let first_moved = merged.first()?.range.start;

    let mut live: Vec<ItemRange> = Vec::new();
    for (index, owner) in backdrop_readers(list) {
        if index < first_moved {
            continue;
        }
        let span = merged.iter().position(|span| span.range.contains(&index));
        if span.is_some_and(|span| {
            merged[span].rigid
                && reads_inside_moving_board(
                    tree,
                    list,
                    &merged[span],
                    (index, owner),
                    scale,
                    margin,
                )
        }) {
            continue;
        }
        // A reader whose owner the tree cannot place goes live with the
        // innermost shape listed around it.
        let range = match slice_root(tree, list, owner, shadows) {
            Some((_, range)) => range,
            None => match ancestors_at(list, index).last() {
                Some(&header) => match list[header] {
                    DisplayListItem::Cull { len, .. } => header..header + 1 + len as usize,
                    _ => continue,
                },
                None => continue,
            },
        };
        match span.map(|span| &mut merged[span]) {
            // Moved with the span, but drawn live over what lies under it.
            Some(span) if range.start > span.range.start && range.end <= span.range.end => {
                span.live.push(range)
            }
            // It reads the backdrop as a whole: nothing in it can be kept.
            Some(span) => span.rigid = false,
            None => live.push(range),
        }
    }
    let moved_ranges: Vec<ItemRange> = merged.iter().map(|span| span.range.clone()).collect();
    // A run of readers that holds a moved shape draws it too.
    let holds_moved = |range: &ItemRange| {
        moved_ranges
            .iter()
            .any(|moved| range.start <= moved.start && moved.end <= range.end)
    };
    let live = join_nearest(outermost(live), MAX_LIVE_RUNS, &moved_ranges);
    for span in merged.iter_mut() {
        span.live = join_nearest(
            outermost(std::mem::take(&mut span.live)),
            MAX_LIVE_RUNS,
            &[],
        );
        if span
            .live
            .iter()
            .any(|live| live.start <= span.range.start && live.end >= span.range.end)
        {
            span.rigid = false;
        }
    }

    // The top-level runs that are not static, in paint order. A live run
    // that holds a moved shape draws it too.
    enum Run {
        Live,
        Moved(MovedSpan),
    }
    let mut runs: Vec<(ItemRange, Run)> =
        live.into_iter().map(|range| (range, Run::Live)).collect();
    runs.extend(
        merged
            .into_iter()
            .map(|span| (span.range.clone(), Run::Moved(span))),
    );
    runs.sort_by_key(|(range, _)| (range.start, std::cmp::Reverse(range.end)));
    let mut outer: Vec<(ItemRange, Run)> = Vec::new();
    for (range, run) in runs {
        match outer.last() {
            Some((last, _)) if range.start < last.end => {}
            _ => outer.push((range, run)),
        }
    }

    let mut slices = Vec::new();
    let mut push = |range: ItemRange, kind: SliceKind| {
        if range.is_empty() || !paints_items(&list[range.clone()]) {
            return;
        }
        let ancestors = ancestors_at(list, range.start);
        let kind = match kind {
            SliceKind::Moving { root, .. } => SliceKind::Moving {
                root,
                fixed: fixed_count(list, &ancestors, root),
            },
            kind => kind,
        };
        slices.push(Slice {
            range,
            ancestors,
            kind,
        });
    };
    let mut cursor = 0;
    for (range, run) in outer {
        push(cursor..range.start, SliceKind::Static);
        match run {
            Run::Live if holds_moved(&range) => push(range.clone(), SliceKind::Live),
            Run::Live => push(range.clone(), SliceKind::Reading),
            Run::Moved(span) if !span.rigid => push(range.clone(), SliceKind::Live),
            Run::Moved(span) => {
                let moving = SliceKind::Moving {
                    root: span.root,
                    fixed: 0,
                };
                let mut inner = span.range.start;
                for live in span.live {
                    push(inner..live.start, moving);
                    push(live.clone(), SliceKind::Live);
                    inner = live.end;
                }
                push(inner..span.range.end, moving);
            }
        }
        cursor = range.end;
    }
    push(cursor..list.len(), SliceKind::Static);
    Some(slices)
}

/// `ranges` without those nested in others, in order. Ranges of a display
/// list are disjoint or nested.
fn outermost(mut ranges: Vec<ItemRange>) -> Vec<ItemRange> {
    ranges.sort_by_key(|range| (range.start, std::cmp::Reverse(range.end)));
    let mut outer: Vec<ItemRange> = Vec::with_capacity(ranges.len());
    for range in ranges {
        match outer.last() {
            Some(last) if range.start < last.end => {}
            _ => outer.push(range),
        }
    }
    outer
}

/// Joins the nearest of `runs`, disjoint and in order, until at most `max`
/// remain. A join takes in the items between, which are then drawn as the
/// runs are: every slice costs an image on each tile, so many small static
/// slices between live ones cost more than drawing them live. Two runs with
/// one of `apart` between them are never joined.
fn join_nearest(mut runs: Vec<ItemRange>, max: usize, apart: &[ItemRange]) -> Vec<ItemRange> {
    while runs.len() > max.max(1) {
        let joinable = |i: &usize| {
            let (end, start) = (runs[*i].end, runs[*i + 1].start);
            !apart
                .iter()
                .any(|range| range.start >= end && range.end <= start)
        };
        let Some(index) = (0..runs.len() - 1)
            .filter(joinable)
            .min_by_key(|i| runs[i + 1].start - runs[*i].end)
        else {
            break;
        };
        let next = runs.remove(index + 1);
        runs[index].end = next.end;
    }
    runs
}

/// How many of `ancestors` stay put while `root` moves: those outside
/// `root`'s own range.
fn fixed_count(list: &[DisplayListItem], ancestors: &[usize], root: Uuid) -> usize {
    ancestors
        .iter()
        .take_while(
            |header| !matches!(list[**header], DisplayListItem::Cull { id, .. } if id == root),
        )
        .count()
}

/// Feeds `item` to `state`, for keying slices by what they draw.
fn hash_item(item: &DisplayListItem, state: &mut impl Hasher) {
    match *item {
        DisplayListItem::Cull { id, len, mask } => {
            0u8.hash(state);
            id.hash(state);
            len.hash(state);
            mask.hash(state);
        }
        DisplayListItem::Shape { id } => (1u8, id).hash(state),
        DisplayListItem::Open { id } => (2u8, id).hash(state),
        DisplayListItem::Close => 3u8.hash(state),
        DisplayListItem::SaveClip(id) => (4u8, id).hash(state),
        DisplayListItem::SaveLayer {
            alpha,
            blend,
            filter,
        } => {
            5u8.hash(state);
            alpha.to_bits().hash(state);
            (blend as i32).hash(state);
            match filter {
                LayerFilter::None => 0u8.hash(state),
                LayerFilter::FrameBlur(id) => (1u8, id).hash(state),
                LayerFilter::MaskedGroup(id) => (2u8, id).hash(state),
            }
        }
        DisplayListItem::Restore => 6u8.hash(state),
        DisplayListItem::DropShadow { id } => (7u8, id).hash(state),
        DisplayListItem::BackgroundBlur { id } => (8u8, id).hash(state),
        DisplayListItem::Stroke { id } => (9u8, id).hash(state),
    }
}

/// What `slice` draws, to key its images by. Two slices with equal keys draw
/// the same pixels at the same `scale_bits`, wherever the list puts them, so
/// a moving slice keeps its images while a drop preview reparents it.
///
/// A static or live slice is drawn inside its ancestors. A moving one is
/// drawn inside the ancestors that move with it; those that stay put pass it
/// only an inherited layer blur and, to a root without fills, their fills.
fn slice_key(tree: ShapesPoolRef, list: &[DisplayListItem], slice: &Slice, scale_bits: u32) -> u64 {
    let mut state = DefaultHasher::new();
    scale_bits.hash(&mut state);
    let header_id = |header: usize| match list[header] {
        DisplayListItem::Cull { id, mask, .. } => Some((id, mask)),
        _ => None,
    };
    match slice.kind {
        SliceKind::Static | SliceKind::Live | SliceKind::Reading => {
            0u8.hash(&mut state);
            for &header in &slice.ancestors {
                header_id(header).hash(&mut state);
            }
        }
        SliceKind::Moving { root, fixed } => {
            1u8.hash(&mut state);
            root.hash(&mut state);
            for &header in &slice.ancestors[fixed..] {
                header_id(header).hash(&mut state);
            }
            for &header in &slice.ancestors[..fixed] {
                let Some(shape) = header_id(header).and_then(|(id, _)| tree.get(&id)) else {
                    continue;
                };
                if let Some(blur) = shape.blur.filter(|blur| !blur.hidden) {
                    (shape.id, blur.value.to_bits()).hash(&mut state);
                }
            }
            let inherits = tree.get(&root).is_some_and(|shape| shape.inherits_fills());
            if inherits {
                if let Some(&header) = slice.ancestors[..fixed].last() {
                    header_id(header).hash(&mut state);
                }
            }
        }
    }
    // A header whose range runs past the slice's end draws the same in it,
    // however far past: what changes in a container the slice starts, such
    // as a moving shape or a drop preview, leaves its key alone.
    for index in slice.range.clone() {
        let item = match list[index] {
            DisplayListItem::Cull { id, len, mask } => DisplayListItem::Cull {
                id,
                len: len.min((slice.range.end - index - 1) as u32),
                mask,
            },
            item => item,
        };
        hash_item(&item, &mut state);
    }
    state.finish()
}

/// An image of a slice on one screen tile, with where it goes on Current.
/// `None` when the slice paints nothing there. `outset` says how far past the
/// tile it holds, in device pixels.
#[derive(Clone)]
struct KeptImage {
    image: Option<skia::Image>,
    origin: (i32, i32),
    outset: i32,
}

/// A backdrop reader in a reading slice, in document units.
#[derive(Clone, Debug, PartialEq)]
struct ReaderArea {
    /// The shape whose items hold it, with the mask flag of its header.
    id: Uuid,
    mask: bool,
    /// What it draws over.
    paints: Rect,
    /// How far past a pixel it draws it reads.
    reach: f32,
}

/// Where a slice's pixels change while an interactive transform lasts, in
/// document units.
#[derive(Clone, Copy, Debug, PartialEq)]
enum Changes {
    /// Nowhere, unless it reads its backdrop: see `still_readings`.
    Nowhere,
    /// Within `extent` while `root`, which it moves with, stands at `at`.
    WithRoot {
        root: Uuid,
        extent: Rect,
        at: (f32, f32),
    },
    Anywhere,
}

/// The slices an interactive transform draws its tiles in, and what drawing
/// them needs, each by the slice's place in `slices`.
#[derive(Default)]
struct Cut {
    slices: Vec<Slice>,
    /// What each slice draws: keys its images.
    keys: Vec<u64>,
    /// Where each slice's pixels change, as the slices were cut.
    changes: Vec<Changes>,
    /// The backdrop readers of each reading slice. None when one of them is
    /// not in the tree: the slice is always drawn live.
    readers: Vec<Option<Vec<ReaderArea>>>,
    /// For each reading slice, what the tile drawn up to it without what
    /// changes holds: keys its fixed images.
    fixed_keys: Vec<u64>,
}

/// What drawing `slices` of `list` needs besides the slices themselves, at
/// `scale` and with the tile `margin` in device pixels. See `Cut`.
fn prepare_cut(
    tree: ShapesPoolRef,
    list: &[DisplayListItem],
    slices: Vec<Slice>,
    scale: f32,
    margin: f32,
) -> Cut {
    let keys: Vec<u64> = slices
        .iter()
        .map(|slice| slice_key(tree, list, slice, scale.to_bits()))
        .collect();

    let roots: Vec<Uuid> = slices
        .iter()
        .filter_map(|slice| match slice.kind {
            SliceKind::Moving { root, .. } => Some(root),
            _ => None,
        })
        .collect();
    let with_root = |root: Uuid| match (
        tree.get(&root),
        tree.get_modifier(&root).and_then(translation_of),
    ) {
        (Some(shape), Some(at)) => Changes::WithRoot {
            root,
            extent: shape.extrect(tree, scale),
            at,
        },
        _ => Changes::Anywhere,
    };
    // A live slice cut out of a moving one moves with its root, inside it.
    let changes = slices
        .iter()
        .map(|slice| match slice.kind {
            SliceKind::Static | SliceKind::Reading => Changes::Nowhere,
            SliceKind::Moving { root, .. } => with_root(root),
            SliceKind::Live => slice
                .ancestors
                .iter()
                .rev()
                .find_map(|header| match list[*header] {
                    DisplayListItem::Cull { id, .. } if roots.contains(&id) => Some(id),
                    _ => None,
                })
                .map_or(Changes::Anywhere, with_root),
        })
        .collect();

    let all_readers = backdrop_readers(list);
    let readers = slices
        .iter()
        .map(|slice| {
            if slice.kind != SliceKind::Reading {
                return Some(Vec::new());
            }
            all_readers
                .iter()
                .filter(|(index, _)| slice.range.contains(index))
                .map(|&(index, owner)| {
                    let shape = tree.get(&owner)?;
                    let mask = match ancestors_at(list, index).last().map(|header| list[*header]) {
                        Some(DisplayListItem::Cull { id, mask, .. }) if id == owner => mask,
                        _ => false,
                    };
                    Some(ReaderArea {
                        id: owner,
                        mask,
                        paints: shape.extrect(tree, scale),
                        reach: reader_reach(&list[index], shape, scale, margin),
                    })
                })
                .collect()
        })
        .collect();

    // What stays put up to each reading slice.
    let mut state = DefaultHasher::new();
    let fixed_keys = slices
        .iter()
        .zip(&keys)
        .map(|(slice, key)| {
            if matches!(slice.kind, SliceKind::Static | SliceKind::Reading) {
                key.hash(&mut state);
            }
            if slice.kind == SliceKind::Reading {
                state.finish()
            } else {
                0
            }
        })
        .collect();

    Cut {
        slices,
        keys,
        changes,
        readers,
        fixed_keys,
    }
}

/// Which of `slices` are reading slices a tile can draw from images: those
/// whose readers that `show` on the tile read nothing over `area`, the tile in
/// document units, that the slices under them change. `changes` says where
/// each slice's pixels change now. A reading slice drawn live changes them
/// where its readers draw.
///
/// The image of the tile drawn without what changes then holds, where those
/// readers draw, the pixels a full render draws there.
fn still_readings(
    slices: &[Slice],
    changes: &[Changes],
    readers: &[Option<Vec<ReaderArea>>],
    area: Rect,
    shows: impl Fn(&ReaderArea) -> bool,
) -> Vec<bool> {
    let mut changed: Vec<Rect> = Vec::new();
    let mut anywhere = false;
    let mut still = vec![false; slices.len()];
    for (index, slice) in slices.iter().enumerate() {
        match changes[index] {
            Changes::Nowhere => {}
            Changes::WithRoot { extent, .. } => changed.push(extent),
            Changes::Anywhere => anywhere = true,
        }
        if slice.kind != SliceKind::Reading {
            continue;
        }
        let Some(readers) = &readers[index] else {
            anywhere = true;
            continue;
        };
        let showing: Vec<&ReaderArea> = readers.iter().filter(|reader| shows(reader)).collect();
        let reads_a_change = |reader: &&ReaderArea| {
            let mut drawn = reader.paints;
            if !drawn.intersect(area) {
                return false;
            }
            let read = drawn.with_outset((reader.reach, reader.reach));
            anywhere || changed.iter().any(|extent| extent.intersects(read))
        };
        if showing.iter().any(reads_a_change) {
            changed.extend(showing.iter().map(|reader| reader.paints));
        } else {
            still[index] = true;
        }
    }
    still
}

/// How an interactive transform draws its tiles in slices, and the images it
/// keeps while the transform lasts.
#[derive(Default)]
struct SliceCache {
    /// What `cut` was cut for: the display list's version, the moved shapes,
    /// the scale and whether drop shadows are drawn.
    cut_for: Option<(u64, u64, u32, bool)>,
    cut: Cut,
    /// The background blurs that may be drawn live. Images under one that
    /// shows on a tile keep the tile's margins, which the blur reads.
    live_blurs: Vec<(Uuid, bool)>,
    /// Images of static and reading slices, by slice key and screen tile.
    images: HashMap<(u64, tiles::Tile), KeptImage>,
    /// Images of moving slices, by slice key and tile of their own space:
    /// the document as it stands with the slice's translation taken away.
    moving: HashMap<(u64, tiles::Tile), Option<skia::Image>>,
    /// Images of the tile drawn up to a reading slice without what changes,
    /// by the slice's fixed key and screen tile.
    fixed: HashMap<(u64, tiles::Tile), KeptImage>,
}

impl SliceCache {
    fn clear(&mut self) {
        *self = Self::default();
    }

    /// The bytes held by every kept image.
    fn bytes(&self) -> usize {
        let size = |image: &skia::Image| image.width() as usize * image.height() as usize * 4;
        self.images
            .values()
            .chain(self.fixed.values())
            .filter_map(|kept| kept.image.as_ref())
            .chain(self.moving.values().flatten())
            .map(size)
            .sum()
    }
}

/// Builds a display list, reusing the ranges of an older one. See
/// `RenderState::build_displaylist`.
struct DisplayListBuilder<'a> {
    tree: ShapesPoolRef<'a>,
    old: &'a [DisplayListItem],
    /// Shapes to list afresh: the changed ones and all their ancestors.
    dirty: HashSet<Uuid>,
    cmds: Vec<DisplayListItem>,
}

impl DisplayListBuilder<'_> {
    /// Lists `id` and its subtree. `old_range` is where the old list holds the
    /// shape, when it was listed there under the same parent.
    fn visit(&mut self, id: Uuid, mask: bool, old_range: Option<ItemRange>) {
        let (tree, old) = (self.tree, self.old);
        let header = self.cmds.len();

        let mut old_children = match old_range {
            // Nothing under this shape changed: its old items still stand.
            Some(range) if !self.dirty.contains(&id) => {
                let len = (range.len() - 1) as u32;
                self.cmds.extend_from_slice(&old[range]);
                // It may have become its group's mask, or stopped being it.
                self.cmds[header] = DisplayListItem::Cull { id, len, mask };
                return;
            }
            Some(range) => OldRanges::new(old, range.start + 1..range.end),
            None => OldRanges::new(old, 0..0),
        };

        let shape = tree.get(&id).unwrap();

        // The header's `len` is patched once the shape's range is complete.
        self.cmds.push(DisplayListItem::Cull { id, len: 0, mask });

        if matches!(shape.shape_type, Type::Frame(_) | Type::Group(_)) {
            self.cmds.push(DisplayListItem::Open { id });
        }

        // Text paints its own shadows, and a masked group's ride on its
        // layer filter.
        let has_drop_shadows = !matches!(shape.shape_type, Type::Text(_))
            && !shape.is_masked_group()
            && shape.drop_shadows_visible().next().is_some();
        let has_frame_blur = shape.frame_clip_layer_blur().is_some();

        if has_drop_shadows && has_frame_blur {
            self.cmds.push(DisplayListItem::DropShadow { id });
        }
        if shape.visible_background_blur().is_some() {
            self.cmds.push(DisplayListItem::BackgroundBlur { id });
        }
        if has_drop_shadows && !has_frame_blur {
            self.cmds.push(DisplayListItem::DropShadow { id });
        }

        if shape.is_masked_group() {
            self.cmds.push(DisplayListItem::SaveLayer {
                alpha: 1.,
                blend: skia::BlendMode::SrcOver,
                filter: LayerFilter::MaskedGroup(id),
            });
        }

        if shape.needs_layer() {
            self.cmds.push(DisplayListItem::SaveLayer {
                alpha: shape.opacity,
                blend: shape.blend_mode().into(),
                filter: if has_frame_blur {
                    LayerFilter::FrameBlur(id)
                } else {
                    LayerFilter::None
                },
            });
        }

        self.cmds.push(DisplayListItem::Shape { id });

        if matches!(shape.shape_type, Type::Frame(_) | Type::Group(_)) {
            if shape.clip() {
                self.cmds.push(DisplayListItem::SaveClip(id));
            }
            for child in children_paint_order(tree, shape) {
                let old_range = old_children.take(child);
                self.visit(child, false, old_range);
            }
            if let Some(mask_id) = shape.mask_id() {
                self.cmds.push(DisplayListItem::SaveLayer {
                    alpha: 1.0,
                    blend: skia::BlendMode::DstIn,
                    filter: LayerFilter::None,
                });
                let old_range = old_children.take(mask_id);
                self.visit(mask_id, true, old_range);
                self.cmds.push(DisplayListItem::Restore);
            }

            if shape.clip() {
                self.cmds.push(DisplayListItem::Restore);
            }

            if shape.clip()
                || (matches!(shape.shape_type, Type::Frame(_)) && shape.has_inner_stroke())
            {
                self.cmds.push(DisplayListItem::Stroke { id });
            }
        }

        if shape.needs_layer() {
            self.cmds.push(DisplayListItem::Restore);
        }

        if shape.is_masked_group() {
            self.cmds.push(DisplayListItem::Restore);
        }

        if matches!(shape.shape_type, Type::Frame(_) | Type::Group(_)) {
            self.cmds.push(DisplayListItem::Close);
        }

        let len = (self.cmds.len() - header - 1) as u32;
        self.cmds[header] = DisplayListItem::Cull { id, len, mask };
    }
}

/// Whether this `render_shape_exit` pass closes the shape's focus scope. A
/// masked group keeps it open across the mask pass.
fn exit_closes_focus_scope(element: &Shape, visited_mask: bool) -> bool {
    visited_mask || !element.is_masked_group()
}

/// Whether this pass pops the nested fill/blur/shadow stacks, pushed once on
/// enter. The mask pass skips them.
fn exit_pops_nested_stacks(element: &Shape, visited_mask: bool) -> bool {
    !(visited_mask && element.is_masked_group())
}

/// Whether this pass draws strokes over the children: all of them for a
/// clipped frame, only the inner one otherwise.
fn exit_draws_strokes_over_children(element: &Shape, visited_mask: bool) -> bool {
    !visited_mask
        && (element.clip()
            || (matches!(element.shape_type, Type::Frame(_)) && element.has_inner_stroke()))
}

struct RenderStats {
    pub counts: HashMap<Uuid, i32>,
}

#[allow(dead_code)]
impl RenderStats {
    pub fn new() -> Self {
        Self {
            counts: HashMap::new(),
        }
    }

    fn count(&mut self, id: Uuid) -> i32 {
        let counter = self.counts.entry(id).or_insert(0);
        *counter += 1;
        *counter
    }

    fn clear(&mut self) {
        self.counts.clear();
    }

    #[allow(dead_code)]
    fn get(&self, id: &Uuid) -> Option<&i32> {
        self.counts.get(id)
    }

    fn print(&self) {
        let mut sum: i32 = 0;
        for (&id, &count) in self.counts.iter() {
            println!("{}: {}", id, count);
            sum += count;
        }
        println!("{}: {}", self.counts.len(), sum);
    }
}

pub(crate) struct RenderState {
    pub options: RenderOptions,
    stats: RenderStats,
    pub surfaces: Surfaces,
    pub viewbox: Viewbox,
    pub cached_viewbox: Viewbox,
    pub background_color: skia::Color,
    // Stack of nodes pending to be rendered.
    pending_nodes: Vec<NodeRenderState>,
    /// Kept from one render to the next: see `update_displaylist`.
    displaylist: Vec<DisplayListItem>,
    cur_displaylistitem: usize,
    /// The roots the display list was built for, in paint order.
    displaylist_roots: Vec<Uuid>,
    /// Shapes whose items may have changed since the display list was built.
    displaylist_dirty: HashSet<Uuid>,
    /// Whether every change since the display list was built is in
    /// `displaylist_dirty`. When false, the next build lists everything.
    displaylist_valid: bool,
    /// Goes up whenever a build changes the display list's items.
    displaylist_version: u64,
    /// Whether this render draws its tiles in `slices`.
    sliced: bool,
    /// How an interactive transform draws its tiles, and the images it keeps.
    slices: SliceCache,
    pub current_tile: Option<tiles::Tile>,
    pub render_area: Rect,
    // render_area expanded by surface margins — used for visibility checks so that
    // shapes in the margin zone are rendered (needed for background blur sampling).
    pub render_area_with_margins: Rect,
    pub tile_viewbox: tiles::TileViewbox,
    pub tiles: tiles::TileHashMap,
    pub pending_tiles: PendingTiles,
    // nested_fills maintains a stack of group  fills that apply to nested shapes
    // without their own fill definitions. This is necessary because in SVG, a group's `fill`
    // can affect its child elements if they don't specify one themselves. If the planned
    // migration to remove group-level fills is completed, this code should be removed.
    // Frames contained in groups must reset this nested_fills stack pushing a new empty vector.
    pub nested_fills: Vec<Vec<Fill>>,
    pub nested_blurs: Vec<Option<Blur>>, // FIXME: why is this an option?
    /// How far past the current tile shapes can paint into it, in document
    /// units: the walker culls against the tile grown by the last entry. Each
    /// walked frame or group adds its [`Shape::children_reach`]. In a tile
    /// with a background blur the bottom entry is how far its kernel samples
    /// the backdrop, capped at the surface margin.
    group_reach: Vec<f32>,
    pub show_grid: Option<Uuid>,
    pub focus_mode: FocusMode,
    /// Viewer-only whitelist for fixed-scroll layer passes.
    pub include_filter: Option<HashSet<Uuid>>,
    /// Frame id passed as `base_object` for viewer renders; always traversed.
    pub viewer_render_root: Option<Uuid>,
    pub touched_ids: HashSet<Uuid>,
    /// Pre-edit extrects for old∪new tile eviction (captured on first touch).
    touched_prev_extrects: HashMap<Uuid, Rect>,
    /// Temporary flag used for off-screen passes (drop-shadow masks, filter surfaces, etc.)
    /// where we must render shapes without inheriting ancestor layer blurs. Toggle it through
    /// `with_nested_blurs_suppressed` to ensure it's always restored.
    pub ignore_nested_blurs: bool,
    /// Preview render mode - when true, uses simplified rendering for progressive loading
    pub preview_mode: bool,
    pub export_context: Option<(Rect, f32)>,
    /// Cleared at the beginning of a render pass; set to true after we clear Cache the first
    /// time we are about to blit a tile into Cache for this pass.
    pub cache_cleared_this_render: bool,
    /// True if the current tile had shapes assigned to it when we
    /// started rendering it. Lets us distinguish a genuinely empty
    /// tile (skip composite, just clear) from a tile whose walker
    /// finished its work in a previous PAF and is now being resumed
    /// (must composite to present the work). Reset when current_tile
    /// changes.
    pub current_tile_had_shapes: bool,
    /// During interactive transforms we keep `Target` between rAFs. Seed the
    /// interactive backdrop exactly once per gesture (first rAF) so we don't
    /// repeatedly overwrite tiles that have already been updated.
    pub interactive_target_seeded: bool,
    /// When true, the next `start_render_loop` keeps the last presented `Target`
    /// pixels instead of clearing the canvas. Set after incremental shape updates
    /// (e.g. adding a rect) so the workspace stays visible while only affected
    /// tiles are re-rendered asynchronously.
    pub preserve_target_during_render: bool,
    /// Extrect of each moved shape at the previous interactive frame; reset per gesture.
    pub moving_extrects: HashMap<Uuid, Rect>,
    /// Whether we've already forced a GPU flush+submit before a tile-atlas
    /// snapshot this render. The first snapshot of a pass can otherwise capture
    /// a tile before its text glyph uploads complete (blank first/center tile).
    /// One explicit flush warms the submit path for the rest of the pass.
    pub tile_atlas_flushed: bool,
    /// DropShadows→Current touch once per tile when no shape composites a real
    /// shadow. A full skip made flush_and_submit very slow (Skia ops-task
    /// ordering); doing it per shape was wasted GPU work.
    pub drop_shadows_ops_warmed: bool,
    /// Filter-surface snapshots for drop shadows, reused across tiles.
    drop_shadow_filter_cache: shadows::DropShadowFilterCache,
    /// Visible tiles were already presented this pass; interest-ring fill may
    /// still be running. Final Full should not re-present.
    pub viewport_presented: bool,
}

impl RenderState {
    pub fn try_new(width: i32, height: i32) -> Result<RenderState> {
        // This needs to be done once per WebGL context.
        let sampling_options = get_resources().sampling_options;
        let max_dim = get_gpu_state().max_surface_size();
        let width = width.clamp(1, max_dim);
        let height = height.clamp(1, max_dim);

        let surfaces = Surfaces::try_new(
            (width, height),
            sampling_options,
            tiles::get_tile_dimensions(),
        )?;

        Self::assemble(width, height, surfaces)
    }

    fn assemble(width: i32, height: i32, surfaces: Surfaces) -> Result<RenderState> {
        let viewbox = Viewbox::new(width as f32, height as f32);
        let tiles = tiles::TileHashMap::new();
        let options = RenderOptions::default();

        Ok(Self {
            options,
            stats: RenderStats::new(),
            surfaces,
            viewbox,
            cached_viewbox: Viewbox::new(0., 0.),
            background_color: skia::Color::TRANSPARENT,
            pending_nodes: vec![],
            displaylist: vec![],
            cur_displaylistitem: 0,
            displaylist_roots: vec![],
            displaylist_dirty: HashSet::default(),
            displaylist_valid: false,
            displaylist_version: 0,
            sliced: false,
            slices: SliceCache::default(),
            current_tile: None,
            render_area: Rect::new_empty(),
            render_area_with_margins: Rect::new_empty(),
            tiles,
            tile_viewbox: tiles::TileViewbox::new_with_interest(
                &viewbox,
                options.dpr_viewport_interest_area_threshold,
            ),
            pending_tiles: PendingTiles::new(),
            nested_fills: vec![],
            nested_blurs: vec![],
            group_reach: vec![],
            show_grid: None,
            focus_mode: FocusMode::new(),
            include_filter: None,
            viewer_render_root: None,
            touched_ids: HashSet::default(),
            touched_prev_extrects: HashMap::default(),
            ignore_nested_blurs: false,
            preview_mode: false,
            export_context: None,
            cache_cleared_this_render: false,
            current_tile_had_shapes: false,
            interactive_target_seeded: false,
            preserve_target_during_render: false,
            moving_extrects: HashMap::default(),
            tile_atlas_flushed: false,
            drop_shadows_ops_warmed: false,
            drop_shadow_filter_cache: shadows::DropShadowFilterCache::new(),
            viewport_presented: false,
        })
    }

    /// Combines every visible layer blur currently active (ancestors + shape)
    /// into a single equivalent blur. Layer blur radii compound by adding their
    /// variances (σ² = radius²), so we:
    ///   1. Convert each blur radius into variance via `blur_variance`.
    ///   2. Sum all variances.
    ///   3. Convert the total variance back to a radius with `blur_from_variance`.
    ///
    /// This keeps blur math consistent everywhere we need to merge blur sources.
    fn combined_layer_blur(&self, shape_blur: Option<Blur>) -> Option<Blur> {
        let mut total = 0.;

        for nested_blur in self.nested_blurs.iter().flatten() {
            total += Self::blur_variance(Some(*nested_blur));
        }

        total += Self::blur_variance(shape_blur);

        Self::blur_from_variance(total)
    }

    /// Returns the variance (radius²) for a visible layer blur, or zero if the
    /// blur is hidden/absent. Working in variance space lets us add multiple
    /// blur radii correctly.
    fn blur_variance(blur: Option<Blur>) -> f32 {
        match blur {
            Some(blur) if !blur.hidden && blur.blur_type == BlurType::LayerBlur => {
                blur.value.powi(2)
            }
            _ => 0.,
        }
    }

    /// Builds a blur from an accumulated variance value. If no variance was
    /// contributed, we return `None`; otherwise the equivalent single radius is
    /// `sqrt(total)`.
    fn blur_from_variance(total: f32) -> Option<Blur> {
        (total > 0.).then(|| Blur::new(BlurType::LayerBlur, false, total.sqrt()))
    }

    /// Convenience helper to merge two optional layer blurs using the same
    /// variance math as `combined_layer_blur`.
    fn combine_blur_values(base: Option<Blur>, extra: Option<Blur>) -> Option<Blur> {
        let total = Self::blur_variance(base) + Self::blur_variance(extra);
        Self::blur_from_variance(total)
    }

    fn frame_clip_layer_blur(shape: &Shape) -> Option<Blur> {
        shape.frame_clip_layer_blur()
    }

    /// Fill ∪ stroke-outset silhouette for background blur (GPU, vector, SVG).
    /// Dash/dot strokes are treated as solid so gaps still get a blurred backdrop.
    pub(crate) fn background_blur_clip_path(shape: &Shape, stroke_outset: f32) -> skia::Path {
        let base = match &shape.shape_type {
            Type::Rect(data) if data.corners.is_some() => {
                let rrect = RRect::new_rect_radii(shape.selrect, data.corners.as_ref().unwrap());
                skia::Path::rrect(rrect, None)
            }
            Type::Frame(data) if data.corners.is_some() => {
                let rrect = RRect::new_rect_radii(shape.selrect, data.corners.as_ref().unwrap());
                skia::Path::rrect(rrect, None)
            }
            Type::Rect(_) | Type::Frame(_) => skia::Path::rect(shape.selrect, None),
            Type::Circle => skia::Path::oval(shape.selrect, None),
            _ => shape
                .get_skia_path()
                .unwrap_or_else(|| skia::Path::rect(shape.selrect, None)),
        };

        Self::union_stroke_outset(base, stroke_outset)
    }

    /// Fill ∪ outer stroke outline in shape-local space: the area a drop
    /// shadow must not show under (vector, SVG).
    pub(crate) fn drop_shadow_clear_path(shape: &Shape) -> skia::Path {
        let stroke_outset = Stroke::max_bounds_width(shape.visible_strokes(), shape.is_open());
        Self::background_blur_clip_path(shape, stroke_outset)
    }

    /// Unions a centered stroke of width `2 * stroke_outset` into `base`.
    /// The inward half disappears in the union, leaving `stroke_outset` beyond
    /// the fill outline.
    pub(crate) fn union_stroke_outset(base: skia::Path, stroke_outset: f32) -> skia::Path {
        if stroke_outset <= 0.0 {
            return base;
        }
        let mut paint = skia::Paint::default();
        paint.set_style(skia::PaintStyle::Stroke);
        paint.set_stroke_width(stroke_outset * 2.0);

        let mut outline = skia::PathBuilder::new();
        if skia::path_utils::fill_path_with_paint(&base, &paint, &mut outline, None, None) {
            let outline = outline.detach();
            if let Some(united) = base.op(&outline, skia::PathOp::Union) {
                return united;
            }
        }
        base
    }

    /// Renders background blur effect directly to the given target surface.
    /// Must be called BEFORE any save_layer for the shape's own opacity/blend,
    /// so that the backdrop blur is independent of the shape's visual properties.
    fn render_background_blur(
        &mut self,
        shape: &Shape,
        clip_bounds: Option<&ClipStack>,
        target_surface: SurfaceId,
    ) {
        if matches!(shape.shape_type, Type::SVGRaw(_)) {
            return;
        }
        let blur = match shape.visible_background_blur() {
            Some(blur) => blur,
            None => return,
        };

        let scale = self.get_scale();
        // During export there's no tiling, so skip the margin cap.
        let margin = self
            .export_context
            .is_none()
            .then(|| self.surfaces.margins().width as f32);
        let sigma = Self::background_blur_sigma(blur, scale, margin);

        let blur_filter =
            match skia::image_filters::blur((sigma, sigma), skia::TileMode::Clamp, None, None) {
                Some(filter) => filter,
                None => return,
            };

        let translation = self
            .surfaces
            .get_render_context_translation(self.render_area, scale);

        let center = shape.center();
        let mut matrix = shape.transform;
        matrix.post_translate(center);
        matrix.pre_translate(-center);

        self.surfaces.canvas(target_surface).save();

        if let Some(clips) = clip_bounds {
            let antialias = shape.should_use_antialias(scale, self.options.antialias_threshold);
            self.clip_target_surface_to_stack(clips, target_surface, scale, antialias);
        }

        let canvas = self.surfaces.canvas(target_surface);

        // Current/Export have no render context transform (identity canvas).
        // Apply scale + translate + shape transform so the clip maps
        // from shape-local coords to device pixels correctly.
        canvas.scale((scale, scale));
        canvas.translate(translation);
        canvas.concat(&matrix);

        if matches!(shape.shape_type, Type::Text(_)) {
            // Outset the clip by the max outward stroke reach so the mask
            // (which includes stroke coverage) isn't cut off at the shape rect.
            let mut clip_rect = shape.selrect;
            let stroke_outset = Stroke::max_bounds_width(shape.visible_strokes(), false);
            if stroke_outset > 0.0 {
                clip_rect.outset((stroke_outset, stroke_outset));
            }
            canvas.clip_rect(clip_rect, skia::ClipOp::Intersect, true);
            // Blur in device space
            canvas.reset_matrix();

            // Save the layer rect to the shape's selection rect
            // so the blur is only applied inside the glyphs.
            let layer_rec = skia::canvas::SaveLayerRec::default()
                .backdrop(&blur_filter)
                .backdrop_tile_mode(skia::TileMode::Clamp);

            canvas.save_layer(&layer_rec);

            // Reset
            canvas.scale((scale, scale));
            canvas.translate(translation);
            canvas.concat(&matrix);

            // Keep the blurred backdrop only where the glyphs are
            let mut mask_paint = skia::Paint::default();
            mask_paint.set_blend_mode(skia::BlendMode::DstIn);
            let mask_layer_rec = skia::canvas::SaveLayerRec::default().paint(&mask_paint);
            canvas.save_layer(&mask_layer_rec);

            text::paint_text_mask(canvas, shape);

            // Restore the mask layer, then the blur layer,
            // then the shape transform
            canvas.restore();
            canvas.restore();
            canvas.restore();
            return;
        }

        // Clip to shape's path based on shape type. When the shape has
        // strokes that extend beyond the fill geometry (center/outer), the
        // clip is expanded with the stroke coverage so the backdrop is also
        // blurred under the stroke (visible when the stroke is translucent).
        let stroke_outset = Stroke::max_bounds_width(shape.visible_strokes(), shape.is_open());
        if stroke_outset > 0.0 {
            let clip_path = Self::background_blur_clip_path(shape, stroke_outset);
            canvas.clip_path(&clip_path, skia::ClipOp::Intersect, true);
        } else {
            match &shape.shape_type {
                Type::Rect(data) if data.corners.is_some() => {
                    let rrect =
                        RRect::new_rect_radii(shape.selrect, data.corners.as_ref().unwrap());
                    canvas.clip_rrect(rrect, skia::ClipOp::Intersect, true);
                }
                Type::Frame(data) if data.corners.is_some() => {
                    let rrect =
                        RRect::new_rect_radii(shape.selrect, data.corners.as_ref().unwrap());
                    canvas.clip_rrect(rrect, skia::ClipOp::Intersect, true);
                }
                Type::Rect(_) | Type::Frame(_) => {
                    canvas.clip_rect(shape.selrect, skia::ClipOp::Intersect, true);
                }
                Type::Circle => {
                    let mut pb = skia::PathBuilder::new();
                    pb.add_oval(shape.selrect, None, None);
                    canvas.clip_path(&pb.detach(), skia::ClipOp::Intersect, true);
                }
                _ => {
                    if let Some(path) = shape.get_skia_path() {
                        canvas.clip_path(&path, skia::ClipOp::Intersect, true);
                    } else {
                        canvas.clip_rect(shape.selrect, skia::ClipOp::Intersect, true);
                    }
                }
            }
        }

        // Reset matrix so the blur is applied in device space (sigma is already
        // scaled by the zoom). Clips survive reset_matrix (stored in device coords).
        canvas.reset_matrix();

        // Apply the blur as a backdrop filter on a save_layer. A backdrop filter
        // samples the *current device* contents (respecting the active clip),
        // which includes whatever has been drawn so far — including any in-flight
        // ancestor save_layer, such as a parent frame with opacity < 100% or a
        // non-default blend mode. This way the background blur reflects the actual
        // pixels behind the shape regardless of the layer stack. Src blend makes
        // the layer replace the clipped region with the blurred backdrop instead
        // of compositing over it (which would double-render the backdrop).
        let mut paint = skia::Paint::default();
        paint.set_blend_mode(skia::BlendMode::Src);
        let layer_rec = skia::canvas::SaveLayerRec::default()
            .backdrop(&blur_filter)
            .backdrop_tile_mode(skia::TileMode::Clamp)
            .paint(&paint);
        canvas.save_layer(&layer_rec);

        // Two restores are required, balancing two separate pushes:
        // 1. this restore pops the save_layer above; it is the step that composites
        //    the blurred-backdrop layer back onto the canvas (with the Src paint),
        //    so it is what actually produces the blurred output.
        // 2. the final restore pops the canvas.save() above, removing the shape clip
        //    and the scale/translate/transform so they don't leak into later drawing.
        canvas.restore();
        canvas.restore();
    }

    /// Runs `f` with `ignore_nested_blurs` temporarily forced to `true`.
    /// Certain off-screen passes (e.g. shadow masks) must render shapes without
    /// inheriting ancestor blur. This helper guarantees the flag is restored.
    fn with_nested_blurs_suppressed<F, R>(&mut self, f: F) -> Result<R>
    where
        F: FnOnce(&mut RenderState) -> Result<R>,
    {
        let previous = self.ignore_nested_blurs;
        self.ignore_nested_blurs = true;
        let result = f(self)?;
        self.ignore_nested_blurs = previous;
        Ok(result)
    }

    pub fn set_debug_flags(&mut self, debug: u32) {
        self.options.flags = debug;
    }

    pub fn set_dpr(&mut self, dpr: f32) -> Result<()> {
        // Only when this function returns true (it means the value
        // was properly changed) the rest of the functions is called.
        // Surface/viewbox pixel size is updated by `resize` after the
        // canvas backing store is set, so we do not resize here with a
        // stale CSS size (that desyncs Skia vs the GL framebuffer).
        if self.options.set_dpr(dpr) {
            self.viewbox.set_dpr(dpr);
            self.tile_viewbox
                .set_interest(self.options.dpr_viewport_interest_area_threshold);
            get_resources().fonts.set_scale_debug_font(dpr);
            self.surfaces.set_dpr(dpr);
        }
        Ok(())
    }

    pub fn ensure_tile_atlas_layout(&mut self) {
        self.surfaces
            .ensure_tile_atlas_layout(self.tile_viewbox.interest_rect.len().max(1) as usize);
    }

    pub fn set_background_color(&mut self, color: skia::Color) {
        if self.background_color == color {
            return;
        }
        self.background_color = color;
        // Tiles bake the background in; old atlas pixels would show on pan/zoom.
        self.surfaces.atlas.clear();
        self.clear_slices();
    }

    pub fn set_preview_mode(&mut self, enabled: bool) {
        self.preview_mode = enabled;
    }

    pub fn resize(&mut self, width: i32, height: i32) -> Result<()> {
        let gpu_state = get_gpu_state();
        let max_dim = gpu_state.max_surface_size();
        let css_w = (width as f32).max(1.0);
        let css_h = (height as f32).max(1.0);
        let dpr = view::clamp_dpr_for_surface(css_w, css_h, self.options.dpr, max_dim);
        let mut dpr_width = ((css_w * dpr).floor() as i32).clamp(1, max_dim);
        let mut dpr_height = ((css_h * dpr).floor() as i32).clamp(1, max_dim);
        // Prefer the real GL drawing buffer: wrap_backend_render_target
        // binds the default framebuffer, whose origin is bottom-left.
        if let Some((fb_w, fb_h)) = gpu_state.drawing_buffer_size() {
            dpr_width = fb_w.clamp(1, max_dim);
            dpr_height = fb_h.clamp(1, max_dim);
        }
        let effective_dpr = (dpr_width as f32 / css_w).min(dpr_height as f32 / css_h);
        if (effective_dpr - self.options.dpr).abs() > f32::EPSILON {
            self.set_dpr(effective_dpr)?;
        }
        self.surfaces.resize(dpr_width, dpr_height)?;
        self.viewbox.set_wh(css_w, css_h);
        self.tile_viewbox.update(&self.viewbox);
        self.ensure_tile_atlas_layout();

        Ok(())
    }

    pub fn flush_and_submit(&mut self) {
        self.surfaces.flush_and_submit(SurfaceId::Target);
    }

    /// Copy the clean (no UI overlay) Backbuffer to Target, draw UI/debug overlays
    /// on top of Target, then present. Backbuffer is left clean so it can be reused
    /// as-is across interactive-transform frames without stale overlay pixels.
    pub fn present_frame(&mut self, tree: ShapesPoolRef) {
        self.compose_frame(tree);
        self.surfaces.flush_and_submit(SurfaceId::Target);
    }

    /// Compose the frame on Target — the already-rendered Backbuffer plus the
    /// UI/debug overlays — *without* submitting it, so a caller can draw extra
    /// overlays into the same frame and present them atomically.
    ///
    /// Unlike `render_from_cache`, this reuses the Backbuffer as-is instead of
    /// rebuilding it from the document atlas, so the result is pixel-identical
    /// to the last full render at any zoom level.
    pub fn compose_frame(&mut self, tree: ShapesPoolRef) {
        // Viewer masked passes render a partial scene onto a transparent backbuffer.
        // SrcOver would keep pass-1 pixels wherever the backbuffer stays transparent.
        if self.viewer_masked_pass() {
            self.surfaces.clear_target(skia::Color::TRANSPARENT);
            self.surfaces.copy_backbuffer_to_target_replace();
        } else {
            self.surfaces
                .copy_backbuffer_to_target(self.background_color);
        }

        if self.options.is_debug_visible() {
            debug::render(self);
        }
        if !self.preview_mode {
            self.render_text_editor_overlay(tree);
            ui::render(self, tree);
        }
        debug::render_wasm_label(self);
    }

    /// Drawn on Target before the UI surface is composited, so rulers and guides
    /// stay above the selection band
    fn render_text_editor_overlay(&mut self, tree: ShapesPoolRef) {
        let editor_state = get_text_editor_state();
        let Some(shape_id) = editor_state.active_shape_id else {
            return;
        };
        let Some(shape) = tree.get(&shape_id) else {
            return;
        };

        let viewbox = self.viewbox;
        let options = self.options;
        text_editor::render_overlay(
            self.surfaces.canvas(SurfaceId::Target),
            &viewbox,
            &options,
            editor_state,
            shape,
        );
    }

    /// Renders only the canvas background and UI surface (rulers/frame), without
    /// rebuilding or drawing any shape tiles. Used to show the viewport frame
    /// immediately before shape tiles are built (e.g., right after a DPR change).
    pub fn render_ui_only(&mut self, tree: ShapesPoolRef) {
        self.surfaces
            .canvas(SurfaceId::Target)
            .clear(self.background_color);
        ui::render(self, tree);
        self.flush_and_submit();
    }

    /// Blurs the Backbuffer into Target and draws the rulers sharp on top, for
    /// capturing an already-blurred page-transition snapshot. `blur_radius` is in
    /// CSS pixels, scaled by DPR to match the device-resolution capture.
    pub fn render_blurred_snapshot(&mut self, tree: ShapesPoolRef, blur_radius: f32) {
        let sigma = (blur_radius * self.options.dpr).max(0.0);
        self.surfaces
            .canvas(SurfaceId::Target)
            .clear(self.background_color);

        let mut paint = skia::Paint::default();
        if let Some(filter) = skia::image_filters::blur((sigma, sigma), None, None, None) {
            paint.set_image_filter(filter);
        }
        self.surfaces
            .draw_into(SurfaceId::Backbuffer, SurfaceId::Target, Some(&paint));
        ui::render(self, tree);
        self.surfaces.flush_and_submit(SurfaceId::Target);
    }

    pub fn reset_canvas(&mut self) {
        self.surfaces.reset(self.background_color);
        self.surfaces.clear_backbuffer(self.background_color);
        self.surfaces.clear_target(self.background_color);
    }

    /// Drop cached tile textures before a one-shot `render_sync_shape` render.
    pub fn prepare_sync_shape_render(&mut self) {
        self.surfaces.clear_tile_atlas();
        self.surfaces.invalidate_tile_cache();

        if self.viewer_masked_pass() {
            self.surfaces.clear_backbuffer(skia::Color::TRANSPARENT);
        }
    }

    /// NOTE:
    /// This is currently not being used, but it's set there for testing purposes on
    /// upcoming tasks
    pub fn render_loading_overlay(&mut self) {
        let canvas = self.surfaces.canvas(SurfaceId::Backbuffer);
        let skia::ISize { width, height } = canvas.base_layer_size();

        canvas.save();

        // Full-screen background rect
        let rect = skia::Rect::from_wh(width as f32, height as f32);
        let mut bg_paint = skia::Paint::default();
        bg_paint.set_color(self.background_color);
        bg_paint.set_style(skia::PaintStyle::Fill);
        canvas.draw_rect(rect, &bg_paint);

        // Centered "Loading…" text
        let mut text_paint = skia::Paint::default();
        text_paint.set_color(skia::Color::GRAY);
        text_paint.set_anti_alias(true);

        let font = get_resources().fonts.debug_font();
        // FIXME
        let text = "Loading…";
        let (text_width, _) = font.measure_str(text, None);
        let metrics = font.metrics();
        let text_height = metrics.1.cap_height;
        let x = (width as f32 - text_width) / 2.0;
        let y = (height as f32 + text_height) / 2.0;
        canvas.draw_str(text, skia::Point::new(x, y), font, &text_paint);

        canvas.restore();
        self.flush_and_submit();
    }

    pub fn apply_render_to_final_canvas(&mut self) -> Result<()> {
        // During interactive transforms we render tiles directly into Target; updating the cache
        // (snapshot -> atlas blit -> tiles.add) can force GPU stalls. Defer cache rebuild until
        // the interaction ends.
        if self.options.is_interactive_transform() {
            let tile_rect = self.get_current_aligned_tile_bounds()?;
            self.surfaces.draw_current_tile_into_backbuffer(
                &tile_rect,
                self.background_color,
                surfaces::DrawOnCache::No,
            );
            return Ok(());
        }

        // Viewer masked passes render a partial scene. Reusing the tile texture cache would
        // SrcOver-blend onto textures from the previous pass and leak pixels into the blob.
        if self.viewer_masked_pass() {
            // Use viewbox-aligned bounds (not grid-snapped) to match interactive-transform
            // compositing and avoid a visible offset vs the DOM canvas.
            let tile_rect = self.get_current_tile_bounds()?;
            self.surfaces.draw_current_tile_into_backbuffer(
                &tile_rect,
                self.background_color,
                surfaces::DrawOnCache::No,
            );
            return Ok(());
        }

        // Decide *now* (at the first real cache blit) whether we need to clear Cache.
        // This avoids clearing Cache on renders that don't actually paint tiles (e.g. hover/UI),
        // while still preventing stale pixels from surviving across full-quality renders.
        if !self.cache_cleared_this_render {
            if self.options.is_debug_visible() {
                self.surfaces.clear_cache(self.background_color);
            }
            self.cache_cleared_this_render = true;
        }
        let tile_rect = self.get_current_aligned_tile_bounds()?;

        let current_tile = *self
            .current_tile
            .as_ref()
            .ok_or(Error::CriticalError("Current tile not found".to_string()))?;

        if self.tile_atlas_flushed {
            crate::get_gpu_state().context.flush_and_submit();
        }

        self.surfaces.draw_current_tile_into_tile_atlas(
            &self.tile_viewbox,
            &current_tile,
            &tile_rect,
            !self.options.is_debug_visible(),
            self.render_area,
            self.get_scale(),
            self.viewbox.area,
        );

        Ok(())
    }

    /// This function draws the "surface stack" into the specified "target" surface.
    pub fn draw_shape_surface_stack_into(&mut self, shape: Option<&Shape>, target: SurfaceId) {
        performance::begin_measure!("apply_drawing_to_render_canvas");

        let paint = skia::Paint::default();

        // Only draw surfaces that have content (dirty flag optimization)
        if self.surfaces.is_dirty(SurfaceId::TextDropShadows) {
            self.surfaces
                .draw_into(SurfaceId::TextDropShadows, target, Some(&paint));
        }

        if self.surfaces.is_dirty(SurfaceId::Fills) {
            self.surfaces
                .draw_into(SurfaceId::Fills, target, Some(&paint));
        }

        let mut render_overlay_below_strokes = false;
        if let Some(shape) = shape {
            render_overlay_below_strokes = shape.has_fills();
        }

        if render_overlay_below_strokes && self.surfaces.is_dirty(SurfaceId::InnerShadows) {
            self.surfaces
                .draw_into(SurfaceId::InnerShadows, target, Some(&paint));
        }

        if self.surfaces.is_dirty(SurfaceId::Strokes) {
            self.surfaces
                .draw_into(SurfaceId::Strokes, target, Some(&paint));
        }

        if !render_overlay_below_strokes && self.surfaces.is_dirty(SurfaceId::InnerShadows) {
            self.surfaces
                .draw_into(SurfaceId::InnerShadows, target, Some(&paint));
        }

        // Build mask of dirty surfaces that need clearing
        let mut dirty_surfaces_to_clear = 0u32;
        if self.surfaces.is_dirty(SurfaceId::Strokes) {
            dirty_surfaces_to_clear |= SurfaceId::Strokes as u32;
        }
        if self.surfaces.is_dirty(SurfaceId::Fills) {
            dirty_surfaces_to_clear |= SurfaceId::Fills as u32;
        }
        if self.surfaces.is_dirty(SurfaceId::InnerShadows) {
            dirty_surfaces_to_clear |= SurfaceId::InnerShadows as u32;
        }
        if self.surfaces.is_dirty(SurfaceId::TextDropShadows) {
            dirty_surfaces_to_clear |= SurfaceId::TextDropShadows as u32;
        }

        if dirty_surfaces_to_clear != 0 {
            self.surfaces.apply_mut(dirty_surfaces_to_clear, |s| {
                s.canvas().clear(skia::Color::TRANSPARENT);
            });
            // Clear dirty flags for surfaces we just cleared
            self.surfaces.clear_dirty(dirty_surfaces_to_clear);
        }
    }

    pub fn clear_focus_mode(&mut self) {
        self.focus_mode.clear();
    }

    pub fn set_focus_mode(&mut self, shapes: Vec<Uuid>) {
        self.focus_mode.set_shapes(shapes);
    }

    pub fn clear_include_filter(&mut self) {
        self.include_filter = None;
    }

    pub fn set_include_filter(&mut self, shapes: Vec<Uuid>) {
        self.include_filter = Some(shapes.into_iter().collect());
    }

    fn viewer_masked_pass(&self) -> bool {
        self.include_filter.is_some()
    }

    /// True when the shape or any descendant is whitelisted.
    pub fn shape_visible_in_include_filter(&self, shape_id: &Uuid, tree: ShapesPoolRef) -> bool {
        let Some(ref include) = self.include_filter else {
            return true;
        };
        if include.contains(shape_id) {
            return true;
        }
        let Some(shape) = tree.get(shape_id) else {
            return false;
        };
        shape
            .children_ids_iter(false)
            .any(|child_id| self.shape_visible_in_include_filter(child_id, tree))
    }

    /// When an include whitelist is active, only those ids are painted.
    fn shape_should_paint_for_viewer_layer(&self, shape_id: &Uuid) -> bool {
        match &self.include_filter {
            Some(include) => include.contains(shape_id),
            None => true,
        }
    }

    /// Viewer layer mask: traverse whitelisted subtrees; paint only listed ids.
    pub fn shape_visible_for_viewer_layer(&self, shape_id: &Uuid, tree: ShapesPoolRef) -> bool {
        if self.viewer_render_root.as_ref() == Some(shape_id) {
            return true;
        }
        self.shape_visible_in_include_filter(shape_id, tree)
    }

    /// Apply frame clip stack in document space on the given surface bitmask.
    /// Caller must already have those surfaces in doc transform (Fills-style
    /// scale + tile translation, or Current after the same). Hard (non-AA)
    /// clips avoid alpha seams on semi-transparent overflow.
    fn apply_clip_stack_to_surfaces(
        &mut self,
        clips: &ClipStack,
        surface_ids: u32,
        scale: f32,
        debug_fill_surface: Option<SurfaceId>,
    ) {
        for (mut bounds, corners, transform) in clips.iter() {
            self.surfaces.apply_mut(surface_ids, |s| {
                s.canvas().concat(transform);
            });

            // Outset clip by ~0.5 to include edge pixels that
            // aliased clip misclassifies as outside (causing artifacts).
            let outset = 0.5 / scale;
            bounds.outset((outset, outset));

            // Hard clip edge (antialias = false) to avoid alpha seam when clipping
            // semi-transparent content larger than the frame.
            if let Some(corners) = corners {
                let rrect = RRect::new_rect_radii(bounds, corners);
                self.surfaces.apply_mut(surface_ids, |s| {
                    s.canvas().clip_rrect(rrect, skia::ClipOp::Intersect, false);
                });
            } else {
                self.surfaces.apply_mut(surface_ids, |s| {
                    s.canvas().clip_rect(bounds, skia::ClipOp::Intersect, false);
                });
            }

            // This renders a red line around clipped
            // shapes (frames).
            if self.options.is_debug_visible() {
                if let Some(fills_surface_id) = debug_fill_surface {
                    let mut paint = skia::Paint::default();
                    paint.set_style(skia::PaintStyle::Stroke);
                    paint.set_color(skia::Color::from_argb(255, 255, 0, 0));
                    paint.set_stroke_width(4.);
                    self.surfaces
                        .canvas(fills_surface_id)
                        .draw_rect(bounds, &paint);
                }
            }

            // Uncomment to debug the render_position_data
            // if let Type::Text(text_content) = &shape.shape_type {
            //     text::render_position_data(self, fills_surface_id, &shape, text_content);
            // }

            self.surfaces.apply_mut(surface_ids, |s| {
                s.canvas()
                    .concat(&transform.invert().unwrap_or(Matrix::default()));
            });
        }
    }

    #[allow(clippy::too_many_arguments)]
    pub fn render_shape(
        &mut self,
        shape: &Shape,
        clip_bounds: Option<ClipStack>,
        fills_surface_id: SurfaceId,
        strokes_surface_id: SurfaceId,
        innershadows_surface_id: SurfaceId,
        text_drop_shadows_surface_id: SurfaceId,
        apply_to_current_surface: bool,
        offset: Option<(f32, f32)>,
        parent_shadows: Option<Vec<skia_safe::Paint>>,
        outset: Option<f32>,
        target_surface: SurfaceId,
        text_layout_cache_rotation_only: bool,
    ) -> Result<()> {
        #[cfg(feature = "stats")]
        self.stats.count(shape.id);

        let surface_ids = fills_surface_id as u32
            | strokes_surface_id as u32
            | innershadows_surface_id as u32
            | text_drop_shadows_surface_id as u32;

        let skip_drop_shadows = self.should_skip_drop_shadows();
        // Skip anti-aliasing entirely during fast_mode (interactive
        // gestures + pan/zoom). AA edge sampling is per-pixel and adds
        // up across many shapes; reverts to full quality on commit.
        let antialias =
            shape.should_use_antialias(self.get_scale(), self.options.antialias_threshold);

        let has_nested_fills = self
            .nested_fills
            .last()
            .is_some_and(|fills| !fills.is_empty());
        let has_inherited_blur = !self.ignore_nested_blurs
            && self.nested_blurs.iter().flatten().any(|blur| {
                !blur.hidden && blur.blur_type == BlurType::LayerBlur && blur.value > 0.0
            });

        // Empty non-masked groups paint nothing here (children are separate walker
        // nodes). Skip the layered Fills/Strokes path entirely.
        if matches!(shape.shape_type, Type::Group(g) if !g.masked)
            && shape.fills.is_empty()
            && !shape.has_visible_strokes()
            && shape.shadows.is_empty()
            && shape.blur.is_none()
            && shape.background_blur.is_none()
            && !has_inherited_blur
            && parent_shadows.is_none()
        {
            return Ok(());
        }

        // Only perceptible shadows need the layered Fills/Strokes path. Use the
        // same footprint LOD as when painting drop and inner shadows.
        let scale = self.get_scale();
        let shadows_need_layered = !skip_drop_shadows
            && (shape
                .drop_shadows_visible()
                .any(|s| s.is_perceptible_at_scale_for(scale, shape.is_recursive()))
                || shape
                    .inner_shadows_visible()
                    .any(|s| s.is_perceptible_at_scale_for(scale, shape.is_recursive())));

        // Clip is allowed: we apply the same stack on Current after scale+translate.
        // Opacity < 1 with SrcOver is OK: render_shape_enter already opened a
        // save_layer on Current; painting fills/strokes into that layer matches
        // the layered path without Fills/Strokes blits.
        // Non-SrcOver blend, frame clip blur, and masked groups stay layered.
        // Stroke-only (fills_none) can go direct: empty fills are a no-op and
        // strokes paint into Current. Large files need mid-walk GPU drains so
        // release builds do not backlog a huge ops buffer in one Partial.
        //
        // Plain text (no strokes / effects) also paints into Current: span styles
        // live in Skia Paragraph TextStyles, so multi-style text is fine.
        // Text skips the nested_fills guard because fills are on spans, not
        // shape.fills. Strokes stay layered (masking needs save_layers).
        let is_direct_geometry = matches!(
            shape.shape_type,
            Type::Rect(_) | Type::Circle | Type::Path(_) | Type::Bool(_) | Type::Frame(_)
        ) && !(shape.fills.is_empty() && has_nested_fills);
        let is_direct_text =
            matches!(shape.shape_type, Type::Text(_)) && !shape.has_visible_strokes();
        let can_render_directly = apply_to_current_surface
            && offset.is_none()
            && parent_shadows.is_none()
            && shape.blend_mode().0 == skia::BlendMode::SrcOver
            && !shape.has_frame_clip_layer_blur()
            && !matches!(shape.shape_type, Type::Group(g) if g.masked)
            && shape.blur.is_none()
            && shape.background_blur.is_none()
            && !has_inherited_blur
            && !shadows_need_layered
            && (is_direct_geometry || is_direct_text)
            && target_surface != SurfaceId::Export;

        if can_render_directly {
            let translation = self
                .surfaces
                .get_render_context_translation(self.render_area, scale);

            self.surfaces.apply_mut(target_surface as u32, |s| {
                let canvas = s.canvas();
                canvas.save();
                canvas.scale((scale, scale));
                canvas.translate(translation);
            });

            if let Some(clips) = clip_bounds.as_ref() {
                self.apply_clip_stack_to_surfaces(clips, target_surface as u32, scale, None);
            }

            if !shape.transform.is_identity() {
                let center = shape.center();
                let mut matrix = shape.transform;
                matrix.post_translate(center);
                matrix.pre_translate(-center);
                self.surfaces.apply_mut(target_surface as u32, |s| {
                    s.canvas().concat(&matrix);
                });
            }

            if let Type::Text(stored_text_content) = &shape.shape_type {
                // Glyph uploads need a GPU sync before the tile snapshot. The
                // letter stand-in does not upload glyphs, so it must not.
                let overview = text::paint_overview_block(self, shape, target_surface);
                if !overview {
                    self.tile_atlas_flushed = true;
                }

                if !overview
                    && !text::try_paint_from_layout_cache(
                        Some(self),
                        None,
                        shape,
                        Some(target_surface),
                        text_layout_cache_rotation_only,
                    )?
                {
                    let rebound_text_content =
                        stored_text_content.paint_content_for_selrect(shape.selrect());
                    let text_content = rebound_text_content.as_ref();
                    let mut paragraph_builders =
                        text_content.paragraph_builder_group_from_text(None);
                    text::render(
                        Some(self),
                        None,
                        shape,
                        &mut paragraph_builders,
                        Some(target_surface),
                        None,
                        None,
                        None,
                        None,
                    )?;
                }
            } else {
                fills::render(self, shape, &shape.fills, antialias, target_surface, None)?;

                // Clipped frames draw strokes in render_shape_exit over children.
                let skip_strokes = matches!(shape.shape_type, Type::Frame(_)) && shape.clip_content;
                if !skip_strokes {
                    // Pass strokes in natural order; stroke merging handles top-most ordering internally.
                    let visible_strokes: Vec<&Stroke> = shape.visible_strokes().collect();
                    strokes::render(
                        self,
                        shape,
                        &visible_strokes,
                        Some(target_surface),
                        antialias,
                        outset,
                    )?;
                }
            }

            self.surfaces.apply_mut(target_surface as u32, |s| {
                s.canvas().restore();
            });

            if self.options.is_debug_visible() {
                let shape_selrect_bounds = self.get_shape_selrect_bounds(shape);
                debug::render_debug_shape(self, Some(shape_selrect_bounds), None);
            }

            return Ok(());
        }

        // Only save canvas state if we have clipping or transforms
        // For simple shapes without clipping, skip expensive save/restore
        let needs_save =
            clip_bounds.is_some() || offset.is_some() || !shape.transform.is_identity();

        if needs_save {
            self.surfaces.apply_mut(surface_ids, |s| {
                s.canvas().save();
            });
        }

        // set clipping
        if let Some(clips) = clip_bounds.as_ref() {
            let scale = self.get_scale();
            self.apply_clip_stack_to_surfaces(clips, surface_ids, scale, Some(fills_surface_id));
        }

        // We don't want to change the value in the global state
        let mut shape: Cow<Shape> = Cow::Borrowed(shape);

        // Background blur is stored separately (shape.background_blur) and is
        // rendered before the save_layer in render_background_blur(), so here
        // shape.blur only ever holds a layer blur.

        let frame_has_blur = Self::frame_clip_layer_blur(&shape).is_some();
        let shape_has_blur = shape.blur.is_some();

        if self.ignore_nested_blurs {
            if frame_has_blur && shape_has_blur {
                shape.to_mut().set_blur(None);
            }
        } else if !frame_has_blur {
            if let Some(blur) = self.combined_layer_blur(shape.blur) {
                shape.to_mut().set_blur(Some(blur));
            }
        } else if shape_has_blur {
            shape.to_mut().set_blur(None);
        }

        // For non-text, non-SVG shapes in the normal rendering path, apply blur
        // via a single save_layer on each render surface
        // Clip correctness is preserved
        let blur_sigma_for_layers: Option<f32> = if apply_to_current_surface
            && fills_surface_id == SurfaceId::Fills
            && !matches!(shape.shape_type, Type::Text(_))
            && !matches!(shape.shape_type, Type::SVGRaw(_))
        {
            if let Some(blur) = shape.blur.filter(|b| !b.hidden) {
                shape.to_mut().set_blur(None);
                Some(blur.sigma())
            } else {
                None
            }
        } else {
            None
        };

        let center = shape.center();
        let mut matrix = shape.transform;
        matrix.post_translate(center);
        matrix.pre_translate(-center);

        // Apply the additional transformation matrix if exists
        if let Some(offset) = offset {
            matrix.pre_translate(offset);
        }

        match &shape.shape_type {
            Type::SVGRaw(sr) => {
                if let Some(svg_transform) = shape.svg_transform() {
                    matrix.pre_concat(&svg_transform);
                }

                self.surfaces
                    .canvas_and_mark_dirty(fills_surface_id)
                    .concat(&matrix);

                if let Some(svg) = shape.svg.as_ref() {
                    svg.render(self.surfaces.canvas_and_mark_dirty(fills_surface_id));
                } else {
                    let font_manager =
                        skia::FontMgr::from(get_resources().fonts.font_provider().clone());
                    let dom_result = skia::svg::Dom::from_str(&sr.content, font_manager);
                    match dom_result {
                        Ok(dom) => {
                            dom.render(self.surfaces.canvas_and_mark_dirty(fills_surface_id));
                            shape.to_mut().set_svg(dom);
                        }
                        Err(e) => {
                            eprintln!("Error parsing SVG. Error: {}", e);
                        }
                    }
                }
            }

            Type::Text(stored_text_content) => {
                self.surfaces.apply_mut(surface_ids, |s| {
                    s.canvas().concat(&matrix);
                });

                // Plain fill (no strokes / parent shadows): reuse cached layout
                // paragraphs when valid. Skip builder rebuild + Skia layout.
                let can_use_layout_cache = !shape.has_visible_strokes()
                    && parent_shadows.is_none()
                    && (shape.blur.is_none()
                        && !shape
                            .drop_shadows_visible()
                            .any(|s| s.is_perceptible_at_scale(self.get_scale()))
                        && shape.inner_shadow_paints().is_empty());
                let overview = parent_shadows.is_none()
                    && text::paint_overview_block(self, &shape, fills_surface_id);
                if !overview {
                    // Glyph uploads need a GPU sync before the tile snapshot.
                    self.tile_atlas_flushed = true;
                }
                if !overview
                    && !(can_use_layout_cache
                        && text::try_paint_from_layout_cache(
                            Some(self),
                            None,
                            &shape,
                            Some(fills_surface_id),
                            text_layout_cache_rotation_only,
                        )?)
                {
                    let rebound_text_content =
                        stored_text_content.paint_content_for_selrect(shape.selrect());
                    let text_content = rebound_text_content.as_ref();
                    let count_inner_strokes = shape.count_visible_inner_strokes();
                    // Erode the main text fill by 1px when there are inner strokes, to avoid a visible seam at the glyph edge.
                    let text_fill_inset = (count_inner_strokes > 0).then(|| 1.0 / self.get_scale());
                    let text_stroke_blur_outset =
                        Stroke::max_bounds_width(shape.visible_strokes(), false);
                    let mut paragraph_builders =
                        text_content.paragraph_builder_group_from_text(None);
                    let stroke_kinds: Vec<StrokeKind> =
                        shape.visible_strokes().rev().map(|s| s.kind).collect();
                    let (mut stroke_paragraphs_list, stroke_opacities): (Vec<_>, Vec<_>) = shape
                        .visible_strokes()
                        .rev()
                        .map(|stroke| {
                            text::stroke_paragraph_builder_group_from_text(
                                text_content,
                                stroke,
                                &shape.selrect(),
                                None,
                            )
                        })
                        .unzip();

                    let shape_scale = self.get_scale();
                    let drop_shadows = if skip_drop_shadows {
                        Vec::new()
                    } else {
                        shape
                            .drop_shadows_visible()
                            .filter(|s| s.is_perceptible_at_scale(shape_scale))
                            .map(|shadow| {
                                let mut paint = skia_safe::Paint::default();
                                paint.set_image_filter(shadow.get_drop_shadow_filter());
                                paint
                            })
                            .collect()
                    };

                    let inner_shadows = shape.inner_shadow_paints();
                    let blur_filter = shape.image_filter(1.);
                    let mut paragraphs_with_shadows =
                        text_content.paragraph_builder_group_from_text(Some(true));
                    let (mut stroke_paragraphs_with_shadows_list, _shadow_opacities): (
                        Vec<_>,
                        Vec<_>,
                    ) = shape
                        .visible_strokes()
                        .rev()
                        .map(|stroke| {
                            text::stroke_paragraph_builder_group_from_text(
                                text_content,
                                stroke,
                                &shape.selrect(),
                                Some(true),
                            )
                        })
                        .unzip();

                    if let Some(parent_shadows) = parent_shadows {
                        if !skip_drop_shadows {
                            if !shape.has_visible_strokes() {
                                for shadow in parent_shadows {
                                    text::render(
                                        Some(self),
                                        None,
                                        &shape,
                                        &mut paragraphs_with_shadows,
                                        text_drop_shadows_surface_id.into(),
                                        Some(&shadow),
                                        blur_filter.as_ref(),
                                        None,
                                        None,
                                    )?;
                                }
                            } else {
                                shadows::render_text_shadows(
                                    self,
                                    &shape,
                                    &mut paragraphs_with_shadows,
                                    &mut stroke_paragraphs_with_shadows_list,
                                    text_drop_shadows_surface_id.into(),
                                    &parent_shadows,
                                    &blur_filter,
                                    &stroke_kinds,
                                    text_content,
                                )?;
                            }
                        }
                    } else {
                        // 1. Text drop shadows
                        if !shape.has_visible_strokes() {
                            for shadow in &drop_shadows {
                                text::render(
                                    Some(self),
                                    None,
                                    &shape,
                                    &mut paragraphs_with_shadows,
                                    text_drop_shadows_surface_id.into(),
                                    Some(shadow),
                                    blur_filter.as_ref(),
                                    None,
                                    None,
                                )?;
                            }
                        }

                        // 2. Text fills
                        text::render(
                            Some(self),
                            None,
                            &shape,
                            &mut paragraph_builders,
                            Some(fills_surface_id),
                            None,
                            blur_filter.as_ref(),
                            text_fill_inset,
                            None,
                        )?;

                        // 3. Stroke drop shadows
                        shadows::render_text_shadows(
                            self,
                            &shape,
                            &mut paragraphs_with_shadows,
                            &mut stroke_paragraphs_with_shadows_list,
                            text_drop_shadows_surface_id.into(),
                            &drop_shadows,
                            &blur_filter,
                            &stroke_kinds,
                            text_content,
                        )?;

                        // 4. Stroke fills
                        for (i, (stroke_paragraphs, layer_opacity)) in stroke_paragraphs_list
                            .iter_mut()
                            .zip(stroke_opacities.iter())
                            .enumerate()
                        {
                            if stroke_kinds[i] == StrokeKind::Inner {
                                let mut fill_builders =
                                    text_content.paragraph_builder_group_from_text(None);
                                text::render_inner_stroke(
                                    Some(self),
                                    None,
                                    &shape,
                                    stroke_paragraphs,
                                    &mut fill_builders,
                                    Some(strokes_surface_id),
                                    blur_filter.as_ref(),
                                    text_stroke_blur_outset,
                                    *layer_opacity,
                                )?;
                            } else if stroke_kinds[i] == StrokeKind::Outer {
                                text::render_outer_stroke(
                                    Some(self),
                                    None,
                                    &shape,
                                    stroke_paragraphs,
                                    Some(strokes_surface_id),
                                    blur_filter.as_ref(),
                                    text_stroke_blur_outset,
                                    *layer_opacity,
                                )?;
                            } else {
                                text::render_with_bounds_outset(
                                    Some(self),
                                    None,
                                    &shape,
                                    stroke_paragraphs,
                                    Some(strokes_surface_id),
                                    None,
                                    blur_filter.as_ref(),
                                    text_stroke_blur_outset,
                                    None,
                                    *layer_opacity,
                                )?;
                            }
                        }

                        if shape.has_visible_strokes() && text_content.has_non_ascii() {
                            let mut emoji_builders = text_content.paragraph_builder_group_opaque();
                            let mut deco_builders =
                                text_content.paragraph_builder_group_from_text(None);
                            text::render_emoji_overlay(
                                self,
                                &shape,
                                &mut emoji_builders,
                                &mut deco_builders,
                                strokes_surface_id,
                                blur_filter.as_ref(),
                            );
                        }

                        // 5. Stroke inner shadows
                        shadows::render_text_shadows(
                            self,
                            &shape,
                            &mut paragraphs_with_shadows,
                            &mut stroke_paragraphs_with_shadows_list,
                            Some(innershadows_surface_id),
                            &inner_shadows,
                            &blur_filter,
                            &stroke_kinds,
                            text_content,
                        )?;

                        // 6. Fill Inner shadows
                        if !shape.has_visible_strokes() {
                            for shadow in &inner_shadows {
                                text::render(
                                    Some(self),
                                    None,
                                    &shape,
                                    &mut paragraphs_with_shadows,
                                    Some(innershadows_surface_id),
                                    Some(shadow),
                                    blur_filter.as_ref(),
                                    None,
                                    None,
                                )?;
                            }
                        }
                    }
                } // end layout-cache miss fallback
            }
            _ => {
                self.surfaces.apply_mut(surface_ids, |s| {
                    s.canvas().concat(&matrix);
                });

                // Wrap ALL fill/stroke/shadow rendering so a single GPU blur pass calls
                let blur_filter_for_layers: Option<skia::ImageFilter> = blur_sigma_for_layers
                    .and_then(|sigma| skia::image_filters::blur((sigma, sigma), None, None, None));
                if let Some(ref filter) = blur_filter_for_layers {
                    let mut layer_paint = skia::Paint::default();
                    layer_paint.set_image_filter(filter.clone());
                    let layer_rec = skia::canvas::SaveLayerRec::default().paint(&layer_paint);
                    self.surfaces
                        .canvas(fills_surface_id)
                        .save_layer(&layer_rec);
                    self.surfaces
                        .canvas(strokes_surface_id)
                        .save_layer(&layer_rec);
                    self.surfaces
                        .canvas(innershadows_surface_id)
                        .save_layer(&layer_rec);
                }

                let shape = &shape;

                if shape.inherits_fills() {
                    if let Some(fills_to_render) = self.nested_fills.last() {
                        let fills_to_render = fills_to_render.clone();
                        fills::render(
                            self,
                            shape,
                            &fills_to_render,
                            antialias,
                            fills_surface_id,
                            outset,
                        )?;
                    }
                } else {
                    fills::render(
                        self,
                        shape,
                        &shape.fills,
                        antialias,
                        fills_surface_id,
                        outset,
                    )?;
                }

                // Skip stroke rendering for clipped frames - they are drawn in render_shape_exit
                // over the children. Drawing twice would cause incorrect opacity blending.
                let skip_strokes = matches!(shape.shape_type, Type::Frame(_)) && shape.clip_content;
                if !skip_strokes {
                    // Pass strokes in natural order; stroke merging handles top-most ordering internally.
                    let visible_strokes: Vec<&Stroke> = shape.visible_strokes().collect();
                    strokes::render(
                        self,
                        shape,
                        &visible_strokes,
                        Some(strokes_surface_id),
                        antialias,
                        outset,
                    )?;
                    for stroke in &visible_strokes {
                        shadows::render_stroke_inner_shadows(
                            self,
                            shape,
                            stroke,
                            antialias,
                            innershadows_surface_id,
                        )?;
                    }
                }

                shadows::render_fill_inner_shadows(self, shape, antialias, innershadows_surface_id);

                if blur_filter_for_layers.is_some() {
                    self.surfaces.canvas(innershadows_surface_id).restore();
                    self.surfaces.canvas(strokes_surface_id).restore();
                    self.surfaces.canvas(fills_surface_id).restore();
                }
            }
        };

        if self.options.is_debug_visible() {
            let shape_selrect_bounds = self.get_shape_selrect_bounds(&shape);
            debug::render_debug_shape(self, Some(shape_selrect_bounds), None);
        }

        if apply_to_current_surface {
            self.draw_shape_surface_stack_into(Some(&shape), target_surface);
        }

        // Only restore if we saved (optimization for simple shapes)
        if needs_save {
            self.surfaces.apply_mut(surface_ids, |s| {
                s.canvas().restore();
            });
        }
        Ok(())
    }

    pub fn update_render_context(&mut self, tile: tiles::Tile) {
        self.current_tile = Some(tile);
        self.set_render_area(tiles::get_tile_rect(tile, self.get_scale()));
    }

    /// Points rendering at `area` of the document: what is culled against,
    /// and where Current and the shape surfaces draw.
    fn set_render_area(&mut self, area: Rect) {
        let scale = self.get_scale();
        self.render_area = area;
        let margins = self.surfaces.margins();
        let margin_w = margins.width as f32 / scale;
        let margin_h = margins.height as f32 / scale;
        self.render_area_with_margins = skia::Rect::from_ltrb(
            self.render_area.left - margin_w,
            self.render_area.top - margin_h,
            self.render_area.right + margin_w,
            self.render_area.bottom + margin_h,
        );
        self.surfaces.update_render_context(self.render_area, scale);
    }

    /// Device-space sigma of a background blur at `scale`. In a tile it is
    /// capped so the blur kernel (≈3σ) stays within the tile `margin`, in
    /// device pixels, which prevents visible seams at tile boundaries when
    /// zoomed in.
    fn background_blur_sigma(blur: Blur, scale: f32, margin: Option<f32>) -> f32 {
        let sigma = radius_to_sigma(blur.value * scale);
        margin.map_or(sigma, |margin| sigma.min(margin / 3.0))
    }

    /// How far past `tile_rect` the shapes in `roots` with a visible
    /// background blur that paint into it sample the backdrop, in document
    /// units: the widest blur kernel (about 3σ, plus a device pixel), up to
    /// the tile `margin` in device pixels. `None` when no such shape paints
    /// into the tile.
    fn background_blur_in_tile(
        tree: ShapesPoolRef,
        roots: impl IntoIterator<Item = Uuid>,
        tile_rect: Rect,
        scale: f32,
        margin: f32,
    ) -> Option<f32> {
        let mut reach: Option<f32> = None;
        let mut pending: Vec<Uuid> = roots.into_iter().collect();
        while let Some(id) = pending.pop() {
            let Some(shape) = tree.get(&id) else {
                continue;
            };
            if shape.hidden || !shape.extrect(tree, scale).intersects(tile_rect) {
                continue;
            }
            if let Some(blur) = shape.visible_background_blur() {
                let sigma = Self::background_blur_sigma(blur, scale, Some(margin));
                let device_reach = (3.0 * sigma + 1.0).min(margin);
                reach = Some(reach.unwrap_or(0.0).max(device_reach / scale));
                if device_reach >= margin {
                    // No blur in the tile can sample further.
                    return reach;
                }
            }
            pending.extend(shape.children_ids_iter(false).copied());
            if let Some(mask_id) = shape.mask_id() {
                pending.push(mask_id);
            }
        }
        reach
    }

    pub fn render_from_cache(&mut self, shapes: ShapesPoolRef) {
        let _start = performance::begin_timed_log!("render_from_cache");
        performance::begin_measure!("render_from_cache");
        self.surfaces.draw_combined_atlas_to_backbuffer(
            &self.viewbox,
            &self.tile_viewbox,
            self.background_color,
        );
        self.present_frame(shapes);

        performance::end_measure!("render_from_cache");
        performance::end_timed_log!("render_from_cache", _start);
    }

    /// Render a preview of the shapes during loading.
    /// This rebuilds tiles for touched shapes and renders synchronously.
    pub fn render_preview(&mut self, tree: ShapesPoolRef, timestamp: i32) -> Result<()> {
        let _start = performance::begin_timed_log!("render_preview");
        performance::begin_measure!("render_preview");

        // Skip tile rebuilding during preview - we'll do it at the end
        // Just rebuild tiles for touched shapes and render synchronously
        self.rebuild_touched_tiles(tree);

        // Use the sync render path
        self.start_render_loop(None, tree, timestamp, true)?;

        performance::end_measure!("render_preview");
        performance::end_timed_log!("render_preview", _start);

        Ok(())
    }

    /// Clears all the necessary vecs and hashmaps.
    /// Also garbage collects surfaces.
    fn clear(&mut self, tree: ShapesPoolRef) {
        #[cfg(feature = "stats")]
        self.stats.clear();

        self.surfaces.gc();

        self.pending_nodes.clear();
        if self.pending_nodes.capacity() < tree.len() {
            self.pending_nodes
                .reserve(tree.len() - self.pending_nodes.capacity());
        }

        // Clear nested state stacks to avoid residual fills/blurs from previous renders
        // being incorrectly applied to new frames
        self.nested_fills.clear();
        self.nested_blurs.clear();
        self.group_reach.clear();

        // reorder by distance to the center.
        self.current_tile = None;
        self.drop_shadow_filter_cache.clear();
        self.viewport_presented = false;
    }

    pub fn start_render_loop(
        &mut self,
        base_object: Option<&Uuid>,
        tree: ShapesPoolRef,
        timestamp: i32,
        sync_render: bool,
    ) -> Result<FrameType> {
        self.clear(tree);

        let _start = performance::begin_timed_log!("start_render_loop");
        let scale = self.get_scale();

        self.tile_viewbox.update(&self.viewbox);
        self.focus_mode.reset();

        performance::begin_measure!("render");
        performance::begin_measure!("start_render_loop");

        // Compute and set document-space bounds (1 unit == 1 doc px @ 100% zoom)
        // to clamp atlas updates. This prevents zoom-out tiles from forcing atlas
        // growth far beyond real content.
        let doc_bounds = self.compute_document_bounds(base_object, tree);
        self.surfaces.atlas.set_doc_bounds(doc_bounds);

        self.cache_cleared_this_render = false;
        let preserve_target = self.preserve_target_during_render;
        self.preserve_target_during_render = false;

        if preserve_target {
            self.rebuild_tile_index(tree);
        }

        if self.options.is_interactive_transform() {
            // Keep `Target` as the previous frame and overwrite only the tiles
            // that changed. This avoids clearing + redrawing an atlas backdrop
            // every rAF during drag (a common source of GPU work/stalls).
            self.surfaces
                .reset_interactive_transform(self.background_color);
            if !self.interactive_target_seeded {
                // Seed from the last presented frame; this is stable even when
                // fast_mode skips cache updates and regardless of atlas coverage.
                self.interactive_target_seeded = true;
            }
        } else if preserve_target || self.zoom_changed() {
            // Shape updates or zoom-end: keep the last presented frame on screen
            // while tiles are re-rendered asynchronously. During zoom the
            // preview from render_from_cache stays visible until the full-
            // quality pass completes.
            self.surfaces
                .reset_interactive_transform(self.background_color);
            self.interactive_target_seeded = false;
        } else {
            self.reset_canvas();
            self.interactive_target_seeded = false;
            // Paint rulers/frame now so they survive the progressive frames
            // instead of blanking until the first full `present_frame`.
            // Skip on sync renders (thumbnails/exports)
            if !sync_render {
                ui::render(self, tree);
                self.flush_and_submit();
            }
        }

        let surface_ids = SurfaceId::Strokes as u32
            | SurfaceId::Fills as u32
            | SurfaceId::InnerShadows as u32
            | SurfaceId::TextDropShadows as u32;

        self.surfaces.apply_mut(surface_ids, |s| {
            s.canvas().scale((scale, scale));
        });

        if self.options.is_debug_visible() {
            self.surfaces.resize_cache_from_viewbox(
                &self.viewbox,
                &self.cached_viewbox,
                self.options.dpr_viewport_interest_area_threshold,
            )?;
        }

        // FIXME - review debug
        // debug::render_debug_tiles_for_viewbox(self);

        let _tile_start = performance::begin_timed_log!("tile_cache_update");

        performance::begin_measure!("tile_cache");
        let only_visible = self.options.is_interactive_transform();
        self.pending_tiles
            .update(&self.tile_viewbox, &self.surfaces, scale, only_visible);
        performance::end_measure!("tile_cache");

        performance::end_timed_log!("tile_cache_update", _tile_start);

        self.draw_shape_surface_stack_into(None, SurfaceId::Current);

        // FIXME: Filter to only objects in the viewport
        let root_ids = Self::render_root_ids(base_object, tree)?;
        let paint_roots: Vec<Uuid> = root_ids.iter().rev().copied().collect();
        let focus_root_ids = Self::focus_roots(tree, &self.focus_mode, &paint_roots);
        // Sync and async renders both render the list. A render of a single
        // shape is a one-off, maybe of another tree: its list is neither built
        // from the kept one nor kept itself.
        let keep = base_object.is_none();
        self.update_displaylist(tree, &focus_root_ids, keep);
        self.update_slices(tree);
        self.cur_displaylistitem = self.displaylist.len();

        #[allow(unused)]
        let mut frame_type = FrameType::None;
        if sync_render {
            frame_type = self.render_shape_tree_sync(base_object, tree, timestamp)?;
        } else {
            // Keep progressive yielding, except for a localized shape edit on a
            // stable viewbox (e.g. recoloring) which renders in one frame.
            let allow_stop =
                !preserve_target || self.zoom_changed() || self.options.is_interactive_transform();
            frame_type = self.continue_render_loop(base_object, tree, timestamp, allow_stop)?;

            // This is an option to debug frames.
            if self.options.capture_frames > 0 {
                self.options.capture_frames -= 1;
            }

            // Update cached_viewbox after visible tiles render
            // synchronously so that render_from_cache uses the correct
            // zoom ratio even if interest-area tiles are still rendering
            // asynchronously.  Without this, panning right after a zoom
            // would keep scaling the Cache surface by the old zoom ratio
            // (pixelated/wrong-scale tiles) because the async render
            // never completes — each pan frame cancels it.
            if self.cache_cleared_this_render {
                self.cached_viewbox = self.viewbox;
            }
        }

        performance::end_measure!("start_render_loop");
        performance::end_timed_log!("start_render_loop", _start);
        Ok(frame_type)
    }

    fn compute_document_bounds(
        &mut self,
        base_object: Option<&Uuid>,
        tree: ShapesPoolRef,
    ) -> Option<skia::Rect> {
        let ids: Vec<Uuid> = if let Some(id) = base_object {
            vec![*id]
        } else {
            let root = tree.get(&Uuid::nil())?;
            root.children_ids(false)
        };

        let mut acc: Option<skia::Rect> = None;
        for id in ids.iter() {
            let Some(shape) = tree.get(id) else {
                continue;
            };
            let r = self.get_cached_extrect(shape, tree, 1.0);
            if r.is_empty() {
                continue;
            }
            acc = Some(if let Some(mut a) = acc {
                a.join(r);
                a
            } else {
                r
            });
        }
        acc
    }

    pub fn continue_render_loop(
        &mut self,
        base_object: Option<&Uuid>,
        tree: ShapesPoolRef,
        timestamp: i32,
        allow_stop: bool,
    ) -> Result<FrameType> {
        performance::begin_measure!("continue_render_loop");
        let timestamp = self.render_budget_start(timestamp);
        let frame_type =
            self.render_shape_tree_partial(base_object, tree, timestamp, allow_stop)?;

        // Partial frames are not presented (only flushed), so defer
        // composition until the viewport is ready.
        let should_compose = !self.options.is_interactive_transform()
            && matches!(frame_type, FrameType::Full | FrameType::ViewportReady)
            && !self.viewport_presented;

        if should_compose {
            self.surfaces.draw_tile_atlas_to_backbuffer(
                &self.viewbox,
                &self.tile_viewbox,
                self.background_color,
            );
        }

        match frame_type {
            FrameType::None => {
                panic!("FrameType::None");
            }
            FrameType::Partial => {
                // Final soft drain for this yield (mid-walk also drains; see
                // `drain_partial_gpu_soft`). Full still submits via present_frame.
                Self::drain_partial_gpu_soft();
            }
            FrameType::ViewportReady => {
                // Visible tiles are done: present now so the user sees the
                // viewport without waiting for interest-ring pre-render.
                self.present_frame(tree);
                self.viewport_presented = true;
                wapi::notify_tiles_render_complete!();
                Self::drain_partial_gpu_soft();
            }
            FrameType::Full => {
                if !self.viewport_presented {
                    // A full-quality frame is now complete (no early viewport
                    // present).
                    self.present_frame(tree);
                    wapi::notify_tiles_render_complete!();
                }
                performance::end_measure!("render");
            }
        }
        performance::end_measure!("continue_render_loop");
        Ok(frame_type)
    }

    pub fn render_shape_tree_sync(
        &mut self,
        base_object: Option<&Uuid>,
        tree: ShapesPoolRef,
        timestamp: i32,
    ) -> Result<FrameType> {
        let timestamp = self.render_budget_start(timestamp);
        self.render_shape_tree_partial(base_object, tree, timestamp, false)?;

        // Same composition as `continue_render_loop` for full frames: snapshot only the
        // drawable tile rect into the atlas (no blur-margin overlap), then blit once.
        if !self.viewer_masked_pass() {
            self.surfaces.draw_tile_atlas_to_backbuffer(
                &self.viewbox,
                &self.tile_viewbox,
                self.background_color,
            );
        }

        let saved_preview_mode = self.preview_mode;
        self.preview_mode = true;
        self.present_frame(tree);
        self.preview_mode = saved_preview_mode;
        Ok(FrameType::Full)
    }

    pub fn render_shape_pixels(
        &mut self,
        id: &Uuid,
        tree: ShapesPoolRef,
        scale: f32,
        timestamp: i32,
        format: raster::RasterFormat,
    ) -> Result<(Vec<u8>, i32, i32)> {
        let target_surface = SurfaceId::Export;

        // `render_shape_pixels` is used by the workspace to render thumbnails using the
        // same WASM renderer instance. It must not leak any state into the main
        // viewport renderer (tile cache, atlas, focus mode, render context, etc.).
        //
        // In particular, `update_render_context` clears and reconfigures multiple
        // render surfaces, and `render_area` drives atlas blits. If we don't restore
        // them, the workspace can temporarily show missing tiles until the next
        // interaction (e.g. zoom) forces a full context rebuild.
        let saved_focus_mode = self.focus_mode.clone();
        let saved_export_context = self.export_context;
        let saved_render_area = self.render_area;
        let saved_render_area_with_margins = self.render_area_with_margins;
        let saved_current_tile = self.current_tile;
        let saved_pending_nodes = std::mem::take(&mut self.pending_nodes);
        let saved_nested_fills = std::mem::take(&mut self.nested_fills);
        let saved_nested_blurs = std::mem::take(&mut self.nested_blurs);
        let saved_group_reach = std::mem::take(&mut self.group_reach);
        let saved_ignore_nested_blurs = self.ignore_nested_blurs;
        let saved_preview_mode = self.preview_mode;

        // Reset focus mode so all shapes in the export tree are rendered.
        // Without this, leftover focus_mode state from the workspace could
        // cause shapes (and their background blur) to be skipped.
        self.focus_mode.clear();

        self.surfaces
            .canvas(target_surface)
            .clear(format.clear_color());

        if tree.len() != 0 {
            let Some(shape) = tree.get(id) else {
                // FIXME
                return Ok((Vec::new(), 0, 0));
            };
            self.nested_fills.push(shape.inherited_fills(tree));
            let mut extrect = shape.extrect(tree, scale);
            self.export_context = Some((extrect, scale));
            let margins = self.surfaces.margins;
            extrect.offset((margins.width as f32 / scale, margins.height as f32 / scale));

            self.surfaces.resize_export_surface(scale, extrect);
            self.render_area = extrect;
            self.render_area_with_margins = extrect;
            self.surfaces.update_render_context(extrect, scale);

            // `resize_export_surface` swaps in a brand-new (zeroed, i.e.
            // transparent) surface whenever the dimensions change, discarding
            // the clear above — so an opaque backdrop has to be laid down again
            // here, after the resize.
            if let Some(background) = format.opaque_background() {
                self.surfaces.canvas(target_surface).clear(background);
            }

            self.pending_nodes.push(NodeRenderState {
                id: *id,
                visited_children: false,
                clip_bounds: None,
                visited_mask: false,
                mask: false,
                flattened: false,
            });
            self.render_shape_tree_partial_uncached(tree, timestamp, false, true)?;
        }

        // Clear export context so get_scale() returns to workspace zoom.
        self.export_context = None;

        self.surfaces.flush_and_submit(target_surface);

        let image = self.surfaces.snapshot(target_surface);
        let data = image
            .encode(
                Some(&mut get_gpu_state().context),
                format.encoded(),
                format.quality(),
            )
            .unwrap_or_else(|| panic!("{format:?} encode failed"));
        let skia::ISize { width, height } = image.dimensions();

        // Restore the workspace render state.
        self.focus_mode = saved_focus_mode;
        self.export_context = saved_export_context;
        self.render_area = saved_render_area;
        self.render_area_with_margins = saved_render_area_with_margins;
        self.current_tile = saved_current_tile;
        self.pending_nodes = saved_pending_nodes;
        self.nested_fills = saved_nested_fills;
        self.nested_blurs = saved_nested_blurs;
        self.group_reach = saved_group_reach;
        self.ignore_nested_blurs = saved_ignore_nested_blurs;
        self.preview_mode = saved_preview_mode;

        // Restore render-surface transforms for the workspace context.
        // If we have a current tile, restore its tile render context; otherwise
        // fall back to restoring the previous render_area (may be empty).
        let workspace_scale = self.get_scale();
        if let Some(tile) = self.current_tile {
            self.update_render_context(tile);
        } else if !self.render_area.is_empty() {
            self.surfaces
                .update_render_context(self.render_area, workspace_scale);
        }

        Ok((data.as_bytes().to_vec(), width, height))
    }

    /// Anchor the progressive render budget to wall-clock now when the
    /// caller-provided timestamp is unusable:
    /// - Frontend sometimes passes `0` (finalize-view / debounced zoom-end).
    /// - rAF may hand a timestamp that is already older than the budget when
    ///   the handler runs late. Using that stamp made `should_stop_rendering`
    ///   yield after a few nodes with ~0ms of real work.
    #[inline]
    fn render_budget_start(&self, timestamp: i32) -> i32 {
        let now = performance::get_time();
        if timestamp <= 0 {
            return now;
        }
        if now - timestamp > self.options.max_blocking_time_ms {
            return now;
        }
        timestamp
    }

    #[inline]
    pub fn should_stop_rendering(&self, iteration: i32, timestamp: i32) -> bool {
        if iteration % self.options.node_batch_threshold != 0 {
            return false;
        }
        if performance::get_time() - timestamp <= self.options.max_blocking_time_ms {
            return false;
        }

        // During interactive shape transforms we must complete every
        // visible tile in a single rAF so the user never sees tiles
        // popping in sequentially. Only yield once all visible work is
        // done and we are processing the interest-area pre-render.
        if self.options.is_interactive_transform() {
            if let Some(tile) = self.current_tile {
                if self.tile_viewbox.is_visible(&tile) {
                    return false;
                }
            }
        }

        true
    }

    /// Soft-drain GPU command buffers during progressive tile walks.
    /// Release packs far more cheap Current draws (e.g. fills_none paths) into
    /// one Partial than debug; flushing only at Partial end then stalls. Call
    /// periodically so each flush stays small. Full present still submits.
    #[inline]
    fn drain_partial_gpu_soft() {
        crate::get_gpu_state().context.flush(None);
    }

    /// Skip all drop/inner shadows in fast mode, or when even a large design-space
    /// shadow would be subpixel. Otherwise filter per shadow via
    /// [`Shadow::is_perceptible_at_scale_for`] (stricter for recursive shapes).
    #[inline]
    pub(crate) fn should_skip_drop_shadows(&self) -> bool {
        let scale = self.get_scale();
        scale * crate::shapes::DROP_SHADOW_LARGE_DESIGN_PX
            < crate::shapes::DROP_SHADOW_MIN_DEVICE_PX
    }

    #[inline]
    fn clip_target_surface_to_stack(
        &mut self,
        clips: &ClipStack,
        target_surface: SurfaceId,
        scale: f32,
        antialias: bool,
    ) {
        let translation = self
            .surfaces
            .get_render_context_translation(self.render_area, scale);

        for (bounds, corners, transform) in clips.iter() {
            let mut total_matrix = Matrix::new_identity();
            if target_surface == SurfaceId::Export {
                let Some((export_rect, export_scale)) = self.export_context else {
                    continue;
                };
                total_matrix.pre_scale((export_scale, export_scale), None);
                total_matrix.pre_translate((-export_rect.x(), -export_rect.y()));
            } else {
                total_matrix.pre_scale((scale, scale), None);
                total_matrix.pre_translate((translation.0, translation.1));
            }
            total_matrix.pre_concat(transform);

            let canvas = self.surfaces.canvas(target_surface);
            canvas.concat(&total_matrix);
            if let Some(corners) = corners {
                let rrect = RRect::new_rect_radii(*bounds, corners);
                canvas.clip_rrect(rrect, skia::ClipOp::Intersect, antialias);
            } else {
                canvas.clip_rect(*bounds, skia::ClipOp::Intersect, antialias);
            }
            self.surfaces
                .canvas(target_surface)
                .concat(&total_matrix.invert().unwrap_or_default());
        }
    }

    pub fn render_shape_enter(
        &mut self,
        element: &Shape,
        mask: bool,
        clip_bounds: Option<&ClipStack>,
        target_surface: SurfaceId,
    ) {
        if matches!(element.shape_type, Type::Frame(_) | Type::Group(_)) {
            let reach = self.group_reach.last().copied().unwrap_or(0.0) + element.children_reach();
            self.group_reach.push(reach);
        }

        // Masked groups needs two rendering passes, the first one rendering
        // the content and the second one rendering the mask so we need to do
        // an extra save_layer to keep all the masked group separate from
        // other already drawn elements.
        if let Type::Group(group) = element.shape_type {
            let fills = &element.fills;
            self.nested_fills.push(fills.to_vec());

            if group.masked {
                // A masked group's blur and shadows are applied as a single
                // image filter over the whole masked result.
                let scale = self.get_scale();
                let filter =
                    element.masked_group_layer_filter(scale, self.should_skip_drop_shadows());

                // Unconditional: `render_shape_exit` runs on a later walker pass
                // and restores this from the shape type alone. Gating it on the
                // filter would let fast mode or zoom change in between and leave
                // the save stack (and its clip) unbalanced.
                self.surfaces.canvas(target_surface).save();
                if filter.is_some() {
                    if let Some(clips) = clip_bounds {
                        let antialias =
                            element.should_use_antialias(scale, self.options.antialias_threshold);
                        self.clip_target_surface_to_stack(clips, target_surface, scale, antialias);
                    }
                }

                let mut paint = skia::Paint::default();
                if let Some(filter) = filter {
                    paint.set_image_filter(filter);
                }

                let layer_rec = skia::canvas::SaveLayerRec::default().paint(&paint);
                self.surfaces.canvas(target_surface).save_layer(&layer_rec);
            }
        }

        if let Type::Frame(_) = element.shape_type {
            self.nested_fills.push(Vec::new());
        }

        // When we're rendering the mask shape we need to set a special blend mode
        // called 'destination-in' that keeps the drawn content within the mask.
        // @see https://skia.org/docs/user/api/skblendmode_overview/
        if mask {
            let mut mask_paint = skia::Paint::default();
            mask_paint.set_blend_mode(skia::BlendMode::DstIn);
            let mask_rec = skia::canvas::SaveLayerRec::default().paint(&mask_paint);
            self.surfaces.canvas(target_surface).save_layer(&mask_rec);
        }

        // Only create save_layer if actually needed
        // For simple shapes with default opacity and blend mode, skip expensive save_layer
        // Groups with masks need a layer to properly handle the mask rendering
        let needs_layer = element.needs_layer();

        if needs_layer {
            let mut paint = skia::Paint::default();
            paint.set_blend_mode(element.blend_mode().into());
            paint.set_alpha_f(element.opacity());

            if let Some(frame_blur) = Self::frame_clip_layer_blur(element) {
                let scale = self.get_scale();
                let sigma = radius_to_sigma(frame_blur.value * scale);
                if let Some(filter) = skia::image_filters::blur((sigma, sigma), None, None, None) {
                    paint.set_image_filter(filter);
                }
            }

            let layer_rec = skia::canvas::SaveLayerRec::default().paint(&paint);
            self.surfaces.canvas(target_surface).save_layer(&layer_rec);
        }
    }

    #[inline]
    pub fn render_shape_exit(
        &mut self,
        element: &Shape,
        visited_mask: bool,
        clip_bounds: Option<ClipStack>,
        target_surface: SurfaceId,
    ) -> Result<()> {
        if visited_mask {
            // Because masked groups needs two rendering passes (first drawing
            // the content and then drawing the mask), we need to do an
            // extra restore.
            if let Type::Group(group) = element.shape_type {
                if group.masked {
                    self.surfaces.canvas(target_surface).restore();
                    // Kept through the mask pass: the group's filter also
                    // carries the mask's children into this tile.
                    self.group_reach.pop();
                }
            }
        } else {
            // !visited_mask
            if let Type::Group(group) = element.shape_type {
                // When we're dealing with masked groups we need to
                // do a separate extra step to draw the mask (the last
                // element of a masked group) and blend (using
                // the blend mode 'destination-in') the content
                // of the group and the mask.
                if group.masked {
                    self.pending_nodes.push(NodeRenderState {
                        id: element.id,
                        visited_children: true,
                        clip_bounds: None,
                        visited_mask: true,
                        mask: false,
                        flattened: false,
                    });
                    if let Some(mask_id) = element.mask_id() {
                        self.pending_nodes.push(NodeRenderState {
                            id: mask_id,
                            visited_children: false,
                            clip_bounds: None,
                            visited_mask: false,
                            mask: true,
                            flattened: false,
                        });
                    }
                }
            }
        }

        if exit_pops_nested_stacks(element, visited_mask) {
            match element.shape_type {
                Type::Frame(_) | Type::Group(_) => {
                    self.nested_fills.pop();
                    self.nested_blurs.pop();
                    // A masked group pops it after the mask pass instead.
                    if !element.is_masked_group() {
                        self.group_reach.pop();
                    }
                }
                _ => {}
            }
        }

        // Skip when focus mode excludes this subtree (the focus scope closes after this,
        // so is_active() still reflects this element's focus state here).
        let needs_exit_strokes =
            self.focus_mode.is_active() && exit_draws_strokes_over_children(element, visited_mask);

        if needs_exit_strokes {
            let mut element_strokes: Cow<Shape> = Cow::Borrowed(element);
            element_strokes.to_mut().clear_fills();
            element_strokes.to_mut().clear_shadows();
            element_strokes.to_mut().clip_content = false;

            // For non-clipped frames, non-inner strokes were already rendered inline.
            if !element.clip() {
                let is_open = element.is_open();
                element_strokes
                    .to_mut()
                    .strokes
                    .retain(|s| s.render_kind(is_open) == StrokeKind::Inner);
            }

            // Frame blur is applied at the save_layer level - avoid double blur on the stroke paint
            if Self::frame_clip_layer_blur(element).is_some() {
                element_strokes.to_mut().set_blur(None);
            }
            self.render_shape(
                &element_strokes,
                clip_bounds,
                SurfaceId::Fills,
                SurfaceId::Strokes,
                SurfaceId::InnerShadows,
                SurfaceId::TextDropShadows,
                true,
                None,
                None,
                None,
                target_surface,
                false,
            )?;
        }

        // Only restore if we created a layer (optimization for simple shapes)
        // Groups with masks need restore to properly handle the mask rendering
        let needs_layer = element.needs_layer();

        if needs_layer {
            self.surfaces.canvas(target_surface).restore();
        }

        // Pairs with the unconditional `save()` `render_shape_enter` does for a
        // masked group. Keyed on the shape alone so it cannot disagree with the
        // enter side, which runs on an earlier walker pass.
        if visited_mask && element.is_masked_group() {
            self.surfaces.canvas(target_surface).restore();
        }

        if exit_closes_focus_scope(element, visited_mask) {
            self.focus_mode.exit(&element.id);
        }
        Ok(())
    }

    pub fn get_current_tile_bounds(&mut self) -> Result<Rect> {
        let tile = self
            .current_tile
            .ok_or(Error::CriticalError("Current tile not found".to_string()))?;
        let offset = self.viewbox.get_offset();
        Ok(tile.get_rect_with_offset(&offset))
    }

    pub fn get_rect_bounds(&mut self, rect: skia::Rect) -> Rect {
        let scale = self.get_scale();
        let offset_x = self.viewbox.area.left * scale;
        let offset_y = self.viewbox.area.top * scale;
        Rect::from_xywh(
            (rect.left * scale) - offset_x,
            (rect.top * scale) - offset_y,
            rect.width() * scale,
            rect.height() * scale,
        )
    }

    pub fn get_shape_selrect_bounds(&mut self, shape: &Shape) -> Rect {
        let rect = shape.selrect();
        self.get_rect_bounds(rect)
    }

    pub fn get_shape_extrect_bounds(&mut self, shape: &Shape, tree: ShapesPoolRef) -> Rect {
        let scale = self.get_scale();
        let rect = self.get_cached_extrect(shape, tree, scale);
        self.get_rect_bounds(rect)
    }

    pub fn get_aligned_tile_bounds(&mut self, tile: tiles::Tile) -> Rect {
        let scale = self.get_scale();
        let start_tile_x =
            (self.viewbox.area.left * scale / tiles::TILE_SIZE).floor() * tiles::TILE_SIZE;
        let start_tile_y =
            (self.viewbox.area.top * scale / tiles::TILE_SIZE).floor() * tiles::TILE_SIZE;
        Rect::from_xywh(
            (tile.x() as f32 * tiles::TILE_SIZE) - start_tile_x,
            (tile.y() as f32 * tiles::TILE_SIZE) - start_tile_y,
            tiles::TILE_SIZE,
            tiles::TILE_SIZE,
        )
    }

    // Returns the bounds of the current tile relative to the viewbox,
    // aligned to the nearest tile grid origin.
    //
    // Unlike `get_current_tile_bounds`, which calculates bounds using the exact
    // scaled offset of the viewbox, this method snaps the origin to the nearest
    // lower multiple of `TILE_SIZE`. This ensures the tile bounds are aligned
    // with the global tile grid, which is useful for rendering tiles in a
    /// consistent and predictable layout.
    pub fn get_current_aligned_tile_bounds(&mut self) -> Result<Rect> {
        Ok(self.get_aligned_tile_bounds(
            self.current_tile
                .ok_or(Error::CriticalError("Current tile not found".to_string()))?,
        ))
    }

    /// Renders descendant silhouettes into the current drop-shadow layer.
    #[allow(clippy::too_many_arguments)]
    fn render_drop_shadow_child_silhouettes(
        &mut self,
        element: &Shape,
        tree: ShapesPoolRef,
        shadow: &Shadow,
        scale: f32,
        inherited_layer_blur: Option<Blur>,
        clip_bounds: Option<ClipStack>,
        target_surface: SurfaceId,
    ) -> Result<()> {
        if matches!(element.shape_type, Type::Bool(_)) {
            return Ok(());
        }

        let shadow_children = if element.is_recursive() {
            get_simplified_children(tree, element)
        } else {
            Vec::new()
        };

        for shadow_shape_id in shadow_children.iter() {
            let Some(shadow_shape) = tree.get(shadow_shape_id) else {
                continue;
            };
            if shadow_shape.hidden {
                continue;
            }

            let nested_clip_bounds =
                NodeRenderState::append_nested_shadow_clip(element, clip_bounds.clone(), shadow);

            if !matches!(shadow_shape.shape_type, Type::Text(_)) {
                self.render_drop_black_shadow(
                    shadow_shape,
                    tree,
                    &shadow_shape.extrect(tree, scale),
                    shadow,
                    nested_clip_bounds,
                    scale,
                    inherited_layer_blur,
                    target_surface,
                )?;
            } else {
                let paint = skia::Paint::default();
                let layer_rec = skia::canvas::SaveLayerRec::default().paint(&paint);
                self.surfaces
                    .canvas(SurfaceId::DropShadows)
                    .save_layer(&layer_rec);

                let mut transformed_shadow: Cow<Shadow> = Cow::Borrowed(shadow);
                transformed_shadow.to_mut().color = skia::Color::BLACK;
                transformed_shadow.to_mut().blur = transformed_shadow.blur;
                transformed_shadow.to_mut().spread = transformed_shadow.spread;

                let mut new_shadow_paint = skia::Paint::default();
                new_shadow_paint.set_image_filter(transformed_shadow.get_drop_shadow_filter());
                new_shadow_paint.set_blend_mode(skia::BlendMode::SrcOver);

                self.with_nested_blurs_suppressed(|state| {
                    state.render_shape(
                        shadow_shape,
                        nested_clip_bounds,
                        SurfaceId::DropShadows,
                        SurfaceId::DropShadows,
                        SurfaceId::DropShadows,
                        SurfaceId::DropShadows,
                        true,
                        None,
                        Some(vec![new_shadow_paint.clone()]),
                        None,
                        target_surface,
                        false,
                    )
                })?;
                self.surfaces.canvas(SurfaceId::DropShadows).restore();
            }
        }

        Ok(())
    }

    /// Renders the masked silhouette of a masked group into the current
    /// drop-shadow layer.
    ///
    /// The mask is applied to the flat silhouettes *before* the offset, blur and
    /// spread: blurring each child first and then cutting the result against an
    /// unshifted mask would trim the shadow along the wrong edge.
    fn render_masked_group_black_shadow(
        &mut self,
        shape: &Shape,
        shape_bounds: &Rect,
        shadow: &Shadow,
        clip_bounds: Option<ClipStack>,
        pass: SilhouettePass,
    ) -> Result<()> {
        let mut black_shadow: Cow<Shadow> = Cow::Borrowed(shadow);
        black_shadow.to_mut().color = skia::Color::BLACK;
        let Some(drop_filter) = black_shadow.get_drop_shadow_filter() else {
            return Ok(());
        };

        // Early cull, mirroring `render_drop_black_shadow`.
        let bounds = drop_filter.compute_fast_bounds(*shape_bounds);
        if !bounds.intersects(self.render_area_with_margins)
            && pass.target_surface != SurfaceId::Export
        {
            return Ok(());
        }

        // Size the layer to the silhouette plus everything the shadow reaches.
        // Left unbounded, Skia falls back to the clip — the tile-sized
        // `DropShadows` surface — and a wide blur gets cut at the tile edge.
        // The union keeps the source geometry inside the layer as well.
        let mut layer_bounds = bounds;
        layer_bounds.join(*shape_bounds);

        let mut shadow_paint = skia::Paint::default();
        shadow_paint.set_image_filter(drop_filter);
        let shadow_rec = skia::canvas::SaveLayerRec::default()
            .bounds(&layer_bounds)
            .paint(&shadow_paint);
        self.surfaces
            .canvas(SurfaceId::DropShadows)
            .save_layer(&shadow_rec);

        self.render_masked_group_silhouette(shape, clip_bounds, pass)?;

        self.surfaces.canvas(SurfaceId::DropShadows).restore();

        Ok(())
    }

    /// Draws the mask-trimmed silhouette of a masked group, flat black, on the
    /// drop-shadow surface.
    ///
    /// The mask is composited here rather than by the caller so the offset,
    /// blur and spread always land on the trimmed result: blurring the content
    /// first and then cutting it against an unshifted mask would trim the
    /// shadow along the wrong edge.
    fn render_masked_group_silhouette(
        &mut self,
        shape: &Shape,
        clip_bounds: Option<ClipStack>,
        pass: SilhouettePass,
    ) -> Result<()> {
        let Some(mask_shape) = shape.mask_id().and_then(|id| pass.tree.get(&id)) else {
            return Ok(());
        };

        // `children_ids_iter` already excludes the mask for a masked group.
        let content_ids: Vec<Uuid> = shape.children_ids_iter(false).copied().collect();
        if content_ids.is_empty() || mask_shape.hidden {
            return Ok(());
        }

        // The masked group's children are clipped by the group itself before
        // anything below it applies.
        let children_clip_bounds =
            NodeRenderState::append_child_clip(shape, clip_bounds, None, None);

        for content_id in content_ids {
            let Some(content) = pass.tree.get(&content_id) else {
                continue;
            };
            if content.hidden {
                continue;
            }
            self.render_black_silhouette_subtree(content, children_clip_bounds.clone(), pass)?;
        }

        let mut mask_paint = skia::Paint::default();
        mask_paint.set_blend_mode(skia::BlendMode::DstIn);
        let mask_rec = skia::canvas::SaveLayerRec::default().paint(&mask_paint);
        self.surfaces
            .canvas(SurfaceId::DropShadows)
            .save_layer(&mask_rec);

        self.render_black_silhouette_subtree(mask_shape, children_clip_bounds, pass)?;

        self.surfaces.canvas(SurfaceId::DropShadows).restore();

        Ok(())
    }

    /// Draws `shape` and its descendants as a flat black silhouette on the
    /// drop-shadow surface: a shadow with no offset, blur or spread turns
    /// [`Self::render_drop_black_shadow`] into a plain silhouette pass.
    fn render_black_silhouette_subtree(
        &mut self,
        shape: &Shape,
        clip_bounds: Option<ClipStack>,
        pass: SilhouettePass,
    ) -> Result<()> {
        // Already the trimmed silhouette of its own subtree, and the caller's
        // layer carries the shadow — no second filter layer for a nested one.
        if shape.is_masked_group() {
            return self.render_masked_group_silhouette(shape, clip_bounds, pass);
        }

        self.render_drop_black_shadow(
            shape,
            pass.tree,
            &shape.extrect(pass.tree, pass.scale),
            &Shadow::silhouette(),
            clip_bounds.clone(),
            pass.scale,
            pass.extra_layer_blur,
            pass.target_surface,
        )?;

        if !shape.is_recursive() {
            return Ok(());
        }

        // Descendants of a clipping container are invisible outside it, so they
        // must not widen the silhouette either.
        let children_clip_bounds =
            NodeRenderState::append_child_clip(shape, clip_bounds, None, None);

        for child_id in get_simplified_children(pass.tree, shape) {
            let Some(child) = pass.tree.get(&child_id) else {
                continue;
            };
            if child.hidden {
                continue;
            }
            self.render_black_silhouette_subtree(child, children_clip_bounds.clone(), pass)?;
        }

        Ok(())
    }

    /// Renders a drop shadow effect for the given shape.
    ///
    /// Creates a black shadow by converting the original shadow color to black,
    /// scaling the blur radius, and rendering the shape with the shadow offset applied.
    #[allow(clippy::too_many_arguments)]
    fn render_drop_black_shadow(
        &mut self,
        shape: &Shape,
        tree: ShapesPoolRef,
        shape_bounds: &Rect,
        shadow: &Shadow,
        clip_bounds: Option<ClipStack>,
        scale: f32,
        extra_layer_blur: Option<Blur>,
        target_surface: SurfaceId,
    ) -> Result<()> {
        // A group has no geometry of its own, so a masked group would
        // contribute nothing here. Draw its masked silhouette instead.
        if shape.is_masked_group() {
            let pass = SilhouettePass {
                tree,
                scale,
                extra_layer_blur,
                target_surface,
            };
            return self.render_masked_group_black_shadow(
                shape,
                shape_bounds,
                shadow,
                clip_bounds,
                pass,
            );
        }

        let mut transformed_shadow: Cow<Shadow> = Cow::Borrowed(shadow);
        transformed_shadow.to_mut().offset = (0.0, 0.0);
        transformed_shadow.to_mut().color = skia::Color::BLACK;

        let mut plain_shape = Cow::Borrowed(shape);
        let combined_blur =
            Self::combine_blur_values(self.combined_layer_blur(shape.blur), extra_layer_blur);
        let blur_filter = combined_blur.and_then(|blur| {
            let sigma = blur.sigma();
            skia::image_filters::blur((sigma, sigma), None, None, None)
        });

        let use_low_zoom_path = scale <= 1.0 && combined_blur.is_none();
        let mut transform_matrix = shape.transform;
        let center = shape.center();
        // Re-center the matrix so rotations/scales happen around the shape center,
        // matching how the shape itself is rendered.
        transform_matrix.post_translate(center);
        transform_matrix.pre_translate(-center);

        // Transform the local shadow offset into world coordinates so that rotations/scales
        // applied to the shape are respected when positioning the shadow.
        let mapped = transform_matrix.map_vector((shadow.offset.0, shadow.offset.1));
        let world_offset = (mapped.x, mapped.y);

        // The opacity of fills and strokes shouldn't affect the shadow,
        // so we paint everything black with the same opacity. Image fills stay
        // so their alpha shapes the shadow; `shadow_mask_paint` tints them.
        let plain_shape_mut = plain_shape.to_mut();
        let image_silhouette = shape.has_only_image_fills();
        if image_silhouette {
            let image_fills = shape.fills().map(Fill::with_full_opacity).collect();
            plain_shape_mut.set_fills(image_fills);
        } else if shape.has_fills() {
            plain_shape_mut.set_fills(vec![Fill::Solid(SolidColor(skia::Color::BLACK))]);
        }

        // Reuse existing strokes and only override their fill color.
        for stroke in plain_shape_mut.strokes.iter_mut() {
            stroke.fill = Fill::Solid(SolidColor(skia::Color::BLACK));
        }

        plain_shape_mut.clear_shadows();
        plain_shape_mut.blur = None;
        plain_shape_mut.background_blur = None;

        // Shadow rendering uses a single render_shape call with no render_shape_exit,
        // so strokes must be drawn here. Disable clip_content to avoid skip_strokes
        // (which defers strokes to render_shape_exit for clipped frames).
        plain_shape_mut.clip_content = false;

        // Image spread dilates the mask, which on a tile only sees its margin.
        let image_spread = image_silhouette && shadow.spread > 0.0;
        let dilate_fits_tile =
            !image_spread || shadow.spread * scale <= self.surfaces.margins().width as f32;
        let spread_outset = if image_spread {
            None
        } else if shadow.spread > 0.0 && shape.spreads_through_strokes() {
            plain_shape_mut.apply_shadow_spread(shadow.spread);
            None
        } else {
            Some(shadow.spread)
        };

        let Some(drop_filter) = transformed_shadow.get_drop_shadow_filter() else {
            return Ok(());
        };

        let mut bounds = drop_filter.compute_fast_bounds(shape_bounds);
        // Account for the shadow offset so the temporary surface fully contains the shifted blur.
        bounds.offset(world_offset);
        // Early cull if the shadow bounds are outside the render area.
        if !bounds.intersects(self.render_area_with_margins) && target_surface != SurfaceId::Export
        {
            return Ok(());
        }

        let shadow_paint = shadows::shadow_mask_paint(
            radius_to_sigma(shadow.blur),
            image_silhouette,
            shadow.spread,
        );
        let layer_rec = skia::canvas::SaveLayerRec::default().paint(&shadow_paint);

        // blur=0 at high zoom: draw directly on DropShadows with geometric spread (no filter).
        if scale > 1.0 && shadow.blur <= 0.0 && dilate_fits_tile {
            let drop_canvas = self.surfaces.canvas(SurfaceId::DropShadows);
            if image_silhouette {
                drop_canvas.save_layer(
                    &skia::canvas::SaveLayerRec::default()
                        .bounds(&bounds)
                        .paint(&shadow_paint),
                );
            } else {
                drop_canvas.save();
            }
            //drop_canvas.scale((scale, scale));
            //drop_canvas.translate(translation);

            self.with_nested_blurs_suppressed(|state| {
                state.render_shape(
                    &plain_shape,
                    clip_bounds,
                    SurfaceId::DropShadows,
                    SurfaceId::DropShadows,
                    SurfaceId::DropShadows,
                    SurfaceId::DropShadows,
                    false,
                    Some(shadow.offset),
                    None,
                    spread_outset,
                    target_surface,
                    false,
                )
            })?;

            self.surfaces.canvas(SurfaceId::DropShadows).restore();
            return Ok(());
        }

        // Low zoom path: use blur filter but apply offset and spread geometrically
        if use_low_zoom_path && dilate_fits_tile {
            let drop_canvas = self.surfaces.canvas(SurfaceId::DropShadows);
            drop_canvas.save_layer(&layer_rec);
            //drop_canvas.scale((scale, scale));
            //drop_canvas.translate(translation);

            self.with_nested_blurs_suppressed(|state| {
                state.render_shape(
                    &plain_shape,
                    clip_bounds,
                    SurfaceId::DropShadows,
                    SurfaceId::DropShadows,
                    SurfaceId::DropShadows,
                    SurfaceId::DropShadows,
                    false,
                    Some(shadow.offset), // Offset is geometric
                    None,
                    spread_outset,
                    target_surface,
                    false,
                )
            })?;

            self.surfaces.canvas(SurfaceId::DropShadows).restore();
            return Ok(());
        }

        // High zoom with blur: use render_into_filter_surface to ensure blur has enough space
        // Apply spread geometrically to avoid dilate filter rounding issues
        let layer_blur_value = combined_blur.map(|b| b.value).unwrap_or(0.0);

        // Only the part that can blur into this tile matters. A shadow bigger
        // than the filter surface would otherwise be cut at MIN_FIT_SCALE.
        let mut filter_bounds = bounds;
        if target_surface != SurfaceId::Export {
            let reach = 2.0 * (shadow.blur + layer_blur_value) + 1.0;
            let tile_reach = self.render_area_with_margins.with_outset((reach, reach));
            if !filter_bounds.intersect(tile_reach) {
                return Ok(());
            }
        }

        let cache_key = (clip_bounds.is_none() && filter_bounds == bounds).then(|| {
            shadows::DropShadowFilterCacheKey::for_shape(
                shape.id,
                shadow,
                scale,
                &shape.transform,
                layer_blur_value,
            )
        });

        if let Some(ref key) = cache_key {
            if let Some(cached) = self.drop_shadow_filter_cache.lookup(key) {
                shadows::blit_cached_drop_shadow_filter(
                    &mut self.surfaces,
                    cached,
                    blur_filter.clone(),
                );
                return Ok(());
            }
        }

        let blur_downscale_threshold: f32 = self.options.blur_downscale_threshold;
        let min_blur_downscale: f32 = 1.0 / blur_downscale_threshold;
        let blur_downscale = if shadow.blur > blur_downscale_threshold {
            (blur_downscale_threshold / shadow.blur).max(min_blur_downscale)
        } else {
            1.0
        };

        // High zoom with blur: use render_into_filter_surface to ensure blur has enough space
        // Apply spread geometrically to avoid dilate filter rounding issues
        let filter_result = filters::render_into_filter_surface(
            self,
            filter_bounds,
            blur_downscale,
            |state, temp_surface| {
                let canvas = state.surfaces.canvas(temp_surface);
                canvas.save_layer(&layer_rec);

                state.with_nested_blurs_suppressed(|state| {
                    // Apply offset and spread geometrically
                    state.render_shape(
                        &plain_shape,
                        clip_bounds,
                        temp_surface,
                        temp_surface,
                        temp_surface,
                        temp_surface,
                        false,
                        Some(shadow.offset), // Offset is geometric
                        None,
                        spread_outset,
                        target_surface,
                        false,
                    )
                })?;

                state.surfaces.canvas(temp_surface).restore();
                Ok(())
            },
        )?;

        if let Some((mut surface, filter_scale)) = filter_result {
            let cached =
                shadows::CachedDropShadowFilter::new(filter_bounds, filter_scale, &mut surface);
            shadows::blit_cached_drop_shadow_filter(
                &mut self.surfaces,
                &cached,
                blur_filter.clone(),
            );
            if let Some(key) = cache_key {
                self.drop_shadow_filter_cache.store(key, cached);
            }
        }

        Ok(())
    }

    /// Renders element drop shadows to DropShadows surface and composites to Current.
    /// Used for both normal shadow rendering and pre-layer rendering (frame_clip_layer_blur).
    /// Returns `true` when at least one visible drop shadow was composited.
    #[allow(clippy::too_many_arguments)]
    fn render_element_drop_shadows_and_composite(
        &mut self,
        element: &Shape,
        tree: ShapesPoolRef,
        extrect: &mut Option<Rect>,
        clip_bounds: Option<ClipStack>,
        scale: f32,
        target_surface: SurfaceId,
    ) -> Result<bool> {
        // Avoid a blank DropShadows→Current blit + clear when nothing will paint
        // (no shadows, fast/overview skip, or all footprints subpixel). Callers
        // must still touch DropShadows once per tile when this returns false
        // (see `drop_shadows_ops_warmed`).
        if self.should_skip_drop_shadows()
            || !element
                .drop_shadows_visible()
                .any(|s| s.is_perceptible_at_scale_for(scale, element.is_recursive()))
        {
            return Ok(false);
        }

        // A masked group's own shadows ride on its layer filter (see
        // `Shape::masked_group_layer_filter`). Compositing them here would
        // paint them inside the layer that the mask pass then erases.
        if element.is_masked_group() {
            return Ok(false);
        }

        let element_extrect = extrect.get_or_insert_with(|| element.extrect(tree, scale));
        let inherited_layer_blur = match element.shape_type {
            Type::Frame(_) | Type::Group(_) => element.blur,
            _ => None,
        };

        let recursive = element.is_recursive();
        let use_direct_container_shadow = element.uses_direct_container_drop_shadow(tree);
        let mut rendered_any = false;
        for shadow in element.drop_shadows_visible() {
            if !shadow.is_perceptible_at_scale_for(scale, recursive) {
                continue;
            }
            rendered_any = true;
            let paint = skia::Paint::default();
            let layer_rec = skia::canvas::SaveLayerRec::default().paint(&paint);
            self.surfaces
                .canvas(SurfaceId::DropShadows)
                .save_layer(&layer_rec);

            // Fast path: frame geometry only (no child silhouettes).
            if use_direct_container_shadow {
                shadows::render_direct_frame_drop_shadow(
                    self,
                    element,
                    element_extrect,
                    shadow,
                    scale,
                )?;
            } else {
                self.render_drop_black_shadow(
                    element,
                    tree,
                    element_extrect,
                    shadow,
                    clip_bounds.clone(),
                    scale,
                    None,
                    target_surface,
                )?;
                if !element.container_fill_covers_shadow_descendants(tree) {
                    self.render_drop_shadow_child_silhouettes(
                        element,
                        tree,
                        shadow,
                        scale,
                        inherited_layer_blur,
                        clip_bounds.clone(),
                        target_surface,
                    )?;
                }
            }

            let mut paint = skia::Paint::default();
            paint.set_color(shadow.color);
            paint.set_blend_mode(skia::BlendMode::SrcIn);
            self.surfaces
                .canvas(SurfaceId::DropShadows)
                .draw_paint(&paint);

            // Like CSS box-shadow, the shadow never shows under the shape.
            if element.clears_drop_shadow_underneath() {
                let mut paint = skia::Paint::default();
                paint.set_blend_mode(skia::BlendMode::DstOut);
                let layer_rec = skia::canvas::SaveLayerRec::default().paint(&paint);
                self.surfaces
                    .canvas(SurfaceId::DropShadows)
                    .save_layer(&layer_rec);
                self.render_drop_black_shadow(
                    element,
                    tree,
                    element_extrect,
                    &Shadow::silhouette(),
                    clip_bounds.clone(),
                    scale,
                    None,
                    target_surface,
                )?;
                self.surfaces.canvas(SurfaceId::DropShadows).restore();
            }

            self.surfaces.canvas(SurfaceId::DropShadows).restore();
        }

        if !rendered_any {
            return Ok(false);
        }

        if let Some(clips) = clip_bounds.as_ref() {
            let antialias = element.should_use_antialias(scale, self.options.antialias_threshold);
            self.surfaces.canvas(target_surface).save();
            self.clip_target_surface_to_stack(clips, target_surface, scale, antialias);
            self.surfaces
                .draw_into(SurfaceId::DropShadows, target_surface, None);
            self.surfaces.canvas(target_surface).restore();
        } else {
            self.surfaces
                .draw_into(SurfaceId::DropShadows, target_surface, None);
        }

        self.surfaces
            .canvas(SurfaceId::DropShadows)
            .clear(skia::Color::TRANSPARENT);
        Ok(true)
    }

    /// Whether the current tile skips a shape's whole range: the
    /// viewer filter, then `shape_is_culled` against the tile. `group_reach`
    /// widens the tile by how far effects around the shape can sample.
    fn culls_shape(&self, tree: ShapesPoolRef, id: &Uuid, mask: bool) -> bool {
        let Some(shape) = tree.get(id) else {
            // The shape isn't available yet (likely still streaming in from WASM).
            // Skip it for this pass; a subsequent render will pick it up once present.
            return true;
        };
        if !self.shape_visible_for_viewer_layer(id, tree) {
            return true;
        }
        let area = match self.group_reach.last() {
            Some(&reach) => self.render_area.with_outset((reach, reach)),
            None => self.render_area,
        };
        shape_is_culled(shape, tree, mask, area, self.get_scale())
    }

    /// Builds a layer's Skia filter for the current scale and render mode.
    /// Layers are opened on a canvas with an identity matrix, so radii are
    /// scaled to device px here.
    fn layer_image_filter(
        &self,
        tree: ShapesPoolRef,
        filter: LayerFilter,
    ) -> Option<skia::ImageFilter> {
        match filter {
            LayerFilter::None => None,
            LayerFilter::FrameBlur(id) => {
                let blur = tree.get(&id)?.frame_clip_layer_blur()?;
                let sigma = radius_to_sigma(blur.value * self.get_scale());
                skia::image_filters::blur((sigma, sigma), None, None, None)
            }
            LayerFilter::MaskedGroup(id) => tree
                .get(&id)?
                .masked_group_layer_filter(self.get_scale(), self.should_skip_drop_shadows()),
        }
    }

    pub fn render_displaylistitem(
        &mut self,
        tree: ShapesPoolRef,
        target_surface: SurfaceId,
        cmd: DisplayListItem,
    ) {
        match cmd {
            // The tile loop reads the header and skips the range itself.
            DisplayListItem::Cull { .. } => {}
            DisplayListItem::Shape { id } => {
                let Some(element) = tree.get(&id) else {
                    // The shape isn't available yet (likely still streaming in from WASM).
                    // Skip it for this pass; a subsequent render will pick it up once present.
                    return;
                };
                // TODO: can we split all strokes out into their own displaylistitem? and remove stroke drawing from self.render_shape
                // For frames without clip_content, inner strokes must render after children in
                // render_shape_exit so children don't paint over them. Strip them here.
                let element_for_inline: Cow<Shape> = if matches!(element.shape_type, Type::Frame(_))
                    && !element.clip_content
                    && element.has_inner_stroke()
                {
                    let is_open = element.is_open();
                    let mut modified = element.clone();
                    modified
                        .strokes
                        .retain(|s| s.render_kind(is_open) != StrokeKind::Inner);
                    Cow::Owned(modified)
                } else {
                    Cow::Borrowed(element)
                };

                let text_layout_cache_rotation_only = self.options.is_interactive_transform()
                    && text_layout_cache_rotation_only(tree, element);

                self.render_shape(
                    &element_for_inline,
                    None,
                    SurfaceId::Fills,
                    SurfaceId::Strokes,
                    SurfaceId::InnerShadows,
                    SurfaceId::TextDropShadows,
                    true,
                    None,
                    None,
                    None,
                    target_surface,
                    text_layout_cache_rotation_only,
                );
            }
            DisplayListItem::Open { id } => {
                let Some(element) = tree.get(&id) else { return };
                if !matches!(element.shape_type, Type::Frame(_) | Type::Group(_)) {
                    return;
                }
                let reach =
                    self.group_reach.last().copied().unwrap_or(0.0) + element.children_reach();
                self.group_reach.push(reach);
                self.nested_fills.push(element.fills.to_vec());
                self.nested_blurs.push(element.blur);
                // TODO: are we misisng anything here?
            }
            DisplayListItem::Close => {
                self.group_reach.pop();
                self.nested_fills.pop();
                self.nested_blurs.pop();
            }
            DisplayListItem::SaveClip(id) => {
                let Some(board) = tree.get(&id) else { return };
                let scale = self.get_scale();
                // Develop shrinks a clipping board's child clip by ~1 device px when the
                // board has an inner stroke, so clipped overflow doesn't show at the
                // stroke's edge (render.rs ~4424).
                let inset = board.has_inner_stroke().then_some(1.0 / scale);
                let antialias = board.should_use_antialias(scale, self.options.antialias_threshold);

                self.surfaces.canvas(target_surface).save();
                if let Some(clip) = NodeRenderState::append_child_clip(board, None, None, inset) {
                    self.clip_target_surface_to_stack(&clip, target_surface, scale, antialias);
                }
            }
            DisplayListItem::SaveLayer {
                alpha,
                blend,
                filter,
            } => {
                let mut paint = skia::Paint::default();
                paint.set_alpha_f(alpha);
                paint.set_blend_mode(blend);
                if let Some(filter) = self.layer_image_filter(tree, filter) {
                    paint.set_image_filter(filter);
                }
                let layer_rec = skia::canvas::SaveLayerRec::default().paint(&paint);
                self.surfaces.canvas(target_surface).save_layer(&layer_rec);
            }
            DisplayListItem::Restore => {
                self.surfaces.canvas(target_surface).restore();
            }
            DisplayListItem::DropShadow { id } => {
                let Some(element) = tree.get(&id) else { return };
                // Returns false, having drawn nothing, in fast mode, at
                // overview zooms and when no shadow is big enough to see.
                if let Ok(true) = self.render_element_drop_shadows_and_composite(
                    element,
                    tree,
                    &mut None,
                    /*clip_bounds*/ None,
                    self.get_scale(),
                    target_surface,
                ) {
                    self.drop_shadows_ops_warmed = true;
                }
            }
            DisplayListItem::BackgroundBlur { id } => {
                let Some(element) = tree.get(&id) else { return };
                self.render_background_blur(element, /*clip_counds */ None, target_surface);
            }
            DisplayListItem::Stroke { id } => {
                let Some(element) = tree.get(&id) else { return };
                let mut element_strokes: Cow<Shape> = Cow::Borrowed(element);
                element_strokes.to_mut().clear_fills();
                element_strokes.to_mut().clear_shadows();
                element_strokes.to_mut().clip_content = false;

                // For non-clipped frames, non-inner strokes were already rendered inline.
                if !element.clip() {
                    let is_open = element.is_open();
                    element_strokes
                        .to_mut()
                        .strokes
                        .retain(|s| s.render_kind(is_open) == StrokeKind::Inner);
                }

                // Frame blur is applied at the save_layer level - avoid double blur on the stroke paint
                if Self::frame_clip_layer_blur(element).is_some() {
                    element_strokes.to_mut().set_blur(None);
                }
                self.render_shape(
                    &element_strokes,
                    /*TODO clip_bounds*/ None,
                    SurfaceId::Fills,
                    SurfaceId::Strokes,
                    SurfaceId::InnerShadows,
                    SurfaceId::TextDropShadows,
                    true,
                    None,
                    None,
                    None,
                    target_surface,
                    false,
                );
            }
        }
    }

    // TODO: Remove me once everything is migrated over to displaylist
    pub fn render_shape_tree_partial_uncached(
        &mut self,
        tree: ShapesPoolRef,
        timestamp: i32,
        allow_stop: bool,
        export: bool,
    ) -> Result<(bool, bool)> {
        let mut iteration = 0;
        let mut is_empty = true;

        let mut target_surface = SurfaceId::Current;
        if export {
            target_surface = SurfaceId::Export;
        }

        while let Some(node_render_state) = self.pending_nodes.pop() {
            let node_id = node_render_state.id;
            let visited_children = node_render_state.visited_children;
            let visited_mask = node_render_state.visited_mask;
            let mask = node_render_state.mask;
            let clip_bounds = node_render_state.clip_bounds.clone();

            is_empty = false;

            let Some(element) = tree.get(&node_id) else {
                // The shape isn't available yet (likely still streaming in from WASM).
                // Skip it for this pass; a subsequent render will pick it up once present.
                continue;
            };
            let scale = self.get_scale();
            let mut extrect: Option<Rect> = None;

            // If the shape is not in the tile set, then we add them.
            if self.tiles.get_tiles_of(node_id).is_none() {
                self.add_shape_tiles(element, tree);
            }

            if visited_children {
                if !node_render_state.flattened {
                    self.render_shape_exit(element, visited_mask, clip_bounds, target_surface)?;
                }
                continue;
            }

            if !node_render_state.is_root() {
                let transformed_element: Cow<Shape> = Cow::Borrowed(element);

                // Aggressive early exit: check hidden first (fastest check)
                if transformed_element.hidden {
                    continue;
                }

                if !self.shape_visible_for_viewer_layer(&node_id, tree) {
                    continue;
                }

                // Ancestors needed to reach whitelisted descendants: traverse only.
                if self.include_filter.is_some()
                    && self.shape_visible_for_viewer_layer(&node_id, tree)
                    && !self.shape_should_paint_for_viewer_layer(&node_id)
                {
                    if element.is_recursive() {
                        let children_ids: Vec<_> =
                            element.children_ids_iter(false).copied().collect();
                        let children_ids = sort_z_index(tree, element, children_ids);
                        for child_id in children_ids.iter() {
                            self.pending_nodes.push(NodeRenderState {
                                id: *child_id,
                                visited_children: false,
                                clip_bounds: clip_bounds.clone(),
                                visited_mask: false,
                                mask: false,
                                flattened: false,
                            });
                        }
                    }
                    continue;
                }

                // For frames and groups, we must use extrect because they can have nested content
                // that extends beyond their selrect. Using selrect for early exit would incorrectly
                // skip frames/groups that have nested content in the current tile.
                let is_container = matches!(
                    transformed_element.shape_type,
                    crate::shapes::Type::Frame(_) | crate::shapes::Type::Group(_)
                );

                let has_effects = transformed_element.has_effects_that_extend_bounds();
                let area = match self.group_reach.last() {
                    Some(&reach) => self.render_area.with_outset((reach, reach)),
                    None => self.render_area,
                };

                let is_visible = export
                    || mask
                    || if is_container || has_effects {
                        let element_extrect =
                            extrect.get_or_insert_with(|| transformed_element.extrect(tree, scale));
                        element_extrect.intersects(area)
                            && !transformed_element.visually_insignificant(scale, tree)
                    } else {
                        let selrect = transformed_element.selrect();
                        selrect.intersects(area)
                            && !transformed_element.visually_insignificant(scale, tree)
                    };

                if self.options.is_debug_visible() {
                    let shape_extrect_bounds = self.get_shape_extrect_bounds(element, tree);
                    debug::render_debug_shape(self, None, Some(shape_extrect_bounds));
                }

                if !is_visible {
                    continue;
                }
            }

            let can_flatten = element.can_flatten() && !self.focus_mode.should_focus(&element.id);

            // Skip render_shape_enter/exit for flattened containers
            // If a container was flattened, it doesn't affect children visually, so we skip
            // the expensive enter/exit operations and process children directly
            if !can_flatten {
                // Enter focus early so shadow_before_layer can run (it needs focus_mode.is_active())
                self.focus_mode.enter(&element.id);

                // For frames with layer blur, render shadow BEFORE the layer so it doesn't get
                // the layer blur (which would make it more diffused than without clipping)
                let shadow_before_layer = !node_render_state.is_root()
                    && self.focus_mode.is_active()
                    && !self.should_skip_drop_shadows()
                    && !matches!(element.shape_type, Type::Text(_))
                    && Self::frame_clip_layer_blur(element).is_some()
                    && element
                        .drop_shadows_visible()
                        .any(|s| s.is_perceptible_at_scale_for(scale, element.is_recursive()));

                if shadow_before_layer
                    && self.render_element_drop_shadows_and_composite(
                        element,
                        tree,
                        &mut extrect,
                        clip_bounds.clone(),
                        scale,
                        target_surface,
                    )?
                {
                    self.drop_shadows_ops_warmed = true;
                }

                // Render background blur BEFORE save_layer so it modifies
                // the backdrop independently of the shape's opacity.
                if !node_render_state.is_root() && self.focus_mode.is_active() {
                    self.render_background_blur(element, clip_bounds.as_ref(), target_surface);
                }

                self.render_shape_enter(element, mask, clip_bounds.as_ref(), target_surface);
            }

            if !node_render_state.is_root() && self.focus_mode.is_active() {
                // Skip expensive drop shadows in fast mode and at overview zooms.
                let skip_shadows = self.should_skip_drop_shadows();

                // Skip shadow block when already rendered before the layer (frame_clip_layer_blur)
                let shadows_already_rendered = Self::frame_clip_layer_blur(element).is_some();

                // For text shapes, render drop shadow using text rendering logic
                if !skip_shadows
                    && !shadows_already_rendered
                    && !matches!(element.shape_type, Type::Text(_))
                    && self.render_element_drop_shadows_and_composite(
                        element,
                        tree,
                        &mut extrect,
                        clip_bounds.clone(),
                        scale,
                        target_surface,
                    )?
                {
                    // Real shadow composite already clears DropShadows.
                    self.drop_shadows_ops_warmed = true;
                }

                if !self.drop_shadows_ops_warmed {
                    // Touch DropShadows→Current once per tile when no shape has
                    // composited real shadows yet. Omitting this entirely made
                    // flush_and_submit very slow (ops-task ordering); repeating
                    // it per shape was waste.
                    self.surfaces.draw_into(
                        SurfaceId::DropShadows,
                        target_surface,
                        Some(&skia::Paint::default()),
                    );
                    self.surfaces
                        .canvas(SurfaceId::DropShadows)
                        .clear(skia::Color::TRANSPARENT);
                    self.drop_shadows_ops_warmed = true;
                }

                // For frames without clip_content, inner strokes must render after children in
                // render_shape_exit so children don't paint over them. Strip them here.
                let element_for_inline: Cow<Shape> = if matches!(element.shape_type, Type::Frame(_))
                    && !element.clip_content
                    && element.has_inner_stroke()
                {
                    let is_open = element.is_open();
                    let mut modified = element.clone();
                    modified
                        .strokes
                        .retain(|s| s.render_kind(is_open) != StrokeKind::Inner);
                    Cow::Owned(modified)
                } else {
                    Cow::Borrowed(element)
                };

                let text_layout_cache_rotation_only = self.options.is_interactive_transform()
                    && text_layout_cache_rotation_only(tree, element);

                self.render_shape(
                    &element_for_inline,
                    clip_bounds.clone(),
                    SurfaceId::Fills,
                    SurfaceId::Strokes,
                    SurfaceId::InnerShadows,
                    SurfaceId::TextDropShadows,
                    true,
                    None,
                    None,
                    None,
                    target_surface,
                    text_layout_cache_rotation_only,
                )?;

                self.surfaces
                    .canvas(SurfaceId::DropShadows)
                    .clear(skia::Color::TRANSPARENT);
            } else if visited_children {
                self.draw_shape_surface_stack_into(Some(element), target_surface);
            }

            // Skip nested state updates for flattened containers
            // Flattened containers don't affect children, so we don't need to track their state
            if !can_flatten {
                match element.shape_type {
                    Type::Frame(_) if Self::frame_clip_layer_blur(element).is_some() => {
                        self.nested_blurs.push(None);
                    }
                    Type::Group(_) if element.masked_group_layer_blur().is_some() => {
                        self.nested_blurs.push(None);
                    }
                    Type::Frame(_) | Type::Group(_) => {
                        self.nested_blurs.push(element.blur);
                    }
                    _ => {}
                }
            }

            // Set the node as visited_children before processing children
            self.pending_nodes.push(NodeRenderState {
                id: node_id,
                visited_children: true,
                clip_bounds: clip_bounds.clone(),
                visited_mask: false,
                mask,
                flattened: can_flatten,
            });

            if element.is_recursive() {
                // Shrink the child clip by ~1 device px when the frame has an inner stroke, same
                // epsilon as `fills::render` inset, so clipped overflow does not sit under the
                // stroke band drawn later in `render_shape_exit`.
                let clip_inset_for_children = (matches!(element.shape_type, Type::Frame(_))
                    && element.clip()
                    && element.has_inner_stroke())
                .then_some(1.0 / scale);
                let children_clip_bounds = node_render_state.get_children_clip_bounds(
                    element,
                    None,
                    clip_inset_for_children,
                );

                let children_ids: Vec<_> = if can_flatten {
                    // Container was flattened: get simplified children (which skip this level)
                    get_simplified_children(tree, element)
                } else {
                    // Container not flattened: use original children
                    element.children_ids_iter(false).copied().collect()
                };

                let children_ids = sort_z_index(tree, element, children_ids);

                for child_id in children_ids.iter() {
                    self.pending_nodes.push(NodeRenderState {
                        id: *child_id,
                        visited_children: false,
                        clip_bounds: children_clip_bounds.clone(),
                        visited_mask: false,
                        mask: false,
                        flattened: false,
                    });
                }
            }

            // We try to avoid doing too many calls to get_time
            if allow_stop && self.should_stop_rendering(iteration, timestamp) {
                return Ok((is_empty, true));
            }
            // Keep GPU ops buffers bounded when many shapes paint cheaply to
            // Current (release packs far more per Partial than debug).
            let drain_every = self.options.partial_gpu_drain_every_n;
            if allow_stop && drain_every > 0 && iteration > 0 && iteration % drain_every == 0 {
                Self::drain_partial_gpu_soft();
            }
            iteration += 1;
        }

        Ok((is_empty, false))
    }

    /// Lists what each root's subtree paints, in paint order. The list reads
    /// only the tree: it holds no geometry, and nothing in it depends on the
    /// scale or the render mode. Those are decided when it is rendered.
    ///
    /// `old` is the list of an earlier build and `changed` the shapes changed
    /// since. Those shapes and their ancestors are listed afresh. Every other
    /// shape that is still under the same parent keeps its old range, copied
    /// whole. With an empty `old`, everything is listed afresh.
    fn build_displaylist(
        tree: ShapesPoolRef,
        root_ids: &[Uuid],
        old: &[DisplayListItem],
        changed: &HashSet<Uuid>,
    ) -> Vec<DisplayListItem> {
        let mut builder = DisplayListBuilder {
            tree,
            old,
            dirty: dirty_with_ancestors(tree, changed),
            cmds: Vec::with_capacity(old.len()),
        };
        let mut old_roots = OldRanges::new(old, 0..old.len());
        for &root_id in root_ids {
            let old_range = old_roots.take(root_id);
            builder.visit(root_id, false, old_range);
        }
        builder.cmds
    }

    /// Brings the display list up to date for a render of `root_ids`.
    ///
    /// The list is kept between renders. With nothing changed it is left as
    /// it is. Otherwise the changed shapes and their ancestors are listed
    /// afresh and every other range is copied from the old list.
    ///
    /// With `keep` false the list is built from nothing and the next build
    /// starts from nothing too.
    fn update_displaylist(&mut self, tree: ShapesPoolRef, root_ids: &[Uuid], keep: bool) {
        if !keep {
            self.invalidate_displaylist();
        }
        if self.displaylist_valid
            && self.displaylist_dirty.is_empty()
            && self.displaylist_roots == root_ids
        {
            return;
        }
        let old = if self.displaylist_valid {
            std::mem::take(&mut self.displaylist)
        } else {
            Vec::new()
        };
        self.displaylist = Self::build_displaylist(tree, root_ids, &old, &self.displaylist_dirty);
        if self.displaylist != old {
            self.displaylist_version += 1;
        }
        self.displaylist_roots.clear();
        self.displaylist_roots.extend_from_slice(root_ids);
        self.displaylist_dirty.clear();
        self.displaylist_valid = keep;
    }

    /// Records that the items of `id` may have changed: its own, or the order
    /// and set of its children. The next build lists it afresh.
    pub fn mark_displaylist_dirty(&mut self, id: Uuid) {
        self.displaylist_dirty.insert(id);
    }

    /// Makes the next build list everything afresh. For changes that are not
    /// tracked shape by shape: bulk loading, or a swapped or reset pool.
    pub fn invalidate_displaylist(&mut self) {
        self.displaylist_valid = false;
        self.displaylist_dirty.clear();
    }

    /// Drops the slices kept for an interactive transform.
    pub fn clear_slices(&mut self) {
        self.slices.clear();
        self.sliced = false;
    }

    /// Decides whether this render draws its tiles in slices, and cuts the
    /// display list again when the list, the moved shapes, the scale or the
    /// drop shadows changed. Kept images stay through a new cut: they are
    /// keyed by what they draw.
    ///
    /// Only an interactive transform is sliced.
    fn update_slices(&mut self, tree: ShapesPoolRef) {
        self.sliced = false;
        if !self.options.is_interactive_transform()
            || self.viewer_masked_pass()
            || !self.displaylist_valid
        {
            return;
        }
        let moved = tree.modifier_ids();
        if moved.is_empty() {
            return;
        }
        let shadows = !self.should_skip_drop_shadows();
        let scale_bits = self.get_scale().to_bits();
        // The moved shapes come in no fixed order. Whether each one only
        // moves decides whether its slice is kept, so it keys the cut too.
        let moved_key = moved.iter().fold(0u64, |key, id| {
            let mut state = DefaultHasher::new();
            id.hash(&mut state);
            tree.get_modifier(id)
                .and_then(translation_of)
                .is_some()
                .hash(&mut state);
            key.wrapping_add(state.finish())
        });
        let cut_for = (self.displaylist_version, moved_key, scale_bits, shadows);
        if self.slices.cut_for != Some(cut_for) {
            if self
                .slices
                .cut_for
                .is_some_and(|(_, _, bits, _)| bits != scale_bits)
            {
                self.slices.images.clear();
                self.slices.moving.clear();
                self.slices.fixed.clear();
            }
            let scale = self.get_scale();
            let margin = self.surfaces.margins().width as f32;
            let slices = partition_slices(tree, &self.displaylist, moved, shadows, scale, margin)
                .unwrap_or_default();
            self.slices.live_blurs = slices
                .iter()
                .filter(|slice| matches!(slice.kind, SliceKind::Live | SliceKind::Reading))
                .flat_map(|slice| background_blurs(&self.displaylist[slice.range.clone()]))
                .collect();
            self.slices.cut = prepare_cut(tree, &self.displaylist, slices, scale, margin);
            self.slices.cut_for = Some(cut_for);
        }
        self.sliced = !self.slices.cut.slices.is_empty();
    }

    /// Renders `range` of the display list on Current. See `render_slice_from`.
    fn render_slice(&mut self, tree: ShapesPoolRef, ancestors: &[usize], range: ItemRange) -> bool {
        self.render_slice_from(tree, ancestors, 0, range)
    }

    /// Renders `range` of the display list on Current for the render area.
    ///
    /// `ancestors` are the headers of the containers that `range` starts
    /// inside. Each is entered first, its state and its clip but not its own
    /// painting, unless the area culls it. The first `clips_from` are entered
    /// for their state alone and never culled: their clips apply where the
    /// result is laid down. Whatever is still open at the end is closed.
    /// Returns whether anything was drawn.
    fn render_slice_from(
        &mut self,
        tree: ShapesPoolRef,
        ancestors: &[usize],
        clips_from: usize,
        range: ItemRange,
    ) -> bool {
        let saves = self.surfaces.canvas(SurfaceId::Current).save_count();
        let stacks = (
            self.group_reach.len(),
            self.nested_fills.len(),
            self.nested_blurs.len(),
        );

        let mut next = range.start;
        for (depth, &header) in ancestors.iter().enumerate() {
            let DisplayListItem::Cull { id, len, mask } = self.displaylist[header] else {
                break;
            };
            let clipped = depth >= clips_from;
            if clipped && self.culls_shape(tree, &id, mask) {
                // Nothing under it shows in this area: go on after it.
                next = next.max(header + 1 + len as usize);
                break;
            }
            // Its own items end where its first child starts.
            for index in header + 1..self.displaylist.len() {
                match self.displaylist[index] {
                    DisplayListItem::Cull { .. } => break,
                    item @ DisplayListItem::Open { .. } => {
                        self.render_displaylistitem(tree, SurfaceId::Current, item);
                    }
                    item @ DisplayListItem::SaveClip(_) if clipped => {
                        self.render_displaylistitem(tree, SurfaceId::Current, item);
                    }
                    _ => {}
                }
            }
        }

        let mut drew = false;
        while next < range.end {
            let item = self.displaylist[next];
            next += 1;
            match item {
                DisplayListItem::Cull { id, len, mask } => {
                    if self.culls_shape(tree, &id, mask) {
                        next += len as usize;
                    }
                }
                item => {
                    drew |= !matches!(
                        item,
                        DisplayListItem::Open { .. }
                            | DisplayListItem::Close
                            | DisplayListItem::SaveClip(_)
                            | DisplayListItem::Restore
                    );
                    self.render_displaylistitem(tree, SurfaceId::Current, item);
                }
            }
        }

        self.surfaces
            .canvas(SurfaceId::Current)
            .restore_to_count(saves);
        self.group_reach.truncate(stacks.0);
        self.nested_fills.truncate(stacks.1);
        self.nested_blurs.truncate(stacks.2);
        drew
    }

    /// Draws the current tile on Current from the slices of the display list,
    /// bottom to top: static ones from images kept per tile, moving ones from
    /// images kept in their own space and laid down at their translation, and
    /// live ones from the list. The images the tile misses are taken first.
    /// When one cannot be taken, the tile is drawn in one piece.
    fn render_tile_in_slices(&mut self, tree: ShapesPoolRef, tile: tiles::Tile) {
        let cut = std::mem::take(&mut self.slices.cut);
        let composed = self.compose_tile_slices(tree, tile, &cut);
        self.slices.cut = cut;
        if !composed {
            let end = self.displaylist.len();
            self.surfaces
                .canvas(SurfaceId::Current)
                .clear(self.background_color);
            self.render_slice(tree, &[], 0..end);
        }
        self.trim_slice_images(tree);
    }

    /// How far past the current tile the background blurs drawn live on it
    /// read, in whole device pixels, up to the tile's margin.
    fn live_blur_reach(&self, tree: ShapesPoolRef) -> i32 {
        let scale = self.get_scale();
        let margin = self.surfaces.margins().width as f32;
        let mut reach = 0.0f32;
        for (id, mask) in &self.slices.live_blurs {
            if self.culls_shape(tree, id, *mask) {
                continue;
            }
            let Some(blur) = tree
                .get(id)
                .and_then(|shape| shape.visible_background_blur())
            else {
                continue;
            };
            let sigma = Self::background_blur_sigma(blur, scale, Some(margin));
            reach = reach.max((3.0 * sigma + 1.0).min(margin));
        }
        reach.ceil() as i32
    }

    fn compose_tile_slices(&mut self, tree: ShapesPoolRef, tile: tiles::Tile, cut: &Cut) -> bool {
        let slices = &cut.slices;
        if slices.is_empty() {
            return false;
        }
        // An image holds the tile and a border: the tile is copied to the
        // screen with filtering, which reads a pixel past its edge. A blur
        // drawn live on this tile reads further, into the tile's margins, so
        // the images under it keep as much of them as it reaches.
        let outset = SLICE_BORDER + self.live_blur_reach(tree);
        let wanted = self
            .surfaces
            .tile_drawable_rect()
            .with_outset((outset, outset));
        let Some(rect) = skia::IRect::intersect(&wanted, &self.surfaces.tile_surface_rect()) else {
            return false;
        };
        // A moving slice whose modifier no longer only moves it is drawn live.
        let translations: Vec<Option<(f32, f32)>> = slices
            .iter()
            .map(|slice| match slice.kind {
                SliceKind::Moving { root, .. } => tree.get_modifier(&root).and_then(translation_of),
                _ => None,
            })
            .collect();
        let scale = self.get_scale();
        let area = self
            .render_area
            .with_outset((outset as f32 / scale, outset as f32 / scale));
        let changes: Vec<Changes> = cut
            .changes
            .iter()
            .map(|changes| self.changes_now(tree, *changes))
            .collect();
        let still = still_readings(slices, &changes, &cut.readers, area, |reader| {
            !self.culls_shape(tree, &reader.id, reader.mask)
        });

        // Take the images this tile misses, each on an empty Current.
        for (index, (slice, translation)) in slices.iter().zip(&translations).enumerate() {
            let key = cut.keys[index];
            match (slice.kind, translation) {
                (SliceKind::Static, _) => {
                    if !self.keep_slice_image(tree, slice, key, tile, rect, outset) {
                        return false;
                    }
                }
                (SliceKind::Reading, _) if still[index] => {
                    if !self.keep_slice_image(tree, slice, key, tile, rect, outset)
                        || !self.keep_fixed_image(tree, cut, index, tile, rect, outset)
                    {
                        return false;
                    }
                }
                (SliceKind::Moving { root, fixed }, Some(translation)) => {
                    // What the slice draws lies in its root's bounds: tiles
                    // of its own space away from them hold nothing.
                    let reach = tree.get(&root).map(|shape| {
                        shape
                            .extrect(tree, scale)
                            .with_offset((-translation.0, -translation.1))
                            .with_outset((1.0 / scale, 1.0 / scale))
                    });
                    let mut drew_own_space = false;
                    for own in self.own_tiles_under(rect, *translation) {
                        if self.slices.moving.contains_key(&(key, own)) {
                            continue;
                        }
                        let own_rect = tiles::get_tile_rect(own, scale);
                        if reach.is_some_and(|reach| !reach.intersects(own_rect)) {
                            self.slices.moving.insert((key, own), None);
                            continue;
                        }
                        drew_own_space = true;
                        let image = self.draw_own_tile(tree, slice, fixed, own, *translation);
                        let Some(image) = image else {
                            self.update_render_context(tile);
                            return false;
                        };
                        self.slices.moving.insert((key, own), image);
                    }
                    // Drawing in its own space moved the render area: the
                    // slices after this one are drawn on the tile again.
                    if drew_own_space {
                        self.update_render_context(tile);
                    }
                }
                _ => {}
            }
        }

        // Lay the slices down, bottom to top.
        self.surfaces
            .canvas(SurfaceId::Current)
            .clear(self.background_color);
        for (index, (slice, translation)) in slices.iter().zip(&translations).enumerate() {
            let key = cut.keys[index];
            let laid = match (slice.kind, translation) {
                (SliceKind::Static, _) => match self.slices.images.get(&(key, tile)).cloned() {
                    Some(kept) => {
                        self.draw_kept(&kept, slice.range.start == 0);
                        true
                    }
                    None => false,
                },
                (SliceKind::Reading, _) if still[index] => {
                    self.lay_down_reading(tree, cut, index, tile, rect)
                }
                (SliceKind::Moving { fixed, .. }, Some(translation)) => {
                    self.lay_down_moving(tree, slice, fixed, key, rect, *translation)
                }
                _ => false,
            };
            if !laid {
                self.render_slice(tree, &slice.ancestors, slice.range.clone());
            }
        }
        true
    }

    /// Where a slice's pixels change now: `changes` as the slices were cut,
    /// moved with its root since, with a device pixel more for the rounding
    /// of where moving slices are laid down.
    fn changes_now(&self, tree: ShapesPoolRef, changes: Changes) -> Changes {
        let Changes::WithRoot { root, extent, at } = changes else {
            return changes;
        };
        let Some(now) = tree.get_modifier(&root).and_then(translation_of) else {
            return Changes::Anywhere;
        };
        let pixel = 1.0 / self.get_scale();
        Changes::WithRoot {
            root,
            extent: extent
                .with_offset((now.0 - at.0, now.1 - at.1))
                .with_outset((pixel, pixel)),
            at: now,
        }
    }

    /// Takes the image of `slice`, keyed `key`, on `tile` unless one is kept
    /// that holds `outset` pixels past the tile: `rect` of Current, with the
    /// slice drawn alone. False when the image cannot be taken.
    fn keep_slice_image(
        &mut self,
        tree: ShapesPoolRef,
        slice: &Slice,
        key: u64,
        tile: tiles::Tile,
        rect: skia::IRect,
        outset: i32,
    ) -> bool {
        let kept = self
            .slices
            .images
            .get(&(key, tile))
            .is_some_and(|kept| kept.outset >= outset);
        if kept {
            return true;
        }
        // The first slice holds what lies under everything: the background,
        // which what reads its backdrop there reads.
        let ground = if slice.range.start == 0 {
            self.background_color
        } else {
            skia::Color::TRANSPARENT
        };
        self.surfaces.canvas(SurfaceId::Current).clear(ground);
        let painted = self.render_slice(tree, &slice.ancestors, slice.range.clone());
        let image = if painted {
            let Some(image) = self.surfaces.snapshot_rect(SurfaceId::Current, rect) else {
                return false;
            };
            Some(image)
        } else {
            None
        };
        self.slices.images.insert(
            (key, tile),
            KeptImage {
                image,
                origin: (rect.left, rect.top),
                outset,
            },
        );
        true
    }

    /// Draws a kept image on Current where it was taken. The image of the
    /// `first` slice holds the background already, and replaces what is there.
    fn draw_kept(&mut self, kept: &KeptImage, first: bool) {
        let Some(image) = &kept.image else {
            return;
        };
        let mut paint = skia::Paint::default();
        if first {
            paint.set_blend_mode(skia::BlendMode::Src);
        }
        let origin = (kept.origin.0 as f32, kept.origin.1 as f32);
        self.surfaces
            .canvas(SurfaceId::Current)
            .draw_image(image, origin, Some(&paint));
    }

    /// Takes the fixed image of the reading slice at `index` of `cut` on
    /// `tile`, unless one is kept that holds `outset` pixels past it: the tile
    /// drawn up to that slice without the slices that change, static ones
    /// from their images. False when it cannot be taken.
    fn keep_fixed_image(
        &mut self,
        tree: ShapesPoolRef,
        cut: &Cut,
        index: usize,
        tile: tiles::Tile,
        rect: skia::IRect,
        outset: i32,
    ) -> bool {
        let key = cut.fixed_keys[index];
        let kept = self
            .slices
            .fixed
            .get(&(key, tile))
            .is_some_and(|kept| kept.outset >= outset);
        if kept {
            return true;
        }
        self.surfaces
            .canvas(SurfaceId::Current)
            .clear(self.background_color);
        for (slice, below) in cut.slices[..=index].iter().zip(&cut.keys) {
            match slice.kind {
                SliceKind::Static => {
                    let Some(kept) = self.slices.images.get(&(*below, tile)).cloned() else {
                        return false;
                    };
                    self.draw_kept(&kept, slice.range.start == 0);
                }
                SliceKind::Reading => {
                    self.render_slice(tree, &slice.ancestors, slice.range.clone());
                }
                SliceKind::Live | SliceKind::Moving { .. } => {}
            }
        }
        let Some(image) = self.surfaces.snapshot_rect(SurfaceId::Current, rect) else {
            return false;
        };
        self.slices.fixed.insert(
            (key, tile),
            KeptImage {
                image: Some(image),
                origin: (rect.left, rect.top),
                outset,
            },
        );
        true
    }

    /// Lays the reading slice at `index` of `cut` down on Current from its
    /// image, then copies from its fixed image the areas its readers that
    /// show draw over, within `rect`. There the fixed image holds what a full
    /// render draws: nothing they read changes. False when an image is
    /// missing.
    fn lay_down_reading(
        &mut self,
        tree: ShapesPoolRef,
        cut: &Cut,
        index: usize,
        tile: tiles::Tile,
        rect: skia::IRect,
    ) -> bool {
        let own = self.slices.images.get(&(cut.keys[index], tile)).cloned();
        let fixed = self
            .slices
            .fixed
            .get(&(cut.fixed_keys[index], tile))
            .cloned();
        let (Some(own), Some(fixed), Some(Some(readers))) = (own, fixed, cut.readers.get(index))
        else {
            return false;
        };
        let Some(image) = fixed.image else {
            return false;
        };
        self.draw_kept(&own, cut.slices[index].range.start == 0);

        let scale = self.get_scale();
        let margins = self.surfaces.margins();
        let area = self.render_area;
        let held = skia::IRect::from_xywh(
            fixed.origin.0,
            fixed.origin.1,
            image.width(),
            image.height(),
        );
        let mut replace = skia::Paint::default();
        replace.set_blend_mode(skia::BlendMode::Src);
        for reader in readers {
            if self.culls_shape(tree, &reader.id, reader.mask) {
                continue;
            }
            let paints = reader.paints;
            let device: skia::IRect = skia::RoundOut::round_out(&Rect::from_ltrb(
                (paints.left - area.left) * scale + margins.width as f32,
                (paints.top - area.top) * scale + margins.height as f32,
                (paints.right - area.left) * scale + margins.width as f32,
                (paints.bottom - area.top) * scale + margins.height as f32,
            ));
            let Some(dst) = skia::IRect::intersect(&device, &rect)
                .and_then(|dst| skia::IRect::intersect(&dst, &held))
            else {
                continue;
            };
            let src = Rect::from(dst.with_offset((-fixed.origin.0, -fixed.origin.1)));
            self.surfaces.canvas(SurfaceId::Current).draw_image_rect(
                &image,
                Some((&src, skia::canvas::SrcRectConstraint::Strict)),
                Rect::from(dst),
                &replace,
            );
        }
        true
    }

    /// A translation as Current's pixels show it, rounded to whole pixels.
    fn device_offset(&self, translation: (f32, f32)) -> (f32, f32) {
        let scale = self.get_scale();
        (
            (translation.0 * scale).round(),
            (translation.1 * scale).round(),
        )
    }

    /// The tiles of a moving slice's own space that `rect` of Current shows
    /// once the slice is laid down at `translation`.
    fn own_tiles_under(&self, rect: skia::IRect, translation: (f32, f32)) -> Vec<tiles::Tile> {
        let scale = self.get_scale();
        let margins = self.surfaces.margins();
        let (dx, dy) = self.device_offset(translation);
        // Current's pixel `at` shows the render area's corner plus
        // (at - margin) / scale of the document.
        let doc = |at: i32, margin: i32, corner: f32, offset: f32| {
            corner + ((at - margin) as f32 - offset) / scale
        };
        let area = Rect::from_ltrb(
            doc(rect.left, margins.width, self.render_area.left, dx),
            doc(rect.top, margins.height, self.render_area.top, dy),
            doc(rect.right - 1, margins.width, self.render_area.left, dx),
            doc(rect.bottom - 1, margins.height, self.render_area.top, dy),
        );
        tiles::get_tiles_for_rect(area, tiles::get_tile_size(scale))
            .iter(true)
            .collect()
    }

    /// Where the image of an own-space tile goes on Current once its slice is
    /// laid down at `translation`.
    fn own_tile_origin(&self, own: tiles::Tile, translation: (f32, f32)) -> (f32, f32) {
        let scale = self.get_scale();
        let margins = self.surfaces.margins();
        let (dx, dy) = self.device_offset(translation);
        let rect = tiles::get_tile_rect(own, scale);
        (
            ((rect.left - self.render_area.left) * scale).round() + dx + margins.width as f32,
            ((rect.top - self.render_area.top) * scale).round() + dy + margins.height as f32,
        )
    }

    /// Draws one tile of a moving slice's own space and takes its image. The
    /// slice is drawn where it stands now, at `translation`, so the render
    /// area moves with it. Its containers that stay put are entered for their
    /// state alone. None when the image cannot be taken; `Some(None)` when the
    /// slice paints nothing there.
    fn draw_own_tile(
        &mut self,
        tree: ShapesPoolRef,
        slice: &Slice,
        fixed: usize,
        own: tiles::Tile,
        translation: (f32, f32),
    ) -> Option<Option<skia::Image>> {
        let area = tiles::get_tile_rect(own, self.get_scale()).with_offset(translation);
        self.set_render_area(area);
        self.surfaces
            .canvas(SurfaceId::Current)
            .clear(skia::Color::TRANSPARENT);
        if !self.render_slice_from(tree, &slice.ancestors, fixed, slice.range.clone()) {
            return Some(None);
        }
        let drawable = self.surfaces.tile_drawable_rect();
        self.surfaces
            .snapshot_rect(SurfaceId::Current, drawable)
            .map(Some)
    }

    /// Lays a moving slice down on Current from the images of its own space,
    /// at `translation` rounded to whole pixels, inside the clips of the
    /// containers that stay put. False when an image it needs is missing.
    fn lay_down_moving(
        &mut self,
        tree: ShapesPoolRef,
        slice: &Slice,
        fixed: usize,
        key: u64,
        rect: skia::IRect,
        translation: (f32, f32),
    ) -> bool {
        let owns = self.own_tiles_under(rect, translation);
        if owns
            .iter()
            .any(|own| !self.slices.moving.contains_key(&(key, *own)))
        {
            return false;
        }
        let saves = self.surfaces.canvas(SurfaceId::Current).save_count();
        if self.enter_clips(tree, &slice.ancestors[..fixed]) {
            self.surfaces
                .canvas(SurfaceId::Current)
                .clip_irect(rect, skia::ClipOp::Intersect);
            for own in owns {
                let Some(Some(image)) = self.slices.moving.get(&(key, own)).cloned() else {
                    continue;
                };
                let origin = self.own_tile_origin(own, translation);
                self.surfaces
                    .canvas(SurfaceId::Current)
                    .draw_image(&image, origin, None);
            }
        }
        self.surfaces
            .canvas(SurfaceId::Current)
            .restore_to_count(saves);
        true
    }

    /// Enters on Current the clips of the containers whose headers are
    /// `ancestors`. False when the render area culls one of them: nothing
    /// inside it shows. The caller restores the saves.
    fn enter_clips(&mut self, tree: ShapesPoolRef, ancestors: &[usize]) -> bool {
        for &header in ancestors {
            let DisplayListItem::Cull { id, mask, .. } = self.displaylist[header] else {
                return false;
            };
            if self.culls_shape(tree, &id, mask) {
                return false;
            }
            for index in header + 1..self.displaylist.len() {
                match self.displaylist[index] {
                    DisplayListItem::Cull { .. } => break,
                    item @ DisplayListItem::SaveClip(_) => {
                        self.render_displaylistitem(tree, SurfaceId::Current, item);
                    }
                    _ => {}
                }
            }
        }
        true
    }

    /// Keeps the slice images within budget, a tile's worth for each image a
    /// slice keeps on a tile, on every tile in view and some spare, up to
    /// `MAX_SLICE_BYTES`. Drops
    /// first the images of slices no longer cut, then those out of view. When
    /// the images in view alone go over, keeping them would only redraw them
    /// every frame: slicing stops until the slices are cut again.
    fn trim_slice_images(&mut self, tree: ShapesPoolRef) {
        let side = tiles::TILE_SIZE as usize + 2 * SLICE_BORDER as usize;
        let in_view = self.tile_viewbox.visible_rect.len().max(0) as usize;
        // A reading slice keeps two images on a tile.
        let cut = &self.slices.cut;
        let readings = cut
            .slices
            .iter()
            .filter(|slice| slice.kind == SliceKind::Reading)
            .count();
        let images = (cut.slices.len() + readings).max(1);
        let budget =
            ((in_view + SLICED_TILES_SPARE) * images * side * side * 4).min(MAX_SLICE_BYTES);
        if self.slices.bytes() <= budget {
            return;
        }
        let keys: HashSet<u64> = cut.keys.iter().copied().collect();
        let fixed_keys: HashSet<u64> = cut.fixed_keys.iter().copied().collect();
        self.slices.images.retain(|(key, _), _| keys.contains(key));
        self.slices.moving.retain(|(key, _), _| keys.contains(key));
        self.slices
            .fixed
            .retain(|(key, _), _| fixed_keys.contains(key));
        if self.slices.bytes() <= budget {
            return;
        }
        let viewbox = &self.tile_viewbox;
        self.slices
            .images
            .retain(|(_, tile), _| viewbox.is_visible(tile));
        self.slices
            .fixed
            .retain(|(_, tile), _| viewbox.is_visible(tile));
        // A tile of a moving slice's own space is in view when, laid down at
        // the slice's translation, it meets the view.
        let scale = self.get_scale();
        let view = self.viewbox.area;
        let translations: HashMap<u64, (f32, f32)> = self
            .slices
            .cut
            .slices
            .iter()
            .zip(&self.slices.cut.keys)
            .filter_map(|(slice, key)| match slice.kind {
                SliceKind::Moving { root, .. } => tree
                    .get_modifier(&root)
                    .and_then(translation_of)
                    .map(|translation| (*key, translation)),
                _ => None,
            })
            .collect();
        self.slices.moving.retain(|(key, own), _| {
            translations.get(key).is_some_and(|translation| {
                tiles::get_tile_rect(*own, scale)
                    .with_offset(*translation)
                    .intersects(view)
            })
        });
        if self.slices.bytes() <= budget {
            return;
        }
        // Keep `cut_for`: the slices are not cut again until it changes.
        let cut_for = self.slices.cut_for;
        self.slices.clear();
        self.slices.cut_for = cut_for;
        self.sliced = false;
    }

    /// The focused shapes in paint order, as roots. A focused shape inside
    /// another focused shape is left out: it comes with its ancestor's subtree.
    fn focus_roots(tree: ShapesPoolRef, focus: &FocusMode, root_ids: &[Uuid]) -> Vec<Uuid> {
        fn visit(tree: ShapesPoolRef, focus: &FocusMode, id: Uuid, out: &mut Vec<Uuid>) {
            if focus.shapes.contains(&id) {
                out.push(id);
                return;
            }
            let Some(shape) = tree.get(&id) else { return };
            for child in children_paint_order(tree, shape) {
                visit(tree, focus, child, out);
            }
            if let Some(mask_id) = shape.mask_id() {
                visit(tree, focus, mask_id, out);
            }
        }

        if focus.shapes.is_empty() {
            return root_ids.to_vec();
        }
        let mut out = Vec::new();
        for &id in root_ids {
            visit(tree, focus, id, &mut out);
        }
        out
    }

    /// The top-level shapes a render starts from: `base_object` alone when it
    /// is set, otherwise the children of the root frame.
    fn render_root_ids(base_object: Option<&Uuid>, tree: ShapesPoolRef) -> Result<Vec<Uuid>> {
        if let Some(shape_id) = base_object {
            return Ok(vec![*shape_id]);
        }
        let Some(root) = tree.get(&Uuid::nil()) else {
            return Err(Error::CriticalError("Root shape not found".to_string()));
        };
        Ok(root.children_ids(false))
    }

    pub fn render_shape_tree_partial(
        &mut self,
        base_object: Option<&Uuid>,
        tree: ShapesPoolRef,
        timestamp: i32,
        allow_stop: bool,
    ) -> Result<FrameType> {
        let mut should_stop = false;
        self.viewer_render_root = base_object.copied();
        let root_ids = Self::render_root_ids(base_object, tree)?;

        while !should_stop {
            if let Some(current_tile) = self.current_tile {
                // NOTE: For now we don't need to cover the case where the tile
                // is not cached because everything will be handled from draw_atlas.
                // Viewer masked passes (include_filter) must not reuse cached tiles from
                // a previous pass; otherwise pass-1 pixels can leak into pass 2.
                if self.viewer_masked_pass()
                    || !self
                        .surfaces
                        .has_cached_tile_surface(current_tile, self.get_scale())
                {
                    performance::begin_measure!("render_shape_tree::uncached");
                    // let (is_empty, early_return) = self
                    //     .render_shape_tree_partial_uncached(tree, timestamp, allow_stop, false)?;
                    let mut is_empty = true;
                    let mut early_return = false;
                    let mut iteration = 0;
                    // An interactive transform draws a fresh tile in slices,
                    // in one go: its visible tiles never yield.
                    if self.cur_displaylistitem == 0 && self.sliced {
                        self.render_tile_in_slices(tree, current_tile);
                        self.cur_displaylistitem = self.displaylist.len();
                    }
                    while self.cur_displaylistitem < self.displaylist.len() {
                        let item = self.displaylist[self.cur_displaylistitem];
                        self.cur_displaylistitem += 1;
                        if let DisplayListItem::Cull { id, len, mask } = item {
                            if self.culls_shape(tree, &id, mask) {
                                self.cur_displaylistitem += len as usize;
                            }
                        } else {
                            self.render_displaylistitem(tree, SurfaceId::Current, item);
                        }
                        // We try to avoid doing too many calls to get_time
                        if allow_stop && self.should_stop_rendering(iteration, timestamp) {
                            is_empty = false;
                            early_return = true;
                            break;
                        }
                        // Keep GPU ops buffers bounded when many shapes paint cheaply to
                        // Current (release packs far more per Partial than debug).
                        let drain_every = self.options.partial_gpu_drain_every_n;
                        if allow_stop
                            && drain_every > 0
                            && iteration > 0
                            && iteration % drain_every == 0
                        {
                            Self::drain_partial_gpu_soft();
                        }
                        iteration += 1;
                    }

                    #[cfg(target_arch = "wasm32")]
                    if self.options.capture_frames > 0 {
                        debug::console_debug_surface(self, SurfaceId::Backbuffer);
                    }

                    if early_return {
                        self.viewer_render_root = None;
                        return Ok(FrameType::Partial);
                    }
                    performance::end_measure!("render_shape_tree::uncached");

                    let tile_rect = self.get_current_tile_bounds()?;
                    // Composite if the walker did work in this PAF (`!is_empty`) OR
                    // the tile has unfinished work from a previous PAF
                    // (`current_tile_had_shapes` was set when we populated pending_nodes
                    // for this tile).
                    if !is_empty || self.current_tile_had_shapes {
                        if self.options.is_interactive_transform() {
                            // During drag, avoid snapshot-based caching. Draw Current directly
                            // into Target (and Cache, for the debug views) to reduce stalls.
                            let draw_on_cache = if self.options.is_debug_visible() {
                                surfaces::DrawOnCache::Yes
                            } else {
                                surfaces::DrawOnCache::No
                            };
                            self.surfaces.draw_current_tile_into_backbuffer(
                                &tile_rect,
                                self.background_color,
                                draw_on_cache,
                            );
                        } else {
                            self.apply_render_to_final_canvas()?;
                        }

                        if self.options.is_debug_visible() {
                            debug::render_workspace_current_tile(
                                self,
                                "".to_string(),
                                current_tile,
                                tile_rect,
                            );
                        }
                    }
                } else if self.tiles.is_empty_at(current_tile) {
                    // Keep other-scale entries for mid-zoom overlays.
                    self.surfaces
                        .remove_cached_tile_surface_at(current_tile, self.get_scale());
                }
            }

            self.surfaces
                .canvas(SurfaceId::Current)
                .clear(self.background_color);

            // If we finish processing every node rendering is complete
            // let's check if there are more pending nodes
            if let Some(next_tile) = self.pending_tiles.pop() {
                self.update_render_context(next_tile);
                self.group_reach.clear();
                // Reset for the new tile. We'll flip it to true if the
                // tile has shapes, so a later "is_empty=true" reflects
                // a resumed-from-yield case rather than a genuinely
                // empty tile.
                self.current_tile_had_shapes = false;
                self.tile_atlas_flushed = false;
                self.drop_shadows_ops_warmed = false;
                // Every tile walks from the root shapes with depth zero. Only a
                // drained walk reaches here; an interrupted one returns Partial.
                self.focus_mode.reset();

                let viewer_masked_pass = self.viewer_masked_pass();
                let current_scale = self.get_scale();

                let Some(ids) = self.tiles.get_shapes_at(next_tile) else {
                    // If the tile is empty we do not need to render it.
                    continue;
                };

                // Never skip based on cached surfaces during viewer masked passes.
                if !viewer_masked_pass
                    && self
                        .surfaces
                        .has_cached_tile_surface(next_tile, current_scale)
                {
                    // If the tile is cached, then we do not need to
                    // render it.
                    continue;
                }

                // Check if any shape on this tile has a background blur.
                // If so, we need ALL root shapes rendered (not just those
                // assigned to this tile) because the blur snapshots Current
                // which must contain the shapes behind it.
                let bg_blur_reach = Self::background_blur_in_tile(
                    tree,
                    root_ids.iter().filter(|id| ids.contains(*id)).copied(),
                    self.render_area,
                    current_scale,
                    self.surfaces.margins().width as f32,
                );
                let tile_has_bg_blur = bg_blur_reach.is_some();
                if let Some(reach) = bg_blur_reach {
                    self.group_reach.push(reach);
                }

                // We only need first level shapes, in the same order as the parent node.
                //
                // During interactive transforms we may invalidate only the modified shapes
                // (to avoid massive ancestor eviction). However, we still composite full
                // tiles (we clear the tile rect before drawing Current), so we must render
                // all root shapes that can contribute to this tile; otherwise, unchanged
                // siblings inside the same tile would disappear.
                let mut valid_ids = Vec::with_capacity(ids.len());
                if self.options.is_interactive_transform() || tile_has_bg_blur {
                    valid_ids.extend(root_ids.iter().copied());
                } else {
                    for root_id in root_ids.iter() {
                        if ids.contains(root_id) {
                            valid_ids.push(*root_id);
                        }
                    }
                }

                if !valid_ids.is_empty() {
                    self.current_tile_had_shapes = true;
                }

                // Render the display list from the start for this tile.
                self.cur_displaylistitem = 0;

                self.pending_nodes
                    .extend(valid_ids.into_iter().map(|id| NodeRenderState {
                        id,
                        visited_children: false,
                        clip_bounds: None,
                        visited_mask: false,
                        mask: false,
                        flattened: false,
                    }));
            } else {
                // Visible tiles finished. Promote deferred interest-ring work
                // so pan/zoom pre-render still happens, but yield first when
                // allowed so continue_render_loop can present the viewport.
                if self.pending_tiles.promote_deferred_interest() {
                    if allow_stop {
                        should_stop = true;
                    }
                    // Sync path (allow_stop=false): keep looping on interest
                    // tiles in the same call without an early present.
                } else {
                    should_stop = true;
                }
            }
        }

        self.viewer_render_root = None;

        // Mark cache as valid for render_from_cache.
        // Only update for full-quality renders (non-fast mode).
        // An async render can complete while fast mode is active
        // (e.g. interest-area tiles finish during a pan gesture).
        // Those tiles lack effects (shadows, blur).  Updating
        // cached_viewbox here would make zoom_changed() return false,
        // so set_view_end would skip tile invalidation and the next
        // full render would reuse the low-quality tiles.
        self.cached_viewbox = self.viewbox;

        // Visible done with interest still queued and we yielded: present
        // viewport now, keep Partial-like rAFs for the ring.
        if allow_stop && !self.pending_tiles.list.is_empty() {
            return Ok(FrameType::ViewportReady);
        }

        Ok(FrameType::Full)
    }

    /*
     * Given a shape returns the TileRect with the range of tiles that the shape is in.
     * This is always limited to the interest area to optimize performance and prevent
     * processing unnecessary tiles outside the viewport. The interest area already
     * includes a margin (VIEWPORT_INTEREST_AREA_THRESHOLD) calculated via
     * get_tiles_for_viewbox_with_interest, ensuring smooth pan/zoom interactions.
     *
     * When the viewport changes (pan/zoom), the interest area is updated and shapes
     * are dynamically added to the tile index via the fallback mechanism in
     * render_shape_tree_partial_uncached, ensuring all shapes render correctly.
     */
    pub fn get_tiles_for_shape(&mut self, shape: &Shape, tree: ShapesPoolRef) -> TileRect {
        let scale = self.get_scale();
        let extrect = self.get_cached_extrect(shape, tree, scale);
        let tile_size = tiles::get_tile_size(scale);
        let shape_tiles = tiles::get_tiles_for_rect(extrect, tile_size);
        let interest_rect = &self.tile_viewbox.interest_rect;
        // Calculate the intersection of shape_tiles with interest_rect
        // This returns only the tiles that are both in the shape and in the interest area
        let intersection_x1 = shape_tiles.x1().max(interest_rect.x1());
        let intersection_y1 = shape_tiles.y1().max(interest_rect.y1());
        let intersection_x2 = shape_tiles.x2().min(interest_rect.x2());
        let intersection_y2 = shape_tiles.y2().min(interest_rect.y2());

        // Return the intersection if valid (there is overlap), otherwise return empty rect
        if intersection_x1 <= intersection_x2 && intersection_y1 <= intersection_y2 {
            // Valid intersection: return the tiles that are in both shape_tiles and interest_rect
            TileRect(
                intersection_x1,
                intersection_y1,
                intersection_x2,
                intersection_y2,
            )
        } else {
            // No intersection: shape is completely outside interest area
            // The shape will be added dynamically via add_shape_tiles when it enters
            // the interest area during pan/zoom operations
            TileRect(0, 0, -1, -1)
        }
    }

    /*
     * Given a shape, check the indexes and update it's location in the tile set
     * returns the tiles that have changed in the process.
     */
    pub fn update_shape_tiles(
        &mut self,
        shape: &Shape,
        tree: ShapesPoolRef,
    ) -> HashSet<tiles::Tile> {
        let tile_rect = self.get_tiles_for_shape(shape, tree);

        // Collect old tiles to avoid borrow conflict with remove_shape_at
        let old_tiles: Vec<_> = self
            .tiles
            .get_tiles_of(shape.id)
            .map_or(Vec::new(), |t| t.iter().copied().collect());

        let mut result = HashSet::<tiles::Tile>::with_capacity(old_tiles.len());

        // When the shape has an active modifier (i.e. is being moved/resized),
        // clear its OLD doc-space extent from the atlas using the raw
        // (pre-modifier) shape.  The per-tile clearing done later via
        // `clear_tile_in_atlas` only covers tiles tracked in `atlas.tile_doc_rects`
        // at the current zoom level. However, the atlas may also contain stale
        // pixels from previous zoom levels (tiles are larger / smaller in doc
        // space at different zoom scales) that were never re-tracked after a zoom
        // change.  Clearing the full raw extrect here removes all such residual
        // content without growing the atlas.
        //
        // We intentionally skip this when there is NO modifier so that plain
        // zoom / pan tile-index rebuilds do NOT invalidate valid atlas content.
        // Once per gesture: later frames only move away from pixels already cleared.
        if tree.get_modifier(&shape.id).is_some() && !self.moving_extrects.contains_key(&shape.id) {
            if let Some(raw_shape) = tree.get_raw(&shape.id) {
                let old_extrect = raw_shape.extrect(tree, 1.0);
                self.surfaces
                    .atlas
                    .clear_doc_rect_in_atlas_clipped(old_extrect);
            }
        }

        // First, remove the shape from all tiles where it was previously located
        for tile in old_tiles {
            self.tiles.remove_shape_at(tile, shape.id);
            result.insert(tile);
        }

        // Then, add the shape to the new tiles
        for tile in tile_rect.iter(true) {
            self.tiles.add_shape_at(tile, shape.id);
            result.insert(tile);
        }

        result
    }

    /// Diffs the shape's tile set, leaving cached tiles alone. For callers where the
    /// index moves but painted content does not: pan/zoom.
    pub fn update_shape_tiles_incremental(
        &mut self,
        shape: &Shape,
        tree: ShapesPoolRef,
    ) -> Vec<tiles::Tile> {
        let tile_rect = self.get_tiles_for_shape(shape, tree);
        let old_tiles: HashSet<tiles::Tile> = self
            .tiles
            .get_tiles_of(shape.id)
            .map_or(HashSet::new(), |tiles| tiles.iter().copied().collect());

        let new_tiles: HashSet<tiles::Tile> = tile_rect.iter(true).collect();

        // Tiles where shape is being removed from index (left interest area)
        let removed: Vec<_> = old_tiles.difference(&new_tiles).copied().collect();
        // Tiles where shape is being added to index (entered interest area)
        let added: Vec<_> = new_tiles.difference(&old_tiles).copied().collect();

        // Update the index: remove from old tiles
        for tile in &removed {
            self.tiles.remove_shape_at(*tile, shape.id);
        }

        // Update the index: add to new tiles
        for tile in &added {
            self.tiles.add_shape_at(*tile, shape.id);
        }

        // Don't invalidate cache for pan/zoom - the tile content hasn't changed,
        // only the interest area moved. Tiles that were cached are still valid.
        // New tiles that entered the interest area will be rendered fresh since
        // they weren't in the cache anyway.
        Vec::new()
    }

    /*
     * Add the tiles for the shape to the index.
     * returns the tiles that have been updated
     */
    pub fn add_shape_tiles(&mut self, shape: &Shape, tree: ShapesPoolRef) -> Vec<tiles::Tile> {
        performance::begin_measure!("add_shape_tiles");
        let tiles: Vec<tiles::Tile> = self.get_tiles_for_shape(shape, tree).iter(true).collect();
        for tile in tiles.iter() {
            self.tiles.add_shape_at(*tile, shape.id);
        }
        performance::end_measure!("add_shape_tiles");
        tiles
    }

    pub fn remove_cached_tile(&mut self, tile: tiles::Tile) {
        self.surfaces.remove_cached_tile_surface(tile);
    }

    /// Rebuild the tile index (shape→tile mapping) for all top-level shapes.
    /// This does NOT invalidate the tile texture cache — existing HQ tiles
    /// survive across pan so `render_from_cache` keeps showing shadows/blur
    /// until the post-gesture full render replaces them.
    pub fn rebuild_tile_index(&mut self, tree: ShapesPoolRef) {
        let zoom_changed = self.zoom_changed();
        performance::begin_measure!("rebuild_tile_index");
        let mut nodes = Vec::<Uuid>::with_capacity(64);
        nodes.push(Uuid::nil());
        while let Some(shape_id) = nodes.pop() {
            if let Some(shape) = tree.get(&shape_id) {
                if shape_id != Uuid::nil() {
                    if zoom_changed {
                        let _ = self.update_shape_tiles(shape, tree);
                    } else {
                        let _ = self.update_shape_tiles_incremental(shape, tree);
                    }
                } else {
                    // We only need to rebuild tiles from the first level.
                    for child_id in shape.children_ids_iter(false) {
                        nodes.push(*child_id);
                    }
                }
            }
        }
        performance::end_measure!("rebuild_tile_index");
    }

    pub fn rebuild_tiles_shallow(&mut self, tree: ShapesPoolRef) {
        performance::begin_measure!("rebuild_tiles_shallow");

        self.rebuild_tile_index(tree);

        // Zoom changes world tile size: a partial cache update would mix scales in the
        // mosaic and glitch. Same zoom as last finished render (typical pan): drop only
        // tile textures and keep the cache canvas for render_from_cache.
        if self.zoom_changed() {
            self.surfaces.remove_cached_tiles(self.background_color);
        } else {
            self.surfaces.invalidate_tile_cache();
        }

        performance::end_measure!("rebuild_tiles_shallow");
    }

    pub fn rebuild_tiles_from(&mut self, tree: ShapesPoolRef, base_id: Option<&Uuid>) {
        performance::begin_measure!("rebuild_tiles");

        self.tiles.invalidate();

        let mut all_tiles = HashSet::<tiles::Tile>::new();
        let mut nodes = {
            if let Some(base_id) = base_id {
                vec![*base_id]
            } else {
                vec![Uuid::nil()]
            }
        };

        while let Some(shape_id) = nodes.pop() {
            if let Some(shape) = tree.get(&shape_id) {
                if shape_id != Uuid::nil() {
                    // We have invalidated the tiles so we only need to add the shape
                    all_tiles.extend(self.add_shape_tiles(shape, tree));
                }

                for child_id in shape.children_ids_iter(false) {
                    nodes.push(*child_id);
                }
            }
        }

        // Invalidate changed tiles - old content stays visible until new tiles render
        self.surfaces.remove_cached_tiles(self.background_color);
        for tile in all_tiles {
            self.remove_cached_tile(tile);
        }
        performance::end_measure!("rebuild_tiles");
    }

    /*
     * Rebuild the tiles for the shapes that have been modified from the
     * last time this was executed.
     */
    pub fn rebuild_touched_tiles(&mut self, tree: ShapesPoolRef) {
        performance::begin_measure!("rebuild_touched_tiles");

        let ids = std::mem::take(&mut self.touched_ids);
        let prev_extrects = std::mem::take(&mut self.touched_prev_extrects);
        // Pan release sets `preserve_target` in `set_view_end`; don't reset it
        // here when no shapes changed, or the next render clears the canvas.
        if !ids.is_empty() {
            self.preserve_target_during_render = true;
            // A changed shape may show in any kept slice.
            self.clear_slices();
        }

        for shape_id in ids.iter() {
            if let Some(shape) = tree.get(shape_id) {
                if shape_id != &Uuid::nil() {
                    self.invalidate_shape_and_update_tiles(
                        shape,
                        tree,
                        prev_extrects.get(shape_id).copied(),
                    );
                }
            }
        }

        self.index_dependent_ancestors(&ids, tree);

        performance::end_measure!("rebuild_touched_tiles");
    }

    /// Re-indexes a set of shapes and evicts the cached tiles they dirty. Extrect caches
    /// are not dropped here: `State::touch_shape` and `rebuild_modifier_tiles` invalidate
    /// them at the source.
    pub fn update_tiles_shapes(&mut self, shape_ids: &[Uuid], tree: ShapesPoolRef) -> Result<()> {
        performance::begin_measure!("invalidate_and_update_tiles");
        for shape_id in shape_ids {
            if let Some(shape) = tree.get(shape_id) {
                self.invalidate_shape_and_update_tiles(shape, tree, None);
            }
        }
        performance::end_measure!("invalidate_and_update_tiles");
        Ok(())
    }

    /// old∪new∪indexed document coverage used to evict cached tiles after edits.
    fn dirty_doc_rect_for_shape(
        &mut self,
        shape: &Shape,
        tree: ShapesPoolRef,
        prev_extrect: Option<skia::Rect>,
    ) -> skia::Rect {
        let scale = self.get_scale();
        let new_extrect = self.get_cached_extrect(shape, tree, 1.0);
        let prev_extrect = prev_extrect.or_else(|| {
            tree.get_modifier(&shape.id)
                .and_then(|_| tree.get_raw(&shape.id).map(|raw| raw.extrect(tree, 1.0)))
        });
        let indexed = self
            .tiles
            .get_tiles_of(shape.id)
            .into_iter()
            .flatten()
            .fold(skia::Rect::new_empty(), |acc, tile| {
                tiles::join_nonempty(acc, tiles::get_tile_rect(*tile, scale))
            });
        tiles::union_edit_dirty_rect(prev_extrect, new_extrect, indexed)
    }

    fn invalidate_shape_and_update_tiles(
        &mut self,
        shape: &Shape,
        tree: ShapesPoolRef,
        prev_extrect: Option<skia::Rect>,
    ) {
        let dirty = self.dirty_doc_rect_for_shape(shape, tree, prev_extrect);
        let _ = self.update_shape_tiles(shape, tree);
        self.surfaces.invalidate_cached_tiles_intersecting(dirty);
    }

    fn index_dependent_ancestors(&mut self, ids: &HashSet<Uuid>, tree: ShapesPoolRef) {
        if ids.is_empty() {
            return;
        }

        let mut seen = HashSet::<Uuid>::new();

        for id in ids.iter() {
            for ancestor_id in tree.dependent_ancestor_ids(id) {
                if ids.contains(&ancestor_id) || !seen.insert(ancestor_id) {
                    break;
                }
                let Some(shape) = tree.get(&ancestor_id) else {
                    continue;
                };
                // A hidden ancestor paints nothing, but its parent may
                if shape.hidden() {
                    continue;
                }
                let _ = self.update_shape_tiles_incremental(shape, tree);
            }
        }
    }

    pub fn rebuild_modifier_tiles(
        &mut self,
        tree: ShapesPoolMutRef<'_>,
        ids: &[Uuid],
    ) -> Result<()> {
        // `set_modifiers` runs per pointer move, this runs once per rAF, so the ancestor
        // caches are dropped here. Must precede any read of their tile coverage below.
        for id in ids {
            tree.invalidate_ancestors_extrect(id);
        }

        if self.options.is_interactive_transform() {
            self.update_moving_tiles(ids, tree);
        } else {
            let ancestors = all_with_ancestors(ids, tree, false);
            self.update_tiles_shapes(&ancestors, tree)?;
        }
        Ok(())
    }

    /// Evicts each moved shape's previous-frame ∪ current coverage. Tiles it left
    /// before the previous frame were already repainted without it.
    fn update_moving_tiles(&mut self, ids: &[Uuid], tree: ShapesPoolRef) {
        let mut next = HashMap::with_capacity(ids.len());
        for id in ids {
            let Some(shape) = tree.get(id) else {
                continue;
            };
            let prev_extrect = self.moving_extrects.get(id).copied();
            self.invalidate_shape_and_update_tiles(shape, tree, prev_extrect);
            let extrect = self.get_cached_extrect(shape, tree, 1.0);
            next.insert(*id, extrect);
        }
        // Shapes that stopped moving (e.g. flex siblings no longer reflowed) leave their
        // last position behind and return to one painted without them; dropping them also
        // restarts their coverage if they re-enter.
        let previous = std::mem::replace(&mut self.moving_extrects, next);
        for (id, rect) in previous {
            if !self.moving_extrects.contains_key(&id) {
                self.surfaces.invalidate_cached_tiles_intersecting(rect);
                if let Some(shape) = tree.get(&id) {
                    let extrect = self.get_cached_extrect(shape, tree, 1.0);
                    self.surfaces.invalidate_cached_tiles_intersecting(extrect);
                }
            }
        }
    }

    pub fn get_scale(&self) -> f32 {
        // During export, use the export scale instead of the workspace zoom.
        if let Some((_, export_scale)) = self.export_context {
            return export_scale;
        }
        self.viewbox.get_scale()
    }

    pub fn zoom_changed(&self) -> bool {
        (self.viewbox.zoom - self.cached_viewbox.zoom).abs() > f32::EPSILON
    }

    pub fn mark_touched(&mut self, uuid: Uuid) {
        self.mark_touched_with_prev(uuid, None);
    }

    /// Marks a changed shape: its tiles are repainted and its display list
    /// items are listed afresh.
    pub fn mark_touched_with_prev(&mut self, uuid: Uuid, prev_extrect: Option<Rect>) {
        self.mark_displaylist_dirty(uuid);
        self.mark_repaint_with_prev(uuid, prev_extrect);
    }

    /// Marks a shape for repaint only. For a shape that still lists the same
    /// items but paints them elsewhere or in another order, as when its
    /// parent's children change.
    pub fn mark_repaint_with_prev(&mut self, uuid: Uuid, prev_extrect: Option<Rect>) {
        if self.touched_ids.insert(uuid) {
            if let Some(rect) = prev_extrect.filter(|r| !r.is_empty()) {
                self.touched_prev_extrects.insert(uuid, rect);
            }
        }
    }

    #[allow(dead_code)]
    pub fn clean_touched(&mut self) {
        self.touched_ids.clear();
        self.touched_prev_extrects.clear();
    }

    pub fn get_cached_extrect(&mut self, shape: &Shape, tree: ShapesPoolRef, scale: f32) -> Rect {
        shape.extrect(tree, scale)
    }

    pub fn set_view(&mut self, zoom: f32, x: f32, y: f32) {
        self.viewbox.set_all(zoom, x, y);
    }

    pub fn print_stats(&self) {
        self.stats.print();
    }

    pub fn prepare_context_loss_cleanup(&mut self) {
        // Drop cached GPU-backed snapshots before dropping the render state.
        self.clear_slices();
        self.surfaces.invalidate_tile_cache();
        // Mark context as abandoned so resource destructors avoid issuing
        // GL commands when the browser has already lost/restored the context.
        get_gpu_state().context.abandon();
    }

    pub fn free_gpu_resources(&mut self) {
        get_gpu_state().context.free_gpu_resources();
    }
}

#[cfg(test)]
mod tests {
    use super::DisplayListItem as Item;
    use super::*;
    use crate::shapes::{
        Bool, Fill, Frame, Group, Rect as RectType, ShadowStyle, SolidColor, StructureEntry,
        StructureEntryType,
    };
    use crate::state::ShapesPool;

    fn frame(clip: bool) -> Shape {
        let mut shape = Shape::new(Uuid::new_v4());
        shape.set_shape_type(Type::Frame(Frame::default()));
        shape.set_selrect(10.0, 20.0, 110.0, 120.0);
        shape.clip_content = clip;
        shape
    }

    fn group(masked: bool) -> Shape {
        let mut shape = Shape::new(Uuid::new_v4());
        shape.set_shape_type(Type::Group(Group { masked }));
        shape.set_selrect(10.0, 20.0, 110.0, 120.0);
        shape
    }

    fn rect() -> Shape {
        let mut shape = Shape::new(Uuid::new_v4());
        shape.set_shape_type(Type::Rect(RectType::default()));
        shape.set_selrect(10.0, 20.0, 110.0, 120.0);
        shape
    }

    /// Both exit passes of a masked group, in walker order.
    fn exit_masked_group(focus: &mut FocusMode, group: &Shape) {
        for visited_mask in [false, true] {
            if exit_closes_focus_scope(group, visited_mask) {
                focus.exit(&group.id);
            }
        }
    }

    #[test]
    fn a_masked_group_closes_its_focus_scope_on_the_mask_pass_only() {
        let masked = group(true);

        assert!(!exit_closes_focus_scope(&masked, false));
        assert!(exit_closes_focus_scope(&masked, true));
    }

    #[test]
    fn every_other_shape_closes_its_focus_scope_on_its_single_exit() {
        for shape in [frame(true), frame(false), group(false), rect()] {
            assert!(
                exit_closes_focus_scope(&shape, false),
                "{:?} exits once and must close its scope there",
                shape.shape_type
            );
        }
    }

    /// The mask shape renders between the two exit passes, so it must still be
    /// inside the group's focus scope.
    #[test]
    fn a_masked_group_leaves_the_focus_depth_as_it_found_it() {
        let masked = group(true);
        let mut focus = FocusMode::new();

        focus.enter(&masked.id);
        if exit_closes_focus_scope(&masked, false) {
            focus.exit(&masked.id);
        }
        assert!(focus.is_active(), "the mask pass renders inside the group");

        if exit_closes_focus_scope(&masked, true) {
            focus.exit(&masked.id);
        }
        assert!(!focus.is_active());
    }

    /// GH-11805: a clipped frame paints its border on exit, gated on the focus
    /// depth, so a masked group sibling must not eat a level of it.
    #[test]
    fn a_frame_keeps_its_focus_scope_after_a_masked_group_sibling() {
        let board = frame(true);
        let first = (frame(true), group(true));
        let second = (frame(true), group(true));

        let mut focus = FocusMode::new();
        focus.enter(&board.id);

        for (container, masked) in [&first, &second] {
            focus.enter(&container.id);
            focus.enter(&masked.id);
            exit_masked_group(&mut focus, masked);

            assert!(
                focus.is_active(),
                "the frame must still be in focus to draw its border"
            );
            focus.exit(&container.id);
        }

        assert!(focus.is_active(), "the board is still open");
        focus.exit(&board.id);
        assert!(!focus.is_active());
    }

    /// The mask shape is an alpha silhouette and must not inherit the group's
    /// fills, so the content pass is the one that pops.
    #[test]
    fn a_masked_group_pops_the_nested_stacks_on_the_content_pass_only() {
        let masked = group(true);

        assert!(exit_pops_nested_stacks(&masked, false));
        assert!(!exit_pops_nested_stacks(&masked, true));
    }

    #[test]
    fn a_masked_group_leaves_the_nested_stacks_as_it_found_them() {
        let board = frame(true);
        let masked = group(true);
        let mut nested_fills: Vec<Vec<Fill>> = vec![];

        nested_fills.push(board.fills.to_vec());
        let depth_inside_the_board = nested_fills.len();

        nested_fills.push(masked.fills.to_vec());
        for visited_mask in [false, true] {
            if exit_pops_nested_stacks(&masked, visited_mask) {
                nested_fills.pop();
            }
        }

        assert_eq!(nested_fills.len(), depth_inside_the_board);
    }

    #[test]
    fn only_the_content_pass_draws_strokes_over_children() {
        let masked = group(true);

        assert!(exit_draws_strokes_over_children(&masked, false));
        assert!(!exit_draws_strokes_over_children(&masked, true));
    }

    #[test]
    fn append_child_clip_leaves_the_stack_alone_for_a_non_clipping_shape() {
        let shape = frame(false);
        assert!(NodeRenderState::append_child_clip(&shape, None, None, None).is_none());

        let existing: ClipStack = vec![(
            Rect::from_ltrb(0.0, 0.0, 10.0, 10.0),
            None,
            Matrix::new_identity(),
        )];
        let stack = NodeRenderState::append_child_clip(&shape, Some(existing), None, None)
            .expect("the incoming stack is returned as-is");
        assert_eq!(stack.len(), 1);
    }

    #[test]
    fn append_child_clip_adds_the_selrect_of_a_clipping_shape() {
        let shape = frame(true);
        let stack = NodeRenderState::append_child_clip(&shape, None, None, None)
            .expect("a clipping shape starts a stack");

        assert_eq!(stack.len(), 1);
        assert_eq!(stack[0].0, shape.selrect());
    }

    #[test]
    fn append_child_clip_stacks_nested_clips() {
        let outer = frame(true);
        let mut inner = frame(true);
        inner.set_selrect(30.0, 40.0, 60.0, 70.0);

        let stack = NodeRenderState::append_child_clip(&outer, None, None, None);
        let stack = NodeRenderState::append_child_clip(&inner, stack, None, None)
            .expect("both clips are kept");

        assert_eq!(stack.len(), 2);
        assert_eq!(stack[0].0, outer.selrect());
        assert_eq!(stack[1].0, inner.selrect());
    }

    /// The silhouette recursion and the main walker must narrow the clip by the
    /// same rule, or a drop shadow stops matching the shape that casts it.
    #[test]
    fn append_child_clip_agrees_with_get_children_clip_bounds() {
        let mut masked = Shape::new(Uuid::new_v4());
        masked.set_shape_type(Type::Group(Group { masked: true }));
        masked.set_selrect(0.0, 0.0, 50.0, 50.0);

        for shape in [frame(true), frame(false), masked] {
            for clip_inset in [None, Some(2.0)] {
                let node = NodeRenderState {
                    id: Uuid::new_v4(),
                    visited_children: false,
                    clip_bounds: None,
                    visited_mask: false,
                    mask: false,
                    flattened: false,
                };

                let walker = node.get_children_clip_bounds(&shape, None, clip_inset);
                let silhouette = NodeRenderState::append_child_clip(&shape, None, None, clip_inset);

                assert_eq!(
                    walker.as_ref().map(|s| s.len()),
                    silhouette.as_ref().map(|s| s.len())
                );
                assert_eq!(
                    walker.map(|s| s[0].0),
                    silhouette.map(|s| s[0].0),
                    "clip rect disagreement for {:?} inset {clip_inset:?}",
                    shape.shape_type
                );
            }
        }
    }

    #[test]
    fn append_child_clip_applies_the_inset() {
        let mut shape = Shape::new(Uuid::new_v4());
        shape.set_shape_type(Type::Rect(RectType::default()));
        shape.set_selrect(0.0, 0.0, 100.0, 100.0);
        shape.clip_content = true;

        let stack = NodeRenderState::append_child_clip(&shape, None, None, Some(2.0))
            .expect("a clipping shape starts a stack");

        assert_eq!(stack[0].0, Rect::from_ltrb(2.0, 2.0, 98.0, 98.0));
    }

    #[test]
    fn finds_a_visible_nested_background_blur_in_the_tiles_it_touches() {
        // A board holding a rect with a background blur at (300, 300)-(400, 400).
        let mut pool = ShapesPool::new();
        pool.initialize(2);
        let board = Uuid::new_v4();
        let glass = Uuid::new_v4();
        {
            let shape = pool.add_shape(board);
            shape.set_shape_type(Type::Frame(Frame::default()));
            shape.set_selrect(0.0, 0.0, 1000.0, 1000.0);
            shape.add_child(glass);
        }
        {
            let shape = pool.add_shape(glass);
            shape.set_shape_type(Type::Rect(RectType::default()));
            shape.set_selrect(300.0, 300.0, 400.0, 400.0);
            shape.set_parent(board);
        }
        let blur = |value| Some(Blur::new(BlurType::BackgroundBlur, false, value));
        let touching = Rect::from_xywh(256.0, 256.0, 256.0, 256.0);
        let away = Rect::from_xywh(512.0, 512.0, 256.0, 256.0);
        let reach = |pool: &ShapesPool, tile| {
            RenderState::background_blur_in_tile(pool, [board], tile, 2.0, 256.0)
        };
        let found = |pool: &ShapesPool, tile| reach(pool, tile).is_some();
        let set_hidden = |pool: &mut ShapesPool, id, hidden| {
            pool.get_mut(id).expect("shape").set_hidden(hidden);
        };
        let set_blur = |pool: &mut ShapesPool, blur| {
            pool.get_mut(&glass)
                .expect("glass")
                .set_background_blur(blur);
        };

        set_blur(&mut pool, blur(10.0));
        assert!(found(&pool, touching));
        assert!(!found(&pool, away));

        set_hidden(&mut pool, &glass, true);
        assert!(!found(&pool, touching), "hidden shape");
        set_hidden(&mut pool, &glass, false);

        set_hidden(&mut pool, &board, true);
        assert!(!found(&pool, touching), "hidden board");
        set_hidden(&mut pool, &board, false);

        // The reach grows with the blur, up to the margin (256 / 2).
        let small = reach(&pool, touching).expect("small blur");
        set_blur(&mut pool, blur(40.0));
        assert!(reach(&pool, touching).expect("larger blur") > small);
        set_blur(&mut pool, blur(1000.0));
        assert_eq!(reach(&pool, touching), Some(128.0));
    }

    /// Adds a shape at (10, 20)-(110, 120) as the last child of `parent`. It
    /// does not clip its children: a new `Shape` does, so tests opt in.
    fn add_shape(pool: &mut ShapesPool, parent: Option<Uuid>, shape_type: Type) -> Uuid {
        let id = Uuid::new_v4();
        let shape = pool.add_shape(id);
        shape.set_shape_type(shape_type);
        shape.set_selrect(10.0, 20.0, 110.0, 120.0);
        shape.set_clip(false);
        if let Some(parent) = parent {
            shape.set_parent(parent);
            pool.get_mut(&parent).expect("parent").add_child(id);
        }
        id
    }

    fn frame_type() -> Type {
        Type::Frame(Frame::default())
    }

    fn rect_type() -> Type {
        Type::Rect(RectType::default())
    }

    fn masked_group_type() -> Type {
        Type::Group(Group { masked: true })
    }

    fn drop_shadow(offset: (f32, f32)) -> Shadow {
        Shadow::new(
            skia::Color::BLACK,
            0.0,
            0.0,
            offset,
            ShadowStyle::Drop,
            false,
        )
    }

    fn layer_blur(value: f32) -> Option<Blur> {
        Some(Blur::new(BlurType::LayerBlur, false, value))
    }

    fn culled(pool: &ShapesPool, id: &Uuid, mask: bool, area: Rect, scale: f32) -> bool {
        shape_is_culled(pool.get(id).expect("shape"), pool, mask, area, scale)
    }

    /// A display list built from nothing.
    fn build(pool: &ShapesPool, roots: &[Uuid]) -> Vec<Item> {
        RenderState::build_displaylist(pool, roots, &[], &HashSet::new())
    }

    /// A display list built from `old`, with `changed` marked as changed.
    fn rebuild(pool: &ShapesPool, roots: &[Uuid], old: &[Item], changed: &[Uuid]) -> Vec<Item> {
        let changed = changed.iter().copied().collect();
        RenderState::build_displaylist(pool, roots, old, &changed)
    }

    #[test]
    fn a_leaf_is_listed_as_a_header_and_its_shape() {
        let mut pool = ShapesPool::new();
        let leaf = add_shape(&mut pool, None, rect_type());

        assert_eq!(
            build(&pool, &[leaf]),
            vec![
                Item::Cull {
                    id: leaf,
                    len: 1,
                    mask: false
                },
                Item::Shape { id: leaf },
            ]
        );
    }

    #[test]
    fn a_header_spans_the_whole_subtree_of_its_shape() {
        let mut pool = ShapesPool::new();
        let board = add_shape(&mut pool, None, frame_type());
        pool.get_mut(&board).expect("board").set_clip(true);
        let first = add_shape(&mut pool, Some(board), rect_type());
        let second = add_shape(&mut pool, Some(board), rect_type());
        let leaf = |id| Item::Cull {
            id,
            len: 1,
            mask: false,
        };

        assert_eq!(
            build(&pool, &[board]),
            vec![
                Item::Cull {
                    id: board,
                    len: 10,
                    mask: false
                },
                Item::Open { id: board },
                Item::Shape { id: board },
                Item::SaveClip(board),
                leaf(first),
                Item::Shape { id: first },
                leaf(second),
                Item::Shape { id: second },
                Item::Restore,
                Item::Stroke { id: board },
                Item::Close,
            ]
        );
    }

    /// Rendering jumps `len` items from a header it culls. The jump must
    /// leave the canvas and the nested stacks as it found them.
    #[test]
    fn every_header_range_closes_exactly_what_it_opens() {
        // board (clips, half opacity)
        //   masked group: mask, content
        //   rect with a drop shadow
        //   frame with a layer blur: rect
        let mut pool = ShapesPool::new();
        let board = add_shape(&mut pool, None, frame_type());
        {
            let shape = pool.get_mut(&board).expect("board");
            shape.set_clip(true);
            shape.set_opacity(0.5);
        }
        let masked = add_shape(&mut pool, Some(board), masked_group_type());
        add_shape(&mut pool, Some(masked), rect_type());
        add_shape(&mut pool, Some(masked), rect_type());
        let shadowed = add_shape(&mut pool, Some(board), rect_type());
        pool.get_mut(&shadowed)
            .expect("rect")
            .add_shadow(drop_shadow((4.0, 4.0)));
        let blurred = add_shape(&mut pool, Some(board), frame_type());
        {
            let shape = pool.get_mut(&blurred).expect("frame");
            shape.set_clip(true);
            shape.set_blur(layer_blur(8.0));
        }
        add_shape(&mut pool, Some(blurred), rect_type());

        let list = build(&pool, &[board]);

        let mut headers = 0;
        for (index, item) in list.iter().enumerate() {
            let Item::Cull { id, len, .. } = *item else {
                continue;
            };
            headers += 1;
            let range = &list[index + 1..index + 1 + len as usize];
            let (mut saves, mut opens) = (0, 0);
            for item in range {
                match item {
                    Item::SaveLayer { .. } | Item::SaveClip(_) => saves += 1,
                    Item::Restore => saves -= 1,
                    Item::Open { .. } => opens += 1,
                    Item::Close => opens -= 1,
                    _ => {}
                }
                assert!(
                    saves >= 0 && opens >= 0,
                    "a range closes only what it opened"
                );
            }
            assert_eq!((saves, opens), (0, 0), "the range of {id:?}");
            assert!(
                range.contains(&Item::Shape { id }),
                "a range holds its own shape"
            );
        }
        assert_eq!(headers, 7, "one header for each shape");
    }

    #[test]
    fn a_masked_group_lists_its_layers_and_marks_its_mask() {
        let mut pool = ShapesPool::new();
        let masked = add_shape(&mut pool, None, masked_group_type());
        let mask = add_shape(&mut pool, Some(masked), rect_type());
        let content = add_shape(&mut pool, Some(masked), rect_type());
        let layer = |blend, filter| Item::SaveLayer {
            alpha: 1.0,
            blend,
            filter,
        };

        assert_eq!(
            build(&pool, &[masked]),
            vec![
                Item::Cull {
                    id: masked,
                    len: 13,
                    mask: false
                },
                Item::Open { id: masked },
                layer(skia::BlendMode::SrcOver, LayerFilter::MaskedGroup(masked)),
                layer(skia::BlendMode::SrcOver, LayerFilter::None),
                Item::Shape { id: masked },
                Item::Cull {
                    id: content,
                    len: 1,
                    mask: false
                },
                Item::Shape { id: content },
                layer(skia::BlendMode::DstIn, LayerFilter::None),
                Item::Cull {
                    id: mask,
                    len: 1,
                    mask: true
                },
                Item::Shape { id: mask },
                Item::Restore,
                Item::Restore,
                Item::Restore,
                Item::Close,
            ]
        );
    }

    /// The blur's radius is read at render time, so neither a zoom nor a drag
    /// that scales the frame's content needs the list built again.
    #[test]
    fn a_frame_layer_blur_is_listed_by_its_frame() {
        let mut pool = ShapesPool::new();
        let board = add_shape(&mut pool, None, frame_type());
        {
            let shape = pool.get_mut(&board).expect("board");
            shape.set_clip(true);
            shape.set_blur(layer_blur(8.0));
        }

        let list = build(&pool, &[board]);

        assert!(list.contains(&Item::SaveLayer {
            alpha: 1.0,
            blend: skia::BlendMode::SrcOver,
            filter: LayerFilter::FrameBlur(board),
        }));
    }

    /// Whether a shadow is big enough to see depends on the zoom, so that is
    /// decided at render time. The list holds it at every zoom.
    #[test]
    fn a_drop_shadow_is_listed_however_small() {
        let mut pool = ShapesPool::new();
        let leaf = add_shape(&mut pool, None, rect_type());
        pool.get_mut(&leaf)
            .expect("rect")
            .add_shadow(drop_shadow((0.01, 0.01)));

        assert_eq!(
            build(&pool, &[leaf]),
            vec![
                Item::Cull {
                    id: leaf,
                    len: 2,
                    mask: false
                },
                Item::DropShadow { id: leaf },
                Item::Shape { id: leaf },
            ]
        );
    }

    /// A frame's layer blur must not blur its own drop shadow, so the shadow
    /// goes before the background blur and the layer. Otherwise it goes after
    /// the background blur.
    #[test]
    fn a_drop_shadow_is_listed_around_the_background_blur() {
        let background_blur = Some(Blur::new(BlurType::BackgroundBlur, false, 4.0));
        let mut pool = ShapesPool::new();
        let plain = add_shape(&mut pool, None, frame_type());
        let blurred = add_shape(&mut pool, None, frame_type());
        for id in [plain, blurred] {
            let shape = pool.get_mut(&id).expect("frame");
            shape.set_clip(true);
            shape.add_shadow(drop_shadow((4.0, 4.0)));
            shape.set_background_blur(background_blur);
        }
        pool.get_mut(&blurred)
            .expect("frame")
            .set_blur(layer_blur(8.0));
        let effects = |id| {
            build(&pool, &[id])
                .into_iter()
                .filter(|item| {
                    matches!(item, Item::DropShadow { .. } | Item::BackgroundBlur { .. })
                })
                .collect::<Vec<_>>()
        };

        assert_eq!(
            effects(plain),
            vec![
                Item::BackgroundBlur { id: plain },
                Item::DropShadow { id: plain }
            ]
        );
        assert_eq!(
            effects(blurred),
            vec![
                Item::DropShadow { id: blurred },
                Item::BackgroundBlur { id: blurred }
            ]
        );
    }

    #[test]
    fn a_plain_shape_is_culled_by_its_selrect() {
        let mut pool = ShapesPool::new();
        let leaf = add_shape(&mut pool, None, rect_type());
        let touching = Rect::from_ltrb(100.0, 100.0, 200.0, 200.0);
        let away = Rect::from_ltrb(200.0, 200.0, 300.0, 300.0);

        assert!(!culled(&pool, &leaf, false, touching, 1.0));
        assert!(culled(&pool, &leaf, false, away, 1.0));
    }

    #[test]
    fn a_shape_with_effects_is_culled_by_its_extrect() {
        let mut pool = ShapesPool::new();
        let leaf = add_shape(&mut pool, None, rect_type());
        pool.get_mut(&leaf)
            .expect("rect")
            .add_shadow(drop_shadow((200.0, 0.0)));
        // Right of the selrect, where only the shadow falls.
        let under_shadow = Rect::from_ltrb(250.0, 20.0, 300.0, 120.0);
        let away = Rect::from_ltrb(400.0, 20.0, 450.0, 120.0);

        assert!(!culled(&pool, &leaf, false, under_shadow, 1.0));
        assert!(culled(&pool, &leaf, false, away, 1.0));
    }

    #[test]
    fn a_board_is_culled_by_its_extrect_with_overflowing_children() {
        let mut pool = ShapesPool::new();
        let board = add_shape(&mut pool, None, frame_type());
        let child = add_shape(&mut pool, Some(board), rect_type());
        pool.get_mut(&child)
            .expect("child")
            .set_selrect(500.0, 500.0, 600.0, 600.0);
        let over_child = Rect::from_ltrb(450.0, 450.0, 650.0, 650.0);
        let away = Rect::from_ltrb(700.0, 700.0, 800.0, 800.0);

        assert!(!culled(&pool, &board, false, over_child, 1.0));
        assert!(culled(&pool, &board, false, away, 1.0));
    }

    #[test]
    fn a_hidden_shape_is_culled_wherever_it_is() {
        let mut pool = ShapesPool::new();
        let leaf = add_shape(&mut pool, None, rect_type());
        let touching = Rect::from_ltrb(0.0, 0.0, 200.0, 200.0);
        assert!(!culled(&pool, &leaf, false, touching, 1.0));

        pool.get_mut(&leaf).expect("rect").set_hidden(true);

        assert!(culled(&pool, &leaf, false, touching, 1.0));
    }

    #[test]
    fn a_shape_too_small_to_see_is_culled() {
        let mut pool = ShapesPool::new();
        let leaf = add_shape(&mut pool, None, rect_type());
        let touching = Rect::from_ltrb(0.0, 0.0, 200.0, 200.0);

        // 100 document px wide: 10 device px at 0.1, 1 device px at 0.01.
        assert!(!culled(&pool, &leaf, false, touching, 0.1));
        assert!(culled(&pool, &leaf, false, touching, 0.01));
    }

    /// The mask shapes the whole group, so it is drawn even where it misses
    /// the tile or is too small to see.
    #[test]
    fn a_mask_is_only_culled_when_hidden() {
        let mut pool = ShapesPool::new();
        let mask = add_shape(&mut pool, None, rect_type());
        let away = Rect::from_ltrb(200.0, 200.0, 300.0, 300.0);

        assert!(!culled(&pool, &mask, true, away, 1.0));
        assert!(!culled(&pool, &mask, true, away, 0.01));

        pool.get_mut(&mask).expect("mask").set_hidden(true);

        assert!(culled(&pool, &mask, true, away, 1.0));
    }

    fn add_drop_shadow(pool: &mut ShapesPool, id: &Uuid) {
        pool.get_mut(id)
            .expect("shape")
            .add_shadow(drop_shadow((4.0, 4.0)));
    }

    fn set_children(pool: &mut ShapesPool, parent: &Uuid, children: &[Uuid]) {
        pool.get_mut(parent).expect("parent").children = children.to_vec();
        for child in children {
            pool.get_mut(child).expect("child").set_parent(*parent);
        }
    }

    #[test]
    fn a_rebuild_with_nothing_changed_gives_the_old_list() {
        let mut pool = ShapesPool::new();
        let board = add_shape(&mut pool, None, frame_type());
        let group = add_shape(&mut pool, Some(board), masked_group_type());
        add_shape(&mut pool, Some(group), rect_type());
        add_shape(&mut pool, Some(group), rect_type());
        let leaf = add_shape(&mut pool, None, rect_type());
        let old = build(&pool, &[board, leaf]);

        assert_eq!(rebuild(&pool, &[board, leaf], &old, &[]), old);
    }

    /// A rebuild reads a shape again only when told it changed. The rest of
    /// the old list is copied, which is the point of keeping it.
    #[test]
    fn a_shape_not_marked_as_changed_keeps_its_old_range() {
        let mut pool = ShapesPool::new();
        let board = add_shape(&mut pool, None, frame_type());
        let leaf = add_shape(&mut pool, Some(board), rect_type());
        let old = build(&pool, &[board]);

        add_drop_shadow(&mut pool, &leaf);

        assert_eq!(rebuild(&pool, &[board], &old, &[]), old);
        assert_ne!(build(&pool, &[board]), old);
    }

    #[test]
    fn a_changed_shape_is_listed_afresh_and_its_siblings_are_copied() {
        let mut pool = ShapesPool::new();
        let board = add_shape(&mut pool, None, frame_type());
        let first = add_shape(&mut pool, Some(board), rect_type());
        let second = add_shape(&mut pool, Some(board), rect_type());
        let old = build(&pool, &[board]);

        add_drop_shadow(&mut pool, &first);
        add_drop_shadow(&mut pool, &second);
        let list = rebuild(&pool, &[board], &old, &[first]);

        assert!(list.contains(&Item::DropShadow { id: first }));
        assert!(
            !list.contains(&Item::DropShadow { id: second }),
            "the sibling was not marked, so its old range is copied"
        );
    }

    /// Only the changed shape is marked. The rebuild has to find its way down
    /// to it through ancestors that are not marked themselves.
    #[test]
    fn a_change_deep_in_the_tree_is_reached_through_its_ancestors() {
        let mut pool = ShapesPool::new();
        let board = add_shape(&mut pool, None, frame_type());
        let other = add_shape(&mut pool, None, frame_type());
        let inner = add_shape(&mut pool, Some(board), frame_type());
        let leaf = add_shape(&mut pool, Some(inner), rect_type());
        add_shape(&mut pool, Some(other), rect_type());
        let roots = [board, other];
        let old = build(&pool, &roots);

        add_drop_shadow(&mut pool, &leaf);

        assert_eq!(rebuild(&pool, &roots, &old, &[leaf]), build(&pool, &roots));
    }

    #[test]
    fn a_parent_marked_as_changed_lists_its_children_in_their_new_order() {
        let mut pool = ShapesPool::new();
        let board = add_shape(&mut pool, None, frame_type());
        let first = add_shape(&mut pool, Some(board), rect_type());
        let second = add_shape(&mut pool, Some(board), frame_type());
        let third = add_shape(&mut pool, Some(board), rect_type());
        add_shape(&mut pool, Some(second), rect_type());
        let old = build(&pool, &[board]);

        // `first` goes, a new shape comes in, and the rest swap places.
        let added = add_shape(&mut pool, None, rect_type());
        set_children(&mut pool, &board, &[third, added, second]);
        let list = rebuild(&pool, &[board], &old, &[board]);

        assert_eq!(list, build(&pool, &[board]));
        assert!(!list.contains(&Item::Shape { id: first }));
    }

    #[test]
    fn a_shape_moved_to_another_parent_is_listed_there_only() {
        let mut pool = ShapesPool::new();
        let from = add_shape(&mut pool, None, frame_type());
        let to = add_shape(&mut pool, None, frame_type());
        let moved = add_shape(&mut pool, Some(from), frame_type());
        add_shape(&mut pool, Some(moved), rect_type());
        add_shape(&mut pool, Some(to), rect_type());
        let roots = [from, to];
        let old = build(&pool, &roots);

        let stays = pool.get(&to).expect("board").children.clone();
        set_children(&mut pool, &from, &[]);
        set_children(&mut pool, &to, &[stays[0], moved]);
        let list = rebuild(&pool, &roots, &old, &[from, to]);

        assert_eq!(list, build(&pool, &roots));
        let listed = list
            .iter()
            .filter(|item| **item == Item::Shape { id: moved })
            .count();
        assert_eq!(listed, 1);
    }

    /// The first child of a masked group is its mask. Whether a child is the
    /// mask is the parent's business, so a copied range takes the new flag.
    #[test]
    fn a_copied_range_takes_its_new_mask_flag() {
        let mut pool = ShapesPool::new();
        let group = add_shape(&mut pool, None, Type::Group(Group { masked: false }));
        let first = add_shape(&mut pool, Some(group), rect_type());
        add_shape(&mut pool, Some(group), rect_type());
        let old = build(&pool, &[group]);

        pool.get_mut(&group)
            .expect("group")
            .set_shape_type(masked_group_type());
        let list = rebuild(&pool, &[group], &old, &[group]);

        assert_eq!(list, build(&pool, &[group]));
        assert!(list.contains(&Item::Cull {
            id: first,
            len: 1,
            mask: true
        }));
    }

    #[test]
    fn new_roots_keep_the_ranges_of_the_old_roots_among_them() {
        let mut pool = ShapesPool::new();
        let dropped = add_shape(&mut pool, None, frame_type());
        let kept = add_shape(&mut pool, None, frame_type());
        let leaf = add_shape(&mut pool, Some(kept), rect_type());
        add_shape(&mut pool, Some(dropped), rect_type());
        let old = build(&pool, &[dropped, kept]);

        let added = add_shape(&mut pool, None, rect_type());
        add_drop_shadow(&mut pool, &leaf);
        let list = rebuild(&pool, &[added, kept], &old, &[]);

        assert!(!list.contains(&Item::Shape { id: dropped }));
        assert!(list.contains(&Item::Shape { id: added }));
        assert!(
            !list.contains(&Item::DropShadow { id: leaf }),
            "the kept root was not marked, so its old range is copied"
        );
    }

    /// A reparent preview moves a child with structure modifiers alone: the
    /// committed children stay as they were. Both parents are marked when the
    /// preview is set, and again when it is cleaned.
    #[test]
    fn a_reparent_preview_is_listed_and_then_taken_back() {
        let mut pool = ShapesPool::new();
        let from = add_shape(&mut pool, None, frame_type());
        let to = add_shape(&mut pool, None, frame_type());
        let moved = add_shape(&mut pool, Some(from), rect_type());
        add_shape(&mut pool, Some(to), rect_type());
        let roots = [from, to];
        let committed = build(&pool, &roots);

        let entry = |entry_type, parent| StructureEntry::new(entry_type, 0, parent, moved, 0.0);
        pool.set_structure(HashMap::from([
            (from, vec![entry(StructureEntryType::RemoveChild, from)]),
            (to, vec![entry(StructureEntryType::AddChild, to)]),
        ]));
        let parents = pool.structure_ids();
        let preview = rebuild(&pool, &roots, &committed, &parents);

        assert_eq!(preview, build(&pool, &roots));
        assert_ne!(preview, committed);

        pool.clean_all();

        assert_eq!(rebuild(&pool, &roots, &preview, &parents), committed);
    }

    /// Where `id`'s items sit in `list`.
    fn range_of(list: &[Item], id: Uuid) -> ItemRange {
        let start = list
            .iter()
            .position(|item| matches!(item, Item::Cull { id: listed, .. } if *listed == id))
            .expect("the shape is listed");
        let Item::Cull { len, .. } = list[start] else {
            unreachable!()
        };
        start..start + 1 + len as usize
    }

    #[test]
    fn a_transform_is_cut_around_the_moved_shape() {
        let mut pool = ShapesPool::new();
        let board = add_shape(&mut pool, None, frame_type());
        pool.get_mut(&board).expect("board").set_clip(true);
        add_shape(&mut pool, Some(board), rect_type());
        let moved = add_shape(&mut pool, Some(board), rect_type());
        add_shape(&mut pool, Some(board), rect_type());
        let list = build(&pool, &[board]);

        let cut = slice_cut(&pool, &list, &[moved], false).expect("a cut");

        assert_eq!(cut.range, range_of(&list, moved));
        assert_eq!(cut.ancestors, vec![range_of(&list, board).start]);
    }

    /// A slice cannot start inside an open layer, so the cut goes around the
    /// outermost ancestor that draws into one.
    #[test]
    fn a_cut_moves_out_to_the_outermost_layer() {
        let mut pool = ShapesPool::new();
        let root = add_shape(&mut pool, None, frame_type());
        let outer = add_shape(&mut pool, Some(root), frame_type());
        let inner = add_shape(&mut pool, Some(outer), frame_type());
        let moved = add_shape(&mut pool, Some(inner), rect_type());
        for id in [outer, inner] {
            pool.get_mut(&id).expect("frame").set_opacity(0.5);
        }
        let list = build(&pool, &[root]);

        let cut = slice_cut(&pool, &list, &[moved], false).expect("a cut");

        assert_eq!(cut.range, range_of(&list, outer));
        assert_eq!(cut.ancestors, vec![range_of(&list, root).start]);
    }

    /// A masked group draws into a layer, so moving its mask or its content
    /// cuts around the whole group.
    #[test]
    fn a_cut_goes_around_a_masked_group() {
        let mut pool = ShapesPool::new();
        let masked = add_shape(&mut pool, None, masked_group_type());
        let mask = add_shape(&mut pool, Some(masked), rect_type());
        let content = add_shape(&mut pool, Some(masked), rect_type());
        let list = build(&pool, &[masked]);

        for moved in [mask, content] {
            let cut = slice_cut(&pool, &list, &[moved], false).expect("a cut");
            assert_eq!(cut.range, 0..list.len());
            assert!(cut.ancestors.is_empty());
        }
    }

    /// A bool is drawn from its children as one path: they have no items of
    /// their own to cut around.
    #[test]
    fn a_cut_goes_around_a_bool() {
        let mut pool = ShapesPool::new();
        let board = add_shape(&mut pool, None, frame_type());
        let bool_shape = add_shape(&mut pool, Some(board), Type::Bool(Bool::default()));
        let operand = add_shape(&mut pool, Some(bool_shape), rect_type());
        let list = build(&pool, &[board]);

        let cut = slice_cut(&pool, &list, &[operand], false).expect("a cut");

        assert_eq!(cut.range, range_of(&list, bool_shape));
    }

    /// A group casts the shadow of its children, and that shadow is drawn
    /// before them: cut inside the group, it would stay behind in the slice
    /// below while a child moves.
    #[test]
    fn a_cut_goes_around_a_group_that_casts_its_childrens_shadow() {
        let mut pool = ShapesPool::new();
        let board = add_shape(&mut pool, None, frame_type());
        let group = add_shape(&mut pool, Some(board), Type::Group(Group::default()));
        let moved = add_shape(&mut pool, Some(group), rect_type());
        pool.get_mut(&group)
            .expect("group")
            .add_shadow(drop_shadow((4.0, 4.0)));
        let list = build(&pool, &[board]);

        let cut = slice_cut(&pool, &list, &[moved], true).expect("a cut");
        assert_eq!(cut.range, range_of(&list, group));

        // A render that draws no shadows can cut inside the group.
        let cut = slice_cut(&pool, &list, &[moved], false).expect("a cut");
        assert_eq!(cut.range, range_of(&list, moved));
    }

    /// A filled board that clips its children casts the shadow of its own
    /// geometry, whatever its children do.
    #[test]
    fn a_cut_goes_inside_a_board_that_casts_its_own_shadow() {
        let mut pool = ShapesPool::new();
        let board = add_shape(&mut pool, None, frame_type());
        let moved = add_shape(&mut pool, Some(board), rect_type());
        let fill = crate::shapes::Fill::Solid(crate::shapes::SolidColor(skia::Color::WHITE));
        let shape = pool.get_mut(&board).expect("board");
        shape.set_clip(true);
        shape.add_fill(fill);
        shape.add_shadow(drop_shadow((4.0, 4.0)));
        let list = build(&pool, &[board]);

        let cut = slice_cut(&pool, &list, &[moved], true).expect("a cut");
        assert_eq!(cut.range, range_of(&list, moved));

        // Once a child casts a shadow too, the board's shadow follows it.
        pool.get_mut(&moved)
            .expect("moved")
            .add_shadow(drop_shadow((4.0, 4.0)));
        let list = build(&pool, &[board]);

        let cut = slice_cut(&pool, &list, &[moved], true).expect("a cut");
        assert_eq!(cut.range, range_of(&list, board));
    }

    #[test]
    fn several_moved_shapes_are_cut_around_their_common_ancestor() {
        let mut pool = ShapesPool::new();
        let board = add_shape(&mut pool, None, frame_type());
        let other = add_shape(&mut pool, None, frame_type());
        let layout = add_shape(&mut pool, Some(board), frame_type());
        let first = add_shape(&mut pool, Some(layout), rect_type());
        let second = add_shape(&mut pool, Some(layout), rect_type());
        let apart = add_shape(&mut pool, Some(other), rect_type());
        let list = build(&pool, &[board, other]);

        let cut = slice_cut(&pool, &list, &[first, second], false).expect("a cut");
        assert_eq!(cut.range, range_of(&list, layout));

        // A shape and its own container: the container holds both.
        let cut = slice_cut(&pool, &list, &[first, layout], false).expect("a cut");
        assert_eq!(cut.range, range_of(&list, layout));

        // Nothing but the page holds these two.
        assert_eq!(slice_cut(&pool, &list, &[first, apart], false), None);
        assert_eq!(slice_cut(&pool, &list, &[], false), None);
    }

    /// During a reparent preview the list holds the shape under its new
    /// parent, while its `parent_id` still names the old one.
    #[test]
    fn a_reparent_preview_is_cut_under_the_new_parent() {
        let mut pool = ShapesPool::new();
        let from = add_shape(&mut pool, None, frame_type());
        let to = add_shape(&mut pool, None, frame_type());
        let moved = add_shape(&mut pool, Some(from), rect_type());
        let roots = [from, to];
        let entry = |entry_type, parent| StructureEntry::new(entry_type, 0, parent, moved, 0.0);
        pool.set_structure(HashMap::from([
            (from, vec![entry(StructureEntryType::RemoveChild, from)]),
            (to, vec![entry(StructureEntryType::AddChild, to)]),
        ]));
        let list = build(&pool, &roots);

        let cut = slice_cut(&pool, &list, &[moved], false).expect("a cut");

        assert_eq!(cut.range, range_of(&list, moved));
        assert_eq!(cut.ancestors, vec![range_of(&list, to).start]);
    }

    /// A background blur reads what is drawn under it. Above the cut it reads
    /// the moving shapes; below it, or on a moving shape, it does not.
    #[test]
    fn background_blurs_are_found_on_either_side_of_a_cut() {
        let mut pool = ShapesPool::new();
        let board = add_shape(&mut pool, None, frame_type());
        let under = add_shape(&mut pool, Some(board), rect_type());
        let moved = add_shape(&mut pool, Some(board), rect_type());
        let over = add_shape(&mut pool, Some(board), rect_type());
        let blur = Some(crate::shapes::Blur::new(
            crate::shapes::BlurType::BackgroundBlur,
            false,
            10.0,
        ));
        for id in [under, over] {
            pool.get_mut(&id).expect("shape").set_background_blur(blur);
        }
        let list = build(&pool, &[board]);
        let cut = slice_cut(&pool, &list, &[moved], false).expect("a cut");

        assert_eq!(
            background_blurs(&list[cut.range.end..]),
            vec![(over, false)]
        );
        assert!(background_blurs(&list[cut.range.clone()]).is_empty());
        assert_eq!(
            background_blurs(&list[..cut.range.start]),
            vec![(under, false)]
        );

        pool.get_mut(&moved)
            .expect("moved")
            .set_background_blur(blur);
        let list = build(&pool, &[board]);
        let cut = slice_cut(&pool, &list, &[moved], false).expect("a cut");

        assert_eq!(
            background_blurs(&list[cut.range.clone()]),
            vec![(moved, false)]
        );
    }

    /// A background blur reads what lies under it, and so does a layer that
    /// blends with its backdrop, unless another layer holds them.
    #[test]
    fn backdrop_readers_are_blurs_and_blending_layers_outside_other_layers() {
        let layer = |blend| Item::SaveLayer {
            alpha: 1.0,
            blend,
            filter: LayerFilter::None,
        };
        let [a, b, c, d, e] = [(); 5].map(|_| Uuid::new_v4());
        let normal = layer(skia::BlendMode::SrcOver);
        let multiply = layer(skia::BlendMode::Multiply);
        let header = |id, len| Item::Cull {
            id,
            len,
            mask: false,
        };
        let list = [
            header(a, 3),
            multiply,
            Item::Shape { id: a },
            Item::Restore,
            // Inside another layer it blends with that layer alone.
            header(b, 5),
            normal,
            multiply,
            Item::Shape { id: b },
            Item::Restore,
            Item::Restore,
            header(c, 2),
            Item::BackgroundBlur { id: c },
            Item::Shape { id: c },
            // A clip is not a layer.
            header(d, 4),
            Item::SaveClip(d),
            multiply,
            Item::Restore,
            Item::Restore,
            // Inside a layer a blur reads that layer alone.
            header(e, 4),
            normal,
            Item::BackgroundBlur { id: e },
            Item::Shape { id: e },
            Item::Restore,
        ];

        assert_eq!(backdrop_readers(&list), vec![(1, a), (11, c), (15, d)]);
    }

    /// Moves `ids` by `delta`, as a drag does.
    fn translate(pool: &mut ShapesPool, ids: &[Uuid], delta: (f32, f32)) {
        pool.set_modifiers(
            ids.iter()
                .map(|id| (*id, Matrix::translate(delta)))
                .collect(),
        );
    }

    fn group_type() -> Type {
        Type::Group(Group { masked: false })
    }

    fn background_blur() -> Option<Blur> {
        Some(Blur::new(BlurType::BackgroundBlur, false, 10.0))
    }

    fn slices_of(pool: &ShapesPool, list: &[Item]) -> Vec<Slice> {
        partition_slices(pool, list, pool.modifier_ids(), false, 1.0, 256.0).expect("slices")
    }

    #[test]
    fn a_dragged_shape_moves_between_two_static_slices() {
        let mut pool = ShapesPool::new();
        let board = add_shape(&mut pool, None, frame_type());
        pool.get_mut(&board).expect("board").set_clip(true);
        add_shape(&mut pool, Some(board), rect_type());
        let moved = add_shape(&mut pool, Some(board), rect_type());
        add_shape(&mut pool, Some(board), rect_type());
        translate(&mut pool, &[moved], (30.0, 0.0));
        let list = build(&pool, &[board]);
        let range = range_of(&list, moved);

        assert_eq!(
            slices_of(&pool, &list),
            vec![
                Slice {
                    range: 0..range.start,
                    ancestors: vec![],
                    kind: SliceKind::Static,
                },
                Slice {
                    range: range.clone(),
                    ancestors: vec![0],
                    kind: SliceKind::Moving {
                        root: moved,
                        fixed: 1,
                    },
                },
                Slice {
                    range: range.end..list.len(),
                    ancestors: vec![0],
                    kind: SliceKind::Static,
                },
            ]
        );
    }

    #[test]
    fn a_shape_that_does_more_than_move_is_drawn_live() {
        let mut pool = ShapesPool::new();
        let board = add_shape(&mut pool, None, frame_type());
        let resized = add_shape(&mut pool, Some(board), rect_type());
        add_shape(&mut pool, Some(board), rect_type());
        pool.set_modifiers(HashMap::from([(resized, Matrix::scale((2.0, 1.0)))]));
        let list = build(&pool, &[board]);

        let kinds: Vec<_> = slices_of(&pool, &list)
            .into_iter()
            .map(|slice| (slice.range, slice.kind))
            .collect();

        assert!(kinds.contains(&(range_of(&list, resized), SliceKind::Live)));
    }

    /// 1:[A, B, 2:[C, D, E]] with a background blur on C, dragging 2: C reads
    /// what lies under it, which moves under it, so it is drawn on every
    /// frame. D and E only move, so they are kept and laid down over C, and
    /// so are 2's own items under C.
    #[test]
    fn a_blur_inside_a_dragged_group_is_drawn_live_and_the_rest_kept() {
        let mut pool = ShapesPool::new();
        let outer = add_shape(&mut pool, None, group_type());
        for _ in 0..2 {
            add_shape(&mut pool, Some(outer), rect_type());
        }
        let dragged = add_shape(&mut pool, Some(outer), group_type());
        let blurred = add_shape(&mut pool, Some(dragged), rect_type());
        let next = add_shape(&mut pool, Some(dragged), rect_type());
        add_shape(&mut pool, Some(dragged), rect_type());
        pool.get_mut(&blurred)
            .expect("blurred")
            .set_background_blur(background_blur());
        translate(&mut pool, &[dragged], (0.0, 40.0));
        let list = build(&pool, &[outer]);
        let dragged_range = range_of(&list, dragged);
        let blurred_range = range_of(&list, blurred);

        let slices = slices_of(&pool, &list);

        assert_eq!(
            slices,
            vec![
                Slice {
                    range: 0..dragged_range.start,
                    ancestors: vec![],
                    kind: SliceKind::Static,
                },
                Slice {
                    range: dragged_range.start..blurred_range.start,
                    ancestors: vec![0],
                    kind: SliceKind::Moving {
                        root: dragged,
                        fixed: 1,
                    },
                },
                Slice {
                    range: blurred_range.clone(),
                    ancestors: vec![0, dragged_range.start],
                    kind: SliceKind::Live,
                },
                Slice {
                    range: range_of(&list, next).start..dragged_range.end,
                    ancestors: vec![0, dragged_range.start],
                    kind: SliceKind::Moving {
                        root: dragged,
                        fixed: 1,
                    },
                },
            ]
        );
    }

    /// A blur under a dragged shape reads only what stays put, so it is kept.
    /// One over it reads the moving shape where the shape reaches it.
    #[test]
    fn only_a_blur_over_a_dragged_shape_reads_it() {
        let mut pool = ShapesPool::new();
        let board = add_shape(&mut pool, None, frame_type());
        let under = add_shape(&mut pool, Some(board), rect_type());
        let moved = add_shape(&mut pool, Some(board), rect_type());
        let over = add_shape(&mut pool, Some(board), rect_type());
        for id in [under, over] {
            pool.get_mut(&id)
                .expect("blurred")
                .set_background_blur(background_blur());
        }
        translate(&mut pool, &[moved], (5.0, 5.0));
        let list = build(&pool, &[board]);

        let kinds: Vec<_> = slices_of(&pool, &list)
            .into_iter()
            .map(|slice| (slice.range, slice.kind))
            .collect();

        assert_eq!(
            kinds,
            vec![
                (0..range_of(&list, moved).start, SliceKind::Static),
                (
                    range_of(&list, moved),
                    SliceKind::Moving {
                        root: moved,
                        fixed: 1
                    }
                ),
                (range_of(&list, over), SliceKind::Reading),
            ]
        );
        assert!(range_of(&list, under).end <= range_of(&list, moved).start);
    }

    /// Each slice costs an image on every tile, so many blurs over a dragged
    /// shape share a few reading slices, which also draw what lies between
    /// them.
    #[test]
    fn many_blurs_over_a_dragged_shape_share_a_few_reading_slices() {
        let mut pool = ShapesPool::new();
        let board = add_shape(&mut pool, None, frame_type());
        let moved = add_shape(&mut pool, Some(board), rect_type());
        let mut blurred = Vec::new();
        for index in 0..(MAX_LIVE_RUNS * 2) {
            let id = add_shape(&mut pool, Some(board), rect_type());
            if index % 2 == 0 {
                add_shape(&mut pool, Some(board), rect_type());
            }
            pool.get_mut(&id)
                .expect("blurred")
                .set_background_blur(background_blur());
            blurred.push(id);
        }
        translate(&mut pool, &[moved], (5.0, 5.0));
        let list = build(&pool, &[board]);

        let live: Vec<_> = slices_of(&pool, &list)
            .into_iter()
            .filter(|slice| slice.kind == SliceKind::Reading)
            .map(|slice| slice.range)
            .collect();

        assert!(!live.is_empty() && live.len() <= MAX_LIVE_RUNS);
        for id in blurred {
            let range = range_of(&list, id);
            assert!(live
                .iter()
                .any(|live| live.start <= range.start && range.end <= live.end));
        }
    }

    /// A shape that blends with what lies under it reads it, as a blur does.
    #[test]
    fn a_blending_shape_over_a_dragged_shape_reads_it() {
        let mut pool = ShapesPool::new();
        let board = add_shape(&mut pool, None, frame_type());
        let moved = add_shape(&mut pool, Some(board), rect_type());
        let over = add_shape(&mut pool, Some(board), rect_type());
        pool.get_mut(&over)
            .expect("over")
            .set_blend_mode(crate::shapes::BlendMode(skia::BlendMode::Multiply));
        translate(&mut pool, &[moved], (5.0, 5.0));
        let list = build(&pool, &[board]);

        let kinds: Vec<_> = slices_of(&pool, &list)
            .into_iter()
            .map(|slice| (slice.range, slice.kind))
            .collect();

        assert!(kinds.contains(&(range_of(&list, over), SliceKind::Reading)));
    }

    /// Past `MAX_MOVED_SLICES` shapes with nothing in common but the page,
    /// one live slice runs from the first to the last of them.
    #[test]
    fn too_many_shapes_dragged_from_different_boards_are_drawn_live_together() {
        let mut pool = ShapesPool::new();
        let mut boards = Vec::new();
        let mut moved = Vec::new();
        for _ in 0..=MAX_MOVED_SLICES {
            let board = add_shape(&mut pool, None, frame_type());
            add_shape(&mut pool, Some(board), rect_type());
            moved.push(add_shape(&mut pool, Some(board), rect_type()));
            boards.push(board);
        }
        translate(&mut pool, &moved, (3.0, 0.0));
        let list = build(&pool, &boards);
        let first = range_of(&list, moved[0]);
        let last = range_of(&list, moved[MAX_MOVED_SLICES]);

        let kinds: Vec<_> = slices_of(&pool, &list)
            .into_iter()
            .map(|slice| (slice.range, slice.kind))
            .collect();

        assert!(kinds.contains(&(first.start..last.end, SliceKind::Live)));
        assert_eq!(kinds[0], (0..first.start, SliceKind::Static));
    }

    /// A dragged board at (0, 0)-(400, 400) that clips its children, filled
    /// with `fill`, holding a shape at `child` with a background blur that
    /// reads 20 units past it. Returns the slices, the board, and the board's
    /// and the blurred shape's ranges.
    fn dragged_board_with_a_blur(
        fill: skia::Color,
        child: (f32, f32, f32, f32),
    ) -> (Vec<Slice>, Uuid, ItemRange, ItemRange) {
        let mut pool = ShapesPool::new();
        let before = add_shape(&mut pool, None, rect_type());
        let board = add_shape(&mut pool, None, frame_type());
        let shape = pool.get_mut(&board).expect("board");
        shape.set_selrect(0.0, 0.0, 400.0, 400.0);
        shape.set_clip(true);
        shape.add_fill(Fill::Solid(SolidColor(fill)));
        add_shape(&mut pool, Some(board), rect_type());
        let blurred = add_shape(&mut pool, Some(board), rect_type());
        let shape = pool.get_mut(&blurred).expect("blurred");
        shape.set_selrect(child.0, child.1, child.2, child.3);
        shape.set_background_blur(background_blur());
        add_shape(&mut pool, Some(board), rect_type());
        translate(&mut pool, &[board], (25.0, 10.0));
        let list = build(&pool, &[before, board]);
        let slices = slices_of(&pool, &list);
        (
            slices,
            board,
            range_of(&list, board),
            range_of(&list, blurred),
        )
    }

    /// A blur inside a dragged board that hides what lies under it reads
    /// only what moves with it: the board moves in one piece.
    #[test]
    fn a_blur_inside_an_opaque_dragged_board_moves_with_it() {
        let (slices, board, range, _) =
            dragged_board_with_a_blur(skia::Color::WHITE, (150.0, 150.0, 250.0, 250.0));

        let kinds: Vec<_> = slices
            .into_iter()
            .map(|slice| (slice.range, slice.kind))
            .collect();
        assert_eq!(
            kinds,
            vec![
                (0..range.start, SliceKind::Static),
                (
                    range,
                    SliceKind::Moving {
                        root: board,
                        fixed: 0
                    }
                ),
            ]
        );
    }

    /// Near the board's edge the blur reads what lies outside it, and through
    /// a fill that lets the backdrop show it reads what lies under it: either
    /// way it reads what stays put, so it is drawn live.
    #[test]
    fn a_blur_reading_past_a_dragged_board_is_drawn_live() {
        let near_the_edge =
            dragged_board_with_a_blur(skia::Color::WHITE, (5.0, 150.0, 105.0, 250.0));
        let see_through = dragged_board_with_a_blur(
            skia::Color::from_argb(128, 255, 255, 255),
            (150.0, 150.0, 250.0, 250.0),
        );

        for (slices, _, _, blurred) in [near_the_edge, see_through] {
            assert!(slices
                .iter()
                .any(|slice| slice.kind == SliceKind::Live && slice.range == blurred));
        }
    }

    /// A blur inside a layer reads only that layer, which moves with it.
    #[test]
    fn a_blur_inside_a_dragged_translucent_group_moves_with_it() {
        let mut pool = ShapesPool::new();
        let group = add_shape(&mut pool, None, group_type());
        pool.get_mut(&group).expect("group").set_opacity(0.5);
        add_shape(&mut pool, Some(group), rect_type());
        let blurred = add_shape(&mut pool, Some(group), rect_type());
        pool.get_mut(&blurred)
            .expect("blurred")
            .set_background_blur(background_blur());
        translate(&mut pool, &[group], (0.0, 40.0));
        let list = build(&pool, &[group]);

        let kinds: Vec<_> = slices_of(&pool, &list)
            .into_iter()
            .map(|slice| (slice.range, slice.kind))
            .collect();

        assert_eq!(
            kinds,
            vec![(
                range_of(&list, group),
                SliceKind::Moving {
                    root: group,
                    fixed: 0
                }
            )]
        );
    }

    /// A reading slice is drawn from images on a tile where what its readers
    /// read there stays put: away from what moves under it, and from the
    /// readers under it drawn live.
    #[test]
    fn a_reading_slice_is_still_where_nothing_it_reads_changes() {
        let slice = |start: usize, kind| Slice {
            range: start..start + 1,
            ancestors: vec![],
            kind,
        };
        let moved = Uuid::new_v4();
        let slices = [
            slice(0, SliceKind::Static),
            slice(
                1,
                SliceKind::Moving {
                    root: moved,
                    fixed: 0,
                },
            ),
            slice(2, SliceKind::Reading),
            slice(3, SliceKind::Reading),
            slice(4, SliceKind::Reading),
        ];
        let changes = [
            Changes::Nowhere,
            Changes::WithRoot {
                root: moved,
                extent: Rect::from_ltrb(0.0, 0.0, 100.0, 100.0),
                at: (0.0, 0.0),
            },
            Changes::Nowhere,
            Changes::Nowhere,
            Changes::Nowhere,
        ];
        let reader = |left: f32, right: f32, reach: f32| ReaderArea {
            id: Uuid::new_v4(),
            mask: false,
            paints: Rect::from_ltrb(left, 0.0, right, 100.0),
            reach,
        };
        let readers = [
            Some(vec![]),
            Some(vec![]),
            // Away from the moving shape.
            Some(vec![reader(200.0, 300.0, 20.0)]),
            // Its reach meets the moving shape.
            Some(vec![reader(110.0, 160.0, 20.0)]),
            // It reads what the one before draws, which is drawn live.
            Some(vec![reader(170.0, 190.0, 15.0)]),
        ];
        let tile = Rect::from_ltrb(0.0, 0.0, 512.0, 512.0);

        assert_eq!(
            still_readings(&slices, &changes, &readers, tile, |_| true),
            vec![false, false, true, false, false]
        );
        // On a tile away from where it draws, a reader reads nothing there.
        let far = Rect::from_ltrb(0.0, 1000.0, 512.0, 1512.0);
        assert_eq!(
            still_readings(&slices, &changes, &readers, far, |_| true),
            vec![false, false, true, true, true]
        );
        // A reader that does not show on the tile is not drawn there.
        assert_eq!(
            still_readings(&slices, &changes, &readers, tile, |_| false),
            vec![false, false, true, true, true]
        );
        // Under something that may change anywhere, nothing is still.
        let mut anywhere = changes;
        anywhere[0] = Changes::Anywhere;
        assert_eq!(
            still_readings(&slices, &anywhere, &readers, tile, |_| true),
            vec![false; 5]
        );
    }

    /// The fixed image of a reading slice is the tile drawn up to it without
    /// what moves: its key follows what stays put under it, not what moves.
    #[test]
    fn the_fixed_key_of_a_reading_slice_follows_only_what_stays_put() {
        let mut pool = ShapesPool::new();
        let board = add_shape(&mut pool, None, frame_type());
        let under = add_shape(&mut pool, Some(board), group_type());
        add_shape(&mut pool, Some(under), rect_type());
        let moved = add_shape(&mut pool, Some(board), group_type());
        add_shape(&mut pool, Some(moved), rect_type());
        let over = add_shape(&mut pool, Some(board), rect_type());
        pool.get_mut(&over)
            .expect("over")
            .set_background_blur(background_blur());
        translate(&mut pool, &[moved], (5.0, 5.0));
        let fixed_key = |pool: &ShapesPool| {
            let list = build(pool, &[board]);
            let cut = prepare_cut(pool, &list, slices_of(pool, &list), 1.0, 256.0);
            let reading = cut
                .slices
                .iter()
                .position(|slice| slice.kind == SliceKind::Reading)
                .expect("a reading slice");
            cut.fixed_keys[reading]
        };
        let before = fixed_key(&pool);

        add_shape(&mut pool, Some(moved), rect_type());
        translate(&mut pool, &[moved], (5.0, 5.0));
        assert_eq!(fixed_key(&pool), before);

        add_shape(&mut pool, Some(under), rect_type());
        assert_ne!(fixed_key(&pool), before);
    }

    /// What a cut needs besides the slices: where each one's pixels change,
    /// and what the readers of a reading slice draw over and read.
    #[test]
    fn a_cut_tells_where_each_slice_changes_and_what_its_readers_read() {
        let mut pool = ShapesPool::new();
        let board = add_shape(&mut pool, None, frame_type());
        let dragged = add_shape(&mut pool, Some(board), group_type());
        let inside = add_shape(&mut pool, Some(dragged), rect_type());
        add_shape(&mut pool, Some(dragged), rect_type());
        let over = add_shape(&mut pool, Some(board), rect_type());
        for id in [inside, over] {
            pool.get_mut(&id)
                .expect("blurred")
                .set_background_blur(background_blur());
        }
        translate(&mut pool, &[dragged], (0.0, 40.0));
        let list = build(&pool, &[board]);

        let cut = prepare_cut(&pool, &list, slices_of(&pool, &list), 1.0, 256.0);

        let extent = pool.get(&dragged).expect("dragged").extrect(&pool, 1.0);
        let with_dragged = Changes::WithRoot {
            root: dragged,
            extent,
            at: (0.0, 40.0),
        };
        let kinds: Vec<_> = cut.slices.iter().map(|slice| slice.kind).collect();
        assert_eq!(
            kinds
                .iter()
                .copied()
                .zip(cut.changes.iter().copied())
                .collect::<Vec<_>>(),
            vec![
                (SliceKind::Static, Changes::Nowhere),
                (
                    SliceKind::Moving {
                        root: dragged,
                        fixed: 1
                    },
                    with_dragged
                ),
                // The blur cut out of the dragged group moves with it.
                (SliceKind::Live, with_dragged),
                (
                    SliceKind::Moving {
                        root: dragged,
                        fixed: 1
                    },
                    with_dragged
                ),
                (SliceKind::Reading, Changes::Nowhere),
            ]
        );
        let shape = pool.get(&over).expect("over");
        let sigma = radius_to_sigma(10.0);
        assert_eq!(
            cut.readers[4],
            Some(vec![ReaderArea {
                id: over,
                mask: false,
                paints: shape.extrect(&pool, 1.0),
                reach: 3.0 * sigma + 1.0,
            }])
        );
    }

    #[test]
    fn live_runs_are_joined_nearest_first_but_never_across_a_moved_shape() {
        let gap = 2..4;
        let moved = std::slice::from_ref(&gap);
        assert_eq!(
            join_nearest(vec![0..2, 4..6, 20..22], 2, &[]),
            vec![0..6, 20..22]
        );
        assert_eq!(
            join_nearest(vec![0..2, 4..6, 20..22], 2, moved),
            vec![0..2, 4..22]
        );
        // Nothing left to join: more runs than asked for stay apart.
        assert_eq!(join_nearest(vec![0..2, 4..6], 1, moved), vec![0..2, 4..6]);
    }

    #[test]
    fn the_ancestors_of_an_item_are_the_headers_around_it_outermost_first() {
        let mut pool = ShapesPool::new();
        let board = add_shape(&mut pool, None, frame_type());
        let group = add_shape(&mut pool, Some(board), group_type());
        let leaf = add_shape(&mut pool, Some(group), rect_type());
        let after = add_shape(&mut pool, Some(board), rect_type());
        let list = build(&pool, &[board]);
        let leaf_range = range_of(&list, leaf);

        assert_eq!(
            ancestors_at(&list, leaf_range.start),
            vec![0, range_of(&list, group).start]
        );
        assert_eq!(ancestors_at(&list, leaf_range.start + 1), {
            let mut with_leaf = ancestors_at(&list, leaf_range.start);
            with_leaf.push(leaf_range.start);
            with_leaf
        });
        assert_eq!(ancestors_at(&list, range_of(&list, after).start), vec![0]);
        assert_eq!(ancestors_at(&list, 0), Vec::<usize>::new());
    }

    /// Shapes dragged together from different boards share no ancestor but
    /// the page: each gets its own moving slice.
    #[test]
    fn shapes_dragged_from_different_boards_move_in_slices_of_their_own() {
        let mut pool = ShapesPool::new();
        let first_board = add_shape(&mut pool, None, frame_type());
        let second_board = add_shape(&mut pool, None, frame_type());
        let first = add_shape(&mut pool, Some(first_board), rect_type());
        let second = add_shape(&mut pool, Some(second_board), rect_type());
        translate(&mut pool, &[first, second], (12.0, 0.0));
        let list = build(&pool, &[first_board, second_board]);

        let moving: Vec<_> = slices_of(&pool, &list)
            .into_iter()
            .filter(|slice| matches!(slice.kind, SliceKind::Moving { .. }))
            .map(|slice| slice.range)
            .collect();

        assert_eq!(
            moving,
            vec![range_of(&list, first), range_of(&list, second)]
        );
    }

    /// A shape inside a dragged board that moves some other way, as a layout
    /// child does: the board does not move as one piece.
    #[test]
    fn a_dragged_board_with_a_child_moving_another_way_is_drawn_live() {
        let mut pool = ShapesPool::new();
        let board = add_shape(&mut pool, None, frame_type());
        let child = add_shape(&mut pool, Some(board), rect_type());
        pool.set_modifiers(HashMap::from([
            (board, Matrix::translate((10.0, 0.0))),
            (child, Matrix::translate((20.0, 0.0))),
        ]));
        let list = build(&pool, &[board]);

        let kinds: Vec<_> = slices_of(&pool, &list)
            .into_iter()
            .map(|slice| (slice.range, slice.kind))
            .collect();

        assert_eq!(kinds, vec![(range_of(&list, board), SliceKind::Live)]);
    }

    /// A drop preview moves the dragged shape into another board. What it
    /// draws is the same, so its kept images stay; the slices around it change.
    #[test]
    fn a_drop_preview_keeps_the_key_of_the_dragged_slice() {
        let mut pool = ShapesPool::new();
        let from = add_shape(&mut pool, None, frame_type());
        let to = add_shape(&mut pool, None, frame_type());
        let moved = add_shape(&mut pool, Some(from), rect_type());
        pool.get_mut(&moved)
            .expect("moved")
            .add_fill(Fill::Solid(SolidColor(skia::Color::RED)));
        translate(&mut pool, &[moved], (40.0, 0.0));
        let roots = [from, to];
        let keys = |pool: &ShapesPool| {
            let list = build(pool, &roots);
            slices_of(pool, &list)
                .iter()
                .map(|slice| (slice.kind, slice_key(pool, &list, slice, 1.0f32.to_bits())))
                .collect::<Vec<_>>()
        };
        let moving_key = |keys: &[(SliceKind, u64)]| {
            keys.iter()
                .find(|(kind, _)| matches!(kind, SliceKind::Moving { .. }))
                .map(|(_, key)| *key)
        };
        let before = keys(&pool);

        let entry = |entry_type, parent| StructureEntry::new(entry_type, 0, parent, moved, 0.0);
        pool.set_structure(HashMap::from([
            (from, vec![entry(StructureEntryType::RemoveChild, from)]),
            (to, vec![entry(StructureEntryType::AddChild, to)]),
        ]));
        let during = keys(&pool);

        assert!(moving_key(&before).is_some());
        assert_eq!(moving_key(&before), moving_key(&during));
        assert_ne!(before, during);
    }

    /// A shape without fills draws with those of the container it is in, so
    /// a drop preview into another container changes what it draws.
    #[test]
    fn a_dragged_shape_without_fills_is_keyed_by_its_container() {
        let mut pool = ShapesPool::new();
        let from = add_shape(&mut pool, None, frame_type());
        let to = add_shape(&mut pool, None, frame_type());
        let moved = add_shape(&mut pool, Some(from), rect_type());
        translate(&mut pool, &[moved], (40.0, 0.0));
        let roots = [from, to];
        let key = |pool: &ShapesPool| {
            let list = build(pool, &roots);
            let slices = slices_of(pool, &list);
            let slice = slices
                .iter()
                .find(|slice| matches!(slice.kind, SliceKind::Moving { .. }))
                .expect("a moving slice");
            slice_key(pool, &list, slice, 1.0f32.to_bits())
        };
        let before = key(&pool);

        let entry = |entry_type, parent| StructureEntry::new(entry_type, 0, parent, moved, 0.0);
        pool.set_structure(HashMap::from([
            (from, vec![entry(StructureEntryType::RemoveChild, from)]),
            (to, vec![entry(StructureEntryType::AddChild, to)]),
        ]));

        assert_ne!(before, key(&pool));
    }

    #[test]
    fn a_changed_shape_marks_every_ancestor_up_to_the_page() {
        let mut pool = ShapesPool::new();
        let page = Uuid::nil();
        pool.add_shape(page);
        let board = add_shape(&mut pool, Some(page), frame_type());
        let inner = add_shape(&mut pool, Some(board), frame_type());
        let leaf = add_shape(&mut pool, Some(inner), rect_type());
        let sibling = add_shape(&mut pool, Some(board), rect_type());

        let dirty = dirty_with_ancestors(&pool, &HashSet::from([leaf]));

        assert_eq!(dirty, HashSet::from([leaf, inner, board]));
        assert!(!dirty.contains(&sibling));
    }
}
