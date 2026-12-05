use std::collections::HashMap;
use std::collections::VecDeque;
use std::iter;

use super::id_hash::IdMap;

use crate::performance;
use crate::shapes;
use crate::shapes::BoardSpace;
use crate::shapes::Shape;
use crate::uuid::Uuid;

use crate::shapes::StructureEntry;
use crate::skia;

use std::cell::OnceCell;
use std::rc::Rc;

use crate::math;
use crate::math::bools as math_bools;
use crate::math::Matrix;

const SHAPES_POOL_ALLOC_MULTIPLIER: f32 = 1.3;

/// A pool allocator for `Shape` objects that attempts to minimize memory reallocations.
///
/// `ShapesPoolImpl` pre-allocates a contiguous vector of `Shape` instances,
/// which can be reused and indexed efficiently. This design helps avoid
/// memory reallocation overhead by reserving enough space in advance.
///
/// # Memory Layout
///
/// Shapes are stored in a `Vec<Shape>`, which keeps the `Shape` instances
/// in a contiguous memory block.
///
/// # Index-based Design
///
/// All auxiliary HashMaps (modifiers, structure, scale_content, modified_shape_cache)
/// use `usize` indices instead of `&'a Uuid` references. This eliminates:
/// - Unsafe lifetime extensions
/// - The need for `rebuild_references()` after Vec reallocation
/// - Complex lifetime annotations
///
/// The `uuid_to_idx` HashMap maps `Uuid` (owned) to indices, avoiding lifetime issues.
///
pub struct ShapesPoolImpl {
    shapes: Vec<Shape>,
    counter: usize,

    /// Maps UUID to index in the shapes Vec. Uses owned Uuid, no lifetime needed.
    uuid_to_idx: IdMap<Uuid, usize>,

    /// Cache for modified shapes, keyed by index
    modified_shape_cache: IdMap<usize, OnceCell<Shape>>,
    /// Transform modifiers, keyed by index
    modifiers: IdMap<usize, skia::Matrix>,
    /// UUIDs of shapes that have an active transform modifier, kept in sync
    /// with `modifiers`. Stored explicitly so that `modifier_ids()` is O(K)
    /// (K = number of modified shapes) instead of O(N_shapes) — avoids
    /// building a full reverse-index HashMap on every call.
    modifier_uuids: Vec<Uuid>,
    /// The last `set_modifiers` call when its roots all moved by one
    /// translation, so every entry in `modifiers` holds it. While the tree
    /// stays as it is, the next move of the same roots only replaces that
    /// matrix.
    uniform_move: Option<UniformMove>,
    /// The spaces of the boards the current uniform move moves whole (see
    /// `move_boards_whole`): the shapes inside them follow through the
    /// space, with no modifier of their own.
    moved_spaces: Vec<Rc<BoardSpace>>,
    /// False for a subtree or a clone: its shapes share their board spaces
    /// with the pool it came from, so it must not move them.
    owns_spaces: bool,
    /// Structure entries, keyed by index
    structure: IdMap<usize, Vec<StructureEntry>>,
    /// Scale content values, keyed by index
    scale_content: IdMap<usize, f32>,
}

/// The roots of a `set_modifiers` call that moved them all by one
/// translation.
struct UniformMove {
    /// The sorted indices of the roots.
    roots: Vec<usize>,
    /// What the move expanded to, while `clear_transform_modifiers` leaves
    /// the pool without modifiers.
    parked: Option<ParkedMove>,
}

struct ParkedMove {
    modifiers: IdMap<usize, skia::Matrix>,
    modified_shape_cache: IdMap<usize, OnceCell<Shape>>,
    modifier_uuids: Vec<Uuid>,
    /// Their move taken back while parked.
    moved_spaces: Vec<Rc<BoardSpace>>,
}

// Type aliases - no longer need lifetimes!
pub type ShapesPool = ShapesPoolImpl;
pub type ShapesPoolRef<'a> = &'a ShapesPoolImpl;
pub type ShapesPoolMutRef<'a> = &'a mut ShapesPoolImpl;

impl ShapesPoolImpl {
    pub fn new() -> Self {
        ShapesPoolImpl {
            shapes: vec![],
            counter: 0,
            uuid_to_idx: IdMap::default(),

            modified_shape_cache: IdMap::default(),
            modifiers: IdMap::default(),
            modifier_uuids: Vec::new(),
            uniform_move: None,
            moved_spaces: Vec::new(),
            owns_spaces: true,
            structure: IdMap::default(),
            scale_content: IdMap::default(),
        }
    }

    pub fn initialize(&mut self, capacity: usize) {
        performance::begin_measure!("shapes_pool_initialize");
        // The pool reuses its shapes, and with them the spaces of boards
        self.release_moved_spaces();
        self.counter = 0;
        self.uuid_to_idx = IdMap::with_capacity_and_hasher(capacity, Default::default());

        let additional = capacity as i32 - self.shapes.len() as i32;
        if additional <= 0 {
            return;
        }

        // Reserve extra capacity to avoid future reallocations
        let target_capacity = (capacity as f32 * SHAPES_POOL_ALLOC_MULTIPLIER) as usize;
        self.shapes
            .reserve_exact(target_capacity.saturating_sub(self.shapes.len()));

        self.shapes
            .extend(iter::repeat_with(|| Shape::new(Uuid::nil())).take(additional as usize));
        performance::end_measure!("shapes_pool_initialize");
    }

    pub fn add_shape(&mut self, id: Uuid) -> &mut Shape {
        if self.counter >= self.shapes.len() {
            // We need more space
            let current_capacity = self.shapes.capacity();
            // Ensure we add at least 1 shape when the pool is empty
            let additional =
                ((self.shapes.len() as f32 * SHAPES_POOL_ALLOC_MULTIPLIER) as usize).max(1);
            let needed_capacity = self.shapes.len() + additional;

            if needed_capacity > current_capacity {
                // Reserve extra space to minimize future reallocations
                let extra_reserve = (needed_capacity as f32 * 0.5) as usize;
                self.shapes
                    .reserve(needed_capacity + extra_reserve - current_capacity);
            }

            self.shapes
                .extend(iter::repeat_with(|| Shape::new(Uuid::nil())).take(additional));
        }

        let idx = self.counter;
        let new_shape = &mut self.shapes[idx];
        new_shape.id = id;

        // Simply store the UUID -> index mapping. No unsafe lifetime tricks needed!
        self.uuid_to_idx.insert(id, idx);
        self.uniform_move = None;
        self.counter += 1;

        &mut self.shapes[idx]
    }
    // No longer needed! Index-based storage means no references to rebuild.
    // The old rebuild_references() function has been removed entirely.

    pub fn len(&self) -> usize {
        self.uuid_to_idx.len()
    }

    pub fn has(&self, id: &Uuid) -> bool {
        self.uuid_to_idx.contains_key(id)
    }

    /// Runs `render` with the fills of `id` removed when it hides them on
    /// export. Only the exported board applies the flag; nested boards keep
    /// their fills.
    pub fn with_export_root<T>(&mut self, id: &Uuid, render: impl FnOnce(&Self) -> T) -> T {
        let hide = self.get(id).is_some_and(|shape| shape.hide_fill_on_export);
        let fills = if hide {
            self.get_mut(id)
                .map(|shape| std::mem::take(&mut shape.fills))
        } else {
            None
        };
        let result = render(self);
        if let (Some(fills), Some(shape)) = (fills, self.get_mut(id)) {
            shape.fills = fills;
        }
        result
    }

    pub fn get_mut(&mut self, id: &Uuid) -> Option<&mut Shape> {
        let idx = *self.uuid_to_idx.get(id)?;
        // The caller may change the shape, so its modified copy goes stale,
        // and so may the descendants a move reaches.
        if let Some(cell) = self.modified_shape_cache.get_mut(&idx) {
            *cell = OnceCell::new();
        }
        self.uniform_move = None;
        Some(&mut self.shapes[idx])
    }

    /// Returns the current transform modifier matrix for the shape, if any.
    pub fn get_modifier(&self, id: &Uuid) -> Option<&skia::Matrix> {
        let idx = *self.uuid_to_idx.get(id)?;
        self.modifiers.get(&idx)
    }

    /// Modifier applied to `id`, including one inherited from an ancestor.
    pub fn get_layout_modifier(&self, id: &Uuid) -> Option<skia::Matrix> {
        if let Some(matrix) = self.get_modifier(id) {
            return Some(*matrix);
        }
        let idx = *self.uuid_to_idx.get(id)?;
        self.find_nearest_ancestor_modifier(idx)
    }

    /// Get a shape by UUID without applying modifiers/structure/scale-content.
    pub fn get_raw(&self, id: &Uuid) -> Option<&Shape> {
        let idx = *self.uuid_to_idx.get(id)?;
        Some(&self.shapes[idx])
    }

    /// Get a shape by UUID. Returns the modified shape if modifiers/structure
    /// are applied, otherwise returns the base shape.
    pub fn get(&self, id: &Uuid) -> Option<&Shape> {
        let idx = *self.uuid_to_idx.get(id)?;

        let shape = &self.shapes[idx];

        // Check if this shape needs modification (has modifiers, structure changes, or is a bool)
        let needs_modification = shape.is_bool()
            || self.modifiers.contains_key(&idx)
            || self.structure.contains_key(&idx)
            || self.scale_content.contains_key(&idx);

        if needs_modification {
            // Check if we have a cached modified version
            if let Some(cell) = self.modified_shape_cache.get(&idx) {
                Some(cell.get_or_init(|| {
                    let mut modified_shape =
                        shape.transformed(self.modifiers.get(&idx), self.structure.get(&idx));

                    if self.to_update_bool(&modified_shape) {
                        math_bools::update_bool_to_path(&mut modified_shape, self);
                    }

                    if let Some(scale) = self.scale_content.get(&idx) {
                        modified_shape.scale_content(*scale);
                    }
                    modified_shape
                }))
            } else {
                Some(shape)
            }
        } else {
            if let Some(cell) = self.modified_shape_cache.get(&idx) {
                return Some(cell.get_or_init(|| {
                    if let Some(m) = self.find_nearest_ancestor_modifier(idx) {
                        shape.transformed(Some(&m), None)
                    } else {
                        shape.clone()
                    }
                }));
            }
            Some(shape)
        }
    }

    // Given an id, returns the depth in the tree-shaped structure
    // of shapes.
    pub fn get_depth(&self, id: &Uuid) -> usize {
        if id == &Uuid::nil() {
            return 0;
        }

        let Some(idx) = self.uuid_to_idx.get(id) else {
            return 0;
        };

        let shape = &self.shapes[*idx];

        let Some(parent_id) = shape.parent_id else {
            return 0;
        };

        self.get_depth(&parent_id) + 1
    }

    #[allow(dead_code)]
    pub fn iter(&self) -> std::slice::Iter<'_, Shape> {
        self.shapes.iter()
    }

    #[allow(dead_code)]
    pub fn iter_mut(&mut self) -> std::slice::IterMut<'_, Shape> {
        self.shapes.iter_mut()
    }

    fn clean_shape_cache(&mut self) {
        self.modified_shape_cache.clear();
        self.uniform_move = None;
    }

    pub fn dependent_ancestor_ids<'a>(&'a self, id: &Uuid) -> impl Iterator<Item = Uuid> + 'a {
        let mut current = self
            .uuid_to_idx
            .get(id)
            .and_then(|idx| self.shapes[*idx].parent_id);

        std::iter::from_fn(move || {
            let parent_id = current.filter(|parent_id| !parent_id.is_nil())?;
            let parent_idx = self.uuid_to_idx.get(&parent_id).copied()?;
            let parent = &self.shapes[parent_idx];
            if !parent.extrect_depends_on_children() {
                return None;
            }
            current = parent.parent_id;
            Some(parent_id)
        })
    }

    /// Drops the extrect cache of every ancestor whose extrect is affected by this shape
    /// stopping at the first ancestor that clips.
    pub fn invalidate_ancestors_extrect(&mut self, id: &Uuid) {
        let mut current = self
            .uuid_to_idx
            .get(id)
            .and_then(|idx| self.shapes[*idx].parent_id);

        while let Some(parent_id) = current.filter(|parent_id| !parent_id.is_nil()) {
            let Some(parent_idx) = self.uuid_to_idx.get(&parent_id).copied() else {
                break;
            };
            if !self.shapes[parent_idx].extrect_depends_on_children() {
                break;
            }

            self.shapes[parent_idx].invalidate_extrect();
            // `get` returns a snapshot clone, we need to get mut
            // and replace the OnceCell to reset it.
            if let Some(cell) = self.modified_shape_cache.get_mut(&parent_idx) {
                *cell = OnceCell::new();
            }

            current = self.shapes[parent_idx].parent_id;
        }
    }

    pub fn set_modifiers(&mut self, modifiers: HashMap<Uuid, skia::Matrix>) {
        let uniform_move = self.uniform_move_of(&modifiers);
        if let Some((matrix, roots)) = &uniform_move {
            if self.move_same_roots(roots, matrix) {
                return;
            }
        }
        self.release_moved_spaces();

        let mut ids = Vec::<Uuid>::new();
        let mut modifiers_with_idx =
            IdMap::with_capacity_and_hasher(modifiers.len(), Default::default());

        for (uuid, matrix) in modifiers {
            if let Some(idx) = self.uuid_to_idx.get(&uuid).copied() {
                modifiers_with_idx.insert(idx, matrix);
                ids.push(uuid);
            }
        }

        let moved_boards = match &uniform_move {
            Some((matrix, _)) => self.move_boards_whole(&mut modifiers_with_idx, matrix),
            None => Vec::new(),
        };
        if !moved_boards.is_empty() {
            ids.retain(|uuid| {
                self.uuid_to_idx
                    .get(uuid)
                    .is_some_and(|idx| modifiers_with_idx.contains_key(idx))
            });
        }
        self.uniform_move = uniform_move.map(|(_, roots)| UniformMove {
            roots,
            parked: None,
        });

        // Expand every pure-move root modifier to the descendants without one.
        // When CLJS sends only root shapes (translation on drag), descendants
        // need the same matrix. Other matrices come from propagate-modifiers,
        // where a missing child means the child stays put (e.g. an auto-size
        // layout parent or a layout child that does not move).
        // Descendants are NOT pushed into `ids` / `modifier_uuids`: rebuild_modifier_tiles
        // runs for roots, and drops the non-clipping ancestors' extrects separately.
        let root_pairs: Vec<(usize, skia::Matrix)> = ids
            .iter()
            .filter_map(|uuid| {
                let idx = self.uuid_to_idx.get(uuid).copied()?;
                let matrix = modifiers_with_idx.get(&idx).copied()?;
                (math::is_move_only_matrix(&matrix) && !moved_boards.contains(&idx))
                    .then_some((idx, matrix))
            })
            .collect();

        for (root_idx, matrix) in root_pairs {
            for descendant_idx in self.collect_inheriting_descendants(root_idx, &modifiers_with_idx)
            {
                modifiers_with_idx.insert(descendant_idx, matrix);
            }
        }

        self.modifiers = modifiers_with_idx;

        for &idx in self.modifiers.keys() {
            self.modified_shape_cache.insert(idx, OnceCell::new());
        }

        // Snapped translations arrive propagated to every descendant. Keep only the shapes
        // that move relative to their parent, so tiles are rebuilt per moved subtree.
        let roots: Vec<Uuid> = ids
            .into_iter()
            .filter(|uuid| !self.moves_with_parent(uuid))
            .collect();

        for uuid in shapes::all_with_ancestors(&roots, self, true) {
            if let Some(idx) = self.uuid_to_idx.get(&uuid).copied() {
                self.modified_shape_cache.insert(idx, OnceCell::new());
            }
        }

        // rebuild_modifier_tiles doesn't process every descendant individually.
        self.modifier_uuids = roots;
    }

    /// Moves the roots of the last uniform move again, by `matrix`, when
    /// `roots` are the same: every entry, expanded to their descendants,
    /// takes the new translation.
    fn move_same_roots(&mut self, roots: &[usize], matrix: &skia::Matrix) -> bool {
        let Some(last) = self
            .uniform_move
            .as_mut()
            .filter(|last| last.roots == roots)
        else {
            return false;
        };
        if let Some(parked) = last.parked.take() {
            // Only `set_modifiers` writes modifiers, so the pool holds none
            // since they were parked.
            let added =
                std::mem::replace(&mut self.modified_shape_cache, parked.modified_shape_cache);
            self.modified_shape_cache.extend(added);
            self.modifiers = parked.modifiers;
            self.modifier_uuids = parked.modifier_uuids;
            self.moved_spaces = parked.moved_spaces;
        }
        for value in self.modifiers.values_mut() {
            *value = *matrix;
        }
        for space in &self.moved_spaces {
            space.set_moved(Some(*matrix));
        }
        for cell in self.modified_shape_cache.values_mut() {
            *cell = OnceCell::new();
        }
        true
    }

    /// The translation and the sorted root indices of `modifiers` when they
    /// all move by one translation.
    fn uniform_move_of(
        &self,
        modifiers: &HashMap<Uuid, skia::Matrix>,
    ) -> Option<(skia::Matrix, Vec<usize>)> {
        let mut matrices = modifiers.values();
        let matrix = *matrices.next()?;
        if !math::is_move_only_matrix(&matrix) || matrices.any(|other| *other != matrix) {
            return None;
        }
        let mut roots: Vec<usize> = modifiers
            .keys()
            .filter_map(|id| self.uuid_to_idx.get(id).copied())
            .collect();
        roots.sort_unstable();
        Some((matrix, roots))
    }

    /// Moves the boards among the roots of a uniform move by `matrix`
    /// through their space, so the shapes inside them follow without a
    /// modifier, a cached copy and its drop each: the boards that opened a
    /// space and clip their contents, whose extrect the contents leave as
    /// it is. Takes out of `modifiers` the entries inside those boards, as
    /// a snapped move sends them, and returns the boards. Leaves the move
    /// to the modifiers when a root lies inside another, as it would move
    /// twice, and in a pool that shares its spaces.
    fn move_boards_whole(
        &mut self,
        modifiers: &mut IdMap<usize, skia::Matrix>,
        matrix: &skia::Matrix,
    ) -> Vec<usize> {
        if !self.owns_spaces {
            return Vec::new();
        }
        let roots: Vec<usize> = modifiers
            .keys()
            .copied()
            .filter(|&idx| {
                self.parent_idx(idx)
                    .is_none_or(|parent| !modifiers.contains_key(&parent))
            })
            .collect();
        if roots
            .iter()
            .any(|&idx| self.ancestor_idxs(idx).any(|a| modifiers.contains_key(&a)))
        {
            return Vec::new();
        }
        let boards: Vec<usize> = roots
            .iter()
            .copied()
            .filter(|&idx| {
                let shape = &self.shapes[idx];
                shape.is_frame()
                    && shape.contents_space().is_some()
                    && !shape.extrect_depends_on_children()
            })
            .collect();
        if modifiers.len() > roots.len() {
            for &board in &boards {
                for idx in self.collect_inheriting_descendants(board, &IdMap::default()) {
                    modifiers.remove(&idx);
                }
            }
        }
        for &board in &boards {
            if let Some(space) = self.shapes[board].contents_space() {
                space.set_moved(Some(*matrix));
                self.moved_spaces.push(Rc::clone(space));
            }
        }
        boards
    }

    /// Takes back the move of the boards `move_boards_whole` moved.
    fn release_moved_spaces(&mut self) {
        for space in self.moved_spaces.drain(..) {
            space.set_moved(None);
        }
    }

    fn parent_idx(&self, idx: usize) -> Option<usize> {
        let parent_id = self.shapes[idx].parent_id?;
        if parent_id.is_nil() {
            return None;
        }
        self.uuid_to_idx.get(&parent_id).copied()
    }

    /// The indices of the ancestors of `idx`, the nearest first.
    fn ancestor_idxs(&self, idx: usize) -> impl Iterator<Item = usize> + '_ {
        std::iter::successors(self.parent_idx(idx), move |&idx| self.parent_idx(idx))
    }

    fn moves_with_parent(&self, id: &Uuid) -> bool {
        let Some(&idx) = self.uuid_to_idx.get(id) else {
            return false;
        };
        let Some(&parent_idx) = self.shapes[idx]
            .parent_id
            .as_ref()
            .and_then(|parent_id| self.uuid_to_idx.get(parent_id))
        else {
            return false;
        };
        self.modifiers
            .get(&parent_idx)
            .is_some_and(|parent| self.modifiers.get(&idx) == Some(parent))
    }

    pub fn set_structure(&mut self, structure: HashMap<Uuid, Vec<StructureEntry>>) {
        self.uniform_move = None;
        // Convert HashMap<Uuid, V> to HashMap<usize, V> using indices
        // Initialize the cache cells for affected shapes
        let mut structure_with_idx =
            IdMap::with_capacity_and_hasher(structure.len(), Default::default());
        let mut ids = Vec::<Uuid>::new();

        for (uuid, entries) in structure {
            if let Some(idx) = self.uuid_to_idx.get(&uuid).copied() {
                structure_with_idx.insert(idx, entries);
                ids.push(uuid);
            }
        }
        self.structure = structure_with_idx;

        let all_ids = shapes::all_with_ancestors(&ids, self, true);
        for uuid in all_ids {
            if let Some(idx) = self.uuid_to_idx.get(&uuid).copied() {
                self.modified_shape_cache.insert(idx, OnceCell::new());
            }
        }
    }

    pub fn set_scale_content(&mut self, scale_content: HashMap<Uuid, f32>) {
        self.uniform_move = None;
        // Convert HashMap<Uuid, V> to HashMap<usize, V> using indices
        // Initialize the cache cells for affected shapes
        let mut scale_content_with_idx =
            IdMap::with_capacity_and_hasher(scale_content.len(), Default::default());
        let mut ids = Vec::<Uuid>::new();

        for (uuid, value) in scale_content {
            if let Some(idx) = self.uuid_to_idx.get(&uuid).copied() {
                scale_content_with_idx.insert(idx, value);
                ids.push(uuid);
            }
        }
        self.scale_content = scale_content_with_idx;

        let all_ids = shapes::all_with_ancestors(&ids, self, true);
        for uuid in all_ids {
            if let Some(idx) = self.uuid_to_idx.get(&uuid).copied() {
                self.modified_shape_cache.insert(idx, OnceCell::new());
            }
        }
    }

    /// Clears transient per-frame state (modifiers, structure, scale_content)
    /// and returns the list of UUIDs that had a `modifier` applied at the
    /// moment of cleaning. The caller can use that list to re-sync the tile
    /// index / tile cache for those shapes: after cleaning their modifier is
    /// gone, but if we don't touch their tiles they keep pointing at the
    /// previous modified position and the tile texture cache may serve stale
    /// pixels.
    /// Drops the transform modifiers, keeping structure and scale-content
    /// entries, so the pool serves committed geometry again. Called before
    /// propagating a new set of transforms, which are relative to that
    /// geometry.
    pub fn clear_transform_modifiers(&mut self) {
        if self.modifiers.is_empty() {
            return;
        }

        if let Some(last) = self.uniform_move.as_mut() {
            // A snapped drag clears the modifiers before it propagates each
            // move: set aside what the last move expanded to, for the next
            // move of the same roots.
            let mut modified_shape_cache = std::mem::take(&mut self.modified_shape_cache);
            for cell in modified_shape_cache.values_mut() {
                *cell = OnceCell::new();
            }
            for space in &self.moved_spaces {
                space.set_moved(None);
            }
            last.parked = Some(ParkedMove {
                modifiers: std::mem::take(&mut self.modifiers),
                modified_shape_cache,
                modifier_uuids: std::mem::take(&mut self.modifier_uuids),
                moved_spaces: std::mem::take(&mut self.moved_spaces),
            });
            return;
        }

        self.clean_shape_cache();
        self.release_moved_spaces();
        self.modifiers = IdMap::default();
        self.modifier_uuids.clear();
    }

    pub fn clean_all(&mut self) -> Vec<Uuid> {
        self.clean_shape_cache();
        self.release_moved_spaces();

        // `modifier_uuids` is kept in sync with `modifiers` by `set_modifiers`,
        // so we can take it directly — no need to rebuild a reverse index.
        let modified_uuids = std::mem::take(&mut self.modifier_uuids);

        self.modifiers = IdMap::default();
        self.structure = IdMap::default();
        self.scale_content = IdMap::default();

        modified_uuids
    }

    /// UUIDs of all shapes that currently have a transform modifier.
    /// Used by the throttled drag path so per-rAF tile invalidation can
    /// be done once with the current modifier set instead of once per
    /// pointer move.
    ///
    /// Returns a reference to avoid allocation on every call — callers
    /// inside hot render loops should hold this reference rather than
    /// calling `modifier_ids()` repeatedly.
    pub fn modifier_ids(&self) -> &[Uuid] {
        &self.modifier_uuids
    }

    pub fn subtree(&self, id: &Uuid) -> ShapesPoolImpl {
        let Some(shape) = self.get(id) else {
            panic!("Subtree not found");
        };

        let mut shapes = vec![];
        let mut new_idx = 0;
        let mut uuid_to_idx = IdMap::default();

        for child_id in shape.all_children_iter(self, true, true) {
            let Some(child_shape) = self.get(&child_id) else {
                panic!("Not found");
            };
            shapes.push(child_shape.clone());
            uuid_to_idx.insert(child_id, new_idx);
            new_idx += 1;
        }

        ShapesPoolImpl {
            shapes,
            counter: new_idx,
            uuid_to_idx,
            modified_shape_cache: IdMap::default(),
            modifiers: IdMap::default(),
            modifier_uuids: Vec::new(),
            uniform_move: None,
            moved_spaces: Vec::new(),
            owns_spaces: false,
            structure: IdMap::default(),
            scale_content: IdMap::default(),
        }
    }

    /// Descendants of `idx` without a modifier of their own, stopping at the subtrees of
    /// those that have one: they inherit from their nearest ancestor with a modifier.
    fn collect_inheriting_descendants(
        &self,
        idx: usize,
        modifiers: &IdMap<usize, skia::Matrix>,
    ) -> Vec<usize> {
        let mut result = Vec::new();
        let mut queue: VecDeque<&Uuid> = VecDeque::new();
        let shape = &self.shapes[idx];
        for child_id in shape.children_ids_iter(true) {
            queue.push_back(child_id);
        }
        while let Some(child_id) = queue.pop_front() {
            if let Some(&child_idx) = self.uuid_to_idx.get(child_id) {
                if modifiers.contains_key(&child_idx) {
                    continue;
                }
                result.push(child_idx);
                let child_shape = &self.shapes[child_idx];
                for grandchild_id in child_shape.children_ids_iter(true) {
                    queue.push_back(grandchild_id);
                }
            }
        }
        result
    }

    fn find_nearest_ancestor_modifier(&self, idx: usize) -> Option<Matrix> {
        let mut current_idx = idx;
        loop {
            let shape = &self.shapes[current_idx];
            let parent_id = shape.parent_id?;
            if parent_id == Uuid::nil() {
                return None;
            }
            let &parent_idx = self.uuid_to_idx.get(&parent_id)?;
            if let Some(matrix) = self.modifiers.get(&parent_idx) {
                return Some(*matrix);
            }
            current_idx = parent_idx;
        }
    }

    fn to_update_bool(&self, shape: &Shape) -> bool {
        if !shape.is_bool() {
            return false;
        }

        let default = &Matrix::default();

        // Get parent modifier by index
        let parent_idx = self.uuid_to_idx.get(&shape.id);
        let parent_modifier = parent_idx
            .and_then(|idx| self.modifiers.get(idx))
            .unwrap_or(default);

        // Returns true if the transform of any child is different to the parent's
        shape.all_children_iter(self, true, false).any(|child_id| {
            let child_modifier = self
                .uuid_to_idx
                .get(&child_id)
                .and_then(|idx| self.modifiers.get(idx))
                .unwrap_or(default);
            !math::is_close_matrix(parent_modifier, child_modifier)
        })
    }
}

impl Default for ShapesPoolImpl {
    fn default() -> Self {
        Self::new()
    }
}

impl Clone for ShapesPoolImpl {
    fn clone(&self) -> Self {
        ShapesPoolImpl {
            shapes: self.shapes.clone(),
            counter: self.counter,
            uuid_to_idx: self.uuid_to_idx.clone(),
            // The modified_shape_cache is a derived/computed cache; reset it on clone
            // so it gets lazily rebuilt on demand rather than cloning OnceCell state.
            modified_shape_cache: IdMap::default(),
            modifiers: self.modifiers.clone(),
            modifier_uuids: self.modifier_uuids.clone(),
            // A move of the same roots only resets the cache entries it
            // finds, and the clone starts without any.
            uniform_move: None,
            // The shapes share their board spaces with the clone, moves
            // included: the pool that moved them takes the moves back.
            moved_spaces: Vec::new(),
            owns_spaces: false,
            structure: self.structure.clone(),
            scale_content: self.scale_content.clone(),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn get_mut_refreshes_the_modified_shape() {
        let mut pool = ShapesPool::new();
        pool.initialize(1);
        let id = Uuid::new_v4();
        pool.add_shape(id).set_opacity(1.0);

        pool.set_modifiers(HashMap::from([(id, skia::Matrix::translate((10.0, 0.0)))]));
        assert_eq!(pool.get(&id).expect("shape").opacity, 1.0);

        pool.get_mut(&id).expect("shape").set_opacity(0.5);
        assert_eq!(pool.get(&id).expect("shape").opacity, 0.5);
    }

    fn pool_with_parent_and_child() -> (ShapesPool, Uuid, Uuid) {
        let mut pool = ShapesPool::new();
        pool.initialize(2);
        let parent = Uuid::new_v4();
        let child = Uuid::new_v4();
        pool.add_shape(parent).add_child(child);
        pool.add_shape(child).set_parent(parent);
        (pool, parent, child)
    }

    #[test]
    fn with_export_root_hides_only_the_root_fills() {
        let (mut pool, parent, child) = pool_with_parent_and_child();
        let fills = vec![shapes::Fill::Solid(shapes::SolidColor(skia::Color::RED))];
        for id in [parent, child] {
            let shape = pool.get_mut(&id).expect("shape");
            shape.set_fills(fills.clone());
            shape.set_hide_fill_on_export(true);
        }

        pool.with_export_root(&parent, |tree| {
            assert!(tree.get(&parent).expect("parent").fills.is_empty());
            assert_eq!(tree.get(&child).expect("child").fills, fills);
        });

        assert_eq!(pool.get(&parent).expect("parent").fills, fills);
    }

    #[test]
    fn set_modifiers_passes_a_move_down_to_children() {
        let (mut pool, parent, child) = pool_with_parent_and_child();
        let translate = skia::Matrix::translate((10.0, 0.0));

        pool.set_modifiers(HashMap::from([(parent, translate)]));

        assert_eq!(pool.get_modifier(&child), Some(&translate));
    }

    #[test]
    fn set_modifiers_passes_a_move_down_to_bool_operands() {
        let (mut pool, parent, child) = pool_with_parent_and_child();
        pool.get_mut(&parent)
            .expect("parent")
            .set_shape_type(shapes::Type::Bool(shapes::Bool::default()));
        let translate = skia::Matrix::translate((10.0, 0.0));

        pool.set_modifiers(HashMap::from([(parent, translate)]));

        assert_eq!(pool.get_modifier(&child), Some(&translate));
    }

    #[test]
    fn set_modifiers_passes_a_move_down_to_the_mask() {
        let mut pool = ShapesPool::new();
        pool.initialize(3);
        let (group, mask, content) = (Uuid::new_v4(), Uuid::new_v4(), Uuid::new_v4());
        let shape = pool.add_shape(group);
        shape.set_shape_type(shapes::Type::Group(shapes::Group { masked: true }));
        shape.add_child(mask);
        shape.add_child(content);
        pool.add_shape(mask).set_parent(group);
        pool.add_shape(content).set_parent(group);
        let translate = skia::Matrix::translate((10.0, 0.0));

        pool.set_modifiers(HashMap::from([(group, translate)]));

        assert_eq!(pool.get_modifier(&mask), Some(&translate));
        assert_eq!(pool.get_modifier(&content), Some(&translate));
    }

    #[test]
    fn moving_the_same_roots_again_moves_their_descendants_again() {
        let (mut pool, parent, child) = pool_with_parent_and_child();
        pool.get_mut(&child)
            .expect("child")
            .set_selrect(0.0, 0.0, 5.0, 5.0);
        pool.set_modifiers(HashMap::from([(
            parent,
            skia::Matrix::translate((10.0, 0.0)),
        )]));
        assert_eq!(pool.get(&child).expect("child").selrect.left, 10.0);

        let next = skia::Matrix::translate((20.0, 3.0));
        pool.set_modifiers(HashMap::from([(parent, next)]));

        assert_eq!(pool.get_modifier(&parent), Some(&next));
        assert_eq!(pool.get_modifier(&child), Some(&next));
        let moved = pool.get(&child).expect("child").selrect;
        assert_eq!((moved.left, moved.top), (20.0, 3.0));
    }

    #[test]
    fn a_move_after_the_tree_changes_reaches_the_new_shapes() {
        let (mut pool, parent, child) = pool_with_parent_and_child();
        pool.set_modifiers(HashMap::from([(
            parent,
            skia::Matrix::translate((10.0, 0.0)),
        )]));
        let grandchild = Uuid::new_v4();
        pool.add_shape(grandchild).set_parent(child);
        pool.get_mut(&child).expect("child").add_child(grandchild);

        let next = skia::Matrix::translate((20.0, 0.0));
        pool.set_modifiers(HashMap::from([(parent, next)]));

        assert_eq!(pool.get_modifier(&grandchild), Some(&next));
    }

    #[test]
    fn a_move_of_other_roots_leaves_the_previous_ones() {
        let (mut pool, parent, child) = pool_with_parent_and_child();
        pool.set_modifiers(HashMap::from([(
            parent,
            skia::Matrix::translate((10.0, 0.0)),
        )]));

        let next = skia::Matrix::translate((20.0, 0.0));
        pool.set_modifiers(HashMap::from([(child, next)]));

        assert_eq!(pool.get_modifier(&parent), None);
        assert_eq!(pool.get_modifier(&child), Some(&next));
    }

    #[test]
    fn a_move_after_cleaning_the_modifiers_expands_again() {
        let (mut pool, parent, child) = pool_with_parent_and_child();
        let translate = skia::Matrix::translate((10.0, 0.0));
        pool.set_modifiers(HashMap::from([(parent, translate)]));
        pool.clean_all();

        pool.set_modifiers(HashMap::from([(parent, translate)]));

        assert_eq!(pool.get_modifier(&child), Some(&translate));
        assert_eq!(pool.get(&child).expect("child").selrect.left, 10.0);
    }

    #[test]
    fn a_snapped_drag_moves_the_descendants_after_each_clear() {
        let (mut pool, parent, child) = pool_with_parent_and_child();
        pool.get_mut(&child)
            .expect("child")
            .set_selrect(0.0, 0.0, 5.0, 5.0);
        pool.set_modifiers(HashMap::from([(
            parent,
            skia::Matrix::translate((10.0, 0.0)),
        )]));
        assert_eq!(pool.get(&child).expect("child").selrect.left, 10.0);

        // Each move of a snapped drag propagates from the shapes as stored.
        pool.clear_transform_modifiers();
        assert_eq!(pool.get_modifier(&child), None);
        assert_eq!(pool.get(&child).expect("child").selrect.left, 0.0);
        assert!(pool.modifier_ids().is_empty());

        let next = skia::Matrix::translate((20.0, 3.0));
        pool.set_modifiers(HashMap::from([(parent, next)]));

        assert_eq!(pool.get_modifier(&child), Some(&next));
        let moved = pool.get(&child).expect("child").selrect;
        assert_eq!((moved.left, moved.top), (20.0, 3.0));
        assert_eq!(pool.modifier_ids(), &[parent]);
    }

    #[test]
    fn a_move_after_a_clear_and_a_change_expands_again() {
        let (mut pool, parent, child) = pool_with_parent_and_child();
        pool.set_modifiers(HashMap::from([(
            parent,
            skia::Matrix::translate((10.0, 0.0)),
        )]));
        pool.clear_transform_modifiers();
        let grandchild = Uuid::new_v4();
        pool.add_shape(grandchild).set_parent(child);
        pool.get_mut(&child).expect("child").add_child(grandchild);

        let next = skia::Matrix::translate((20.0, 0.0));
        pool.set_modifiers(HashMap::from([(parent, next)]));

        assert_eq!(pool.get_modifier(&grandchild), Some(&next));
    }

    #[test]
    fn a_clone_moves_the_descendants_again() {
        let (mut pool, parent, child) = pool_with_parent_and_child();
        pool.get_mut(&child)
            .expect("child")
            .set_selrect(0.0, 0.0, 5.0, 5.0);
        pool.set_modifiers(HashMap::from([(
            parent,
            skia::Matrix::translate((10.0, 0.0)),
        )]));
        let mut clone = pool.clone();

        clone.set_modifiers(HashMap::from([(
            parent,
            skia::Matrix::translate((20.0, 0.0)),
        )]));

        assert_eq!(clone.get(&child).expect("child").selrect.left, 20.0);
    }

    #[test]
    fn set_modifiers_keeps_a_resize_on_the_parent() {
        let (mut pool, parent, child) = pool_with_parent_and_child();

        pool.set_modifiers(HashMap::from([(parent, skia::Matrix::scale((1.0, 2.4)))]));

        assert_eq!(pool.get_modifier(&child), None);
    }
}
