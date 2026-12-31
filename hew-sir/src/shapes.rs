//! Tables of concrete shapes, found by position or by type.

use std::fmt;
use std::ops::{Deref, DerefMut};
use std::sync::OnceLock;

use hew_types::ResolvedTy;
use rustc_hash::{FxBuildHasher, FxHashMap};

use crate::{SemAggregateShape, SemVariantShape};

/// A shape that one concrete type has.
pub trait TypedShape {
    fn ty(&self) -> &ResolvedTy;
}

impl TypedShape for SemAggregateShape {
    fn ty(&self) -> &ResolvedTy {
        &self.aggregate_ty
    }
}

impl TypedShape for SemVariantShape {
    fn ty(&self) -> &ResolvedTy {
        &self.enum_ty
    }
}

/// The shapes of a module in ID order. The first search by type builds an
/// index, which any later change to the shapes drops.
pub struct ShapeTable<S> {
    shapes: Vec<S>,
    by_type: OnceLock<FxHashMap<ResolvedTy, usize>>,
}

impl<S: TypedShape> ShapeTable<S> {
    /// The first shape of exactly this type.
    #[must_use]
    pub fn for_type(&self, ty: &ResolvedTy) -> Option<&S> {
        let index = self.by_type.get_or_init(|| {
            let mut index = FxHashMap::with_capacity_and_hasher(self.shapes.len(), FxBuildHasher);
            for (position, shape) in self.shapes.iter().enumerate() {
                index.entry(shape.ty().clone()).or_insert(position);
            }
            index
        });
        index.get(ty).map(|position| &self.shapes[*position])
    }
}

impl<S> From<Vec<S>> for ShapeTable<S> {
    fn from(shapes: Vec<S>) -> Self {
        Self {
            shapes,
            by_type: OnceLock::new(),
        }
    }
}

impl<S> Default for ShapeTable<S> {
    fn default() -> Self {
        Vec::new().into()
    }
}

impl<S: Clone> Clone for ShapeTable<S> {
    fn clone(&self) -> Self {
        self.shapes.clone().into()
    }
}

impl<S: PartialEq> PartialEq for ShapeTable<S> {
    fn eq(&self, other: &Self) -> bool {
        self.shapes == other.shapes
    }
}

impl<S: fmt::Debug> fmt::Debug for ShapeTable<S> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.shapes.fmt(formatter)
    }
}

impl<S> Deref for ShapeTable<S> {
    type Target = Vec<S>;

    fn deref(&self) -> &Vec<S> {
        &self.shapes
    }
}

impl<S> DerefMut for ShapeTable<S> {
    fn deref_mut(&mut self) -> &mut Vec<S> {
        self.by_type.take();
        &mut self.shapes
    }
}

impl<'a, S> IntoIterator for &'a ShapeTable<S> {
    type Item = &'a S;
    type IntoIter = std::slice::Iter<'a, S>;

    fn into_iter(self) -> Self::IntoIter {
        self.shapes.iter()
    }
}

impl<'a, S> IntoIterator for &'a mut ShapeTable<S> {
    type Item = &'a mut S;
    type IntoIter = std::slice::IterMut<'a, S>;

    fn into_iter(self) -> Self::IntoIter {
        self.iter_mut()
    }
}
