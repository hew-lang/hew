//! A frozen declaration inventory followed by one checker's additions.
//! A revision indexes shared rows directly. A program copies only the index Arc.
//! A program can extend a bucket (e.g. methods of an existing nominal) without
//! copying other keys or publishing its additions to the next program.

use rustc_hash::FxHashMap as HashMap;
use std::borrow::Borrow;
use std::hash::Hash;
use std::sync::Arc;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LayeredMap<K: Eq + Hash, V> {
    base: Option<Arc<HashMap<K, Arc<V>>>>,
    local: HashMap<K, V>,
}

impl<K: Eq + Hash, V> Default for LayeredMap<K, V> {
    fn default() -> Self {
        Self {
            base: None,
            local: HashMap::default(),
        }
    }
}

impl<K: Eq + Hash, V> LayeredMap<K, V> {
    pub(crate) fn freeze(&mut self)
    where
        K: Clone,
    {
        if self.local.is_empty() {
            return;
        }
        let index = Arc::make_mut(self.base.get_or_insert_with(Arc::default));
        index.extend(
            std::mem::take(&mut self.local)
                .into_iter()
                .map(|(k, v)| (k, Arc::new(v))),
        );
    }

    pub fn get<Q: Eq + Hash + ?Sized>(&self, key: &Q) -> Option<&V>
    where
        K: Borrow<Q>,
    {
        if !self.local.is_empty() {
            if let Some(row) = self.local.get(key) {
                return Some(row);
            }
        }
        self.base.as_ref()?.get(key).map(AsRef::as_ref)
    }

    pub fn insert(&mut self, key: K, value: V) {
        self.local.insert(key, value);
    }

    pub(crate) fn extend_value(&mut self, key: K) -> &mut V
    where
        V: Default + Clone,
    {
        self.local.entry(key).or_insert_with_key(|key| {
            self.base
                .as_ref()
                .and_then(|base| base.get(key))
                .map(|v| v.as_ref().clone())
                .unwrap_or_default()
        })
    }

    pub fn iter(&self) -> impl Iterator<Item = (&K, &V)> {
        self.base
            .iter()
            .flat_map(|base| base.iter().map(|(k, v)| (k, v.as_ref())))
            .filter(|(key, _)| self.local.is_empty() || !self.local.contains_key(*key))
            .chain(&self.local)
    }
}

impl<K: Eq + Hash, V> LayeredMap<K, V> {
    #[must_use]
    pub fn new() -> Self {
        Self::default()
    }
    pub fn keys(&self) -> impl Iterator<Item = &K> {
        self.iter().map(|(key, _)| key)
    }
    pub fn values(&self) -> impl Iterator<Item = &V> {
        self.iter().map(|(_, value)| value)
    }
    pub fn contains_key<Q: Eq + Hash + ?Sized>(&self, key: &Q) -> bool
    where
        K: Borrow<Q>,
    {
        self.get(key).is_some()
    }
    #[must_use]
    pub fn len(&self) -> usize {
        let Some(base) = &self.base else {
            return self.local.len();
        };
        base.len()
            + self
                .local
                .keys()
                .filter(|key| !base.contains_key(*key))
                .count()
    }
    #[must_use]
    pub fn is_empty(&self) -> bool {
        self.local.is_empty() && self.base.as_ref().is_none_or(|base| base.is_empty())
    }
    pub fn get_mut(&mut self, key: &K) -> Option<&mut V>
    where
        K: Clone,
        V: Clone,
    {
        if !self.local.contains_key(key) {
            self.local
                .insert(key.clone(), self.base.as_ref()?.get(key)?.as_ref().clone());
        }
        self.local.get_mut(key)
    }
    pub(crate) fn entry(&mut self, key: K) -> std::collections::hash_map::Entry<'_, K, V>
    where
        K: Clone,
        V: Clone,
    {
        if let Some(value) = self.base.as_ref().and_then(|base| base.get(&key)) {
            self.local
                .entry(key.clone())
                .or_insert_with(|| value.as_ref().clone());
        }
        self.local.entry(key)
    }
    /// Publish each new row through its owning unit. The resulting index
    /// shares both inherited values and values seen through another importer.
    pub(crate) fn freeze_with(&mut self, mut publish: impl FnMut(&K, V) -> Arc<V>)
    where
        K: Clone,
    {
        if self.local.is_empty() {
            return;
        }
        let index = Arc::make_mut(self.base.get_or_insert_with(Arc::default));
        index.extend(
            std::mem::take(&mut self.local)
                .into_iter()
                .map(|(key, value)| {
                    let row = publish(&key, value);
                    (key, row)
                }),
        );
    }

    /// Every row as one map this table owns alone.
    pub(crate) fn rows_mut(&mut self) -> &mut HashMap<K, V>
    where
        K: Clone,
        V: Clone,
    {
        if let Some(base) = self.base.take() {
            let mut rows: HashMap<K, V> = Arc::unwrap_or_clone(base)
                .into_iter()
                .map(|(key, row)| (key, Arc::unwrap_or_clone(row)))
                .collect();
            rows.extend(std::mem::take(&mut self.local));
            self.local = rows;
        }
        &mut self.local
    }

    pub(crate) fn values_mut(&mut self) -> impl Iterator<Item = &mut V>
    where
        K: Clone,
        V: Clone,
    {
        self.rows_mut().values_mut()
    }

    pub(crate) fn retain(&mut self, keep: impl FnMut(&K, &mut V) -> bool)
    where
        K: Clone,
        V: Clone,
    {
        self.rows_mut().retain(keep);
    }

    /// Take every row out, leaving the table empty.
    pub(crate) fn take_rows(&mut self) -> HashMap<K, V>
    where
        K: Clone,
        V: Clone,
    {
        std::mem::take(self.rows_mut())
    }

    pub fn clear(&mut self) {
        self.base = None;
        self.local.clear();
    }

    pub fn remove(&mut self, key: &K) -> Option<V>
    where
        K: Clone,
        V: Clone,
    {
        let base = self
            .base
            .as_mut()
            .filter(|index| index.contains_key(key))
            .and_then(|index| Arc::make_mut(index).remove(key));
        self.local
            .remove(key)
            .or_else(|| base.map(Arc::unwrap_or_clone))
    }

    pub(crate) fn attach(&mut self, rows: impl Iterator<Item = (K, Arc<V>)>)
    where
        K: Clone,
    {
        let mut rows = rows.peekable();
        if rows.peek().is_some() {
            Arc::make_mut(self.base.get_or_insert_with(Arc::default)).extend(rows);
        }
    }

    pub(crate) fn attach_index(&mut self, other: &Self)
    where
        K: Clone,
    {
        if let Some(extra) = &other.base {
            let index = Arc::make_mut(self.base.get_or_insert_with(Arc::default));
            index.extend(
                extra
                    .iter()
                    .map(|(key, row)| (key.clone(), Arc::clone(row))),
            );
        }
    }
    pub(crate) fn local(&self) -> &HashMap<K, V> {
        &self.local
    }
    pub(crate) fn local_mut(&mut self) -> &mut HashMap<K, V> {
        &mut self.local
    }
    /// Select the solved view at handoff. A client addition to a library
    /// type takes precedence over the frozen definition.
    pub(crate) fn map_local(
        &self,
        solved: Self,
        already_solved: Option<&Self>,
        mut resolve: impl FnMut(&K, &V) -> V,
    ) -> Self
    where
        K: Clone,
    {
        // A single-use library shares the input rows between body writers
        // and the client. It resolves them only at the client's handoff.
        if self.base.is_some() && solved.base.is_none() && already_solved.is_none() {
            return self
                .iter()
                .map(|(k, v)| (k.clone(), resolve(k, v)))
                .collect();
        }
        Self {
            base: solved.base,
            local: self
                .local
                .iter()
                .filter(|(key, _)| already_solved.is_none_or(|rows| !rows.contains_key(*key)))
                .map(|(key, v)| (key.clone(), resolve(key, v)))
                .collect(),
        }
    }
}

impl<K: Eq + Hash, V, const N: usize> From<[(K, V); N]> for LayeredMap<K, V> {
    fn from(entries: [(K, V); N]) -> Self {
        entries.into_iter().collect()
    }
}
impl<K: Eq + Hash, V> Extend<(K, V)> for LayeredMap<K, V> {
    fn extend<I: IntoIterator<Item = (K, V)>>(&mut self, rows: I) {
        self.local.extend(rows);
    }
}
impl<K: Eq + Hash + Clone, V: Clone> IntoIterator for LayeredMap<K, V> {
    type Item = (K, V);
    type IntoIter = std::collections::hash_map::IntoIter<K, V>;
    fn into_iter(mut self) -> Self::IntoIter {
        self.take_rows().into_iter()
    }
}
impl<K: Eq + Hash, V> FromIterator<(K, V)> for LayeredMap<K, V> {
    fn from_iter<I: IntoIterator<Item = (K, V)>>(iter: I) -> Self {
        Self {
            base: None,
            local: iter.into_iter().collect(),
        }
    }
}
impl<K: Eq + Hash, V> From<HashMap<K, V>> for LayeredMap<K, V> {
    fn from(local: HashMap<K, V>) -> Self {
        Self { base: None, local }
    }
}
impl<K: Eq + Hash, V> std::ops::Index<&K> for LayeredMap<K, V> {
    type Output = V;
    fn index(&self, key: &K) -> &V {
        self.get(key).expect("missing declaration")
    }
}
impl<'a, K: Eq + Hash, V> IntoIterator for &'a LayeredMap<K, V> {
    type Item = (&'a K, &'a V);
    type IntoIter = Box<dyn Iterator<Item = Self::Item> + 'a>;
    fn into_iter(self) -> Self::IntoIter {
        Box::new(self.iter())
    }
}

/// A fixed compiler row or a reserved library slot can acquire a source
/// in one program. Only the affected row moves into that program's layer.
#[derive(Clone, PartialEq, Eq)]
pub(crate) struct Rows<T> {
    base: Option<Arc<Vec<Arc<T>>>>,
    local: Vec<T>,
    adopted: HashMap<usize, Arc<T>>,
}

impl<T> Default for Rows<T> {
    fn default() -> Self {
        Self {
            base: None,
            local: Vec::new(),
            adopted: HashMap::default(),
        }
    }
}

impl<T> Extend<T> for Rows<T> {
    fn extend<I: IntoIterator<Item = T>>(&mut self, rows: I) {
        self.local.extend(rows);
    }
}

impl<T> FromIterator<T> for Rows<T> {
    fn from_iter<I: IntoIterator<Item = T>>(rows: I) -> Self {
        let mut table = Self::default();
        table.extend(rows);
        table
    }
}

impl<'a, T> IntoIterator for &'a Rows<T> {
    type Item = &'a T;
    type IntoIter = Box<dyn Iterator<Item = &'a T> + 'a>;
    fn into_iter(self) -> Self::IntoIter {
        Box::new(self.iter())
    }
}

impl<'a, T: Clone> IntoIterator for &'a mut Rows<T> {
    type Item = &'a mut T;
    type IntoIter = std::slice::IterMut<'a, T>;
    fn into_iter(self) -> Self::IntoIter {
        self.rows_mut().iter_mut()
    }
}

impl<T: Clone> IntoIterator for Rows<T> {
    type Item = T;
    type IntoIter = std::vec::IntoIter<T>;
    fn into_iter(mut self) -> Self::IntoIter {
        self.take_rows().into_iter()
    }
}

impl<T> Rows<T> {
    pub(crate) fn freeze(&mut self) {
        if self.local.is_empty() && self.adopted.is_empty() {
            return;
        }
        let rows = Arc::make_mut(self.base.get_or_insert_with(Arc::default));
        for (i, row) in self.adopted.drain() {
            rows[i] = row;
        }
        rows.extend(self.local.drain(..).map(Arc::new));
    }

    /// Every row as one list this table owns alone.
    pub(crate) fn rows_mut(&mut self) -> &mut Vec<T>
    where
        T: Clone,
    {
        if self.base.is_some() {
            self.freeze();
            let base = self.base.take().map_or_else(Vec::new, Arc::unwrap_or_clone);
            self.local = base.into_iter().map(Arc::unwrap_or_clone).collect();
        }
        &mut self.local
    }

    /// Take every row out, leaving the table empty.
    pub(crate) fn take_rows(&mut self) -> Vec<T>
    where
        T: Clone,
    {
        std::mem::take(self.rows_mut())
    }

    fn prefix(&self) -> usize {
        self.base.as_ref().map_or(0, |base| base.len())
    }

    pub(crate) fn len(&self) -> usize {
        self.prefix() + self.local.len()
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.len() == 0
    }

    pub(crate) fn retain(&mut self, keep: impl FnMut(&T) -> bool)
    where
        T: Clone,
    {
        self.rows_mut().retain(keep);
    }

    /// A caller interested only in new rows must not adopt frozen ones.
    pub(crate) fn local_row_mut(&mut self, index: usize) -> Option<&mut T> {
        let local = index.checked_sub(self.prefix())?;
        self.local.get_mut(local)
    }

    pub(crate) fn push(&mut self, row: T) {
        self.local.push(row);
    }

    pub(crate) fn iter(&self) -> impl Iterator<Item = &T> {
        self.base
            .iter()
            .flat_map(|base| base.iter())
            .enumerate()
            .map(|(index, row)| self.adopted.get(&index).unwrap_or(row).as_ref())
            .chain(&self.local)
    }

    /// A compiler-known declaration gains its library source without copying
    /// the row into each program that imports it.
    pub(crate) fn adopt_shared(&mut self, index: usize, row: &Arc<T>) {
        assert!(index < self.prefix(), "only a reserved row can be adopted");
        self.adopted.insert(index, Arc::clone(row));
    }

    pub(crate) fn adopt(&mut self, index: usize) -> &mut T
    where
        T: Clone,
    {
        if let Some(base) = &self.base {
            if index < base.len() {
                return Arc::make_mut(
                    self.adopted
                        .entry(index)
                        .or_insert_with(|| Arc::clone(&base[index])),
                );
            }
            return &mut self.local[index - base.len()];
        }
        &mut self.local[index]
    }
}

impl<T> std::ops::Index<usize> for Rows<T> {
    type Output = T;
    fn index(&self, index: usize) -> &T {
        if let Some(base) = &self.base {
            if index < base.len() {
                if self.adopted.is_empty() {
                    return &base[index];
                }
                return self.adopted.get(&index).unwrap_or(&base[index]).as_ref();
            }
            return &self.local[index - base.len()];
        }
        &self.local[index]
    }
}

impl<T: std::fmt::Debug> std::fmt::Debug for Rows<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_list().entries(self.iter()).finish()
    }
}

#[cfg(test)]
mod tests {
    use super::{LayeredMap, Rows};

    #[test]
    fn a_frozen_map_and_its_copy_keep_their_own_changes() {
        let mut map = LayeredMap::from([(1, "one"), (2, "two")]);
        map.freeze();
        let mut copy = map.clone();
        assert!(copy.local().is_empty(), "the copy shares every frozen row");

        copy.insert(1, "uno");
        copy.insert(3, "three");
        map.insert(2, "zwei");
        map.freeze();
        assert_eq!(copy.len(), 3);
        assert_eq!(map.get(&1), Some(&"one"));
        assert_eq!(copy.get(&2), Some(&"two"));

        map.retain(|key, _| *key == 2);
        assert_eq!(
            map.take_rows().into_iter().collect::<Vec<_>>(),
            [(2, "zwei")]
        );
        assert!(map.is_empty());
        for value in copy.values_mut() {
            *value = "changed";
        }
        assert!(copy.values().all(|value| *value == "changed"));
    }

    #[test]
    fn frozen_rows_and_their_copy_keep_their_own_changes_in_order() {
        let mut rows = Rows::from_iter([1, 2]);
        rows.freeze();
        let mut copy = rows.clone();
        copy.push(3);
        rows.push(4);
        rows.freeze();
        rows.push(5);
        rows.retain(|row| *row != 1);
        assert_eq!(rows.take_rows(), [2, 4, 5]);
        assert!(rows.is_empty());
        for row in &mut copy {
            *row *= 10;
        }
        assert_eq!(copy.into_iter().collect::<Vec<_>>(), [10, 20, 30]);
    }
}
