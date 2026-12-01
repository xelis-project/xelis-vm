use std::{
    collections::hash_map::RandomState,
    hash::{BuildHasher, Hash, Hasher},
};

use indexmap::{
    map::{
        raw_entry_v1::RawEntryMut,
        IntoIter,
        Iter,
        Keys,
        RawEntryApiV1,
        Values,
        ValuesMut,
    },
    IndexMap,
};

use crate::{VMContext, ValueError};

/// Gas hooks for keys that use ordinary `Hash` and `Eq`.
pub trait GasMapKey: Hash + Eq {
    /// Validate the key and charge its hash cost before hashing.
    fn pre_hash_cost(&self, _: &mut VMContext<'_, '_>) -> Result<(), ValueError> {
        Ok(())
    }

    /// Charge this key's share of equality. The query always pays, and an
    /// equal stored key pays after the lookup finds it.
    fn pre_eq_cost(&self, _: &mut VMContext<'_, '_>) -> Result<(), ValueError> {
        Ok(())
    }
}

/// An insertion-ordered map that passes the caller's execution context to key operations.
/// The backing map and mutable keys are private.
/// Cloning copies IndexMap's cached hashes without hashing or comparing keys.
#[derive(Debug, Clone)]
pub struct GasMap<K, V> {
    entries: IndexMap<K, V>,
}

/// Charge the query's hash and equality costs, then compute its hash once.
/// Raw-entry lookups and insertions reuse this hash rather than computing it again.
#[inline]
fn key_hash<K: GasMapKey, V>(
    map: &IndexMap<K, V>,
    key: &K,
    context: &mut VMContext<'_, '_>,
) -> Result<u64, ValueError> {
    key.pre_hash_cost(context)?;
    key.pre_eq_cost(context)?;
    let mut state = map.hasher().build_hasher();
    key.hash(&mut state);

    Ok(state.finish())
}

/// Probe with ordinary equality and charge the stored key on a match.
#[inline]
fn entry<'a, K: GasMapKey, V>(
    map: &'a mut IndexMap<K, V>,
    key: &K,
    hash: u64,
    context: &mut VMContext<'_, '_>,
) -> Result<RawEntryMut<'a, K, V, RandomState>, ValueError> {
    let entry = map.raw_entry_mut_v1().from_hash(hash, |candidate| key == candidate);
    if let RawEntryMut::Occupied(entry) = &entry {
        entry.key().pre_eq_cost(context)?;
    }
    Ok(entry)
}

impl<K, V> Default for GasMap<K, V> {
    fn default() -> Self {
        Self {
            entries: IndexMap::new(),
        }
    }
}

impl<K: GasMapKey, V> GasMap<K, V> {
    /// Build a map using the same metering as individual insertions.
    pub fn from_entries(
        entries: impl IntoIterator<Item = (K, V)>,
        context: &mut VMContext<'_, '_>,
    ) -> Result<Self, ValueError> {
        let entries = entries.into_iter();
        let mut map = Self::with_capacity(entries.size_hint().0);

        for (key, value) in entries {
            map.insert(key, value, context)?;
        }

        Ok(map)
    }

    /// Build host data outside execution. VM execution must use `from_entries`.
    pub(crate) fn from_entries_unmetered(entries: impl IntoIterator<Item = (K, V)>) -> Self {
        Self {
            entries: entries.into_iter().collect(),
        }
    }

    /// Charge the query, then charge the stored key if it matches.
    #[inline]
    pub fn get<'a>(&'a self, key: &K, context: &mut VMContext<'_, '_>) -> Result<Option<&'a V>, ValueError> {
        let hash = key_hash(&self.entries, key, context)?;
        let Some((candidate, value)) = self.entries.raw_entry_v1().from_hash(hash, |candidate| key == candidate) else {
            return Ok(None);
        };
        candidate.pre_eq_cost(context)?;
        Ok(Some(value))
    }

    #[inline]
    pub fn contains_key(&self, key: &K, context: &mut VMContext<'_, '_>) -> Result<bool, ValueError> {
        Ok(self.get(key, context)?.is_some())
    }

    /// Charge the query and, on update, the existing key.
    #[inline]
    pub fn insert(
        &mut self,
        key: K,
        value: V,
        context: &mut VMContext<'_, '_>,
    ) -> Result<Option<V>, ValueError> {
        let hash = key_hash(&self.entries, &key, context)?;

        match entry(&mut self.entries, &key, hash, context)? {
            RawEntryMut::Occupied(mut entry) => Ok(Some(entry.insert(value))),
            RawEntryMut::Vacant(entry) => {
                // A regular insertion would compute the hash a second time.
                entry.insert_hashed_nocheck(hash, key, value);
                Ok(None)
            }
        }
    }

    #[inline]
    pub fn shift_remove(&mut self, key: &K, context: &mut VMContext<'_, '_>) -> Result<Option<V>, ValueError> {
        let hash = key_hash(&self.entries, key, context)?;

        match entry(&mut self.entries, key, hash, context)? {
            RawEntryMut::Occupied(entry) => Ok(Some(entry.shift_remove())),
            RawEntryMut::Vacant(_) => Ok(None),
        }
    }

    #[inline]
    pub fn swap_remove(&mut self, key: &K, context: &mut VMContext<'_, '_>) -> Result<Option<V>, ValueError> {
        let hash = key_hash(&self.entries, key, context)?;

        match entry(&mut self.entries, key, hash, context)? {
            RawEntryMut::Occupied(entry) => Ok(Some(entry.swap_remove())),
            RawEntryMut::Vacant(_) => Ok(None),
        }
    }
}

impl<K, V> GasMap<K, V> {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn with_capacity(capacity: usize) -> Self {
        Self {
            entries: IndexMap::with_capacity(capacity),
        }
    }

    pub fn len(&self) -> usize {
        self.entries.len()
    }

    pub fn is_empty(&self) -> bool {
        self.entries.is_empty()
    }

    pub fn clear(&mut self) {
        self.entries.clear();
    }

    // Iteration and value mutation neither hash nor compare keys.
    pub fn iter(&self) -> Iter<'_, K, V> {
        self.entries.iter()
    }

    pub fn keys(&self) -> Keys<'_, K, V> {
        self.entries.keys()
    }

    pub fn values(&self) -> Values<'_, K, V> {
        self.entries.values()
    }

    pub fn values_mut(&mut self) -> ValuesMut<'_, K, V> {
        self.entries.values_mut()
    }

    pub(crate) fn get_index_mut(&mut self, index: usize) -> Option<(&K, &mut V)> {
        self.entries
            .get_index_mut(index)
            .map(|(key, value)| (&*key, value))
    }

    pub(crate) fn into_entries(self) -> IndexMap<K, V> {
        self.entries
    }
}

impl<K, V> IntoIterator for GasMap<K, V> {
    type Item = (K, V);
    type IntoIter = IntoIter<K, V>;

    fn into_iter(self) -> Self::IntoIter {
        self.entries.into_iter()
    }
}
