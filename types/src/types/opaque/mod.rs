use std::{
    any::TypeId,
    borrow::Cow,
    fmt::{
        Debug,
        Display,
        Formatter,
        Result as FmtResult,
    },
    hash::{Hash, Hasher},
};

use matriochka::{Error as ContextError, OptionExt, ResultExt as _};
use schemars::*;
use serde::{
    de::Error as DeserializeError,
    ser::{Error as SerializeError, SerializeStruct},
    Deserialize,
    Deserializer,
    Serialize,
    Serializer,
};
use serde_json::Value;
use traits::*;

use super::Type;
use crate::{
    VMContext,
    Heap,
    HeapError,
    IdentifierType,
    OwnedValue,
    RuntimeValue,
    StackValue,
    ValueError,
    ValuePointer,
};

pub mod traits;
mod runtime;
pub use runtime::RuntimeOpaqueWrapper;

/// Type-level markers that can be declared on an [`OpaqueType`] descriptor.
/// These drive static type-checking behaviour (method-dispatch compatibility,
/// etc.). Runtime capabilities are exposed separately by `dyn Opaque`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
#[repr(u8)]
pub enum OpaqueTypeTrait {
    /// The type is an iterable container (e.g. `Iterator<T>`).  Any
    /// `Array<T>`, `Range<T>`, or other `Iterable` opaque with a compatible
    /// element type may substitute for it during method-dispatch matching.
    Iterable = 1,
}

/// Compact capability flags. Serde retains the existing list-of-markers format.
#[derive(Debug, Default, Clone, Copy)]
struct OpaqueTypeTraits(u8);

impl OpaqueTypeTraits {
    fn is_empty(&self) -> bool {
        self.0 == 0
    }

    fn insert(&mut self, marker: OpaqueTypeTrait) {
        self.0 |= marker as u8;
    }

    fn contains(&self, marker: OpaqueTypeTrait) -> bool {
        self.0 & marker as u8 != 0
    }
}

impl Serialize for OpaqueTypeTraits {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        let markers: Vec<_> = [OpaqueTypeTrait::Iterable]
            .into_iter()
            .filter(|marker| self.contains(*marker))
            .collect();

        markers.serialize(serializer)
    }
}

impl<'de> Deserialize<'de> for OpaqueTypeTraits {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        let mut flags = Self::default();

        for marker in Vec::<OpaqueTypeTrait>::deserialize(deserializer)? {
            flags.insert(marker);
        }

        Ok(flags)
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
struct OpaqueTypeInner {
    id: IdentifierType,
    name: Cow<'static, str>,
    allow_external_input: bool,
    /// How many generic parameters this type accepts (0 = non-generic template)
    #[serde(default)]
    generics_count: u8,
    /// Concrete generic parameters when instantiated (empty for template)
    #[serde(default)]
    generics: Vec<Type>,
    /// Type-level trait markers declared on this opaque type descriptor.
    #[serde(default, skip_serializing_if = "OpaqueTypeTraits::is_empty")]
    traits: OpaqueTypeTraits,
}

impl PartialEq for OpaqueTypeInner {
    fn eq(&self, other: &Self) -> bool {
        self.id == other.id && self.generics == other.generics
    }
}
impl Eq for OpaqueTypeInner {}

impl Hash for OpaqueTypeInner {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.id.hash(state);
        self.generics.hash(state);
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct OpaqueType(OpaqueTypeInner);

impl OpaqueType {
    pub fn new(id: IdentifierType, name: &'static str) -> Self {
        Self::with(id, name, false)
    }

    pub fn with(id: IdentifierType, name: &'static str, allow_external_input: bool) -> Self {
        Self(OpaqueTypeInner {
            id,
            name: name.into(),
            allow_external_input,
            generics_count: 0,
            generics: Vec::new(),
            traits: OpaqueTypeTraits::default(),
        })
    }

    /// Create a generic template that accepts `generics_count` type parameters.
    pub fn with_generics_count(
        id: IdentifierType,
        name: &'static str,
        allow_external_input: bool,
        generics_count: u8,
    ) -> Self {
        Self(OpaqueTypeInner {
            id,
            name: name.into(),
            allow_external_input,
            generics_count,
            generics: Vec::new(),
            traits: OpaqueTypeTraits::default(),
        })
    }

    /// Instantiate this (template) OpaqueType with concrete type arguments.
    pub fn with_generics(&self, generics: Vec<Type>) -> Self {
        Self(OpaqueTypeInner {
            id: self.0.id,
            name: self.0.name.clone(),
            allow_external_input: self.0.allow_external_input,
            generics_count: self.0.generics_count,
            generics,
            traits: self.0.traits,
        })
    }

    /// Builder: add a type-level trait marker to this opaque type descriptor.
    /// Duplicate entries are silently ignored.
    pub fn with_trait(mut self, t: OpaqueTypeTrait) -> Self {
        self.0.traits.insert(t);
        self
    }

    /// Check whether this opaque type has the given type-level trait marker.
    pub fn has_trait(&self, t: OpaqueTypeTrait) -> bool {
        self.0.traits.contains(t)
    }

    /// Whether this type carries the [`OpaqueTypeTrait::Iterable`] marker.
    pub fn is_iterable(&self) -> bool {
        self.has_trait(OpaqueTypeTrait::Iterable)
    }

    pub fn id(&self) -> IdentifierType {
        self.0.id
    }

    pub fn name(&self) -> &str {
        &self.0.name
    }

    pub fn allow_external_input(&self) -> bool {
        self.0.allow_external_input
    }

    /// How many generic parameters the type declares (0 = non-generic).
    pub fn generics_count(&self) -> u8 {
        self.0.generics_count
    }

    /// The concrete generic parameters (empty when this is a template).
    pub fn generics(&self) -> &[Type] {
        &self.0.generics
    }
}

impl Display for OpaqueType {
    fn fmt<'fmt>(&self, f: &mut Formatter<'fmt>) -> FmtResult {
        write!(f, "{}", self.0.name)?;
        if !self.0.generics.is_empty() {
            write!(f, "<")?;
            for (i, g) in self.0.generics.iter().enumerate() {
                if i > 0 {
                    write!(f, ", ")?;
                }
                write!(f, "{}", g)?;
            }
            write!(f, ">")?;
        }
        Ok(())
    }
}

impl Serialize for OpaqueType {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        self.0.serialize(serializer)
    }
}

impl<'a> Deserialize<'a> for OpaqueType {
    fn deserialize<D: Deserializer<'a>>(deserializer: D) -> Result<Self, D::Error> {
        Ok(Self(OpaqueTypeInner::deserialize(deserializer)?))
    }
}

/// A directly contained VM value or opaque object, borrowed without a wrapper.
#[derive(Debug, Clone, Copy)]
pub enum OpaqueChild<'a> {
    Value(&'a RuntimeValue),
    Owned(&'a OwnedValue),
    Pointer(&'a ValuePointer),
    Opaque(&'a dyn OpaqueValue),
}

impl<'a> From<&'a OwnedValue> for OpaqueChild<'a> {
    fn from(value: &'a OwnedValue) -> Self {
        Self::Owned(value)
    }
}

impl<'a> From<&'a RuntimeValue> for OpaqueChild<'a> {
    fn from(value: &'a RuntimeValue) -> Self {
        Self::Value(value)
    }
}

impl<'a> From<&'a dyn OpaqueValue> for OpaqueChild<'a> {
    fn from(value: &'a dyn OpaqueValue) -> Self {
        Self::Opaque(value)
    }
}

impl<'a> From<&'a StackValue> for OpaqueChild<'a> {
    fn from(value: &'a StackValue) -> Self {
        match value {
            StackValue::Owned(value) => Self::Value(value),
            StackValue::Pointer { ptr, .. } => Self::Pointer(ptr),
        }
    }
}

impl<'a> From<&'a ValuePointer> for OpaqueChild<'a> {
    fn from(value: &'a ValuePointer) -> Self {
        Self::Pointer(value)
    }
}

/// Runtime edges rewritten by the heap's iterative detachment walker.
pub enum OpaqueChildMut<'a> {
    Value(&'a mut RuntimeValue),
    Pointer(&'a mut ValuePointer),
    Stack(&'a mut StackValue),
}

/// Shared inspection capabilities. This trait exposes no heap access.
pub trait OpaqueValue: AsAny + DynType + JSONHelper + Debug {
    /// Return the binary serialization capability when supported.
    fn as_serializable(&self) -> Option<&dyn DynSerializable> {
        None
    }

    /// Return the hashing capability when supported for this value.
    /// Return None when support depends on contents that cannot be hashed.
    fn as_hashable(&self) -> Option<&dyn DynHash> {
        None
    }

    /// Return the value equality capability when supported for this value.
    /// Without it, wrappers compare equal only when they are the same wrapper.
    fn as_eq(&self) -> Option<&dyn DynEq> {
        None
    }

    /// Prepay the gas cost of a metered hash. The default adds no charge.
    fn pre_hash_cost(&self, _: &mut VMContext<'_, '_>) -> Result<(), ValueError> {
        Ok(())
    }

    /// Charge this operand's share of a metered comparison. A map operation
    /// charges the query before probing and an equal stored key after probing.
    /// The default adds no charge.
    fn pre_eq_cost(&self, _: &mut VMContext<'_, '_>) -> Result<(), ValueError> {
        Ok(())
    }

    /// Size used for value accounting, including non-serializable values.
    fn get_size(&self) -> Result<usize, ContextError> {
        self.as_serializable()
            .context("opaque value does not support size accounting")
            .and_then(DynSerializable::get_size)
    }

    /// Bytes owned directly by a runtime container, excluding its VM children.
    /// Returning a size opts the value and its children into runtime memory accounting.
    fn runtime_memory_usage(&self) -> Option<usize> {
        None
    }

    fn display<'fmt>(&self, f: &mut Formatter<'fmt>) -> FmtResult {
        write!(f, "Opaque<{0}>", self.get_type_name())
    }

    fn validate(&self) -> Result<(), ValueError> {
        Ok(())
    }

    /// Expose directly contained VM values and opaque objects to bounded checks.
    /// Containers must expose every contained value; scalar opaque types leave
    /// this empty. Visit direct children only; walkers handle their descendants.
    fn visit_children<'a>(&'a self, _: &mut dyn FnMut(OpaqueChild<'a>)) {}
}

/// Portable host data. It cannot contain non-Send runtime handles.
///
/// ```compile_fail
/// use silex_types::{Opaque, OwnedValue, ValuePointer};
/// #[derive(Debug, Clone, Opaque)]
/// #[opaque(runtime)]
/// struct Local(ValuePointer);
/// fn export(pointer: ValuePointer) -> OwnedValue {
///     OwnedValue::from(Local(pointer))
/// }
/// ```
pub trait Opaque: OpaqueValue + Send + Sync {
    fn clone_box(&self) -> Box<dyn Opaque>;

    fn deep_clone(&self) -> Box<dyn Opaque> {
        self.clone_box()
    }
}

fn opaque_equals(
    left: &dyn OpaqueValue,
    right: &dyn OpaqueValue,
    context: &mut VMContext<'_, '_>,
) -> Result<bool, ValueError> {
    if left.get_type() != right.get_type() {
        return Ok(false);
    }

    match (left.as_eq(), right.as_eq()) {
        (Some(left_eq), Some(right_eq)) => {
            left.pre_eq_cost(context)?;
            right.pre_eq_cost(context)?;
            Ok(left_eq.is_equal(right_eq))
        }
        _ => Err(ValueError::EqualityNotSupported),
    }
}

/// Runtime-only data retained by one execution.
pub trait RuntimeOpaque: OpaqueValue {
    fn clone_runtime(&self) -> Box<dyn RuntimeOpaque>;

    /// Opt into iterative detachment by exposing every direct runtime edge.
    /// Both visits must enumerate the same fields in the same order, including
    /// fields temporarily emptied by the first visit. Visitors must not resolve
    /// emptied handles. Inline structural opaque children may be traversed
    /// iteratively by the visitor.
    /// Return false without invoking the visitor when using deep_clone_in instead.
    fn visit_children_mut(
        &mut self,
        _visitor: &mut dyn for<'child> FnMut(OpaqueChildMut<'child>) -> Result<(), HeapError>,
    ) -> Result<bool, HeapError> {
        Ok(false)
    }

    fn deep_clone_in(&self, _heap: &mut Heap) -> Result<Box<dyn RuntimeOpaque>, HeapError> {
        Ok(self.clone_runtime())
    }
}

impl Hash for dyn Opaque {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.get_type().hash(state);
        if let Some(hashable) = self.as_hashable() {
            hashable.dyn_hash(state);
        }
    }
}

/// An Opaque value that can be used to store any type
/// This allow environments to provide custom types to the VM
#[derive(Debug, JsonSchema)]
pub struct OpaqueWrapper {
    #[schemars(skip)]
    inner: Box<dyn Opaque>,
}

impl PartialEq for OpaqueWrapper {
    fn eq(&self, other: &Self) -> bool {
        // Identity keeps equality reflexive even when no value equality is exposed.
        if std::ptr::eq(self, other) {
            return true;
        }

        if self.get_type_id() != other.get_type_id() {
            return false;
        }

        match (self.inner.as_eq(), other.inner.as_eq()) {
            (Some(value), Some(other)) => value.is_equal(other),
            _ => false,
        }
    }
}

impl Eq for OpaqueWrapper {}

impl Hash for OpaqueWrapper {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.get_type_id().hash(state);
        self.inner.hash(state);
    }
}

impl OpaqueWrapper {
    /// VM equality; unlike host PartialEq this always uses the execution's meter.
    pub fn equals(&self, other: &Self, context: &mut VMContext<'_, '_>) -> Result<bool, ValueError> {
        opaque_equals(self.inner(), other.inner(), context)
    }

    pub(crate) fn pre_eq_cost(&self, context: &mut VMContext<'_, '_>) -> Result<(), ValueError> {
        self.inner.pre_eq_cost(context)
    }

    pub(crate) fn pre_hash_cost(&self, context: &mut VMContext<'_, '_>) -> Result<(), ValueError> {
        self.inner.pre_hash_cost(context)
    }

    /// VM hashing, with the same type tags as the portable host Hash adapter.
    pub fn hash_in(&self, state: &mut dyn Hasher, context: &mut VMContext<'_, '_>) -> Result<(), ValueError> {
        let hashable = self.as_hashable()
            .ok_or(ValueError::HashingNotSupported)?;

        self.pre_hash_cost(context)?;
        self.get_type_id().hash(&mut &mut *state);
        self.inner.get_type().hash(&mut &mut *state);
        hashable.dyn_hash(state);
        Ok(())
    }

    /// Create a new OpaqueWrapper
    /// OpaqueType id is the index of the type in the OpaqueManager
    #[inline]
    pub fn new<T: Opaque>(value: T) -> Self {
        Self {
            inner: Box::new(value),
        }
    }

    /// Get the TypeId of the OpaqueWrapper
    #[inline]
    pub fn get_type_id(&self) -> TypeId {
        self.inner.get_type()
    }

    // Downcast the OpaqueWrapper to a specific type
    pub fn as_ref<T: Opaque>(&self) -> Result<&T, ValueError> {
        (*self.inner)
            .as_any()
            .downcast_ref::<T>()
            .ok_or_else(|| ValueError::InvalidOpaqueTypeMismatch)
    }

    // Downcast the OpaqueWrapper to a specific type
    pub fn as_mut<T: Opaque>(&mut self) -> Result<&mut T, ValueError> {
        (*self.inner)
            .as_any_mut()
            .downcast_mut::<T>()
            .ok_or_else(|| ValueError::InvalidOpaqueTypeMismatch)
    }

    // Downcast the OpaqueWrapper to a specific type
    pub fn into_inner<T: Opaque>(self) -> Result<T, ValueError> {
        self.inner
            .into_any()
            .downcast::<T>()
            .map(|value| *value)
            .map_err(|_| ValueError::InvalidOpaqueTypeMismatch)
    }

    #[inline]
    pub fn as_serializable(&self) -> Option<&dyn DynSerializable> {
        self.inner.as_serializable()
    }

    #[inline]
    pub fn is_serializable(&self) -> bool {
        self.as_serializable().is_some()
    }

    #[inline]
    pub fn is_json_serializable(&self) -> bool {
        self.inner.is_json_supported()
    }

    /// Whether the value can be used as a map key (hashing and equality required).
    #[inline]
    pub fn is_hashable(&self) -> bool {
        self.as_hashable().is_some() && self.is_equatable()
    }

    /// Whether the value can be used for comparison (equality required).
    #[inline]
    pub fn is_equatable(&self) -> bool {
        self.as_eq().is_some()
    }

    #[inline]
    pub fn as_hashable(&self) -> Option<&dyn DynHash> {
        self.inner.as_hashable()
    }

    #[inline]
    pub fn as_eq(&self) -> Option<&dyn DynEq> {
        self.inner.as_eq()
    }

    #[inline]
    pub fn get_size(&self) -> Result<usize, ContextError> {
        self.inner.get_size()
    }

    #[inline]
    pub fn inner(&self) -> &dyn OpaqueValue {
        self.inner.as_ref()
    }

    #[inline]
    pub fn validate(&self) -> Result<(), ValueError> {
        self.inner.validate()
    }
}

impl Serialize for OpaqueWrapper {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        let mut structure = serializer.serialize_struct("OpaqueWrapper", 2)?;
        structure.serialize_field("type", &self.inner.get_type_name())?;

        let value = if self.inner.is_json_supported() {
            self.inner
                .serialize_json()
                .with_context(|| format!(
                    "serializing opaque value of type {}",
                    self.inner.get_type_name(),
                ))
                .map_err(|error| SerializeError::custom(format!("{error:#}")))?
        } else {
            Value::String("JSON not supported".to_owned())
        };

        structure.serialize_field("value", &value)?;
        structure.end()
    }
}

impl<'a> Deserialize<'a> for OpaqueWrapper {
    fn deserialize<D: Deserializer<'a>>(deserializer: D) -> Result<Self, D::Error> {
        #[derive(Deserialize)]
        struct OpaqueWrapperData {
            #[serde(rename = "type")]
            type_: String,
            value: Value,
        }

        let data = OpaqueWrapperData::deserialize(deserializer)?;
        let type_name = data.type_;
        let value = data.value;

        let registry = JSON_REGISTRY.read().map_err(DeserializeError::custom)?;

        let deserialize_fn = registry
            .get(&type_name.as_str())
            .ok_or_else(|| DeserializeError::custom(format!(
                "Unknown type '{}' for registry",
                type_name,
            )))?;

        deserialize_fn(value)
            .with_context(|| format!("deserializing opaque value of type {type_name}"))
            .map_err(|error| DeserializeError::custom(format!("{error:#}")))
    }
}

impl Clone for OpaqueWrapper {
    fn clone(&self) -> Self {
        Self {
            inner: self.inner.clone_box(),
        }
    }
}

impl OpaqueWrapper {
    pub fn deep_clone(&self) -> Self {
        Self {
            inner: self.inner.deep_clone(),
        }
    }
}

impl<T: Opaque> From<T> for OpaqueWrapper {
    fn from(value: T) -> Self {
        Self::new(value)
    }
}

impl Display for OpaqueWrapper {
    fn fmt<'fmt>(&self, f: &mut Formatter<'fmt>) -> FmtResult {
        self.inner.display(f)
    }
}

#[cfg(test)]
mod tests {
    use octet::Serializable;
    use std::{
        any::TypeId,
        hash::{DefaultHasher, Hasher},
    };
    use indexmap::IndexMap;

    use crate::{
        register_opaque_json,
        DynType,
        Opaque,
        Primitive,
        Type,
    };
    use super::*;

    #[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize, Opaque)]
    #[opaque(display, json, hash, eq, size = 4)]
    struct CustomOpaque {
        value: i32,
    }

    impl Display for CustomOpaque {
        fn fmt<'fmt>(&self, f: &mut Formatter<'fmt>) -> FmtResult {
            write!(f, "CustomOpaque({})", self.value)
        }
    }

    #[test]
    fn test_serialization_capability() {
        #[derive(Debug, Clone, PartialEq, Eq, Hash, DynType)]
        struct BinaryOpaque(u32);

        impl JSONHelper for BinaryOpaque {}
        impl Opaque for BinaryOpaque {
            fn clone_box(&self) -> Box<dyn Opaque> {
                Box::new(self.clone())
            }
        }

        impl OpaqueValue for BinaryOpaque {
            fn as_serializable(&self) -> Option<&dyn DynSerializable> {
                Some(&self.0)
            }
        }

        let opaque = OpaqueWrapper::new(BinaryOpaque(42));
        assert!(opaque.is_serializable());
        assert_eq!(opaque.get_size().unwrap(), 4);
        let mut bytes = vec![99];
        assert_eq!(
            opaque.as_serializable().unwrap().serialize(&mut bytes).unwrap(),
            4,
        );
        assert_eq!(
            &bytes[1..],
            Serializable::to_bytes(&42u32).unwrap().as_ref(),
        );
        assert_eq!(bytes[0], 99);

        let unsupported = OpaqueWrapper::new(CustomOpaque { value: 42 });
        assert!(!unsupported.is_serializable());
        assert!(unsupported.as_serializable().is_none());
    }

    #[test]
    fn test_opaque_trait_flags() {
        let template = OpaqueType::with_generics_count(42, "Container", false, 1)
            .with_trait(OpaqueTypeTrait::Iterable)
            .with_trait(OpaqueTypeTrait::Iterable);
        assert_eq!(template.0.traits.0, 1);
        let instance = template.with_generics(vec![Type::U32]);
        assert!(instance.is_iterable());
        let json = serde_json::to_value(&instance).unwrap();
        assert_eq!(json["traits"], serde_json::json!(["iterable"]));
        let decoded: OpaqueType = serde_json::from_value(json).unwrap();
        assert!(decoded.is_iterable());
        assert!(!OpaqueType::new(43, "Plain").is_iterable());
    }

    #[test]
    fn test_opaque_wrapper() {
        let opaque = OpaqueWrapper::new(CustomOpaque { value: 42 });
        assert_eq!(opaque.to_string(), "CustomOpaque(42)");
        assert_eq!(opaque.get_type_id(), TypeId::of::<CustomOpaque>());

        let opaque2 = opaque.clone();
        assert_eq!(opaque, opaque2);

        // Equal opaque values must also hash equally.
        let mut left_hasher = DefaultHasher::new();
        opaque.hash(&mut left_hasher);
        let mut right_hasher = DefaultHasher::new();
        opaque2.hash(&mut right_hasher);
        assert_eq!(left_hasher.finish(), right_hasher.finish());
    }

    #[test]
    fn test_opaque_serde() {
        {
            let mut registry = JSON_REGISTRY.write().unwrap();
            register_opaque_json!(registry, "CustomOpaque", CustomOpaque);
        }

        let opaque = OpaqueWrapper::new(CustomOpaque { value: 42 });
        let json = serde_json::to_string(&opaque).unwrap();
        assert_eq!(
            json,
            r#"{"type":"CustomOpaque","value":{"value":42}}"#,
        );

        let opaque2: OpaqueWrapper = serde_json::from_str(&json).unwrap();
        assert_eq!(opaque, opaque2);
    }

    #[test]
    fn test_opaque_type_serde() {
        let opaque_type = OpaqueType::new(42, "Foo");
        let json = serde_json::to_string(&opaque_type).unwrap();
        assert_eq!(
            json,
            r#"{"id":42,"name":"Foo","allow_external_input":false,"generics_count":0,"generics":[]}"#,
        );

        let opaque_type2: OpaqueType = serde_json::from_str(&json).unwrap();
        assert_eq!(opaque_type, opaque_type2);

        // Backwards-compat: old format (no generics fields) must still deserialise.
        let old_json = r#"{"id":42,"name":"Foo","allow_external_input":false}"#;
        let opaque_type3: OpaqueType = serde_json::from_str(old_json).unwrap();
        assert_eq!(opaque_type, opaque_type3);

        let opaque_type = Type::Opaque(OpaqueType::new(42, "Foo"));
        let json = serde_json::to_string(&opaque_type).unwrap();
        assert_eq!(
            json,
            r#"{"type":"opaque","value":{"id":42,"name":"Foo","allow_external_input":false,"generics_count":0,"generics":[]}}"#,
        );
    }

    #[test]
    fn test_opaque_downcast() {
        let mut opaque = OpaqueWrapper::new(CustomOpaque { value: 42 });
        let _: &CustomOpaque = opaque.as_ref().unwrap();
        let _: &mut CustomOpaque = opaque.as_mut().unwrap();
        let _: CustomOpaque = opaque.into_inner().unwrap();
    }

    #[test]
    fn test_map_opaque_as_key() {
        {
            let mut registry = JSON_REGISTRY.write().unwrap();
            register_opaque_json!(registry, "CustomOpaque", CustomOpaque);
        }

        let opaque = OpaqueWrapper::new(CustomOpaque { value: 42 });
        let mut map = IndexMap::new();
        map.insert(
            OwnedValue::Opaque(opaque),
            OwnedValue::Primitive(Primitive::String("hello world".to_owned())).into(),
        );
        map.insert(
            OwnedValue::Primitive(Primitive::String("key test".to_owned())),
            OwnedValue::Primitive(Primitive::String("hello world 2".to_owned())).into(),
        );

        let map = OwnedValue::Map(map);
        let json = serde_json::to_string(&map).unwrap();
        let map2: OwnedValue = serde_json::from_str(&json).unwrap();

        assert_eq!(map, map2);
    }
}
