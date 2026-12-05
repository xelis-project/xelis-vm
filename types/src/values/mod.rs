use std::{
    borrow::Cow,
    cmp::Ordering,
    fmt::{Display, Formatter, Result as FmtResult},
    hash::{Hash, Hasher},
};

use schemars::JsonSchema;
use serde::{
    de::Error as DeserializeError,
    Deserialize,
    Deserializer,
    Serialize,
    Serializer,
};

use super::{VMContext, Type, U256};

mod integer;
mod depth;
mod range;
mod serde_map;
mod error;
mod runtime_value;
mod gas_map;
mod stack_value;
pub(crate) mod owned;

pub use integer::PrimitiveInteger;
pub use range::PrimitiveRange;
pub use runtime_value::*;
pub use gas_map::{GasMap, GasMapKey};
pub use stack_value::*;
pub use owned::*;
pub use error::*;

/// An execution map with owned keys and heap-backed values.
pub type RuntimeMap = GasMap<OwnedValue, crate::ValuePointer>;

/// A metered map with owned keys and values, convertible to `OwnedValue`.
pub type OwnedMap = GasMap<OwnedValue, OwnedValue>;

// Helper functions for U64 string serialization/deserialization
// JSON parsers may have issues with large integers above 2^53
fn serialize_u64_as_string<S>(value: &u64, serializer: S) -> Result<S::Ok, S::Error>
where
    S: Serializer,
{
    serializer.serialize_str(&value.to_string())
}

fn deserialize_u64_from_string<'de, D>(deserializer: D) -> Result<u64, D::Error>
where
    D: Deserializer<'de>,
{
    let s = String::deserialize(deserializer)?;
    s.parse::<u64>().map_err(DeserializeError::custom)
}

// Helper functions for U128 string serialization
// See https://github.com/serde-rs/json/issues/740
fn serialize_u128_as_string<S>(value: &u128, serializer: S) -> Result<S::Ok, S::Error>
where
    S: Serializer,
{
    serializer.serialize_str(&value.to_string())
}

fn deserialize_u128_from_string<'de, D>(deserializer: D) -> Result<u128, D::Error>
where
    D: Deserializer<'de>,
{
    let s = String::deserialize(deserializer)?;
    s.parse::<u128>().map_err(DeserializeError::custom)
}

macro_rules! checked_cast {
    ($self: expr, $type: expr) => {
        match $self {
            Primitive::Integer(PrimitiveInteger::U8(n)) => n.try_into().map_err(|_| ValueError::CastError),
            Primitive::Integer(PrimitiveInteger::U16(n)) => n.try_into().map_err(|_| ValueError::CastError),
            Primitive::Integer(PrimitiveInteger::U32(n)) => n.try_into().map_err(|_| ValueError::CastError),
            Primitive::Integer(PrimitiveInteger::U64(n)) => n.try_into().map_err(|_| ValueError::CastError),
            Primitive::Integer(PrimitiveInteger::U128(n)) => n.try_into().map_err(|_| ValueError::CastError),
            Primitive::Integer(PrimitiveInteger::U256(n)) => n.try_into().map_err(|_| ValueError::CastError),
            Primitive::Boolean(n) => n.try_into().map_err(|_| ValueError::CastError),
            _ => Err(ValueError::InvalidCastType($type))
        }
    };
}

/// A scalar VM value, without opaque containers or mutable VM references.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, JsonSchema)]
#[serde(rename_all = "snake_case", tag = "type", content = "value")]
pub enum Primitive {
    Null,
    Boolean(bool),
    String(String),
    Range(Box<PrimitiveRange>),
    #[serde(untagged)]
    Integer(PrimitiveInteger),
}

impl PartialOrd for Primitive {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        match (self, other) {
            (Self::Integer(a), Self::Integer(b)) => a.partial_cmp(b),
            (Self::String(a), Self::String(b)) => a.partial_cmp(b),
            (Self::Boolean(a), Self::Boolean(b)) => a.partial_cmp(b),
            _ => None,
        }
    }
}
impl Hash for Primitive {
    fn hash<H: Hasher>(&self, state: &mut H) {
        match self {
            Self::Null => 0.hash(state),
            Self::Integer(n) => n.hash(state),
            Self::String(s) => { 7u8.hash(state); s.hash(state); }
            Self::Boolean(b) => { 8u8.hash(state); b.hash(state); }
            Self::Range(r) => { 9u8.hash(state); r.hash(state); }
        }
    }
}

impl Default for Primitive {
    fn default() -> Self {
        Primitive::Null
    }
}

impl GasMapKey for Primitive {
    fn pre_hash_cost(&self, context: &mut VMContext<'_, '_>) -> Result<(), ValueError> {
        match self {
            Self::String(value) => context.charge_bytes(value.len())?,
            Self::Integer(PrimitiveInteger::U256(_)) => context.increase_gas_usage(U256::HASH_GAS_COST)?,
            Self::Range(range) if matches!(range.as_ref(), PrimitiveRange::U256(_)) => {
                context.increase_gas_usage(2 * U256::HASH_GAS_COST)?;
            }
            _ => {}
        }

        Ok(())
    }

    fn pre_eq_cost(&self, context: &mut VMContext<'_, '_>) -> Result<(), ValueError> {
        match self {
            Self::String(value) => context.charge_bytes(value.len())?,
            Self::Integer(PrimitiveInteger::U256(value)) => value.pre_eq_cost(context)?,
            Self::Range(range) => {
                if let PrimitiveRange::U256(range) = range.as_ref() {
                    range.start.pre_eq_cost(context)?;
                    range.end.pre_eq_cost(context)?;
                }
            }
            _ => {}
        }
        Ok(())
    }
}

impl Primitive {
    /// Compare values with the VM meter, stopping at the first mismatch.
    pub fn equals(&self, other: &Self, context: &mut VMContext<'_, '_>) -> Result<bool, ValueError> {
        match (self, other) {
            (Self::String(left), Self::String(right)) => equal_bytes(left.as_bytes(), right.as_bytes(), context),
            (
                Self::Integer(PrimitiveInteger::U256(left)),
                Self::Integer(PrimitiveInteger::U256(right)),
            ) => left.equals(right, context),
            (Self::Range(left), Self::Range(right)) => match (left.as_ref(), right.as_ref()) {
                (PrimitiveRange::U256(left), PrimitiveRange::U256(right)) => {
                    Ok(left.start.equals(&right.start, context)? && left.end.equals(&right.end, context)?)
                }
                _ => Ok(left == right),
            },
            _ => Ok(self == other),
        }
    }

    pub fn as_integer(&self) -> Result<&PrimitiveInteger, ValueError> {
        match self {
            Self::Integer(value) => Ok(value),
            _ => Err(ValueError::OperationNotNumberType),
        }
    }

    pub fn to_integer(self) -> Result<PrimitiveInteger, ValueError> {
        match self {
            Self::Integer(value) => Ok(value),
            _ => Err(ValueError::OperationNotNumberType),
        }
    }

    pub fn new_range(start: Self, end: Self) -> Result<Self, ValueError> {
        PrimitiveRange::try_from((start, end)).map(|range| Self::Range(Box::new(range)))
    }

    #[inline]
    pub fn get_memory_usage(&self) -> usize {
        match self {
            Primitive::Null => 1,
            Primitive::Integer(value) => value.get_memory_usage(),
            Primitive::String(s) => 8 + s.len(),
            Primitive::Boolean(_) => 1,
            Primitive::Range(b) => b.get_memory_usage(),
        }
    }

    #[inline]
    pub fn is_null(&self) -> bool {
        match &self {
            Primitive::Null => true,
            _ => false
        }
    }

    #[inline]
    pub fn is_string(&self) -> bool {
        match &self {
            Primitive::String(_) => true,
            _ => false
        }
    }

    #[inline]
    pub fn as_u8(&self) -> Result<u8, ValueError> {
        match self {
            Primitive::Integer(PrimitiveInteger::U8(n)) => Ok(*n),
            v => Err(ValueError::InvalidValue(v.clone(), Type::U8))
        }
    }

    #[inline]
    pub fn as_u16(&self) -> Result<u16, ValueError> {
        match self {
            Primitive::Integer(PrimitiveInteger::U16(n)) => Ok(*n),
            v => Err(ValueError::InvalidValue(v.clone(), Type::U16))
        }
    }

    #[inline]
    pub fn as_u32(&self) -> Result<u32, ValueError> {
        match self {
            Primitive::Integer(PrimitiveInteger::U32(n)) => Ok(*n),
            v => Err(ValueError::InvalidValue(v.clone(), Type::U32))
        }
    }

    #[inline]
    pub fn as_u64(&self) -> Result<u64, ValueError> {
        match self {
            Primitive::Integer(PrimitiveInteger::U64(n)) => Ok(*n),
            v => Err(ValueError::InvalidValue(v.clone(), Type::U64))
        }
    }

    #[inline]
    pub fn as_u128(&self) -> Result<u128, ValueError> {
        match self {
            Primitive::Integer(PrimitiveInteger::U128(n)) => Ok(*n),
            v => Err(ValueError::InvalidValue(v.clone(), Type::U128))
        }
    }

    #[inline]
    pub fn as_u256(&self) -> Result<U256, ValueError> {
        match self {
            Primitive::Integer(PrimitiveInteger::U256(n)) => Ok(*n),
            v => Err(ValueError::InvalidValue(v.clone(), Type::U256))
        }
    }

    #[inline]
    pub fn as_string(&self) -> Result<&String, ValueError> {
        match self {
            Primitive::String(n) => Ok(n),
            v => Err(ValueError::InvalidValue(v.clone(), Type::String))
        }
    }

    #[inline]
    pub fn as_bool(&self) -> Result<bool, ValueError> {
        match self {
            Primitive::Boolean(n) => Ok(*n),
            v => Err(ValueError::InvalidValue(v.clone(), Type::Bool))
        }
    }

    #[inline]
    pub fn to_u8(self) -> Result<u8, ValueError> {
        match self {
            Primitive::Integer(PrimitiveInteger::U8(n)) => Ok(n),
            v => Err(ValueError::InvalidValue(v.clone(), Type::U8))
        }
    }

    #[inline]
    pub fn to_u16(self) -> Result<u16, ValueError> {
        match self {
            Primitive::Integer(PrimitiveInteger::U16(n)) => Ok(n),
            v => Err(ValueError::InvalidValue(v.clone(), Type::U16))
        }
    }

    #[inline]
    pub fn to_u32(self) -> Result<u32, ValueError> {
        match self {
            Primitive::Integer(PrimitiveInteger::U32(n)) => Ok(n),
            v => Err(ValueError::InvalidValue(v.clone(), Type::U32))
        }
    }

    #[inline]
    pub fn to_u64(self) -> Result<u64, ValueError> {
        match self {
            Primitive::Integer(PrimitiveInteger::U64(n)) => Ok(n),
            v => Err(ValueError::InvalidValue(v.clone(), Type::U64))
        }
    }

    #[inline]
    pub fn to_u128(self) -> Result<u128, ValueError> {
        match self {
            Primitive::Integer(PrimitiveInteger::U128(n)) => Ok(n),
            v => Err(ValueError::InvalidValue(v.clone(), Type::U128))
        }
    }

    #[inline]
    pub fn to_u256(self) -> Result<U256, ValueError> {
        match self {
            Primitive::Integer(PrimitiveInteger::U256(n)) => Ok(n),
            v => Err(ValueError::InvalidValue(v.clone(), Type::U256))
        }
    }

    #[inline]
    pub fn to_string(self) -> Result<String, ValueError> {
        match self {
            Primitive::String(n) => Ok(n),
            v => Err(ValueError::InvalidValue(v.clone(), Type::String))
        }
    }

    #[inline]
    pub fn to_bool(self) -> Result<bool, ValueError> {
        match self {
            Primitive::Boolean(n) => Ok(n),
            v => Err(ValueError::InvalidValue(v.clone(), Type::Bool))
        }
    }

    #[inline]
    pub fn as_range(&self) -> Result<&PrimitiveRange, ValueError> {
        match self {
            Self::Range(range) => Ok(range),
            v => Err(ValueError::InvalidValue(v.clone(), Type::Range(Box::new(Type::Any)))),
        }
    }

    pub fn to_range(self) -> Result<PrimitiveRange, ValueError> {
        match self {
            Self::Range(range) => Ok(*range),
            v => Err(ValueError::InvalidValue(v.clone(), Type::Range(Box::new(Type::Any)))),
        }
    }

    pub fn is_number(&self) -> bool { matches!(self, Self::Integer(_)) }

    pub fn add(self, other: &Primitive) -> Result<Primitive, ValueError> {
        match (self, other) {
            (Self::Integer(a), Self::Integer(b)) => a.add(b).map(Self::Integer),
            _ => Err(ValueError::OperationNotNumberType),
        }
    }

    pub fn sub(self, other: &Primitive) -> Result<Primitive, ValueError> {
        match (self, other) {
            (Self::Integer(a), Self::Integer(b)) => a.sub(b).map(Self::Integer),
            _ => Err(ValueError::OperationNotNumberType),
        }
    }

    pub fn increment(&mut self) -> Result<(), ValueError> {
        match self {
            Self::Integer(value) => { value.increment(); Ok(()) },
            _ => Err(ValueError::OperationNotNumberType),
        }
    }

    pub fn decrement(&mut self) -> Result<(), ValueError> {
        match self {
            Self::Integer(value) => { value.decrement(); Ok(()) },
            _ => Err(ValueError::OperationNotNumberType),
        }
    }

    // Cast value to string
    #[inline]
    pub fn cast_to_string(self) -> Result<String, ValueError> {
        match self {
            Primitive::Integer(PrimitiveInteger::U8(n)) => Ok(n.to_string()),
            Primitive::Integer(PrimitiveInteger::U16(n)) => Ok(n.to_string()),
            Primitive::Integer(PrimitiveInteger::U32(n)) => Ok(n.to_string()),
            Primitive::Integer(PrimitiveInteger::U64(n)) => Ok(n.to_string()),
            Primitive::Integer(PrimitiveInteger::U128(n)) => Ok(n.to_string()),
            Primitive::Integer(PrimitiveInteger::U256(n)) => Ok(n.to_string()),
            Primitive::String(s) => Ok(s),
            Primitive::Boolean(b) => Ok(b.to_string()),
            _ => Err(ValueError::InvalidCastType(Type::String))
        }
    }

    // transform the value into as string
    pub fn as_string_formatted<'a>(&'a self) -> Result<Cow<'a, str>, ValueError> {
        match self {
            Primitive::String(s) => Ok(Cow::Borrowed(s)),
            Primitive::Integer(PrimitiveInteger::U8(n)) => Ok(Cow::Owned(n.to_string())),
            Primitive::Integer(PrimitiveInteger::U16(n)) => Ok(Cow::Owned(n.to_string())),
            Primitive::Integer(PrimitiveInteger::U32(n)) => Ok(Cow::Owned(n.to_string())),
            Primitive::Integer(PrimitiveInteger::U64(n)) => Ok(Cow::Owned(n.to_string())),
            Primitive::Integer(PrimitiveInteger::U128(n)) => Ok(Cow::Owned(n.to_string())),
            Primitive::Integer(PrimitiveInteger::U256(n)) => Ok(Cow::Owned(n.to_string())),
            Primitive::Boolean(b) => Ok(Cow::Owned(b.to_string())),
            _ => Err(ValueError::InvalidCastType(Type::String))
        }
    }

    // Cast the value to the expected type
    pub fn mut_checked_cast_to_primitive_type(&mut self, expected: &Type) -> Result<(), ValueError> {
        let take = std::mem::take(self);
        let value = take.checked_cast_to_primitive_type(expected)?;
        *self = value;
        Ok(())
    }

    // Cast without loss in the expected type
    #[inline]
    pub fn checked_cast_to_primitive_type(self, expected: &Type) -> Result<Primitive, ValueError> {
        match expected {
            Type::U8 => self.checked_cast_to_u8().map(|value| Primitive::Integer(PrimitiveInteger::U8(value))),
            Type::U16 => self.checked_cast_to_u16().map(|value| Primitive::Integer(PrimitiveInteger::U16(value))),
            Type::U32 => self.checked_cast_to_u32().map(|value| Primitive::Integer(PrimitiveInteger::U32(value))),
            Type::U64 => self.checked_cast_to_u64().map(|value| Primitive::Integer(PrimitiveInteger::U64(value))),
            Type::U128 => self.checked_cast_to_u128().map(|value| Primitive::Integer(PrimitiveInteger::U128(value))),
            Type::U256 => self.checked_cast_to_u256().map(|value| Primitive::Integer(PrimitiveInteger::U256(value))),
            Type::String => self.cast_to_string().map(Primitive::String),
            Type::Bool => self.cast_to_bool().map(Primitive::Boolean),
            Type::Range(inner) => {
                self.to_range()?.checked_cast_to_primitive_type(inner)
                    .map(|range| Primitive::Range(Box::new(range)))
            },
            _ => Err(ValueError::InvalidCastType(expected.clone()))
        }
    }

    // Cast to u8, return an error if value is too big
    #[inline]
    pub fn checked_cast_to_u8(self) -> Result<u8, ValueError> {
        checked_cast!(self, Type::U8)
    }

    // Cast to u16, return an error if value is too big
    #[inline]
    pub fn checked_cast_to_u16(self) -> Result<u16, ValueError> {
        checked_cast!(self, Type::U16)
    }

    // Cast to u32, return an error if value is too big
    #[inline]
    pub fn checked_cast_to_u32(self) -> Result<u32, ValueError> {
        checked_cast!(self, Type::U32)
    }

    // Cast to u64, return an error if value is too big
    #[inline]
    pub fn checked_cast_to_u64(self) -> Result<u64, ValueError> {
        checked_cast!(self, Type::U64)
    }

    // Cast to u128, return an error if value is too big
    #[inline]
    pub fn checked_cast_to_u128(self) -> Result<u128, ValueError> {
        checked_cast!(self, Type::U128)
    }

    // Cast to u256, return an error if value is too big
    #[inline]
    pub fn checked_cast_to_u256(self) -> Result<U256, ValueError> {
        checked_cast!(self, Type::U256)
    }

    // Cast value to bool
    #[inline]
    pub fn cast_to_bool(self) -> Result<bool, ValueError> {
        match self {
            Primitive::Integer(PrimitiveInteger::U8(n)) => Ok(n != 0),
            Primitive::Integer(PrimitiveInteger::U16(n)) => Ok(n != 0),
            Primitive::Integer(PrimitiveInteger::U32(n)) => Ok(n != 0),
            Primitive::Integer(PrimitiveInteger::U64(n)) => Ok(n != 0),
            Primitive::Integer(PrimitiveInteger::U128(n)) => Ok(n != 0),
            Primitive::Integer(PrimitiveInteger::U256(n)) => Ok(!n.is_zero()),
            Primitive::Boolean(b) => Ok(b),
            _ => Err(ValueError::InvalidCastType(Type::Bool))
        }
    }

    // Cast value to u8
    #[inline]
    pub fn cast_to_u8(self) -> Result<u8, ValueError> {
        match self {
            Primitive::Integer(PrimitiveInteger::U8(n)) => Ok(n),
            Primitive::Integer(PrimitiveInteger::U16(n)) => Ok(n as u8),
            Primitive::Integer(PrimitiveInteger::U32(n)) => Ok(n as u8),
            Primitive::Integer(PrimitiveInteger::U64(n)) => Ok(n as u8),
            Primitive::Integer(PrimitiveInteger::U128(n)) => Ok(n as u8),
            Primitive::Integer(PrimitiveInteger::U256(n)) => Ok(n.low_u64() as u8),
            Primitive::Boolean(b) => Ok(b as u8),
            _ => Err(ValueError::InvalidCastType(Type::U8))
        }
    }

    // Cast value to u16
    #[inline]
    pub fn cast_to_u16(self) -> Result<u16, ValueError> {
        match self {
            Primitive::Integer(PrimitiveInteger::U8(n)) => Ok(n as u16),
            Primitive::Integer(PrimitiveInteger::U16(n)) => Ok(n),
            Primitive::Integer(PrimitiveInteger::U32(n)) => Ok(n as u16),
            Primitive::Integer(PrimitiveInteger::U64(n)) => Ok(n as u16),
            Primitive::Integer(PrimitiveInteger::U128(n)) => Ok(n as u16),
            Primitive::Integer(PrimitiveInteger::U256(n)) => Ok(n.low_u64() as u16),
            Primitive::Boolean(b) => Ok(b as u16),
            _ => Err(ValueError::InvalidCastType(Type::U16))
        }
    }

    // Cast value to u32
    #[inline]
    pub fn cast_to_u32(self) -> Result<u32, ValueError> {
        match self {
            Primitive::Integer(PrimitiveInteger::U8(n)) => Ok(n as u32),
            Primitive::Integer(PrimitiveInteger::U16(n)) => Ok(n as u32),
            Primitive::Integer(PrimitiveInteger::U32(n)) => Ok(n),
            Primitive::Integer(PrimitiveInteger::U64(n)) => Ok(n as u32),
            Primitive::Integer(PrimitiveInteger::U128(n)) => Ok(n as u32),
            Primitive::Integer(PrimitiveInteger::U256(n)) => Ok(n.low_u64() as u32),
            Primitive::Boolean(b) => Ok(b as u32),
            _ => Err(ValueError::InvalidCastType(Type::U16))
        }
    }

    // Cast value to u64
    #[inline]
    pub fn cast_to_u64(self) -> Result<u64, ValueError> {
        match self {
            Primitive::Integer(PrimitiveInteger::U8(n)) => Ok(n as u64),
            Primitive::Integer(PrimitiveInteger::U16(n)) => Ok(n as u64),
            Primitive::Integer(PrimitiveInteger::U32(n)) => Ok(n as u64),
            Primitive::Integer(PrimitiveInteger::U64(n)) => Ok(n),
            Primitive::Integer(PrimitiveInteger::U128(n)) => Ok(n as u64),
            Primitive::Integer(PrimitiveInteger::U256(n)) => Ok(n.low_u64()),
            Primitive::Boolean(b) => Ok(b as u64),
            _ => Err(ValueError::InvalidCastType(Type::U64))
        }
    }

    // Cast value to u128
    #[inline]
    pub fn cast_to_u128(self) -> Result<u128, ValueError> {
        match self {
            Primitive::Integer(PrimitiveInteger::U8(n)) => Ok(n as u128),
            Primitive::Integer(PrimitiveInteger::U16(n)) => Ok(n as u128),
            Primitive::Integer(PrimitiveInteger::U32(n)) => Ok(n as u128),
            Primitive::Integer(PrimitiveInteger::U64(n)) => Ok(n as u128),
            Primitive::Integer(PrimitiveInteger::U128(n)) => Ok(n),
            Primitive::Integer(PrimitiveInteger::U256(n)) => Ok(n.low_u128()),
            Primitive::Boolean(b) => Ok(b as u128),
            _ => Err(ValueError::InvalidCastType(Type::U128))
        }
    }

    // Cast value to u256
    #[inline]
    pub fn cast_to_u256(self) -> Result<U256, ValueError> {
        match self {
            Primitive::Integer(PrimitiveInteger::U8(n)) => Ok(U256::from(n)),
            Primitive::Integer(PrimitiveInteger::U16(n)) => Ok(U256::from(n)),
            Primitive::Integer(PrimitiveInteger::U32(n)) => Ok(U256::from(n)),
            Primitive::Integer(PrimitiveInteger::U64(n)) => Ok(U256::from(n)),
            Primitive::Integer(PrimitiveInteger::U128(n)) => Ok(U256::from(n)),
            Primitive::Integer(PrimitiveInteger::U256(n)) => Ok(n),
            Primitive::Boolean(b) => Ok(U256::from(b as u8)),
            _ => Err(ValueError::InvalidCastType(Type::U256))
        }
    }

    // Retrieve the type of a value
    // Returns an error if it can't be determined
    #[inline]
    pub fn get_type(&self) -> Result<Type, ValueError> {
        Type::from_value(self).ok_or_else(|| ValueError::UnknownType)
    }
}

pub(crate) fn equal_bytes(left: &[u8], right: &[u8], context: &mut VMContext) -> Result<bool, ValueError> {
    if left.len() != right.len() {
        return Ok(false);
    }

    context.charge_bytes(left.len())?;
    Ok(left == right)
}

impl Display for Primitive {
    fn fmt<'fmt>(&self, f: &mut Formatter<'fmt>) -> FmtResult {
        match self {
            Primitive::Null => write!(f, "null"),
            Primitive::Integer(v) => write!(f, "{}", v),
            Primitive::String(s) => write!(f, "{}", s),
            Primitive::Boolean(b) => write!(f, "{}", b),
            Primitive::Range(range) => write!(f, "{}", range),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_u128_serialization_as_string() {
        // Test that U128 is serialized as a string
        let value = Primitive::Integer(PrimitiveInteger::U128(340282366920938463463374607431768211455u128)); // max u128
        
        // Serialize to JSON
        let json = serde_json::to_string(&value).expect("Failed to serialize");
        
        // Should contain the value as a string, not a number
        assert!(json.contains("\"340282366920938463463374607431768211455\""), 
            "U128 should be serialized as a string, got: {}", json);
        
        // Deserialize back
        let deserialized: Primitive = serde_json::from_str(&json).expect("Failed to deserialize");
        
        // Should match the original value
        assert_eq!(value, deserialized, "Deserialized value should match original");
    }

    #[test]
    fn test_u128_roundtrip() {
        let test_values = vec![
            0u128,
            1u128,
            u64::MAX as u128,
            u64::MAX as u128 + 1,
            u128::MAX,
        ];

        for val in test_values {
            let primitive = Primitive::Integer(PrimitiveInteger::U128(val));
            let json = serde_json::to_string(&primitive).expect("Failed to serialize");
            let deserialized: Primitive = serde_json::from_str(&json).expect("Failed to deserialize");
            assert_eq!(primitive, deserialized, "Roundtrip failed for value: {}", val);
        }
    }

    #[test]
    fn test_u64_deserialize_from_string() {
        // U64 should deserialize from string input
        let json = r#"{"type":"u64","value":"12345678901234"}"#;
        let deserialized: Primitive = serde_json::from_str(json).expect("Failed to deserialize from string");
        assert_eq!(deserialized, Primitive::Integer(PrimitiveInteger::U64(12345678901234u64)));
    }

    #[test]
    fn test_u64_serialize_as_string() {
        // U64 should serialize as a string
        let value = Primitive::Integer(PrimitiveInteger::U64(12345678901234u64));
        let json = serde_json::to_string(&value).expect("Failed to serialize");
        // Should contain the value as a string
        assert!(json.contains("\"12345678901234\""), "U64 should be serialized as string, got: {}", json);
    }

    #[test]
    fn test_u64_roundtrip() {
        let test_values = vec![0u64, 1u64, u64::MAX];

        for val in test_values {
            let primitive = Primitive::Integer(PrimitiveInteger::U64(val));
            let json = serde_json::to_string(&primitive).expect("Failed to serialize");
            let deserialized: Primitive = serde_json::from_str(&json).expect("Failed to deserialize");
            assert_eq!(primitive, deserialized, "Roundtrip failed for value: {}", val);
        }
    }
}
