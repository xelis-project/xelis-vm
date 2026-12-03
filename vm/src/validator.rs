use silex_types::OpaqueValue;
use std::collections::HashSet;

use thiserror::Error;
use silex_environment::Environment;
use silex_types::{OpaqueChild, Primitive, OwnedValue, ValueError};
use silex_bytecode::{Access, Module, OpCode};

use crate::ChunkReader;

#[derive(Debug, Error)]
pub enum ValidatorError {
    #[error("invalid hooks")]
    InvalidHooks,
    #[error("no accessible chunk")]
    NoAccessibleChunk,
    #[error("too much memory usage in constants")]
    TooMuchMemoryUsage,
    #[error("too many constants")]
    TooManyConstants,
    #[error("too many parameters")]
    TooManyParameters,
    #[error("constant too deep")]
    ConstantTooDeep,
    #[error("too many chunks")]
    TooManyChunks,
    #[error("invalid opaque")]
    InvalidOpaque,
    #[error("invalid chunk parameter at index {0}")]
    InvalidChunkParam(usize),
    #[error("invalid chunk parameters size, expected {0}, got {1}")]
    InvalidChunkParamsSize(usize, usize),
    #[error("invalid op code")]
    InvalidOpCode,
    #[error("invalid opcode {0:?} arguments, expected {1}")]
    InvalidOpCodeArguments(OpCode, usize),
    #[error("invalid range")]
    InvalidRange,
    #[error("invalid range type")]
    InvalidRangeType,
    #[error("reference not allowed")]
    ReferenceNotAllowed,
    #[error("map as key not allowed")]
    MapAsKeyNotAllowed,
    #[error("invalid map key type")]
    InvalidMapKeyType,
    #[error("empty module")]
    EmptyModule,
    #[error("invalid entry id {0}")]
    InvalidEntryId(usize),
    #[error("invalid jump address at '{0:#x}' ({0})")]
    InvalidJumpAddress(u32),
    #[error("invalid constant id {0}")]
    InvalidConstantId(u16),
    #[error("invalid syscall id {0}")]
    InvalidSysCall(u16),
    #[error("invalid hook id {0} with chunk id {1}")]
    InvalidHookId(u8, usize),
    #[error("chunk id {0} is already used")]
    ChunkIdAlreadyUsed(usize),
    #[error(transparent)]
    ValueError(#[from] ValueError),
    #[error("string is too big")]
    StringTooBig,
}

pub struct ModuleValidator<'a, M> {
    module: &'a Module,
    environment: &'a Environment<M>,
    constant_max_depth: usize,
    constant_max_memory: usize
}

impl<'a, M> ModuleValidator<'a, M> {
    pub fn new(module: &'a Module, environment: &'a Environment<M>) -> Self {
        Self { module, environment, constant_max_depth: 16, constant_max_memory: 1024 * 1024 }
    }

    /// Configure the maximum nesting depth for values and chunk parameter types.
    /// The root is depth 0 and the limit is inclusive. Defaults to 16.
    pub fn with_max_depth(mut self, max_depth: usize) -> Self {
        self.constant_max_depth = max_depth;
        self
    }

    // Walk values and opaque children before type matching or custom validation.
    pub fn verify_constant(&self, constant: &OwnedValue) -> Result<(), ValidatorError> {
        enum Node<'a> {
            Value(&'a OwnedValue),
            Opaque(&'a dyn OpaqueValue),
            Runtime,
        }
        let mut stack = vec![(Node::Value(constant), 0, false)];
        let mut opaques = Vec::new();
        while let Some((node, depth, is_key)) = stack.pop() {
            if depth > self.constant_max_depth {
                return Err(ValidatorError::ConstantTooDeep);
            }
            let value = match node {
                Node::Runtime => return Err(ValidatorError::InvalidOpaque),
                Node::Value(value) => value,
                Node::Opaque(opaque) => {
                    if !self
                        .environment
                        .get_opaques()
                        .get(&opaque.get_type())
                        .copied()
                        .unwrap_or(false)
                    {
                        return Err(ValidatorError::InvalidOpaque);
                    }
                    opaques.push(opaque);
                    opaque.visit_children(&mut |child| {
                        match child {
                            OpaqueChild::Owned(value) => stack.push((Node::Value(value), depth + 1, false)),
                            OpaqueChild::Value(_) => stack.push((Node::Runtime, depth + 1, false)),
                            OpaqueChild::Opaque(value) => stack.push((Node::Opaque(value), depth + 1, false)),
                            OpaqueChild::Pointer(_) => stack.push((Node::Runtime, depth + 1, false)),
                        }
                    });
                    continue;
                }
            };
            match value {
                OwnedValue::Object(values) => {
                    if values.len() > u32::MAX as usize {
                        return Err(ValidatorError::TooManyConstants);
                    }
                    stack.extend(
                        values
                            .iter()
                            .map(|v| (Node::Value(v), depth + 1, is_key)),
                    );
                }
                OwnedValue::Bytes(values) => {
                    if values.len() > u32::MAX as usize {
                        return Err(ValidatorError::TooManyConstants);
                    }
                }
                OwnedValue::Map(map) => {
                    if is_key {
                        return Err(ValidatorError::InvalidMapKeyType);
                    }
                    if map.len() > u32::MAX as usize {
                        return Err(ValidatorError::TooManyConstants);
                    }
                    for (key, value) in map.iter() {
                        stack.push((Node::Value(key), depth + 1, true));
                        stack.push((Node::Value(value), depth + 1, false));
                    }
                }
                OwnedValue::Opaque(opaque) => {
                    if is_key && !opaque.is_hashable() {
                        return Err(ValidatorError::InvalidMapKeyType);
                    }
                    stack.push((Node::Opaque(opaque.inner()), depth, is_key));
                }
                OwnedValue::Primitive(Primitive::String(value)) if value.len() > u32::MAX as usize => {
                    return Err(ValidatorError::StringTooBig);
                }
                OwnedValue::Primitive(_) => {}
            }
        }
        // Exposed payloads must be bounded before custom validation can run.
        for opaque in opaques {
            opaque.validate()?;
        }
        Ok(())
    }

    // Verify all the declared constants in the module
    pub fn verify_constants<'b, I: Iterator<Item = &'b OwnedValue>>(&self, constants: I) -> Result<(), ValidatorError> {
        let mut memory_usage = 0;
        for c in constants {
            self.verify_constant(&c)?;

            memory_usage += c.calculate_memory_usage(self.constant_max_memory)?;
            if memory_usage > self.constant_max_memory {
                return Err(ValidatorError::TooMuchMemoryUsage);
            }
        }

        Ok(())
    }

    // Verify the parameters provided to invoke a chunk
    // Returns an error if the parameters are invalid
    pub fn verify_invoke_chunk<'b, I: Iterator<Item = &'b OwnedValue> + ExactSizeIterator>(&self, chunk_id: usize, params: I) -> Result<(), ValidatorError> {
        let chunk = self.module.get_chunk_at(chunk_id)
            .ok_or_else(|| ValidatorError::InvalidEntryId(chunk_id))?;

        match &chunk.access {
            Access::Entry { parameters } | Access::All { parameters } => {
                if let Some(expected_params) = parameters {
                    if expected_params.len() != params.len() {
                        return Err(ValidatorError::InvalidChunkParamsSize(expected_params.len(), params.len()));
                    }

                }
                for (i, provided) in params.enumerate() {
                    self.verify_constant(provided).map_err(|error| match error {
                        ValidatorError::ConstantTooDeep => error,
                        _ => ValidatorError::InvalidChunkParam(i),
                    })?;
                    if let Some(expected_params) = parameters {
                        if !expected_params[i].check_with_fn(provided, |opaque, ty| {
                            self.environment.get_opaques().get_index(ty as usize)
                                .is_some_and(|(v, external)| *v == opaque.get_type_id() && *external)
                        }) {
                            return Err(ValidatorError::InvalidChunkParam(i));
                        }
                    }
                }
            },
            _ => return Err(ValidatorError::InvalidEntryId(chunk_id)),
        }

        Ok(())
    }

    // Verify all the declared chunks in the module
    // We verify that the opcodes are valid and that the count of arguments are correct
    fn verify_chunks(&self) -> Result<(), ValidatorError> {
        let len = self.module.chunks().len();
        if len == 0 {
            return Err(ValidatorError::EmptyModule);
        }

        // All hook ids, ensure uniqueness
        let mut hook_ids = HashSet::new();

        // Verify all the chunks
        for (i, entry) in self.module.chunks().iter().enumerate() {
            match &entry.access {
                Access::Entry { parameters } | Access::All { parameters } => {
                    if let Some(params) = parameters {
                        if params.len() > u8::MAX as usize {
                            return Err(ValidatorError::TooManyParameters);
                        }

                        for param in params {
                            param.verify_with_fn(
                                self.constant_max_depth,
                                |id| self.environment.get_opaques().get_index(id as usize).is_some()
                            )?;
                        }
                    }
                },
                Access::Hook { id } => {
                    if !hook_ids.insert(id) {
                        return Err(ValidatorError::InvalidHookId(*id, i));
                    }

                    // Ensure both pointers are pointing to each others
                    if !self.module.hook_chunk_ids()
                        .get(id)
                        .map_or(false, |id| *id == i) {
                        return Err(ValidatorError::InvalidHookId(*id, i));
                    }

                    if self.environment.hooks() <= *id {
                        return Err(ValidatorError::InvalidHookId(*id, i));
                    }
                },
                _ => {}
            }

            let mut reader = ChunkReader::new(&entry.chunk, 0);
            let mut instruction_starts = HashSet::new();
            let mut jump_targets = HashSet::new();

            while let Some(instruction) = reader.next_u8() {
                instruction_starts.insert(reader.index() - 1);
                let op = OpCode::from_byte(instruction)
                    .ok_or_else(|| ValidatorError::InvalidOpCode)?;

                // How many bytes args available
                let mut count = op.arguments_bytes();
                match op {
                    OpCode::InvokeChunk => {
                        let chunk_id = reader.read_u16()
                            .map_err(|_| ValidatorError::InvalidOpCode)? as usize;

                        // Make sure the chunk id is valid
                        if chunk_id >= len || !self.module.get_chunk_at(chunk_id)
                            .map_or(false, |chunk| match chunk.access {
                                Access::Entry { .. } | Access::Hook { .. } => false,
                                _ => true,
                            })
                        {
                            return Err(ValidatorError::InvalidEntryId(chunk_id as usize));
                        }

                        // Minus 2
                        count -= 2;
                    },
                    OpCode::SysCall => {
                        let syscall_id = reader.read_u16()
                            .map_err(|_| ValidatorError::InvalidOpCode)?;

                        // Make sure the syscall id is valid
                        if syscall_id as usize >= self.environment.get_functions().len() {
                            return Err(ValidatorError::InvalidSysCall(syscall_id));
                        }

                        // Minus 2
                        count -= 2;
                    },
                    OpCode::Jump | OpCode::JumpIfFalse | OpCode::IteratorNext => {
                        let addr = reader.read_u32()
                            .map_err(|_| ValidatorError::InvalidOpCode)?;

                        // Make sure the address is valid
                        if addr as usize >= entry.chunk.index() {
                            return Err(ValidatorError::InvalidJumpAddress(addr));
                        }
                        jump_targets.insert(addr);

                        // Minus 4
                        count -= 4;
                    },
                    OpCode::Match => {
                        reader.read_u8()
                            .map_err(|_| ValidatorError::InvalidOpCode)?;
                        let addr = reader.read_u32()
                            .map_err(|_| ValidatorError::InvalidOpCode)?;
                        if addr as usize >= entry.chunk.index() {
                            return Err(ValidatorError::InvalidJumpAddress(addr));
                        }
                        jump_targets.insert(addr);
                        count -= 5;
                    },
                    OpCode::Constant => {
                        let constant_id = reader.read_u16()
                            .map_err(|_| ValidatorError::InvalidOpCode)?;

                        // Make sure the constant id is valid
                        if constant_id as usize >= self.module.constants().len() {
                            return Err(ValidatorError::InvalidConstantId(constant_id));
                        }

                        // Minus 2
                        count -= 2;
                    },
                    _ => {}
                }

                reader.advance(count)
                    .map_err(|_| ValidatorError::InvalidOpCodeArguments(op, count))?;
            }

            for addr in jump_targets {
                if !instruction_starts.contains(&(addr as usize)) {
                    return Err(ValidatorError::InvalidJumpAddress(addr));
                }
            }
        }

        if hook_ids.len() != self.module.hook_chunk_ids().len() || hook_ids.len() > self.environment.hooks() as usize {
            return Err(ValidatorError::InvalidHooks)
        }

        Ok(())
    }

    // Verify the module integrity and return an error if it's invalid
    pub fn verify(&self) -> Result<(), ValidatorError> {
        let max = u16::MAX as usize;

        // We support max of 65535 constants, chunks, structs and enums
        if self.module.constants().len() >= max {
            return Err(ValidatorError::TooManyConstants);
        }

        if self.module.chunks().len() >= max {
            return Err(ValidatorError::TooManyChunks);
        }

        self.verify_constants(self.module.constants().iter())?;
        self.verify_chunks()?;

        Ok(())
    }
}