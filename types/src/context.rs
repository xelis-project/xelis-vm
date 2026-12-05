use std::ops::{Deref, DerefMut};

use runtime_context::Context;

use crate::{GasError, GasMeter};

pub struct VMContext<'ty, 'r> {
    // main Context
    context: Context<'ty, 'r>,
    // Configurable gas limit for an execution
    // By default, set to u64::MAX because
    // no program should be able to run indefinitely
    gas: GasMeter,
    // Price per byte of memory
    memory_price_per_byte: u64,
    // Max memory usage allowed
    max_memory_usage: usize,
    // Current memory used in the execution
    current_memory: usize,
    // Peak memory used in the execution (Ethereum-style)
    // Only pay gas when growing beyond this peak
    peak_memory: usize,
}

impl<'ty, 'r> Default for VMContext<'ty, 'r> {
    #[inline]
    fn default() -> Self {
        Self::new()
    }
}

impl<'ty, 'r> VMContext<'ty, 'r> {
    // Create a new VMContext with default values
    #[inline]
    pub fn new() -> Self {
        Self::with_context(Context::new())
    }

    /// Create a context with a specific execution gas limit.
    pub fn with_gas_limit(limit: u64) -> Self {
        let mut context = Self::new();
        context.set_gas_limit(limit);
        context
    }

    // Create a new VMContext with a specific Context
    #[inline]
    pub fn with_context(context: Context<'ty, 'r>) -> Self {
        Self {
            context,
            gas: GasMeter::default(),
            memory_price_per_byte: 1,
            max_memory_usage: 1024 * 1024 * 128, // 128 MB
            current_memory: 0,
            peak_memory: 0,
        }
    }

    // Set a gas limit for the Context
    #[inline(always)]
    pub fn set_gas_limit(&mut self, gas: u64) {
        self.gas.set_limit(gas);
    }

    // Increase the gas limit by N
    #[inline(always)]
    pub fn increase_gas_limit(&mut self, gas: u64) -> Result<(), GasError> {
        self.gas.increase_limit(gas)
    }

    // Get current gas limit
    #[inline(always)]
    pub fn get_gas_limit(&self) -> u64 {
        self.gas.limit()
    }

    // Get gas left
    #[inline(always)]
    pub fn get_gas_left(&self) -> u64 {
        self.gas.left()
    }

    // Set the price per byte of memory
    #[inline(always)]
    pub fn set_memory_price_per_byte(&mut self, price: u64) {
        self.memory_price_per_byte = price;
    }

    // Get the price per byte of memory
    #[inline(always)]
    pub fn memory_price_per_byte(&self) -> u64 {
        self.memory_price_per_byte
    }

    // Get the current gas usage
    #[inline(always)]
    pub fn current_gas_usage(&self) -> u64 {
        self.gas.used()
    }

    // Increase the gas usage by a specific amount
    #[inline]
    pub fn increase_gas_usage(&mut self, gas: u64) -> Result<(), GasError> {
        self.gas.charge(gas)
    }

    /// Charge linear byte processing at one gas per eight bytes.
    pub fn charge_bytes(&mut self, bytes: usize) -> Result<(), GasError> {
        self.increase_gas_usage(bytes.div_ceil(8) as u64)
    }

    #[inline]
    /// Borrow the same meter used for instruction, native, and memory charges.
    pub fn gas_meter(&mut self) -> &mut GasMeter {
        &mut self.gas
    }

    // Get the current memory usage
    #[inline(always)]
    pub fn current_memory_usage(&self) -> usize {
        self.current_memory
    }

    // Get the max memory usage allowed
    #[inline(always)]
    pub fn max_memory_usage(&self) -> usize {
        self.max_memory_usage
    }

    // Get the memory left
    #[inline(always)]
    pub fn memory_left(&self) -> usize {
        self.max_memory_usage.saturating_sub(self.current_memory)
    }

    // Check an allocation before performing it. This is useful for native
    // functions whose result must be allocated before it can be returned to
    // the VM and accounted for normally.
    #[inline(always)]
    pub fn ensure_memory_available(&self, memory: usize) -> Result<(), GasError> {
        let new_memory = self.current_memory.checked_add(memory)
            .ok_or(GasError::OutOfMemory)?;

        if new_memory > self.max_memory_usage {
            return Err(GasError::OutOfMemory);
        }

        Ok(())
    }

    // Get the peak memory usage
    #[inline(always)]
    pub fn peak_memory_usage(&self) -> usize {
        self.peak_memory
    }

    #[inline]
    fn handle_peak_memory(&mut self) -> Result<(), GasError> {
        if let Some(growth) = self.current_memory.checked_sub(self.peak_memory) {
            let gas = (growth as u64)
                .checked_mul(self.memory_price_per_byte)
                .ok_or(GasError::Overflow)?;

            self.increase_gas_usage(gas)?;
            self.peak_memory = self.current_memory;
        }

        Ok(())
    }

    // Increase the memory usage by a specific amount
    // Ethereum-style: Only pay gas when growing beyond peak memory
    #[inline]
    pub fn increase_memory_usage(&mut self, memory: usize) -> Result<(), GasError> {
        self.ensure_memory_available(memory)?;
        self.current_memory += memory;

        self.handle_peak_memory()
    }

    // Increase the memory usage by a specific amount
    // Retained for callers that already performed the allocation, but it still
    // enforces the VM memory ceiling and protects the counter from overflow.
    // Ethereum-style: Only pay gas when growing beyond peak memory
    #[inline]
    pub fn increase_memory_usage_unchecked(&mut self, memory: usize) -> Result<(), GasError> {
        self.ensure_memory_available(memory)?;
        self.current_memory += memory;
        self.handle_peak_memory()
    }

    // Decrease the memory usage by a specific amount
    #[inline]
    pub fn decrease_memory_usage(&mut self, memory: usize) {
        self.current_memory = self.current_memory.saturating_sub(memory);
    }

    // Reset the gas & memory usage
    #[inline]
    pub fn reset_usage(&mut self) {
        self.gas.reset();
        self.current_memory = 0;
        self.peak_memory = 0;
    }
}

impl<'ty, 'r> Deref for VMContext<'ty, 'r> {
    type Target = Context<'ty, 'r>;

    #[inline]
    fn deref(&self) -> &Self::Target {
        &self.context
    }
}

impl<'ty, 'r> AsRef<Context<'ty, 'r>> for VMContext<'ty, 'r> {
    #[inline]
    fn as_ref(&self) -> &Context<'ty, 'r> {
        &self.context
    }
}

impl<'ty, 'r> AsMut<Context<'ty, 'r>> for VMContext<'ty, 'r> {
    #[inline]
    fn as_mut(&mut self) -> &mut Context<'ty, 'r> {
        &mut self.context
    }
}

impl<'ty, 'r> DerefMut for VMContext<'ty, 'r> {
    #[inline]
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.context
    }
}
