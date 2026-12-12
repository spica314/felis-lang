#![allow(
    clippy::result_large_err,
    reason = "Preserve the public structured Diagnostic and Result API; boxing its public fields or error type breaks callers."
)]

use super::*;

/// Builds incomplete blocks. `verify` is the only way to obtain a consumer token.
pub struct FunctionBuilder<'a> {
    function: &'a mut Function,
    id: FunctionId,
    next_value: usize,
}
impl<'a> FunctionBuilder<'a> {
    pub fn new(module: &'a mut Module, id: FunctionId) -> Result<Self, Diagnostic> {
        let function = module
            .functions
            .get_mut(id.0)
            .ok_or_else(|| Diagnostic::builder(id, None, "unknown function"))?;
        let next_value = function
            .blocks
            .iter()
            .flat_map(|b| {
                b.parameters
                    .iter()
                    .chain(b.instructions.iter().map(|i| &i.result))
            })
            .map(|v| v.id.index)
            .max()
            .map_or(0, |i| i.saturating_add(1));
        Ok(Self {
            function,
            id,
            next_value,
        })
    }
    fn value(&mut self, ty: TypeId) -> Result<Value, Diagnostic> {
        let index = self.next_value;
        self.next_value = index
            .checked_add(1)
            .ok_or_else(|| Diagnostic::builder(self.id, None, "value ID exhausted"))?;
        Ok(Value {
            id: ValueId {
                function: self.id,
                index,
            },
            ty,
        })
    }
    pub fn block(&mut self, parameters: &[TypeId], origin: Origin) -> Result<BlockId, Diagnostic> {
        let id = BlockId {
            function: self.id,
            index: self.function.blocks.len(),
        };
        let parameters = parameters
            .iter()
            .map(|ty| self.value(*ty))
            .collect::<Result<_, _>>()?;
        self.function.blocks.push(Block {
            parameters,
            instructions: vec![],
            terminator: None,
            origin,
        });
        Ok(id)
    }
    fn get(&mut self, id: BlockId) -> Result<&mut Block, Diagnostic> {
        if id.function != self.id {
            return Err(Diagnostic::builder(self.id, Some(id), "foreign block"));
        }
        self.function
            .blocks
            .get_mut(id.index)
            .ok_or_else(|| Diagnostic::builder(self.id, Some(id), "unknown block"))
    }
    pub fn parameters(&mut self, block: BlockId) -> Result<Vec<ValueId>, Diagnostic> {
        Ok(self.get(block)?.parameters.iter().map(|v| v.id).collect())
    }
    pub fn set_entry(&mut self, block: BlockId) -> Result<(), Diagnostic> {
        self.get(block)?;
        self.function.entry = block;
        Ok(())
    }
    pub fn region(&mut self, ty: TypeId, origin: Origin) -> RegionId {
        let id = RegionId {
            function: self.id,
            index: self.function.regions.len(),
        };
        self.function.regions.push(Region { ty, origin });
        id
    }
    pub fn append(
        &mut self,
        block: BlockId,
        ty: TypeId,
        operation: Operation,
        origin: Origin,
    ) -> Result<ValueId, Diagnostic> {
        if self.get(block)?.terminator.is_some() {
            return Err(Diagnostic::builder(
                self.id,
                Some(block),
                "instruction after terminator",
            ));
        }
        let result = self.value(ty)?;
        let id = result.id;
        self.get(block)?.instructions.push(Instruction {
            result,
            operation,
            origin,
        });
        Ok(id)
    }
    pub fn terminate(&mut self, block: BlockId, terminator: Terminator) -> Result<(), Diagnostic> {
        if self.get(block)?.terminator.is_some() {
            return Err(Diagnostic::builder(
                self.id,
                Some(block),
                "duplicate terminator",
            ));
        }
        self.get(block)?.terminator = Some(terminator);
        Ok(())
    }
}
