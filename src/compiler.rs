use crate::ast::*;
use crate::instruction::Opcode;
use std::collections::HashMap;

const RESERVED_CONSTANT: i64 = i64::MIN;

pub struct Compiler {
    pub program: Vec<u8>,

    // Local register allocation.
    next_register: u8,
    symbols: HashMap<String, u8>,

    // Global register allocation.
    next_global_register: u8,
    globals: HashMap<String, u8>,

    pub constant_pool: Vec<i64>,
    loop_break_targets: Vec<Vec<usize>>,
}

impl Compiler {
    pub fn new() -> Self {
        Compiler {
            program: vec![],
            next_register: 0,
            symbols: HashMap::new(),
            next_global_register: 0,
            globals: HashMap::new(),
            constant_pool: vec![],
            loop_break_targets: vec![],
        }
    }
    pub fn compile_statements(&mut self, program: &Program) -> (Vec<u8>, Vec<i64>, Option<u8>) {
        self.program.clear();
        self.loop_break_targets.clear();

        let mut last_expr_reg: Option<u8> = None;
        for stmt in &program.statements {
            let maybe = self.compile_statement(stmt);
            if let Some(r) = maybe {
                last_expr_reg = Some(r);
            }
        }

        // Ensure program halts when done
        self.program.push(Opcode::HLT as u8);

        log::debug!("next_register: {}", self.next_register);
        log::debug!("symbols: {:?}", self.symbols);
        log::debug!("bytes: {:?}", self.program);
        log::debug!("constant_pool: {:?}", self.constant_pool);

        (
            self.program.clone(),
            self.constant_pool.clone(),
            last_expr_reg,
        )
    }

    pub fn compile_repl_statements(
        &mut self,
        program: &Program,
    ) -> (Vec<u8>, Vec<i64>, Option<u8>) {
        if self.program.last() == Some(&(Opcode::HLT as u8)) {
            self.program.pop();
        }

        let mut last_expr_reg = None;

        for stmt in &program.statements {
            if let Some(reg) = self.compile_statement(stmt) {
                last_expr_reg = Some(reg);
            }
        }

        self.program.push(Opcode::HLT as u8);

        log::debug!("next_register: {}", self.next_register);
        log::debug!("symbols: {:?}", self.symbols);
        log::debug!("bytes: {:?}", self.program);
        log::debug!("constant_pool: {:?}", self.constant_pool);

        (
            self.program.clone(),
            self.constant_pool.clone(),
            last_expr_reg,
        )
    }

    /// Entry point: compile a Program into raw bytes for the VM.
    pub fn compile_program(mut self, program: &Program) -> (Vec<u8>, Vec<i64>) {
        for stmt in &program.statements {
            self.compile_statement(stmt);
        }

        // Ensure program halts when done
        self.program.push(Opcode::HLT as u8);

        (self.program, self.constant_pool)
    }

    fn alloc_register(&mut self) -> u8 {
        let r = self.next_register;
        self.next_register = self.next_register.wrapping_add(1);
        r
    }

    fn alloc_global_register(&mut self) -> u8 {
        let r = self.next_global_register;
        self.next_global_register = self.next_global_register.wrapping_add(1);
        r
    }

    /// Intern a constant value into the constant pool and return its index.
    /// This deduplicates constants so the same value isn't stored multiple times.
    fn intern_constant(&mut self, val: i64) -> u16 {
        // simple linear search for now (constant pool is small); return existing index if found
        for (i, v) in self.constant_pool.iter().enumerate() {
            if *v == val {
                return i as u16;
            }
        }
        self.constant_pool.push(val);
        (self.constant_pool.len() - 1) as u16
    }

    /// Reserve a slot in the constant pool for backpatching and return its index.
    fn reserve_constant(&mut self) -> usize {
        self.constant_pool.push(RESERVED_CONSTANT);
        self.constant_pool.len() - 1
    }

    /// Return the register index for a named symbol, if present.
    pub fn get_symbol(&self, name: &str) -> Option<u8> {
        self.symbols.get(name).copied()
    }

    /// Return the register index for a named global symbol, if present.
    pub fn get_global(&self, name: &str) -> Option<u8> {
        self.globals.get(name).copied()
    }

    fn compile_statement(&mut self, stmt: &Box<dyn Statement>) -> Option<u8> {
        // Downcast to concrete statements we support
        if let Some(let_stmt) = stmt.as_any().downcast_ref::<LetStatement>() {
            // In case of a function literal, we store it in a gloabl register
            // so that it can be called from anywhere.
            if let Some(_func_lit) = let_stmt.value.as_any().downcast_ref::<FunctionLiteral>() {
                // Reserve the global register first.
                let reg = self.alloc_global_register();

                // Make the function visible while its own body is compiled.
                self.globals.insert(let_stmt.name.value.clone(), reg);

                // FunctionLiteral will use this global register.
                self.compile_expression_dest(&let_stmt.value, Some(reg));

                return None;
            }

            // Allocate a register for the `let` binding and compile the value into it.
            let reg = self.alloc_register();
            let _ = self.compile_expression_dest(&let_stmt.value, Some(reg));
            // Do not overwrite an existing symbol mapping; keep the first
            // binding encountered for a given name so later conditional
            // branches don't clobber earlier runtime-visible bindings.
            self.symbols
                .entry(let_stmt.name.value.clone())
                .or_insert(reg);
            return None;
        }

        if let Some(expr_stmt) = stmt.as_any().downcast_ref::<ExpressionStatement>() {
            // compile expression and return the register holding the result
            let reg = self.compile_expression(&expr_stmt.expression);
            return Some(reg);
        }

        if let Some(ret) = stmt.as_any().downcast_ref::<ReturnStatement>() {
            // R0 is the function return register.
            self.compile_expression_dest(&ret.return_value, Some(0));

            self.program.push(Opcode::RET as u8);

            return Some(0);
        }

        if let Some(_break_stmt) = stmt.as_any().downcast_ref::<BreakStatement>() {
            self.compile_break();
            return None;
        }

        if let Some(_block) = stmt.as_any().downcast_ref::<BlockStatement>() {
            // Not implemented yet; no-op
        }
        None
    }

    fn compile_break(&mut self) {
        if self.loop_break_targets.is_empty() {
            log::warn!("break statement outside of loop");
            return;
        }

        let break_const_idx = self.reserve_constant();
        let break_reg = self.alloc_register();

        self.program.push(Opcode::LOAD as u8);
        self.program.push(break_reg);

        let idx_u16 = break_const_idx as u16;
        self.program.push(((idx_u16 >> 8) & 0xFF) as u8);
        self.program.push((idx_u16 & 0xFF) as u8);

        self.program.push(Opcode::JMP as u8);
        self.program.push(break_reg);

        if let Some(breaks) = self.loop_break_targets.last_mut() {
            breaks.push(break_const_idx);
        }
    }

    /// Compile an expression and return the register index holding the result.
    fn compile_expression(&mut self, expr: &Box<dyn Expression>) -> u8 {
        self.compile_expression_dest(expr, None)
    }

    /// Compile an expression, optionally writing the result into `into` register.
    /// Returns the register index containing the result.
    fn compile_expression_dest(&mut self, expr: &Box<dyn Expression>, into: Option<u8>) -> u8 {
        if let Some(int_lit) = expr.as_any().downcast_ref::<IntegerLiteral>() {
            let reg = if let Some(d) = into {
                d
            } else {
                self.alloc_register()
            };
            // LOAD reg constant_pool_index
            let index = self.intern_constant(int_lit.value);
            self.program.push(Opcode::LOAD as u8);
            self.program.push(reg);
            self.program.push(((index >> 8) & 0xFF) as u8);
            self.program.push((index & 0xFF) as u8);
            return reg;
        }

        if let Some(bool_lit) = expr.as_any().downcast_ref::<Boolean>() {
            let reg = if let Some(d) = into {
                d
            } else {
                self.alloc_register()
            };
            let imm: u16 = if bool_lit.value { 1 } else { 0 };
            let index = self.intern_constant(imm as i64);
            self.program.push(Opcode::LOAD as u8);
            self.program.push(reg);
            self.program.push(((index >> 8) & 0xFF) as u8);
            self.program.push((index & 0xFF) as u8);
            return reg;
        }

        if let Some(ident) = expr.as_any().downcast_ref::<Identifier>() {
            if let Some(&reg) = self.symbols.get(&ident.value) {
                // If a destination was requested and differs, we currently
                // don't emit a register-to-register move; just return the
                // existing symbol register.
                return reg;
            }

            // Look in globals after locals; this allows a local `let` to shadow a global function.
            if let Some(&reg) = self.globals.get(&ident.value) {
                return reg;
            }

            // unknown ident -> load 0
            let reg = if let Some(d) = into {
                d
            } else {
                self.alloc_register()
            };
            let zero_idx = self.intern_constant(0);
            self.program.push(Opcode::LOAD as u8);
            self.program.push(reg);
            self.program.push(((zero_idx >> 8) & 0xFF) as u8);
            self.program.push((zero_idx & 0xFF) as u8);
            return reg;
        }

        if let Some(prefix) = expr.as_any().downcast_ref::<PrefixExpression>() {
            // only support -X by computing 0 - X
            let right_reg = self.compile_expression_dest(&prefix.right, None);
            if prefix.operator == "-" {
                let zero_reg = if let Some(d) = into {
                    d
                } else {
                    self.alloc_register()
                };
                let zero_idx = self.intern_constant(0);
                self.program.push(Opcode::LOAD as u8);
                self.program.push(zero_reg);
                self.program.push(((zero_idx >> 8) & 0xFF) as u8);
                self.program.push((zero_idx & 0xFF) as u8);

                let dest = if let Some(d) = into {
                    d
                } else {
                    self.alloc_register()
                };
                // SUB zero_reg, right_reg, dest
                self.program.push(Opcode::SUB as u8);
                self.program.push(zero_reg);
                self.program.push(right_reg);
                self.program.push(dest);
                return dest;
            }
            // fallback: return right
            return right_reg;
        }

        if let Some(infix) = expr.as_any().downcast_ref::<InfixExpression>() {
            let start_next = self.next_register;
            let left = self.compile_expression_dest(&infix.left, None);
            let right = self.compile_expression_dest(&infix.right, None);

            let left_is_composite = infix
                .left
                .as_any()
                .downcast_ref::<InfixExpression>()
                .is_some()
                || infix
                    .left
                    .as_any()
                    .downcast_ref::<PrefixExpression>()
                    .is_some();

            let dest = if let Some(d) = into {
                d
            } else if left >= start_next && left_is_composite {
                left
            } else {
                self.alloc_register()
            };

            match infix.operator.as_str() {
                "+" => {
                    log::debug!("COMPILE INFIX '+' left={} right={}", left, right);
                    self.program.push(Opcode::ADD as u8);
                    self.program.push(left);
                    self.program.push(right);
                    self.program.push(dest);
                }
                "-" => {
                    log::debug!("COMPILE INFIX '-' left={} right={}", left, right);
                    self.program.push(Opcode::SUB as u8);
                    self.program.push(left);
                    self.program.push(right);
                    self.program.push(dest);
                }
                "*" => {
                    log::debug!("COMPILE INFIX '*' left={} right={}", left, right);
                    self.program.push(Opcode::MUL as u8);
                    self.program.push(left);
                    self.program.push(right);
                    self.program.push(dest);
                }
                "/" => {
                    log::debug!("COMPILE INFIX '/' left={} right={}", left, right);
                    self.program.push(Opcode::DIV as u8);
                    self.program.push(left);
                    self.program.push(right);
                    self.program.push(dest);
                }
                "%" => {
                    log::debug!("COMPILE INFIX '%' left={} right={}", left, right);
                    self.program.push(Opcode::MOD as u8);
                    self.program.push(left);
                    self.program.push(right);
                    self.program.push(dest);
                }
                "=" => {
                    if let Some(ident) =
                        infix.left.as_any().downcast_ref::<crate::ast::Identifier>()
                    {
                        let name = ident.value.clone();

                        if let Some(&dest) = self.symbols.get(&name) {
                            let src = self.compile_expression_dest(&infix.right, None);

                            if src != dest {
                                self.program.push(Opcode::MOV as u8);
                                self.program.push(src);
                                self.program.push(dest);
                            }

                            return dest;
                        }
                    }

                    return self.compile_expression_dest(&infix.right, None);
                }
                "==" | "!=" | ">" | "<" | ">=" | "<=" => {
                    let opcode = match infix.operator.as_str() {
                        "==" => Opcode::EQ,
                        "!=" => Opcode::NEQ,
                        ">" => Opcode::GT,
                        "<" => Opcode::LT,
                        ">=" => Opcode::GTQ,
                        "<=" => Opcode::LTQ,
                        _ => Opcode::IGL,
                    };
                    self.program.push(opcode as u8);
                    self.program.push(left);
                    self.program.push(right);
                    self.program.push(0);
                    return dest;
                }
                _ => {
                    return left;
                }
            }

            return dest;
        }

        if let Some(if_expr) = expr.as_any().downcast_ref::<IfExpression>() {
            // Compile condition.
            // If the condition is a comparison operation, the comparison
            // opcode already sets VM.equal_flag, so avoid comparing the
            // compiled result to zero (which would overwrite equal_flag).
            let is_comparison = if_expr
                .condition
                .as_any()
                .downcast_ref::<InfixExpression>()
                .map(|inf| matches!(inf.operator.as_str(), "==" | "!=" | ">" | "<" | ">=" | "<="))
                .unwrap_or(false);

            // Placeholder index for the alternative target; will be set inside
            // each branch so we can backpatch after compiling consequence/alt.
            let alt_const_idx: usize = self.reserve_constant();

            let alt_reg = self.alloc_register();

            if is_comparison {
                // compile the comparison which will set equal_flag
                let _ = self.compile_expression_dest(&if_expr.condition, None);

                // Load the address of the alternative.
                self.program.push(Opcode::LOAD as u8);
                self.program.push(alt_reg);

                let alt_idx_u16 = alt_const_idx as u16;
                self.program.push(((alt_idx_u16 >> 8) & 0xFF) as u8);
                self.program.push((alt_idx_u16 & 0xFF) as u8);

                // For a comparison, equal_flag == true means condition is true.
                // We want to jump to the alternative when condition is false
                // (i.e., equal_flag == false), so emit JNEQ (jump if not equal).
                self.program.push(Opcode::JNEQ as u8);
                self.program.push(alt_reg);
            } else {
                // Non-comparison: evaluate into a register and compare to zero.
                let cond_reg = self.compile_expression_dest(&if_expr.condition, None);

                // load zero constant into a register for comparison
                let zero_idx = self.intern_constant(0) as u16;
                let zero_reg = self.alloc_register();

                self.program.push(Opcode::LOAD as u8);
                self.program.push(zero_reg);
                self.program.push(((zero_idx >> 8) & 0xFF) as u8);
                self.program.push((zero_idx & 0xFF) as u8);

                // emit EQ cond_reg, zero_reg -> sets equal_flag when condition == 0
                self.program.push(Opcode::EQ as u8);
                self.program.push(cond_reg);
                self.program.push(zero_reg);
                self.program.push(0); // padding

                // JEQ alt_reg -> if condition == 0 jump to alternative
                self.program.push(Opcode::LOAD as u8);
                self.program.push(alt_reg);

                let alt_idx_u16 = alt_const_idx as u16;
                self.program.push(((alt_idx_u16 >> 8) & 0xFF) as u8);
                self.program.push((alt_idx_u16 & 0xFF) as u8);

                self.program.push(Opcode::JEQ as u8);
                self.program.push(alt_reg);
            }

            // result register: if a destination is requested, use it; otherwise allocate
            let dest = if let Some(d) = into {
                d
            } else {
                self.alloc_register()
            };

            // Determine if the condition is a compile-time boolean literal.
            // If it's known (true/false) we may commit symbols created in the
            // corresponding branch into the parent symbol table. If unknown,
            // compile branches in an isolated symbol table so branch-local
            // `let` bindings don't leak into the outer scope.
            let const_condition = if_expr
                .condition
                .as_any()
                .downcast_ref::<Boolean>()
                .map(|b| b.value);

            // We'll use a helper method `compile_block` (defined below) to
            // compile blocks with controlled symbol scoping. This avoids
            // borrowing `self` mutably inside a closure here which caused
            // borrow-checker conflicts.

            // Compile consequence. If the condition is a compile-time `true`,
            // commit symbol changes from the consequence; otherwise isolate them.
            let consequence_commit = matches!(const_condition, Some(true));

            if !if_expr.consequence.statements.is_empty() {
                self.compile_block(&if_expr.consequence, consequence_commit, dest);
            }

            // After the consequence, skip over the alternative.
            let after_const_idx = self.reserve_constant();
            let after_reg = self.alloc_register();

            self.program.push(Opcode::LOAD as u8);
            self.program.push(after_reg);

            let after_idx_u16 = after_const_idx as u16;
            self.program.push(((after_idx_u16 >> 8) & 0xFF) as u8);
            self.program.push((after_idx_u16 & 0xFF) as u8);

            // unconditional jump to after-alternative
            self.program.push(Opcode::JMP as u8);
            self.program.push(after_reg);

            // alternative start position
            let alt_start = self.program.len();

            // Patch the condition's false jump to the beginning of the alternative.
            self.constant_pool[alt_const_idx] = alt_start as i64;

            if let Some(alternative) = &if_expr.alternative {
                // If the alternative is another IfExpression, this is an `else if`.
                //
                // Compile it recursively rather than treating it as a normal block.
                if alternative
                    .as_any()
                    .downcast_ref::<IfExpression>()
                    .is_some()
                {
                    self.compile_expression_dest(alternative, Some(dest));
                }
                // Otherwise this is a normal `else { ... }` block.
                else if let Some(alt_block) =
                    alternative.as_any().downcast_ref::<BlockStatement>()
                {
                    // If the condition is a compile-time `false`, commit the
                    // alternative's symbol changes to the parent; otherwise
                    // isolate them so branch-local lets don't leak.
                    let alternative_commit = matches!(const_condition, Some(false));

                    self.compile_block(alt_block, alternative_commit, dest);
                }
            }

            let after_alt = self.program.len();

            // Patch the unconditional jump after the consequence.
            self.constant_pool[after_const_idx] = after_alt as i64;

            return dest;
        }

        if let Some(while_expr) = expr.as_any().downcast_ref::<WhileExpression>() {
            let cond_start = self.program.len();

            let is_comparison = while_expr
                .condition
                .as_any()
                .downcast_ref::<InfixExpression>()
                .map(|inf| matches!(inf.operator.as_str(), "==" | "!=" | ">" | "<" | ">=" | "<="))
                .unwrap_or(false);

            let end_const_idx = self.reserve_constant();
            let end_reg = self.alloc_register();

            if is_comparison {
                // Compile condition. Comparison sets equal_flag.
                self.compile_expression_dest(&while_expr.condition, None);

                self.program.push(Opcode::LOAD as u8);
                self.program.push(end_reg);

                let end_idx = end_const_idx as u16;
                self.program.push((end_idx >> 8) as u8);
                self.program.push(end_idx as u8);

                self.program.push(Opcode::JNEQ as u8);
                self.program.push(end_reg);
            } else {
                let cond_reg = self.compile_expression_dest(&while_expr.condition, None);

                let zero_idx = self.intern_constant(0) as u16;
                let zero_reg = self.alloc_register();

                self.program.push(Opcode::LOAD as u8);
                self.program.push(zero_reg);
                self.program.push(((zero_idx >> 8) & 0xFF) as u8);
                self.program.push((zero_idx & 0xFF) as u8);

                self.program.push(Opcode::EQ as u8);
                self.program.push(cond_reg);
                self.program.push(zero_reg);
                self.program.push(0);

                self.program.push(Opcode::LOAD as u8);
                self.program.push(end_reg);

                let end_idx = end_const_idx as u16;
                self.program.push((end_idx >> 8) as u8);
                self.program.push(end_idx as u8);

                self.program.push(Opcode::JEQ as u8);
                self.program.push(end_reg);
            }

            self.loop_break_targets.push(vec![]);

            // Body.
            if !while_expr.body.statements.is_empty() {
                let body_dest = self.alloc_register();
                self.compile_block(&while_expr.body, false, body_dest);
            }

            let break_targets = self.loop_break_targets.pop().unwrap_or_default();

            // Jump back to condition.
            let cond_start_const_idx = self.intern_constant(cond_start as i64);
            let cond_start_reg = self.alloc_register();

            self.program.push(Opcode::LOAD as u8);
            self.program.push(cond_start_reg);

            let idx = cond_start_const_idx as u16;
            self.program.push((idx >> 8) as u8);
            self.program.push(idx as u8);

            self.program.push(Opcode::JMP as u8);
            self.program.push(cond_start_reg);

            // Patch end address and break addresses.
            let after_loop = self.program.len();
            self.constant_pool[end_const_idx] = after_loop as i64;
            for break_idx in break_targets {
                self.constant_pool[break_idx] = after_loop as i64;
            }

            // while evaluates to 0.
            let result_reg = if let Some(d) = into {
                d
            } else {
                self.alloc_register()
            };

            let zero_idx = self.intern_constant(0);

            self.program.push(Opcode::LOAD as u8);
            self.program.push(result_reg);

            let zero_idx = zero_idx as u16;
            self.program.push((zero_idx >> 8) as u8);
            self.program.push(zero_idx as u8);

            return result_reg;
        }

        if let Some(func_lit) = expr.as_any().downcast_ref::<FunctionLiteral>() {
            // Reserve a constant for the address immediately after the function.
            let after_func_const_idx = self.reserve_constant();

            // Register used by JMP to hold the address after the function.
            let jump_after_func_reg = self.alloc_register();

            // Skip over the function body when executing the main program.
            self.program.push(Opcode::LOAD as u8);
            self.program.push(jump_after_func_reg);
            self.program
                .push(((after_func_const_idx >> 8) & 0xFF) as u8);
            self.program.push((after_func_const_idx & 0xFF) as u8);

            self.program.push(Opcode::JMP as u8);
            self.program.push(jump_after_func_reg);

            // Everything from here until RET is the function.
            let func_address = self.program.len();

            // Function parameters live in the new call frame.
            // For now: argument 0 -> R0, argument 1 -> R1, etc.
            let saved_symbols = self.symbols.clone();

            let saved_next_register = self.next_register;

            self.next_register = (func_lit.parameters.len() + 1) as u8;

            for (i, param) in func_lit.parameters.iter().enumerate() {
                self.symbols.insert(param.value.clone(), (i + 1) as u8);
            }

            // Compile function body.
            for stmt in &func_lit.body.statements {
                self.compile_statement(stmt);
            }

            self.program.push(Opcode::RET as u8);

            // Function compilation is finished. Everything after this is normal
            // main-program code again.
            let after_func = self.program.len();

            // Patch the jump target.
            self.constant_pool[after_func_const_idx] = after_func as i64;

            // Restore the surrounding symbol scope.
            self.symbols = saved_symbols;

            self.next_register = saved_next_register;

            // Store the function's address as its value.
            let func_idx = self.intern_constant(func_address as i64);

            let global_reg = if let Some(d) = into {
                d
            } else {
                self.alloc_global_register()
            };

            self.program.push(Opcode::LOAD_GLOBAL as u8);
            self.program.push(global_reg);
            self.program.push(((func_idx >> 8) & 0xFF) as u8);
            self.program.push((func_idx & 0xFF) as u8);

            return global_reg;
        }

        if let Some(call_expr) = expr.as_any().downcast_ref::<CallExpression>() {
            // Compile the function expression.
            let func_reg = self.compile_expression_dest(&call_expr.function, None);

            // Compile arguments and remember their registers.
            let mut arg_regs = Vec::new();

            for arg in &call_expr.arguments {
                let arg_reg = self.compile_expression_dest(arg, None);
                arg_regs.push(arg_reg);
            }

            // Allocate a register for the result.
            let return_reg = if let Some(dest) = into {
                dest
            } else {
                self.alloc_register()
            };

            // CALL
            // [opcode]
            // [function register]
            // [argument count]
            // [argument registers...]
            // [return register]
            self.program.push(Opcode::CALL as u8);
            self.program.push(func_reg);
            self.program.push(arg_regs.len() as u8);

            for arg_reg in arg_regs {
                self.program.push(arg_reg);
            }

            self.program.push(return_reg);

            return return_reg;
        }

        // Fallback: allocate a register with 0.
        let reg = self.alloc_register();
        self.program.push(Opcode::LOAD as u8);
        self.program.push(reg);
        let zero_idx = self.intern_constant(0);
        self.program.push(((zero_idx >> 8) & 0xFF) as u8);
        self.program.push((zero_idx & 0xFF) as u8);
        reg
    }

    fn compile_block(&mut self, block: &BlockStatement, commit: bool, dest: u8) {
        if commit {
            let count = block.statements.len();
            if count > 0 {
                for (i, stmt) in block.statements.iter().enumerate() {
                    if i + 1 == count {
                        if let Some(expr_stmt) = stmt.as_any().downcast_ref::<ExpressionStatement>()
                        {
                            let _ = self.compile_expression_dest(&expr_stmt.expression, Some(dest));
                            continue;
                        }
                    }
                    self.compile_statement(stmt);
                }
            }
        } else {
            let saved_symbols = self.symbols.clone();
            // Use a copy so lookups for outer symbols still succeed
            self.symbols = saved_symbols.clone();
            let count = block.statements.len();
            if count > 0 {
                for (i, stmt) in block.statements.iter().enumerate() {
                    if i + 1 == count {
                        if let Some(expr_stmt) = stmt.as_any().downcast_ref::<ExpressionStatement>()
                        {
                            let _ = self.compile_expression_dest(&expr_stmt.expression, Some(dest));
                            continue;
                        }
                    }
                    self.compile_statement(stmt);
                }
            }
            // discard symbol changes from the branch
            self.symbols = saved_symbols;
        }
    }
}

/// Convenience function: compile a Program into VM bytes
pub fn compile_program(program: &Program) -> (Vec<u8>, Vec<i64>) {
    // Temporarily use the debug printing version to inspect generated bytecode
    Compiler::new().compile_program(program)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::lexer::{Token, TokenType};

    #[test]
    fn test_compile_integer_literal() {
        let program = Program {
            statements: vec![Box::new(ExpressionStatement {
                token: Token {
                    token_type: TokenType::INT,
                    literal: Some("1".to_string()),
                },
                expression: Box::new(IntegerLiteral {
                    token: Token {
                        token_type: TokenType::INT,
                        literal: Some("1".to_string()),
                    },
                    value: 1,
                }),
            })],
        };

        let (bytes, constant_pool) = compile_program(&program);

        // Expected byte layout:
        // LOAD R0, constant[0]
        // HLT
        // constant[0] = 1
        let expected = vec![
            Opcode::LOAD as u8,
            0u8, // register 0
            0u8, // constant pool index high byte
            0u8, // constant pool index low byte
            Opcode::HLT as u8,
        ];

        assert_eq!(bytes, expected);
        assert_eq!(constant_pool, vec![1]);
    }

    #[test]
    fn test_compile_addition() {
        // compile the expression: 1 + 2
        let program = Program {
            statements: vec![Box::new(ExpressionStatement {
                token: Token {
                    token_type: TokenType::INT,
                    literal: Some("1".to_string()),
                },
                expression: Box::new(InfixExpression {
                    token: Token {
                        token_type: TokenType::PLUS,
                        literal: Some("+".to_string()),
                    },
                    left: Box::new(IntegerLiteral {
                        token: Token {
                            token_type: TokenType::INT,
                            literal: Some("1".to_string()),
                        },
                        value: 1,
                    }),
                    operator: "+".to_string(),
                    right: Box::new(IntegerLiteral {
                        token: Token {
                            token_type: TokenType::INT,
                            literal: Some("2".to_string()),
                        },
                        value: 2,
                    }),
                }),
            })],
        };

        let (bytes, pool) = compile_program(&program);

        // Expected byte layout:
        // LOAD reg0, 0x0001
        // LOAD reg1, 0x0002
        // ADD reg0, reg1, reg2
        // HLT
        let expected = vec![
            Opcode::LOAD as u8,
            0u8, // register 0
            0u8, // constant pool index high byte
            0u8, // constant pool index low byte
            Opcode::LOAD as u8,
            1u8, // register 1
            0u8, // constant pool index high byte
            1u8, // constant pool index low byte
            Opcode::ADD as u8,
            0u8, // left operand reg0
            1u8, // right operand reg1
            2u8, // destination reg2
            Opcode::HLT as u8,
        ];

        assert_eq!(pool, vec![1, 2]);
        assert_eq!(bytes, expected);
    }

    #[test]
    fn test_let_then_identifier_uses_same_register() {
        // let x = 1; x;
        let let_stmt = LetStatement {
            token: Token {
                token_type: TokenType::LET,
                literal: Some("let".to_string()),
            },
            name: Identifier {
                token: Token {
                    token_type: TokenType::IDENT,
                    literal: Some("x".to_string()),
                },
                value: "x".to_string(),
            },
            value: Box::new(IntegerLiteral {
                token: Token {
                    token_type: TokenType::INT,
                    literal: Some("1".to_string()),
                },
                value: 1,
            }),
        };

        let expr_stmt = ExpressionStatement {
            token: Token {
                token_type: TokenType::IDENT,
                literal: Some("x".to_string()),
            },
            expression: Box::new(Identifier {
                token: Token {
                    token_type: TokenType::IDENT,
                    literal: Some("x".to_string()),
                },
                value: "x".to_string(),
            }),
        };

        let program = Program {
            statements: vec![Box::new(let_stmt), Box::new(expr_stmt)],
        };

        // Only a single LOAD should be emitted for the `let` value, the identifier
        // expression should reuse the register and emit no additional bytes.
        let expected = vec![Opcode::LOAD as u8, 0u8, 0u8, 0u8, Opcode::HLT as u8];

        let bytes = compile_program(&program).0;

        assert_eq!(bytes, expected);
    }

    #[test]
    fn test_compile_if_expression_without_else() {
        // if (true) { 10 }
        let if_expr = IfExpression {
            token: Token {
                token_type: TokenType::IF,
                literal: Some("if".to_string()),
            },
            condition: Box::new(Boolean {
                token: Token {
                    token_type: TokenType::TRUE,
                    literal: Some("true".to_string()),
                },
                value: true,
            }),
            consequence: BlockStatement {
                token: Token {
                    token_type: TokenType::LBRACE,
                    literal: Some("{".to_string()),
                },
                statements: vec![Box::new(ExpressionStatement {
                    token: Token {
                        token_type: TokenType::INT,
                        literal: Some("10".to_string()),
                    },
                    expression: Box::new(IntegerLiteral {
                        token: Token {
                            token_type: TokenType::INT,
                            literal: Some("10".to_string()),
                        },
                        value: 10,
                    }),
                })],
            },
            alternative: None,
        };

        let program = Program {
            statements: vec![Box::new(ExpressionStatement {
                token: Token {
                    token_type: TokenType::IF,
                    literal: Some("if".to_string()),
                },
                expression: Box::new(if_expr),
            })],
        };

        let (bytes, pool) = compile_program(&program);

        // Compiler should at least load the constants and emit a conditional jump opcode (JEQ/JNEQ)
        assert!(pool.contains(&10));

        assert!(bytes.contains(&(Opcode::JEQ as u8)) || bytes.contains(&(Opcode::JNEQ as u8)));
    }

    #[test]
    fn test_compile_if_expression_with_else() {
        // if (true) { 10 } else { 20 }
        let if_expr = IfExpression {
            token: Token {
                token_type: TokenType::IF,
                literal: Some("if".to_string()),
            },
            condition: Box::new(Boolean {
                token: Token {
                    token_type: TokenType::TRUE,
                    literal: Some("true".to_string()),
                },
                value: true,
            }),
            consequence: BlockStatement {
                token: Token {
                    token_type: TokenType::LBRACE,
                    literal: Some("{".to_string()),
                },
                statements: vec![Box::new(ExpressionStatement {
                    token: Token {
                        token_type: TokenType::INT,
                        literal: Some("10".to_string()),
                    },
                    expression: Box::new(IntegerLiteral {
                        token: Token {
                            token_type: TokenType::INT,
                            literal: Some("10".to_string()),
                        },
                        value: 10,
                    }),
                })],
            },
            alternative: Some(Box::new(BlockStatement {
                token: Token {
                    token_type: TokenType::LBRACE,
                    literal: Some("{".to_string()),
                },
                statements: vec![Box::new(ExpressionStatement {
                    token: Token {
                        token_type: TokenType::INT,
                        literal: Some("20".to_string()),
                    },
                    expression: Box::new(IntegerLiteral {
                        token: Token {
                            token_type: TokenType::INT,
                            literal: Some("20".to_string()),
                        },
                        value: 20,
                    }),
                })],
            })),
        };

        let program = Program {
            statements: vec![Box::new(ExpressionStatement {
                token: Token {
                    token_type: TokenType::IF,
                    literal: Some("if".to_string()),
                },
                expression: Box::new(if_expr),
            })],
        };

        let (bytes, pool) = compile_program(&program);

        // Compiler should load both constants and emit conditional and unconditional jumps
        assert!(pool.contains(&10));
        assert!(pool.contains(&20));
        assert!(bytes.contains(&(Opcode::JEQ as u8)) || bytes.contains(&(Opcode::JNEQ as u8)));
        assert!(bytes.contains(&(Opcode::JMP as u8)) || bytes.contains(&(Opcode::JMPF as u8)));
    }

    #[test]
    fn test_compile_if_expression_with_else_if() {
        // if (true) { 10 } else if (false) { 20 }
        let if_expr = IfExpression {
            token: Token {
                token_type: TokenType::IF,
                literal: Some("if".to_string()),
            },
            condition: Box::new(Boolean {
                token: Token {
                    token_type: TokenType::TRUE,
                    literal: Some("true".to_string()),
                },
                value: true,
            }),
            consequence: BlockStatement {
                token: Token {
                    token_type: TokenType::LBRACE,
                    literal: Some("{".to_string()),
                },
                statements: vec![Box::new(ExpressionStatement {
                    token: Token {
                        token_type: TokenType::INT,
                        literal: Some("10".to_string()),
                    },
                    expression: Box::new(IntegerLiteral {
                        token: Token {
                            token_type: TokenType::INT,
                            literal: Some("10".to_string()),
                        },
                        value: 10,
                    }),
                })],
            },
            alternative: Some(Box::new(IfExpression {
                token: Token {
                    token_type: TokenType::IF,
                    literal: Some("if".to_string()),
                },
                condition: Box::new(Boolean {
                    token: Token {
                        token_type: TokenType::FALSE,
                        literal: Some("false".to_string()),
                    },
                    value: false,
                }),
                consequence: BlockStatement {
                    token: Token {
                        token_type: TokenType::LBRACE,
                        literal: Some("{".to_string()),
                    },
                    statements: vec![Box::new(ExpressionStatement {
                        token: Token {
                            token_type: TokenType::INT,
                            literal: Some("20".to_string()),
                        },
                        expression: Box::new(IntegerLiteral {
                            token: Token {
                                token_type: TokenType::INT,
                                literal: Some("20".to_string()),
                            },
                            value: 20,
                        }),
                    })],
                },
                alternative: None,
            })),
        };

        let program = Program {
            statements: vec![Box::new(ExpressionStatement {
                token: Token {
                    token_type: TokenType::IF,
                    literal: Some("if".to_string()),
                },
                expression: Box::new(if_expr),
            })],
        };

        let (bytes, pool) = compile_program(&program);

        // Compiler should load both constants and emit conditional and unconditional jumps
        // The first conditional jump should be to the else-if, and the second conditional jump
        // should be to the end of the if-else chain.

        assert!(pool.contains(&10));
        assert!(pool.contains(&20));
        assert!(bytes.contains(&(Opcode::JEQ as u8)) || bytes.contains(&(Opcode::JNEQ as u8)));
        assert!(bytes.contains(&(Opcode::JMP as u8)) || bytes.contains(&(Opcode::JMPF as u8)));
    }

    #[test]
    fn test_compile_if_expression_with_else_if_and_else_runtime() {
        // let x = if (false) { 10 } else if (true) { 20 } else { 30 }
        let if_expr = IfExpression {
            token: Token {
                token_type: TokenType::IF,
                literal: Some("if".to_string()),
            },
            condition: Box::new(Boolean {
                token: Token {
                    token_type: TokenType::FALSE,
                    literal: Some("false".to_string()),
                },
                value: false,
            }),
            consequence: BlockStatement {
                token: Token {
                    token_type: TokenType::LBRACE,
                    literal: Some("{".to_string()),
                },
                statements: vec![Box::new(ExpressionStatement {
                    token: Token {
                        token_type: TokenType::INT,
                        literal: Some("10".to_string()),
                    },
                    expression: Box::new(IntegerLiteral {
                        token: Token {
                            token_type: TokenType::INT,
                            literal: Some("10".to_string()),
                        },
                        value: 10,
                    }),
                })],
            },
            alternative: Some(Box::new(IfExpression {
                token: Token {
                    token_type: TokenType::IF,
                    literal: Some("if".to_string()),
                },
                condition: Box::new(Boolean {
                    token: Token {
                        token_type: TokenType::TRUE,
                        literal: Some("true".to_string()),
                    },
                    value: true,
                }),
                consequence: BlockStatement {
                    token: Token {
                        token_type: TokenType::LBRACE,
                        literal: Some("{".to_string()),
                    },
                    statements: vec![Box::new(ExpressionStatement {
                        token: Token {
                            token_type: TokenType::INT,
                            literal: Some("20".to_string()),
                        },
                        expression: Box::new(IntegerLiteral {
                            token: Token {
                                token_type: TokenType::INT,
                                literal: Some("20".to_string()),
                            },
                            value: 20,
                        }),
                    })],
                },
                alternative: Some(Box::new(BlockStatement {
                    token: Token {
                        token_type: TokenType::LBRACE,
                        literal: Some("{".to_string()),
                    },
                    statements: vec![Box::new(ExpressionStatement {
                        token: Token {
                            token_type: TokenType::INT,
                            literal: Some("30".to_string()),
                        },
                        expression: Box::new(IntegerLiteral {
                            token: Token {
                                token_type: TokenType::INT,
                                literal: Some("30".to_string()),
                            },
                            value: 30,
                        }),
                    })],
                })),
            })),
        };

        let program = Program {
            statements: vec![Box::new(LetStatement {
                token: Token {
                    token_type: TokenType::LET,
                    literal: Some("let".to_string()),
                },
                name: Identifier {
                    token: Token {
                        token_type: TokenType::IDENT,
                        literal: Some("x".to_string()),
                    },
                    value: "x".to_string(),
                },
                value: Box::new(if_expr),
            })],
        };

        let mut compiler = Compiler::new();
        let (bytes, pool, _last) = compiler.compile_statements(&program);

        // runtime test
        assert!(pool.contains(&10));
        assert!(pool.contains(&20));
        assert!(pool.contains(&30));

        // check VM register
        let mut vm = crate::vm::VM::new(bytes, pool);
        vm.run();

        let reg = compiler.get_symbol("x").expect("symbol x should exist");
        assert_eq!(vm.frames[0].registers[reg as usize], 20);
    }

    #[test]
    fn test_compile_if_used_as_expression_in_let() {
        // let x = if (true) { 10 } else { 20 }
        let if_expr = IfExpression {
            token: Token {
                token_type: TokenType::IF,
                literal: Some("if".to_string()),
            },
            condition: Box::new(Boolean {
                token: Token {
                    token_type: TokenType::TRUE,
                    literal: Some("true".to_string()),
                },
                value: true,
            }),
            consequence: BlockStatement {
                token: Token {
                    token_type: TokenType::LBRACE,
                    literal: Some("{".to_string()),
                },
                statements: vec![Box::new(ExpressionStatement {
                    token: Token {
                        token_type: TokenType::INT,
                        literal: Some("10".to_string()),
                    },
                    expression: Box::new(IntegerLiteral {
                        token: Token {
                            token_type: TokenType::INT,
                            literal: Some("10".to_string()),
                        },
                        value: 10,
                    }),
                })],
            },
            alternative: Some(Box::new(BlockStatement {
                token: Token {
                    token_type: TokenType::LBRACE,
                    literal: Some("{".to_string()),
                },
                statements: vec![Box::new(ExpressionStatement {
                    token: Token {
                        token_type: TokenType::INT,
                        literal: Some("20".to_string()),
                    },
                    expression: Box::new(IntegerLiteral {
                        token: Token {
                            token_type: TokenType::INT,
                            literal: Some("20".to_string()),
                        },
                        value: 20,
                    }),
                })],
            })),
        };

        let let_stmt = LetStatement {
            token: Token {
                token_type: TokenType::LET,
                literal: Some("let".to_string()),
            },
            name: Identifier {
                token: Token {
                    token_type: TokenType::IDENT,
                    literal: Some("x".to_string()),
                },
                value: "x".to_string(),
            },
            value: Box::new(if_expr),
        };

        let program = Program {
            statements: vec![Box::new(let_stmt)],
        };

        let (bytes, pool) = compile_program(&program);

        // Expect both constants to be present and that symbol 'x' was allocated (compiler inserts symbol during let)
        assert!(pool.contains(&10));
        assert!(pool.contains(&20));
        // compiler should emit conditional jump opcode(s)
        assert!(
            bytes.contains(&(Opcode::JEQ as u8))
                || bytes.contains(&(Opcode::JNEQ as u8))
                || bytes.contains(&(Opcode::JMPF as u8))
        );
    }

    #[test]
    fn test_compile_if_used_as_statement_with_let_inside() {
        // if (true) { let x = 10 }
        let let_stmt = LetStatement {
            token: Token {
                token_type: TokenType::LET,
                literal: Some("let".to_string()),
            },
            name: Identifier {
                token: Token {
                    token_type: TokenType::IDENT,
                    literal: Some("x".to_string()),
                },
                value: "x".to_string(),
            },
            value: Box::new(IntegerLiteral {
                token: Token {
                    token_type: TokenType::INT,
                    literal: Some("10".to_string()),
                },
                value: 10,
            }),
        };

        let if_expr = IfExpression {
            token: Token {
                token_type: TokenType::IF,
                literal: Some("if".to_string()),
            },
            condition: Box::new(Boolean {
                token: Token {
                    token_type: TokenType::TRUE,
                    literal: Some("true".to_string()),
                },
                value: true,
            }),
            consequence: BlockStatement {
                token: Token {
                    token_type: TokenType::LBRACE,
                    literal: Some("{".to_string()),
                },
                statements: vec![Box::new(let_stmt)],
            },
            alternative: None,
        };

        let program = Program {
            statements: vec![Box::new(ExpressionStatement {
                token: Token {
                    token_type: TokenType::IF,
                    literal: Some("if".to_string()),
                },
                expression: Box::new(if_expr),
            })],
        };

        let (bytes, pool) = compile_program(&program);

        // Expect the constant 10 to be present and that the symbol 'x' was created by compiling the inner let
        assert!(pool.contains(&10));
        // conditional jump emitted
        assert!(
            bytes.contains(&(Opcode::JEQ as u8))
                || bytes.contains(&(Opcode::JNEQ as u8))
                || bytes.contains(&(Opcode::JMPF as u8))
        );
    }

    #[test]
    fn test_compile_while_expression() {
        // while (false) { 10 }
        let while_expr = WhileExpression {
            token: Token {
                token_type: TokenType::WHILE,
                literal: Some("while".to_string()),
            },
            condition: Box::new(Boolean {
                token: Token {
                    token_type: TokenType::FALSE,
                    literal: Some("false".to_string()),
                },
                value: false,
            }),
            body: BlockStatement {
                token: Token {
                    token_type: TokenType::LBRACE,
                    literal: Some("{".to_string()),
                },
                statements: vec![Box::new(ExpressionStatement {
                    token: Token {
                        token_type: TokenType::INT,
                        literal: Some("10".to_string()),
                    },
                    expression: Box::new(IntegerLiteral {
                        token: Token {
                            token_type: TokenType::INT,
                            literal: Some("10".to_string()),
                        },
                        value: 10,
                    }),
                })],
            },
        };

        let program = Program {
            statements: vec![Box::new(ExpressionStatement {
                token: Token {
                    token_type: TokenType::WHILE,
                    literal: Some("while".to_string()),
                },
                expression: Box::new(while_expr),
            })],
        };

        let (bytes, pool) = compile_program(&program);

        // Compiler should load the constant and emit a conditional jump opcode (JEQ/JNEQ)
        assert!(pool.contains(&10));
        assert!(bytes.contains(&(Opcode::JEQ as u8)) || bytes.contains(&(Opcode::JNEQ as u8)));
    }

    #[test]
    fn test_compile_while_expression_runtime() {
        // let x = 0; while (x < 5) { x = x + 1 }
        let let_stmt = LetStatement {
            token: Token {
                token_type: TokenType::LET,
                literal: Some("let".to_string()),
            },
            name: Identifier {
                token: Token {
                    token_type: TokenType::IDENT,
                    literal: Some("x".to_string()),
                },
                value: "x".to_string(),
            },
            value: Box::new(IntegerLiteral {
                token: Token {
                    token_type: TokenType::INT,
                    literal: Some("0".to_string()),
                },
                value: 0,
            }),
        };

        let while_expr = WhileExpression {
            token: Token {
                token_type: TokenType::WHILE,
                literal: Some("while".to_string()),
            },
            condition: Box::new(InfixExpression {
                token: Token {
                    token_type: TokenType::LT,
                    literal: Some("<".to_string()),
                },
                left: Box::new(Identifier {
                    token: Token {
                        token_type: TokenType::IDENT,
                        literal: Some("x".to_string()),
                    },
                    value: "x".to_string(),
                }),
                operator: "<".to_string(),
                right: Box::new(IntegerLiteral {
                    token: Token {
                        token_type: TokenType::INT,
                        literal: Some("5".to_string()),
                    },
                    value: 5,
                }),
            }),
            body: BlockStatement {
                token: Token {
                    token_type: TokenType::LBRACE,
                    literal: Some("{".to_string()),
                },
                statements: vec![Box::new(ExpressionStatement {
                    token: Token {
                        token_type: TokenType::EQ,
                        literal: Some("=".to_string()),
                    },
                    expression: Box::new(InfixExpression {
                        token: Token {
                            token_type: TokenType::EQ,
                            literal: Some("=".to_string()),
                        },
                        left: Box::new(Identifier {
                            token: Token {
                                token_type: TokenType::IDENT,
                                literal: Some("x".to_string()),
                            },
                            value: "x".to_string(),
                        }),
                        operator: "=".to_string(),
                        right: Box::new(InfixExpression {
                            token: Token {
                                token_type: TokenType::PLUS,
                                literal: Some("+".to_string()),
                            },
                            left: Box::new(Identifier {
                                token: Token {
                                    token_type: TokenType::IDENT,
                                    literal: Some("x".to_string()),
                                },
                                value: "x".to_string(),
                            }),
                            operator: "+".to_string(),
                            right: Box::new(IntegerLiteral {
                                token: Token {
                                    token_type: TokenType::INT,
                                    literal: Some("1".to_string()),
                                },
                                value: 1,
                            }),
                        }),
                    }),
                })],
            },
        };

        let program = Program {
            statements: vec![
                Box::new(let_stmt),
                Box::new(ExpressionStatement {
                    token: Token {
                        token_type: TokenType::WHILE,
                        literal: Some("while".to_string()),
                    },
                    expression: Box::new(while_expr),
                }),
            ],
        };

        let mut compiler = Compiler::new();
        let (bytes, pool, _last) = compiler.compile_statements(&program);

        let mut vm = crate::vm::VM::new(bytes, pool);

        vm.run();

        let reg = compiler.get_symbol("x").expect("symbol x should exist");
        assert_eq!(vm.frames[0].registers[reg as usize], 5);
    }

    #[test]
    fn test_constant_pool_deduplicates_integer_literals() {
        // two top-level integer literals should produce a single constant pool entry
        let program = Program {
            statements: vec![
                Box::new(ExpressionStatement {
                    token: Token {
                        token_type: TokenType::INT,
                        literal: Some("1".to_string()),
                    },
                    expression: Box::new(IntegerLiteral {
                        token: Token {
                            token_type: TokenType::INT,
                            literal: Some("1".to_string()),
                        },
                        value: 1,
                    }),
                }),
                Box::new(ExpressionStatement {
                    token: Token {
                        token_type: TokenType::INT,
                        literal: Some("1".to_string()),
                    },
                    expression: Box::new(IntegerLiteral {
                        token: Token {
                            token_type: TokenType::INT,
                            literal: Some("1".to_string()),
                        },
                        value: 1,
                    }),
                }),
            ],
        };

        let (_bytes, pool) = compile_program(&program);
        // only a single '1' should be stored
        assert_eq!(pool, vec![1]);
    }

    #[test]
    fn test_constant_pool_deduplicates_zero() {
        // ensure multiple zeros are deduplicated
        let program = Program {
            statements: vec![
                Box::new(ExpressionStatement {
                    token: Token {
                        token_type: TokenType::INT,
                        literal: Some("0".to_string()),
                    },
                    expression: Box::new(IntegerLiteral {
                        token: Token {
                            token_type: TokenType::INT,
                            literal: Some("0".to_string()),
                        },
                        value: 0,
                    }),
                }),
                Box::new(ExpressionStatement {
                    token: Token {
                        token_type: TokenType::INT,
                        literal: Some("0".to_string()),
                    },
                    expression: Box::new(IntegerLiteral {
                        token: Token {
                            token_type: TokenType::INT,
                            literal: Some("0".to_string()),
                        },
                        value: 0,
                    }),
                }),
            ],
        };

        let (_bytes, pool) = compile_program(&program);
        assert_eq!(pool, vec![0]);
    }

    #[test]
    fn test_assignment_to_non_identifier_does_not_crash() {
        // (1 + 2) = 5; -> left is a composite expression; compiler should
        // compile the RHS and not panic. We don't assert specific bytes,
        // just ensure compile_program returns without panicking and produces
        // a non-empty program and a constant pool that contains 5.
        let infix_left = InfixExpression {
            token: Token {
                token_type: TokenType::LPAREN,
                literal: Some("(".to_string()),
            },
            left: Box::new(IntegerLiteral {
                token: Token {
                    token_type: TokenType::INT,
                    literal: Some("1".to_string()),
                },
                value: 1,
            }),
            operator: "+".to_string(),
            right: Box::new(IntegerLiteral {
                token: Token {
                    token_type: TokenType::INT,
                    literal: Some("2".to_string()),
                },
                value: 2,
            }),
        };

        let program = Program {
            statements: vec![Box::new(ExpressionStatement {
                token: Token {
                    token_type: TokenType::EQ,
                    literal: Some("=".to_string()),
                },
                expression: Box::new(InfixExpression {
                    token: Token {
                        token_type: TokenType::EQ,
                        literal: Some("=".to_string()),
                    },
                    left: Box::new(infix_left),
                    operator: "=".to_string(),
                    right: Box::new(IntegerLiteral {
                        token: Token {
                            token_type: TokenType::INT,
                            literal: Some("5".to_string()),
                        },
                        value: 5,
                    }),
                }),
            })],
        };

        let (bytes, pool) = compile_program(&program);
        assert!(!bytes.is_empty(), "compiled bytes should not be empty");
        assert!(pool.contains(&5), "constant pool should contain 5");
    }

    #[test]
    fn test_compile_assignment_runtime() {
        // let x = 10; x = 20;
        let input = "let x = 10; x = 20;";
        let mut lexer = crate::lexer::Lexer::new(input.to_string());
        let mut parser = crate::parser::Parser::new(lexer);
        let program = parser.parse_program();
        crate::parser::check_parser_errors(&parser);

        let mut compiler = Compiler::new();
        let (bytes, pool, _last) = compiler.compile_statements(&program);

        let mut vm = crate::vm::VM::new(bytes, pool);
        vm.run();

        let reg = compiler.get_symbol("x").expect("symbol x should exist");
        assert_eq!(vm.frames[0].registers[reg as usize], 20);
    }

    #[test]
    fn test_compile_function_return() {
        let input = "let add = fn(a, b) { return a + b; };";

        let lexer = crate::lexer::Lexer::new(input.to_string());
        let mut parser = crate::parser::Parser::new(lexer);
        let program = parser.parse_program();
        crate::parser::check_parser_errors(&parser);

        let mut compiler = Compiler::new();
        let (bytes, _pool, _last) = compiler.compile_statements(&program);

        let add_reg = compiler.get_global("add").expect("symbol add should exist");

        let func_address = {
            let mut vm = crate::vm::VM::new(bytes.clone(), _pool);
            vm.run();

            vm.global_registers[add_reg as usize] as usize
        };

        assert_eq!(
            bytes[func_address],
            Opcode::ADD as u8,
            "function should start with ADD"
        );

        assert_eq!(bytes[func_address + 1], 1, "first operand should be R1");

        assert_eq!(bytes[func_address + 2], 2, "second operand should be R2");

        assert_eq!(
            bytes[func_address + 3],
            0,
            "return value should be written to R0"
        );

        assert_eq!(
            bytes[func_address + 3],
            0,
            "return value should be written to R0"
        );

        assert_eq!(
            bytes[func_address + 4],
            Opcode::RET as u8,
            "function should end with RET"
        );
    }

    #[test]
    fn test_compile_function_call() {
        let input = r#"
        let add = fn(a, b) {
            return a + b;
        };

        add(10, 20);
    "#;

        let lexer = crate::lexer::Lexer::new(input.to_string());
        let mut parser = crate::parser::Parser::new(lexer);
        let program = parser.parse_program();
        crate::parser::check_parser_errors(&parser);

        let mut compiler = Compiler::new();
        let (bytes, pool, result_reg) = compiler.compile_statements(&program);

        let result_reg = result_reg.expect("call should produce a result register");

        let mut vm = crate::vm::VM::new(bytes, pool);
        vm.run();

        assert_eq!(
            vm.frames[0].registers[result_reg as usize], 30,
            "add(10, 20) should return 30"
        );
    }

    #[test]
    fn test_compile_while_break_runtime() {
        let input = r#"
        let x = 0;
        while (x < 10) {
            if (x == 5) {
                break;
            }
            x = x + 1;
        }
        "#;

        let lexer = crate::lexer::Lexer::new(input.to_string());
        let mut parser = crate::parser::Parser::new(lexer);
        let program = parser.parse_program();
        crate::parser::check_parser_errors(&parser);

        let mut compiler = Compiler::new();
        let (bytes, pool, _last) = compiler.compile_statements(&program);

        let mut vm = crate::vm::VM::new(bytes, pool);
        vm.run();

        let reg = compiler.get_symbol("x").expect("symbol x should exist");
        assert_eq!(vm.frames[0].registers[reg as usize], 5);
    }

    #[test]
    fn test_compile_while_true_break_runtime() {
        let input = r#"
        let x = 0;
        while (true) {
            x = x + 1;
            if (x == 7) {
                break;
            }
        }
        "#;

        let lexer = crate::lexer::Lexer::new(input.to_string());
        let mut parser = crate::parser::Parser::new(lexer);
        let program = parser.parse_program();
        crate::parser::check_parser_errors(&parser);

        let mut compiler = Compiler::new();
        let (bytes, pool, _last) = compiler.compile_statements(&program);

        let mut vm = crate::vm::VM::new(bytes, pool);
        vm.run();

        let reg = compiler.get_symbol("x").expect("symbol x should exist");
        assert_eq!(vm.frames[0].registers[reg as usize], 7);
    }

    #[test]
    fn test_compile_nested_while_break_runtime() {
        let input = r#"
        let i = 0;
        let j = 0;
        while (i < 3) {
            j = 0;
            while (j < 5) {
                if (j == 2) {
                    break;
                }
                j = j + 1;
            }
            i = i + 1;
        }
        "#;

        let lexer = crate::lexer::Lexer::new(input.to_string());
        let mut parser = crate::parser::Parser::new(lexer);
        let program = parser.parse_program();
        crate::parser::check_parser_errors(&parser);

        let mut compiler = Compiler::new();
        let (bytes, pool, _last) = compiler.compile_statements(&program);

        let mut vm = crate::vm::VM::new(bytes, pool);
        vm.run();

        let reg_i = compiler.get_symbol("i").expect("symbol i should exist");
        let reg_j = compiler.get_symbol("j").expect("symbol j should exist");
        assert_eq!(vm.frames[0].registers[reg_i as usize], 3);
        assert_eq!(vm.frames[0].registers[reg_j as usize], 2);
    }

    #[test]
    fn test_compile_while_multiple_breaks_runtime() {
        let input = r#"
        let x = 0;
        let flag = 1;
        while (x < 100) {
            x = x + 1;
            if (flag == 1) {
                if (x == 3) {
                    break;
                }
            }
            if (x == 10) {
                break;
            }
        }
        "#;

        let lexer = crate::lexer::Lexer::new(input.to_string());
        let mut parser = crate::parser::Parser::new(lexer);
        let program = parser.parse_program();
        crate::parser::check_parser_errors(&parser);

        let mut compiler = Compiler::new();
        let (bytes, pool, _last) = compiler.compile_statements(&program);

        let mut vm = crate::vm::VM::new(bytes, pool);
        vm.run();

        let reg = compiler.get_symbol("x").expect("symbol x should exist");
        assert_eq!(vm.frames[0].registers[reg as usize], 3);
    }
}
