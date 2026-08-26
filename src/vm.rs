use crate::instruction::Opcode;

pub struct CallFrame {
    pub pc: usize,
    pub registers: [i64; 32],
    pub return_pc: Option<usize>,
    pub return_register: Option<usize>,
}

pub struct VM {
    pub frames: Vec<CallFrame>,
    pub global_registers: [i64; 32],
    pub program: Vec<u8>,
    remainder: u32,
    pub equal_flag: bool,
    pub constant_pool: Vec<i64>,
}

impl VM {
    pub fn new(bytes: Vec<u8>, constant_pool: Vec<i64>) -> Self {
        VM {
            frames: vec![CallFrame {
                pc: 0,
                registers: [0; 32],
                return_pc: None,
                return_register: None,
            }],
            global_registers: [0; 32],
            program: bytes,
            remainder: 0,
            equal_flag: false,
            constant_pool,
        }
    }

    #[inline(always)]
    fn decode_opcode(program: &[u8], pc: &mut usize) -> Opcode {
        let opcode = Opcode::from(program[*pc]);
        *pc += 1;
        opcode
    }

    #[inline(always)]
    fn next_8_bits(program: &[u8], pc: &mut usize) -> u8 {
        let value = program[*pc];
        *pc += 1;
        value
    }

    #[inline(always)]
    fn next_16_bits(program: &[u8], pc: &mut usize) -> u16 {
        let value = u16::from_be_bytes([program[*pc], program[*pc + 1]]);
        *pc += 2;
        value
    }

    /// Loops as long as instructions can be executed.
    pub fn run(&mut self) {
        let mut is_done = false;
        while !is_done {
            is_done = self.execute_instruction();
        }
    }

    /// Executes one instruction. Meant to allow for more controlled execution of the VM
    pub fn run_once(&mut self) {
        self.execute_instruction();
    }

    fn execute_instruction(&mut self) -> bool {
        let frame_idx = self.frames.len() - 1;
        let mut pc = self.frames[frame_idx].pc;

        if pc >= self.program.len() {
            return true;
        }

        let program = &self.program;

        let opcode = Self::decode_opcode(program, &mut pc);

        match opcode {
            Opcode::LOAD => {
                let register = Self::next_8_bits(program, &mut pc) as usize;
                let index = Self::next_16_bits(program, &mut pc) as usize;
                let number = self.constant_pool[index];
                log::debug!("Loading {number} into register {register}");
                let registers = &mut self.frames[frame_idx].registers;
                registers[register] = number;
            }

            Opcode::LOAD_GLOBAL => {
                let register = Self::next_8_bits(program, &mut pc) as usize;
                let index = Self::next_16_bits(program, &mut pc) as usize;
                let number = self.constant_pool[index];
                log::debug!("Loading {number} into global register {register}");
                self.global_registers[register] = number;
            }

            Opcode::MOV => {
                let src = Self::next_8_bits(program, &mut pc) as usize;
                let dest = Self::next_8_bits(program, &mut pc) as usize;

                let registers = &mut self.frames[frame_idx].registers;
                registers[dest] = registers[src];
            }

            Opcode::HLT => {
                log::debug!("HLT encountered");
                self.frames[frame_idx].pc = pc;
                return true;
            }

            Opcode::ADD => {
                let r1 = Self::next_8_bits(program, &mut pc) as usize;
                let r2 = Self::next_8_bits(program, &mut pc) as usize;
                let dest = Self::next_8_bits(program, &mut pc) as usize;
                let registers = &mut self.frames[frame_idx].registers;
                registers[dest] = registers[r1] + registers[r2];
            }

            Opcode::SUB => {
                let r1 = Self::next_8_bits(program, &mut pc) as usize;
                let r2 = Self::next_8_bits(program, &mut pc) as usize;
                let dest = Self::next_8_bits(program, &mut pc) as usize;
                let registers = &mut self.frames[frame_idx].registers;
                registers[dest] = registers[r1] - registers[r2];
            }

            Opcode::MUL => {
                let r1 = Self::next_8_bits(program, &mut pc) as usize;
                let r2 = Self::next_8_bits(program, &mut pc) as usize;
                let dest = Self::next_8_bits(program, &mut pc) as usize;
                let registers = &mut self.frames[frame_idx].registers;
                registers[dest] = registers[r1] * registers[r2];
            }

            Opcode::DIV => {
                let r1 = Self::next_8_bits(program, &mut pc) as usize;
                let r2 = Self::next_8_bits(program, &mut pc) as usize;
                let dest = Self::next_8_bits(program, &mut pc) as usize;
                let registers = &mut self.frames[frame_idx].registers;
                registers[dest] = registers[r1] / registers[r2];
                self.remainder = (registers[r1] % registers[r2]) as u32;
            }

            Opcode::MOD => {
                let r1 = Self::next_8_bits(program, &mut pc) as usize;
                let r2 = Self::next_8_bits(program, &mut pc) as usize;
                let dest = Self::next_8_bits(program, &mut pc) as usize;
                let registers = &mut self.frames[frame_idx].registers;
                registers[dest] = registers[r1] % registers[r2];
            }

            Opcode::JMP => {
                let reg_idx = Self::next_8_bits(program, &mut pc) as usize;
                let registers = &mut self.frames[frame_idx].registers;
                pc = registers[reg_idx] as usize;
            }

            Opcode::JMPF => {
                let reg_idx = Self::next_8_bits(program, &mut pc) as usize;
                let registers = &mut self.frames[frame_idx].registers;
                pc += registers[reg_idx] as usize;
            }

            Opcode::JMPB => {
                let reg_idx = Self::next_8_bits(program, &mut pc) as usize;
                let registers = &mut self.frames[frame_idx].registers;
                pc -= registers[reg_idx] as usize;
            }

            Opcode::EQ => {
                let r1 = Self::next_8_bits(program, &mut pc) as usize;
                let r2 = Self::next_8_bits(program, &mut pc) as usize;
                let dest = Self::next_8_bits(program, &mut pc) as usize;
                let registers = &mut self.frames[frame_idx].registers;
                let op1 = registers[r1];
                let op2 = registers[r2];

                self.equal_flag = op1 == op2;
                registers[dest] = if self.equal_flag { 1 } else { 0 };
            }

            Opcode::NEQ => {
                let r1 = Self::next_8_bits(program, &mut pc) as usize;
                let r2 = Self::next_8_bits(program, &mut pc) as usize;
                let dest = Self::next_8_bits(program, &mut pc) as usize;
                let registers = &mut self.frames[frame_idx].registers;
                let op1 = registers[r1];
                let op2 = registers[r2];

                self.equal_flag = op1 != op2;
                registers[dest] = if self.equal_flag { 1 } else { 0 };
            }

            Opcode::GT => {
                let r1 = Self::next_8_bits(program, &mut pc) as usize;
                let r2 = Self::next_8_bits(program, &mut pc) as usize;
                let dest = Self::next_8_bits(program, &mut pc) as usize;
                let registers = &mut self.frames[frame_idx].registers;
                let op1 = registers[r1];
                let op2 = registers[r2];

                self.equal_flag = op1 > op2;
                registers[dest] = if self.equal_flag { 1 } else { 0 };
            }

            Opcode::GTQ => {
                let r1 = Self::next_8_bits(program, &mut pc) as usize;
                let r2 = Self::next_8_bits(program, &mut pc) as usize;
                let dest = Self::next_8_bits(program, &mut pc) as usize;
                let registers = &mut self.frames[frame_idx].registers;
                let op1 = registers[r1];
                let op2 = registers[r2];

                self.equal_flag = op1 >= op2;
                registers[dest] = if self.equal_flag { 1 } else { 0 };
            }

            Opcode::LT => {
                let r1 = Self::next_8_bits(program, &mut pc) as usize;
                let r2 = Self::next_8_bits(program, &mut pc) as usize;
                let dest = Self::next_8_bits(program, &mut pc) as usize;
                let registers = &mut self.frames[frame_idx].registers;
                let op1 = registers[r1];
                let op2 = registers[r2];

                self.equal_flag = op1 < op2;
                registers[dest] = if self.equal_flag { 1 } else { 0 };
            }

            Opcode::LTQ => {
                let r1 = Self::next_8_bits(program, &mut pc) as usize;
                let r2 = Self::next_8_bits(program, &mut pc) as usize;
                let dest = Self::next_8_bits(program, &mut pc) as usize;
                let registers = &mut self.frames[frame_idx].registers;
                let op1 = registers[r1];
                let op2 = registers[r2];

                self.equal_flag = op1 <= op2;
                registers[dest] = if self.equal_flag { 1 } else { 0 };
            }

            Opcode::JEQ => {
                let reg_idx = Self::next_8_bits(program, &mut pc) as usize;
                let frame = &mut self.frames[frame_idx];
                let target = frame.registers[reg_idx] as usize;
                if self.equal_flag {
                    pc = target;
                }
            }

            Opcode::JNEQ => {
                let reg_idx = Self::next_8_bits(program, &mut pc) as usize;
                let frame = &mut self.frames[frame_idx];
                let target = frame.registers[reg_idx] as usize;
                if !self.equal_flag {
                    pc = target;
                }
            }

            Opcode::CALL => {
                let reg_idx = Self::next_8_bits(program, &mut pc) as usize;
                let arg_count = Self::next_8_bits(program, &mut pc) as usize;

                let target = self.global_registers[reg_idx] as usize;

                let caller_registers = self.frames.last().unwrap().registers;

                let mut registers = [0i64; 32];

                for i in 0..arg_count {
                    let arg_reg = Self::next_8_bits(program, &mut pc) as usize;

                    registers[i + 1] = caller_registers[arg_reg];
                }

                let return_register = Self::next_8_bits(program, &mut pc) as usize;

                let return_pc = pc;

                self.frames.last_mut().unwrap().pc = return_pc;

                self.frames.push(CallFrame {
                    pc: target,
                    registers,
                    return_pc: Some(return_pc),
                    return_register: Some(return_register),
                });

                return false;
            }

            Opcode::RET => {
                let frame = self.frames.pop().unwrap();

                if let Some(return_pc) = frame.return_pc {
                    let return_register = frame.return_register.unwrap();
                    let return_value = frame.registers[0];

                    let caller_frame = self.frames.last_mut().unwrap();
                    caller_frame.pc = return_pc;
                    caller_frame.registers[return_register] = return_value;

                    return false;
                } else {
                    return true;
                }
            }

            Opcode::IGL => {
                self.frames[frame_idx].pc = pc;
                return true;
            }
        }

        self.frames[frame_idx].pc = pc;

        false
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_create_vm() {
        let test_vm = VM::new(vec![], vec![]);
        assert_eq!(test_vm.frames[0].registers[0], 0)
    }

    #[test]
    fn test_opcode_hlt() {
        let mut test_vm = VM::new(vec![], vec![]);
        let test_bytes = vec![5, 0, 0, 0];
        test_vm.program = test_bytes;
        test_vm.run_once();
        assert_eq!(test_vm.frames[0].pc, 1);
    }

    #[test]
    fn test_opcode_igl() {
        let test_bytes = vec![200, 0, 0, 0];
        let mut test_vm = VM::new(test_bytes.clone(), vec![]);
        test_vm.program = test_bytes;
        test_vm.run();
        assert_eq!(test_vm.frames[0].pc, 1);
    }

    #[test]
    fn test_jmp_opcode() {
        let mut test_vm = VM::new(vec![], vec![]);
        test_vm.frames[0].registers[0] = 1;
        test_vm.program = vec![6, 0, 0, 0];
        test_vm.run_once();
        assert_eq!(test_vm.frames[0].pc, 1);
    }

    #[test]
    fn test_eq_opcode() {
        let mut test_vm = VM::new(vec![], vec![]);
        test_vm.frames[0].registers[0] = 10;
        test_vm.frames[0].registers[1] = 10;
        test_vm.program = vec![9, 0, 1, 0, 9, 0, 1, 0];
        test_vm.run_once();
        assert!(test_vm.equal_flag);
        test_vm.frames[0].registers[1] = 20;
        test_vm.run_once();
        assert!(!test_vm.equal_flag);
    }

    #[test]
    fn test_call_frame_returns_value_to_caller() {
        let mut vm = VM::new(vec![], vec![]);

        // R1 global register contains the function address.
        vm.global_registers[1] = 5;

        vm.program = vec![
            Opcode::CALL as u8,
            1, // target register
            0, // number of arguments
            2, // caller destination register
            Opcode::HLT as u8,
            Opcode::RET as u8,
        ];

        vm.run_once();

        assert_eq!(vm.frames.len(), 2);

        // Simulate the function producing a result.
        vm.frames[1].registers[0] = 42;

        vm.run_once();

        assert_eq!(vm.frames.len(), 1);
        assert_eq!(vm.frames[0].registers[2], 42);
    }

    #[test]
    fn test_call_frame_has_separate_registers() {
        let mut vm = VM::new(vec![], vec![]);

        // R1 global register contains the function address.
        vm.global_registers[1] = 5;

        vm.program = vec![
            Opcode::CALL as u8,
            1, // target register
            0, // number of arguments
            2, // caller destination register
            Opcode::HLT as u8,
            Opcode::RET as u8,
        ];

        vm.run_once();

        assert_eq!(vm.frames.len(), 2);

        // Modify the caller's registers.
        vm.frames[0].registers[0] = 99;

        // Ensure the callee's registers are separate.
        assert_eq!(vm.frames[1].registers[0], 0);
    }

    #[test]
    fn test_nested_call_frames() {
        let mut vm = VM::new(vec![], vec![]);

        // Global R1 contains the address of the first function.
        vm.global_registers[1] = 5;

        vm.program = vec![
            // ----------------
            // Main
            // ----------------

            // 0: CALL R1, R3
            Opcode::CALL as u8,
            1, // target register
            0, // number of arguments
            3, // return destination register
            // 4: HLT
            Opcode::HLT as u8,
            // ----------------
            // First function
            // ----------------

            // 5: CALL R1, R4
            Opcode::CALL as u8,
            1, // target register
            0, // number of arguments
            4, // return destination register
            // 9: RET
            Opcode::RET as u8,
            // ----------------
            // Second function
            // ----------------

            // 10: RET
            Opcode::RET as u8,
        ];

        // First CALL:
        // main -> first function
        vm.run_once();

        assert_eq!(vm.frames.len(), 2);

        // The first function knows where the second function is.
        vm.global_registers[1] = 10;

        // Second CALL:
        // first function -> second function
        vm.run_once();

        assert_eq!(vm.frames.len(), 3);

        // Simulate the second function producing a result.
        // RET currently always returns R0.
        vm.frames[2].registers[0] = 42;

        // Return from second function.
        vm.run_once();

        assert_eq!(vm.frames.len(), 2);

        // The result should have been placed in R4
        // of the first function.
        assert_eq!(vm.frames[1].registers[4], 42);

        // The first function wants to return that result.
        // Our current RET convention reads R0.
        vm.frames[1].registers[0] = vm.frames[1].registers[4];

        // Return from first function.
        vm.run_once();

        assert_eq!(vm.frames.len(), 1);

        // The result should now be in R3 of main.
        assert_eq!(vm.frames[0].registers[3], 42);
    }

    #[test]
    fn test_call_frame_passes_arguments() {
        let mut vm = VM::new(vec![], vec![]);

        // Main:
        // R1 = first argument
        // R2 = second argument
        // R3 = function address
        vm.frames[0].registers[1] = 10;
        vm.frames[0].registers[2] = 20;
        vm.frames[0].registers[3] = 7;

        vm.program = vec![
            // 0:
            // CALL R3, 2, R1, R2, R4
            Opcode::CALL as u8,
            3, // function register
            2, // argument count
            1, // argument 1
            2, // argument 2
            4, // return register
            // 6:
            Opcode::HLT as u8,
            // 7:
            // function body
            Opcode::RET as u8,
        ];

        vm.run_once();

        assert_eq!(vm.frames.len(), 2);

        // Arguments should have been copied into
        // R1 and R2 of the new frame.
        assert_eq!(vm.frames[1].registers[1], 10);
        assert_eq!(vm.frames[1].registers[2], 20);
    }

    #[test]
    fn test_call_frame_passes_arguments_and_returns_value() {
        let mut vm = VM::new(vec![], vec![]);

        // Main:
        // R1 = 10
        // R2 = 20
        // R3 = address of function
        vm.frames[0].registers[1] = 10;
        vm.frames[0].registers[2] = 20;
        vm.global_registers[3] = 7;

        vm.program = vec![
            // 0:
            // CALL R3, 2, R1, R2, R4
            Opcode::CALL as u8,
            3, // function register
            2, // argument count
            1, // argument 1
            2, // argument 2
            4, // return register
            // 6:
            // HLT
            Opcode::HLT as u8,
            // 7:
            // R0 = R1 + R2
            Opcode::ADD as u8,
            1, // R1
            2, // R2
            0, // R0
            // 11:
            // return R0
            Opcode::RET as u8,
        ];

        // Enter the function.
        vm.run_once();

        assert_eq!(vm.frames.len(), 2);

        // Arguments were transferred correctly.
        assert_eq!(vm.frames[1].registers[1], 10);
        assert_eq!(vm.frames[1].registers[2], 20);

        // Execute ADD.
        vm.run_once();

        assert_eq!(vm.frames[1].registers[0], 30);

        // Execute RET.
        vm.run_once();

        assert_eq!(vm.frames.len(), 1);
        assert_eq!(vm.frames[0].registers[4], 30);
    }
}
