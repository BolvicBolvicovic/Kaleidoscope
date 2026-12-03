use std::collections::HashMap;
use inkwell::{builder::Builder, context::Context, module::Module, types::BasicMetadataTypeEnum, values::{BasicMetadataValueEnum, BasicValueEnum, FloatValue, FunctionValue, PointerValue}, FloatPredicate};

use crate::ast_builder::ast::*;

/// Named constants usable as variables in expressions.
fn const_value(name: &str) -> Option<f64> {
    match name {
        "\u{03c0}" | "pi" => Some(std::f64::consts::PI),
        "e" => Some(std::f64::consts::E),
        "\u{03c4}" | "tau" => Some(std::f64::consts::TAU),
        _ => None,
    }
}

pub struct Compiler<'a, 'ctx> {
    pub context: &'ctx Context,
    pub builder: &'a Builder<'ctx>,
    pub module: &'a Module<'ctx>,

    variables: HashMap<String, PointerValue<'ctx>>,
    fn_value_opt: Option<FunctionValue<'ctx>>,
    anon_count: usize,
}

impl <'a, 'ctx> Compiler <'a, 'ctx> {
    pub fn new(context: &'ctx Context, builder: &'a Builder<'ctx>, module: &'a Module<'ctx>) -> Self {
        Compiler {
            context,
            builder,
            module,
            variables: HashMap::new(),
            fn_value_opt: None,
            anon_count: 0,
        }
    }

    /// Compiles one parsed item: `def` functions and top-level expressions are
    /// emitted as LLVM functions, `extern` prototypes are only declared.
    /// Returns the compiled function, or None for bare prototypes.
    pub fn compile_function(&mut self, ast: &ExprAST) -> Result<Option<FunctionValue<'ctx>>, Box<dyn std::error::Error>> {
        match ast {
            ExprAST::FunctionAST(proto, body) => {
                let function = self.compile_prototype(proto)?;
                self.fn_value_opt = Some(function);
                self.variables.clear();

                let entry = self.context.append_basic_block(function, "entry");
                self.builder.position_at_end(entry);

                let arg_names = match proto.as_ref() {
                    ExprAST::PrototypeAST(_, args) => args,
                    _ => return Err("invalid function body".into()),
                };
                for (i, param) in function.get_param_iter().enumerate() {
                    let arg_name = &arg_names[i];
                    let alloca = self.create_entry_block_alloc(arg_name);
                    self.builder.build_store(alloca, param.into_float_value()).unwrap();
                    self.variables.insert(arg_name.clone(), alloca);
                }

                let body_val = self.compile_expr(body)?;
                self.builder.build_return(Some(&body_val)).unwrap();

                Ok(Some(function))
            },
            ExprAST::PrototypeAST(..) => Ok(Some(self.compile_prototype(ast)?)),
            _ => Ok(None),
        }
    }

    #[inline]
    fn get_function(&self, name: &str) -> Option<FunctionValue<'ctx>> {
        self.module.get_function(name)
    }

    #[inline]
    fn fn_value(&self) -> FunctionValue<'ctx> {
        self.fn_value_opt.unwrap()
    }

    fn create_entry_block_alloc(&self, name: &str) -> PointerValue<'ctx> {
        let builder = self.context.create_builder();
        let entry = self.fn_value().get_first_basic_block().unwrap();
        match entry.get_first_instruction() {
            Some(first_instuction) => builder.position_before(&first_instuction),
            None => builder.position_at_end(entry),
        }

        builder.build_alloca(self.context.f64_type(), name).unwrap()
    }

    pub fn build_load(&self, ptr: PointerValue<'ctx>, name: &str) -> BasicValueEnum<'ctx> {
        self.builder.build_load(self.context.f64_type(), ptr, name).unwrap()
    }

    fn compile_expr(&mut self, expr: &ExprAST) -> Result<FloatValue<'ctx>, Box<dyn std::error::Error>> {
        match expr {
            ExprAST::NumberExprAST(num) => Ok(self.context.f64_type().const_float(*num)),
            ExprAST::VariableExprAST(name) => {
                if let Some(value) = const_value(name) {
                    return Ok(self.context.f64_type().const_float(value));
                }
                match self.variables.get(name) {
                    Some(var) => Ok(self.build_load(*var, name.as_str()).into_float_value()),
                    None => Err(format!("could not find a matching variable: {name}").into()),
                }
            },
            ExprAST::BinaryExprAST(op, lhs, rhs) => if *op == '=' {
                let var_name = match lhs.as_ref() {
                    ExprAST::VariableExprAST(name) => name,
                    _ => return Err("Expected variable as left-hand operator of assignment".into())
                };
                let var_val = self.compile_expr(rhs)?;
                let var = self.variables.get(var_name).ok_or("Undefined variable")?;
                self.builder.build_store(*var, var_val).unwrap();
                Ok(var_val)
            } else {
                let l = self.compile_expr(lhs)?;
                let r = self.compile_expr(rhs)?;

                match op {
                    '+' => Ok(self.builder.build_float_add(l, r, "tmpadd").unwrap()),
                    '-' => Ok(self.builder.build_float_sub(l, r, "tmpsub").unwrap()),
                    '*' => Ok(self.builder.build_float_mul(l, r, "tmpmul").unwrap()),
                    '/' => Ok(self.builder.build_float_div(l, r, "tmpdiv").unwrap()),
                    '<' => Ok({
                        let cmp = self.builder.build_float_compare(FloatPredicate::ULT, l, r, "tmpcmp").unwrap();
                        self.builder.build_unsigned_int_to_float(cmp, self.context.f64_type(), "tmpbool").unwrap()
                    }),
                    _ => Err("undefined binary operator".into())

                }
            },
            ExprAST::CallExprAST(callee, args) => match self.get_function(callee.as_str()) {
                Some(func) => {
                    let mut compiled_args = Vec::with_capacity(args.len());
                    for arg in args {
                        compiled_args.push(self.compile_expr(arg)?);
                    }
                    let argsv: Vec<BasicMetadataValueEnum> = compiled_args.iter().by_ref().map(|&val| val.into()).collect();
                    match self.builder.build_call(func, argsv.as_slice(), "tmp").unwrap().try_as_basic_value().basic() {
                        Some(value) => Ok(value.into_float_value()),
                        None => Err("invalid call produced".into()),
                    }
                },
                None => Err("unknown function".into()),
            },
            _ => Err("invalid function declaration".into())
        }
    }

    fn compile_prototype(&mut self, proto: &ExprAST) -> Result<FunctionValue<'ctx>, Box<dyn std::error::Error>> {
        if let ExprAST::PrototypeAST(name, args) = proto {
            // Top-level expressions arrive with an empty prototype name; give
            // each one a unique name so it can be looked up in the JIT.
            let fn_name = if name.is_empty() {
                self.anon_count += 1;
                format!("__anon_expr_{}", self.anon_count)
            } else {
                name.clone()
            };
            let ret_type = self.context.f64_type();
            let args_types = std::iter::repeat(ret_type)
                .take(args.len())
                .map(|f| f.into())
                .collect::<Vec<BasicMetadataTypeEnum>>();
            let fn_type = self.context.f64_type().fn_type(&args_types, false);
            let fn_val = self.module.add_function(&fn_name, fn_type, None);
            for (i, arg) in fn_val.get_param_iter().enumerate() {
                arg.into_float_value().set_name(args[i].as_str());
            }

            Ok(fn_val)
        } else {
            Err("invalid compile_prototype call".into())
        }
    }
}
