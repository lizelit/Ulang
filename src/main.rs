use core::panic;
use pest::Parser;
use pest::iterators::Pair;
use pest_derive::Parser;
use std::collections::HashMap;
use std::fs;

#[derive(Debug, Clone)]
enum Value {
    Number(f64),
    String(String),
    Bool(bool),
}

impl Value {
    fn as_number(&self) -> f64 {
        match self {
            Value::Number(n) => *n,
            Value::String(s) => {
                panic!("Type error: Expected a number, but got a string: \"{}\"", s);
            }
            Value::Bool(b) => {
                panic!("Type error: Expected a numberm but got a bool:\"{}\"", b);
            }
        }
    }
    fn as_string(&self) -> String {
        match self {
            Value::Number(n) => n.to_string(),
            Value::String(s) => s.clone(),
            Value::Bool(b) => b.to_string(),
        }
    }
    fn as_bool(&self) -> bool {
        match self {
            Value::Bool(b) => *b,
            Value::Number(_n) => panic!("Type error: Cannot use number as boolean in condition"),
            Value::String(_s) => panic!("Type error: Cannot use string as boolean in condition"),
        }
    }
}

#[derive(Parser)]
#[grammar = "grammar.pest"]
pub struct CalculatorParser;

fn eval_expression(pair: Pair<Rule>, env: &mut HashMap<String, Value>) -> Value {
    match pair.as_rule() {
        Rule::expression => eval_expression(pair.into_inner().next().unwrap(), env),
        Rule::comparison => {
            let mut inner_pairs = pair.into_inner();
            let mut left_value = eval_expression(inner_pairs.next().unwrap(), env);

            while let Some(op) = inner_pairs.next() {
                let right_value = eval_expression(inner_pairs.next().unwrap(), env);
                let left_num = left_value.as_number();
                let right_num = right_value.as_number();

                left_value = Value::Bool(match op.as_rule() {
                    Rule::EQ => left_num == right_num,
                    Rule::NEQ => left_num != right_num,
                    Rule::LT => left_num < right_num,
                    Rule::GT => left_num > right_num,
                    Rule::LE => left_num <= right_num,
                    Rule::GE => left_num >= right_num,
                    _ => unreachable!(),
                });
            }
            left_value
        }
        Rule::additive => {
            let mut inner_pairs = pair.into_inner();
            let mut current_value = eval_expression(inner_pairs.next().unwrap(), env);

            while let Some(op) = inner_pairs.next() {
                let next_value = eval_expression(inner_pairs.next().unwrap(), env);

                match op.as_rule() {
                    Rule::PLUS => {
                        current_value = match (current_value, next_value) {
                            (Value::Number(l), Value::Number(r)) => Value::Number(l + r),
                            (Value::String(l), Value::String(r)) => {
                                Value::String(format!("{l},{r}"))
                            }
                            (l, r) => panic!("Type error: Cannot add {:?} and {:?}", l, r),
                        };
                    }
                    Rule::MINUS => {
                        current_value =
                            Value::Number(current_value.as_number() - next_value.as_number());
                    }
                    _ => unreachable!(),
                }
            }
            current_value
        }
        Rule::term => {
            let mut inner_pairs = pair.into_inner();
            let mut current_value = eval_expression(inner_pairs.next().unwrap(), env);

            while let Some(op) = inner_pairs.next() {
                let next_value = eval_expression(inner_pairs.next().unwrap(), env);

                match op.as_rule() {
                    Rule::TIMES => {
                        current_value =
                            Value::Number(current_value.as_number() * next_value.as_number());
                    }
                    Rule::DIVIDE => {
                        let r = next_value.as_number();
                        if r == 0.0 {
                            panic!("Division by zero!");
                        }
                        current_value = Value::Number(current_value.as_number() / r);
                    }
                    _ => unreachable!(),
                }
            }
            current_value
        }
        Rule::factor => {
            let inner = pair.into_inner().next().unwrap();
            match inner.as_rule() {
                Rule::number => Value::Number(inner.as_str().parse::<f64>().unwrap()),
                Rule::expression => eval_expression(inner, env),
                Rule::identifier => {
                    let var_name = inner.as_str();
                    env.get(var_name)
                        .expect("Undefined variable: {var_name}")
                        .clone()
                }
                Rule::string_literal => {
                    let s = inner.as_str();
                    let trimmed_s = &s[1..s.len() - 1];
                    Value::String(trimmed_s.to_string())
                }
                _ => unreachable!(
                    "eval_expression factor received unexpected inner rule: {:?}",
                    inner.as_rule()
                ),
            }
        }
        _ => unreachable!(
            "eval_expression received unexpected top-level rule: {:?}",
            pair.as_rule()
        ),
    }
}

fn execute_statement(pair: Pair<Rule>, env: &mut HashMap<String, Value>) {
    match pair.as_rule() {
        Rule::expression_statement => {
            let expression_pair = pair.into_inner().next().unwrap();
            let result = eval_expression(expression_pair, env);
            match result {
                Value::Number(n) => println!("  Statement result: {n}"),
                Value::String(s) => println!("  Statement result: \"{s}\""),
                Value::Bool(b) => println!("  Statement result: {b}"),
            }
        }
        Rule::assignment_statement => {
            let mut assignment_parts = pair.into_inner();
            let var_name_pair = assignment_parts.next().unwrap();
            let _assign_op_pair = assignment_parts.next().unwrap();
            let expr_pair = assignment_parts.next().unwrap();

            let var_name = var_name_pair.as_str().to_string();
            let value = eval_expression(expr_pair, env);

            env.insert(var_name.clone(), value.clone());
            match value {
                Value::Number(n) => println!("  Assigned {var_name} = {n}"),
                Value::String(s) => println!("  Assigned {var_name} = \"{s}\""),
                Value::Bool(b) => println!("  Assigned {var_name} = {b}"),
            }
        }
        Rule::print_statement => {
            let mut inner_parts = pair.into_inner();
            let _print_keyword = inner_parts.next().unwrap();
            let expression_to_puts_pair = inner_parts.next().unwrap();
            let value_to_puts = eval_expression(expression_to_puts_pair, env);
            match value_to_puts {
                Value::Number(n) => println!("  PUTS: {n}"),
                Value::String(s) => println!("  PUTS: \"{s}\""),
                Value::Bool(b) => println!("  PUTS: {b}"),
            }
        }
        Rule::block_statement => {
            for inner_statement_pair in pair.into_inner() {
                execute_statement(inner_statement_pair, env);
            }
        }
        Rule::if_statement => {
            let mut inner_rules = pair.into_inner().peekable();

            inner_rules.next();

            let condition_expr_pair = inner_rules.next().unwrap();

            let if_block_pair = inner_rules.next().unwrap();

            let condition_value = eval_expression(condition_expr_pair, env);
            let condition_result = condition_value.as_bool();

            if condition_result {
                execute_statement(if_block_pair, env);
            } else if let Some(peeked_pair) = inner_rules.peek() {
                if peeked_pair.as_rule() == Rule::ELSE_KEYWORD {
                    inner_rules.next();

                    if let Some(else_block_pair) = inner_rules.next() {
                        if else_block_pair.as_rule() == Rule::block_statement {
                            execute_statement(else_block_pair, env);
                        } else {
                            panic!(
                                "Syntax error: 'else' keyword must be followed by a block statement. Found: {:?}",
                                else_block_pair.as_rule()
                            );
                        }
                    } else {
                        panic!("Syntax error: 'else' keyword without a block statement.");
                    }
                }
            }
        }
        Rule::while_statement => {
            let mut inner_rules = pair.into_inner().peekable();

            inner_rules.next();

            let condition_expr_pair_clone = inner_rules.next().unwrap().clone();

            let while_block_pair_clone = inner_rules.next().unwrap().clone();

            loop {
                let condition_value = eval_expression(condition_expr_pair_clone.clone(), env);
                let condition_result = condition_value.as_bool();
                if condition_result {
                    execute_statement(while_block_pair_clone.clone(), env);
                } else {
                    break;
                }
            }
        }
        Rule::statement => {
            let actual_rule_inside_statement = pair.into_inner().next().unwrap();
            execute_statement(actual_rule_inside_statement, env);
        }
        _ => unreachable!(
            "execute_statement received unexpected rule: {:?}",
            pair.as_rule()
        ),
    }
}

fn main() {
    let program_code_raw = fs::read_to_string("program.txt").expect("Failed to read program.txt");
    let program_code = program_code_raw;

    println!("Executing program from file:");

    let mut pairs =
        CalculatorParser::parse(Rule::program, &program_code).expect("Failed to parse program");

    let program_pair = pairs.next().unwrap();
    let inner_rules = program_pair.into_inner();

    let mut env: HashMap<String, Value> = HashMap::new();

    for top_level_pair in inner_rules {
        match top_level_pair.as_rule() {
            Rule::statement => {
                execute_statement(top_level_pair, &mut env);
            }
            Rule::EOI => {
                println!("End of program.");
            }
            _ => {
                println!(
                    "Unexpected top-level rule in program: {:?}",
                    top_level_pair.as_rule()
                );
            }
        }
    }
}
