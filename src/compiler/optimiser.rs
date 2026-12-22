use std::{collections::HashSet, rc::Rc};

use nohash_hasher::IntMap;

use crate::compiler::identifier_map::{AND_ID, FALSE_ID, NOT_ID, OR_ID, TRUE_ID, XOR_ID};

use super::type_system::{resolve_dispatch_arm, TypeInfo};

use super::{
    identifier_map::{
        IdentifierId, IdentifierIdMap, EXP_ID, FADD_ID, FDIV_ID, FMUL_ID, FSUB_ID, IADD_ID,
        IDIV_ID, IMUL_ID, ISUB_ID, LOG_ID, FPOW_ID,
    },
    internal_repr::{
        Destructuring, DestructuringComponent, Expression, FunctionArgument, FunctionCall,
        FunctionDefinition, Pattern, Program,
    },
};

pub fn desugar_function(
    program: &Program,
    definition: &Rc<FunctionDefinition>,
) -> Rc<FunctionDefinition> {
    Rc::new(FunctionDefinition {
        id: definition.id,
        arguments: definition.arguments.clone(),
        bodies: definition
            .bodies
            .iter()
            .map(|(pattern, expr)| (pattern.clone(), desugar_expression(program, expr)))
            .collect(),
    })
}

pub fn desugar_expression(program: &Program, expr: &Rc<Expression>) -> Rc<Expression> {
    desugar_infixes(program, expr)
}

pub fn optimise_function(
    program: &mut Program,
    type_info: &TypeInfo,
    definition: &Rc<FunctionDefinition>,
) -> Rc<FunctionDefinition> {
    Rc::new(FunctionDefinition {
        id: definition.id,
        arguments: definition.arguments.clone(),
        bodies: definition
            .bodies
            .iter()
            .map(|(pattern, expr)| {
                (
                    pattern.clone(),
                    optimise_expression(
                        program,
                        type_info,
                        &definition.id,
                        &HashSet::from([definition.id]),
                        &IntMap::default(),
                        &[],
                        expr,
                    ),
                )
            })
            .collect(),
    })
}

pub fn optimise_expression(
    program: &mut Program,
    type_info: &TypeInfo,
    current_function_id: &IdentifierId,
    caller_ids: &HashSet<IdentifierId>,
    caller_bindings: &IntMap<IdentifierId, Rc<Expression>>,
    local_bindings: &[(IdentifierId, Rc<Expression>)],
    expr: &Rc<Expression>,
) -> Rc<Expression> {
    let expr = expression_inline_optimiser(
        program,
        type_info,
        current_function_id,
        caller_ids,
        caller_bindings,
        local_bindings,
        expr,
    );
    let expr = expression_const_expr_optimiser(&expr);
    expr
}

/*
 * Replaces infix operator calls with the function they were declared to map to.
 * Infix expressions are parsed as function calls keyed by the operator id.
 * This pass is total (it visits every node), so it runs before inlining,
 * which may skip subtrees and would leave operator ids unresolved.
 */
pub fn desugar_infixes(program: &Program, expr: &Rc<Expression>) -> Rc<Expression> {
    match expr.as_ref() {
        Expression::FunctionCall(function_call) => {
            // Only calls parsed from an infix expression may be resolved
            // through the infix table; a direct call to an infix name is an
            // ordinary (undefined) function call and is left untouched.
            // An unresolved tagged call keeps its tag so a later pass with
            // a fuller program view (or the type checker, which reports it
            // as a missing infix) can still tell where it came from.
            let (id, is_infix) = match (
                function_call.is_infix,
                program.infixes.get(&function_call.id),
            ) {
                (true, Some(infix)) => (infix.function_name, false),
                _ => (function_call.id, function_call.is_infix),
            };
            let arguments = function_call
                .arguments
                .iter()
                .map(|arg| desugar_infixes(program, arg))
                .collect();
            Rc::new(Expression::FunctionCall(FunctionCall { id, arguments, is_infix }))
        }
        Expression::TypeConstructor(type_id, variant_id, expressions) => Rc::new(
            Expression::TypeConstructor(
                *type_id,
                *variant_id,
                expressions
                    .iter()
                    .map(|expr| desugar_infixes(program, expr))
                    .collect(),
            ),
        ),
        Expression::WithBlock(items, expression) => Rc::new(Expression::WithBlock(
            items
                .iter()
                .map(|(binding_id, expr)| (*binding_id, desugar_infixes(program, expr)))
                .collect(),
            desugar_infixes(program, expression),
        )),
        Expression::Cast(expression, t) => Rc::new(Expression::Cast(
            desugar_infixes(program, expression),
            Rc::clone(t),
        )),
        Expression::If(condition, true_branch, false_branch) => Rc::new(Expression::If(
            desugar_infixes(program, condition),
            desugar_infixes(program, true_branch),
            desugar_infixes(program, false_branch),
        )),
        Expression::LambdaExpression(function_definition) => Rc::new(Expression::LambdaExpression(
            Rc::new(FunctionDefinition {
                id: function_definition.id,
                arguments: function_definition.arguments.clone(),
                bodies: function_definition
                    .bodies
                    .iter()
                    .map(|(pattern, expr)| (pattern.clone(), desugar_infixes(program, expr)))
                    .collect(),
            }),
        )),
        Expression::Identifier(_) | Expression::Integer(_) | Expression::Float(_) | Expression::String(_) => {
            Rc::clone(expr)
        }
    }
}

fn substitute_bindings(
    bindings: &IntMap<IdentifierId, Rc<Expression>>,
    expr: &Rc<Expression>,
) -> Rc<Expression> {
    match expr.as_ref() {
        Expression::TypeConstructor(type_id, variant_id, expressions) => {
            Rc::new(Expression::TypeConstructor(
                *type_id,
                *variant_id,
                expressions
                    .iter()
                    .map(|expr| substitute_bindings(bindings, expr))
                    .collect(),
            ))
        }
        Expression::FunctionCall(function_call) => {
            Rc::new(Expression::FunctionCall(FunctionCall {
                id: function_call.id,
                arguments: function_call
                    .arguments
                    .iter()
                    .map(|expr| substitute_bindings(bindings, expr))
                    .collect(),
                is_infix: function_call.is_infix,
            }))
        }
        Expression::Identifier(id) => bindings
            .get(id)
            .map_or_else(|| Rc::clone(expr), |expr| Rc::clone(expr)),
        Expression::WithBlock(items, expression) => Rc::new(Expression::WithBlock(
            items
                .iter()
                .map(|(binding_id, expr)| (*binding_id, substitute_bindings(bindings, expr)))
                .collect(),
            substitute_bindings(bindings, expression),
        )),
        Expression::Cast(expression, t) => Rc::new(Expression::Cast(
            substitute_bindings(bindings, expression),
            Rc::clone(t),
        )),
        Expression::If(condition, true_branch, false_branch) => Rc::new(Expression::If(
            substitute_bindings(bindings, condition),
            substitute_bindings(bindings, true_branch),
            substitute_bindings(bindings, false_branch),
        )),
        //todo: might need to replace expressions?
        Expression::LambdaExpression(function_definition) => Rc::clone(expr),
        _ => Rc::clone(expr),
    }
}

fn rename_identifiers(
    renames: &IntMap<IdentifierId, IdentifierId>,
    expr: &Rc<Expression>,
) -> Rc<Expression> {
    match expr.as_ref() {
        Expression::TypeConstructor(type_id, variant_id, expressions) => Rc::new(
            Expression::TypeConstructor(
                *type_id,
                *variant_id,
                expressions
                    .iter()
                    .map(|expr| rename_identifiers(renames, expr))
                    .collect(),
            ),
        ),
        Expression::FunctionCall(function_call) => Rc::new(Expression::FunctionCall(FunctionCall {
            id: function_call.id,
            arguments: function_call
                .arguments
                .iter()
                .map(|expr| rename_identifiers(renames, expr))
                .collect(),
            is_infix: function_call.is_infix,
        })),
        Expression::Identifier(id) => renames
            .get(id)
            .map_or_else(|| Rc::clone(expr), |new_id| Rc::new(Expression::Identifier(*new_id))),
        Expression::Integer(_) | Expression::Float(_) | Expression::String(_) => Rc::clone(expr),
        Expression::WithBlock(items, expression) => Rc::new(Expression::WithBlock(
            items
                .iter()
                .map(|(binding_id, expr)| (*binding_id, rename_identifiers(renames, expr)))
                .collect(),
            rename_identifiers(renames, expression),
        )),
        Expression::Cast(expression, t) => Rc::new(Expression::Cast(
            rename_identifiers(renames, expression),
            Rc::clone(t),
        )),
        Expression::If(condition, true_branch, false_branch) => Rc::new(Expression::If(
            rename_identifiers(renames, condition),
            rename_identifiers(renames, true_branch),
            rename_identifiers(renames, false_branch),
        )),
        Expression::LambdaExpression(function_definition) => Rc::new(Expression::LambdaExpression(
            Rc::new(rename_function_definition(renames, function_definition)),
        )),
    }
}

fn rename_function_definition(
    renames: &IntMap<IdentifierId, IdentifierId>,
    definition: &Rc<FunctionDefinition>,
) -> FunctionDefinition {
    FunctionDefinition {
        id: definition.id,
        arguments: definition
            .arguments
            .iter()
            .map(|argument| FunctionArgument {
                identifier: renames
                    .get(&argument.identifier)
                    .copied()
                    .unwrap_or(argument.identifier),
                typing: Rc::clone(&argument.typing),
            })
            .collect(),
        bodies: definition
            .bodies
            .iter()
            .map(|(pattern, expr)| (
                rename_pattern(renames, pattern),
                rename_identifiers(renames, expr),
            ))
            .collect(),
    }
}

fn rename_pattern(
    renames: &IntMap<IdentifierId, IdentifierId>,
    pattern: &Pattern,
) -> Pattern {
    Pattern {
        components: pattern
            .components
            .iter()
            .map(|component| rename_destructuring_component(renames, component))
            .collect(),
    }
}

fn rename_destructuring_component(
    renames: &IntMap<IdentifierId, IdentifierId>,
    component: &DestructuringComponent,
) -> DestructuringComponent {
    match component {
        DestructuringComponent::Identifier(id) => {
            DestructuringComponent::Identifier(renames.get(id).copied().unwrap_or(*id))
        }
        DestructuringComponent::Destructuring(destructuring) => {
            DestructuringComponent::Destructuring(Destructuring(
                destructuring.0,
                destructuring
                    .1
                    .iter()
                    .map(|component| rename_destructuring_component(renames, component))
                    .collect(),
            ))
        }
        other => other.clone(),
    }
}

/*
 * Substitutes function calls with the contained expression
 */
fn expression_inline_optimiser(
    program: &mut Program,
    type_info: &TypeInfo,
    current_function_id: &IdentifierId,
    caller_ids: &HashSet<IdentifierId>,
    caller_bindings: &IntMap<IdentifierId, Rc<Expression>>,
    local_bindings: &[(IdentifierId, Rc<Expression>)],
    expr: &Rc<Expression>,
) -> Rc<Expression> {
    match expr.as_ref() {
        Expression::FunctionCall(function_call) => {
            // Skip recursive calls
            if caller_ids.contains(&function_call.id) {
                return Rc::clone(expr);
            }

            // For builtins only optimise the call arguments
            if IdentifierIdMap::new()
                .get_identifier(&function_call.id)
                .is_some()
            {
                return Rc::new(Expression::FunctionCall(FunctionCall {
                    id: function_call.id,
                    is_infix: function_call.is_infix,
                    arguments: function_call
                        .arguments
                        .iter()
                        .map(|argument| {
                            optimise_expression(
                                program,
                                type_info,
                                current_function_id,
                                caller_ids,
                                caller_bindings,
                                local_bindings,
                                argument,
                            )
                        })
                        .collect(),
                }));
            }

            if let Some(dispatch) = program.dispatches.get(&function_call.id) {
                let dispatch = Rc::clone(dispatch);
                let arm_index = resolve_dispatch_arm(
                    program,
                    type_info,
                    current_function_id,
                    caller_bindings,
                    local_bindings,
                    &dispatch,
                    &function_call.arguments,
                );
                if let Some(arm_index) = arm_index {
                    let (_, body) = &dispatch.bodies[arm_index];
                    let callee_params: Vec<IdentifierId> =
                        dispatch.arguments.iter().copied().collect();

                    let mut renames = IntMap::<IdentifierId, IdentifierId>::default();
                    let mut bindings = caller_bindings.clone();
                    for (i, argument) in function_call.arguments.iter().enumerate() {
                        let fresh_id = program
                            .identifier_id_map
                            .get_id(&Rc::new(format!(
                                "__inlined_{}_{}",
                                function_call.id, i
                            )));
                        renames.insert(callee_params[i], fresh_id);
                        bindings.insert(
                            fresh_id,
                            optimise_expression(
                                program,
                                type_info,
                                current_function_id,
                                &caller_ids,
                                caller_bindings,
                                local_bindings,
                                argument,
                            ),
                        );
                    }

                    let mut dispatch_ids = caller_ids.clone();
                    dispatch_ids.insert(function_call.id);
                    let optimised = expression_inline_optimiser(
                        program,
                        type_info,
                        current_function_id,
                        &dispatch_ids,
                        &bindings,
                        local_bindings,
                        &rename_identifiers(&renames, body),
                    );

                    return substitute_bindings(&bindings, &optimised);
                } else {
                    return Rc::clone(expr);
                }
            }

            let function_definition = program.functions.get(&function_call.id);
            if function_definition.is_none() {
                return Rc::clone(expr);
            }
            let function_definition = function_definition.unwrap();

            // Skip pattern matched functions from inlining into caller functions
            if function_definition.bodies.len() != 1
                || !function_definition.bodies[0].0.components.is_empty()
            {
                return Rc::clone(expr);
            }

            let callee_params: Vec<IdentifierId> = function_definition
                .arguments
                .iter()
                .map(|argument| argument.identifier)
                .collect();
            let callee_body = Rc::clone(&function_definition.bodies[0].1);

            let mut caller_ids = caller_ids.clone();
            if function_call.arguments.is_empty() {
                // Arity check
                if !callee_params.is_empty() {
                    return Rc::clone(expr);
                }
                caller_ids.insert(function_call.id);
                let optimised = expression_inline_optimiser(
                    program,
                    type_info,
                    current_function_id,
                    &caller_ids,
                    caller_bindings,
                    local_bindings,
                    &callee_body,
                );

                substitute_bindings(&caller_bindings, &optimised)
            } else {
                if function_call.arguments.len() != callee_params.len() {
                    return Rc::clone(expr);
                }

                let mut renames = IntMap::<IdentifierId, IdentifierId>::default();
                let mut bindings = caller_bindings.clone();
                for (i, argument) in function_call.arguments.iter().enumerate() {
                    let fresh_id = program
                        .identifier_id_map
                        .get_id(&Rc::new(format!(
                            "__inlined_{}_{}",
                            function_call.id, i
                        )));
                    renames.insert(callee_params[i], fresh_id);
                    bindings.insert(
                        fresh_id,
                        optimise_expression(
                            program,
                            type_info,
                            current_function_id,
                            &caller_ids,
                            caller_bindings,
                            local_bindings,
                            argument,
                        ),
                    );
                }

                caller_ids.insert(function_call.id);
                let optimised = expression_inline_optimiser(
                    program,
                    type_info,
                    current_function_id,
                    &caller_ids,
                    &bindings,
                    local_bindings,
                    &rename_identifiers(&renames, &callee_body),
                );

                substitute_bindings(&bindings, &optimised)
            }
        }
        Expression::WithBlock(items, expression) => {
            let mut local = local_bindings.to_vec();
            let mut optimised_items = Vec::with_capacity(items.len());
            for (id, expr) in items {
                let optimised_expr = optimise_expression(
                    program,
                    type_info,
                    current_function_id,
                    caller_ids,
                    caller_bindings,
                    &local,
                    expr,
                );
                local.push((*id, optimised_expr.clone()));
                optimised_items.push((*id, optimised_expr));
            }
            let optimised = optimise_expression(
                program,
                type_info,
                current_function_id,
                caller_ids,
                caller_bindings,
                &local,
                expression,
            );
            Rc::new(Expression::WithBlock(optimised_items, optimised))
        }
        Expression::Integer(_) | Expression::Float(_) | Expression::String(_) => Rc::clone(expr),
        Expression::Identifier(id) => {
            if let Some(binding) = caller_bindings.get(id) {
                Rc::clone(binding)
            } else {
                Rc::clone(expr)
            }
        }
        Expression::TypeConstructor(type_id, variant_id, expressions) => {
            Rc::new(Expression::TypeConstructor(
                *type_id,
                *variant_id,
                expressions
                    .iter()
                    .map(|expr| {
                        optimise_expression(
                            program,
                            type_info,
                            current_function_id,
                            caller_ids,
                            caller_bindings,
                            local_bindings,
                            expr,
                        )
                    })
                    .collect(),
            ))
        }
        Expression::Cast(expression, t) => Rc::new(Expression::Cast(
            optimise_expression(
                program,
                type_info,
                current_function_id,
                caller_ids,
                caller_bindings,
                local_bindings,
                expression,
            ),
            Rc::clone(t),
        )),
        Expression::If(expression, expression1, expression2) => Rc::new(Expression::If(
            optimise_expression(
                program,
                type_info,
                current_function_id,
                caller_ids,
                caller_bindings,
                local_bindings,
                expression,
            ),
            optimise_expression(
                program,
                type_info,
                current_function_id,
                caller_ids,
                caller_bindings,
                local_bindings,
                expression1,
            ),
            optimise_expression(
                program,
                type_info,
                current_function_id,
                caller_ids,
                caller_bindings,
                local_bindings,
                expression2,
            ),
        )),
        Expression::LambdaExpression(function_definition) => Rc::new(Expression::LambdaExpression(
            optimise_function(program, type_info, function_definition),
        )),
    }
}

// Computes compile time constant expressions and substitutes its value directly
fn expression_const_expr_optimiser(expr: &Rc<Expression>) -> Rc<Expression> {
    match expr.as_ref() {
        Expression::FunctionCall(function_call) => {
            let args = function_call
                .arguments
                .iter()
                .map(|expr| expression_const_expr_optimiser(expr))
                .collect::<Vec<Rc<Expression>>>();
            let result = match function_call.id {
                EXP_ID => float_expr(expr, &[&args[0]], |args| args[0].exp()),
                LOG_ID => float_expr(expr, &[&args[0]], |args| args[0].ln()),
                FPOW_ID => float_expr(expr, &[&args[0], &args[1]], |args| args[0].powf(args[1])),
                IADD_ID => int_expr(expr, &[&args[0], &args[1]], |args| args[0] + args[1]),
                IMUL_ID => int_expr(expr, &[&args[0], &args[1]], |args| args[0] * args[1]),
                ISUB_ID => int_expr(expr, &[&args[0], &args[1]], |args| args[0] - args[1]),
                IDIV_ID => int_expr(expr, &[&args[0], &args[1]], |args| args[0] / args[1]),
                FADD_ID => float_expr(expr, &[&args[0], &args[1]], |args| args[0] + args[1]),
                FMUL_ID => float_expr(expr, &[&args[0], &args[1]], |args| args[0] * args[1]),
                FSUB_ID => float_expr(expr, &[&args[0], &args[1]], |args| args[0] - args[1]),
                FDIV_ID => float_expr(expr, &[&args[0], &args[1]], |args| args[0] / args[1]),
                AND_ID => boolean_expr(expr, &[&args[0], &args[1]], |args| args[0] && args[1]),
                OR_ID => boolean_expr(expr, &[&args[0], &args[1]], |args| args[0] || args[1]),
                NOT_ID => boolean_expr(expr, &[&args[0]], |args| !args[0]),
                XOR_ID => boolean_expr(expr, &[&args[0], &args[1]], |args| args[0] ^ args[1]),
                _ => Rc::clone(expr),
            };
            return result;
        }
        _ => Rc::clone(expr),
    }
}

fn float_expr<F>(default: &Rc<Expression>, expressions: &[&Rc<Expression>], f: F) -> Rc<Expression>
where
    F: FnOnce(&[f32]) -> f32,
{
    for expr in expressions {
        match expr.as_ref() {
            Expression::Float(_) => {}
            _ => return Rc::clone(default),
        }
    }

    let args = expressions
        .iter()
        .map(|expr| expr.as_float())
        .collect::<Vec<f32>>();
    Rc::new(Expression::Float(f(&args)))
}

fn int_expr<F>(default: &Rc<Expression>, expressions: &[&Rc<Expression>], f: F) -> Rc<Expression>
where
    F: FnOnce(&[i64]) -> i64,
{
    for expr in expressions {
        match expr.as_ref() {
            Expression::Integer(_) => {}
            _ => return Rc::clone(default),
        }
    }

    let args = expressions
        .iter()
        .map(|expr| expr.as_int())
        .collect::<Vec<i64>>();
    Rc::new(Expression::Integer(f(&args)))
}

fn boolean_expr<F>(
    default: &Rc<Expression>,
    expressions: &[&Rc<Expression>],
    f: F,
) -> Rc<Expression>
where
    F: FnOnce(&[bool]) -> bool,
{
    for expr in expressions {
        match expr.as_ref() {
            Expression::Identifier(id) if *id == TRUE_ID || *id == FALSE_ID => {}
            _ => return Rc::clone(default),
        }
    }

    let args = expressions
        .iter()
        .map(|expr| expr.as_bool())
        .collect::<Vec<bool>>();
    let return_value = f(&args);
    Rc::new(Expression::Identifier(if return_value {
        TRUE_ID
    } else {
        FALSE_ID
    }))
}

#[cfg(test)]
mod tests {
    use std::{collections::HashSet, rc::Rc};

    use nohash_hasher::IntMap;

    use crate::{
        compiler::{
            grammar,
            identifier_map::{
                IdentifierId, IdentifierIdMap, FLOAT_ID, FMUL_ID, IADD_ID, INT_ID,
            },
            internal_repr::{
                to_repr, DispatchDefinition, DestructuringComponent, Expression,
                FunctionArgument, FunctionCall, FunctionDefinition, Pattern, Program, Type,
            },
            lexer::Lexer,
            optimiser::{
                expression_const_expr_optimiser, expression_inline_optimiser, optimise_expression,
            },
            type_system::TypeInfo,
        },
        parser::combinators::ParserCombinator,
        utils::InsertionOrderHashMap,
    };

    #[test]
    pub fn test_const_expr_optimise_iadd() {
        assert_eq!(
            expression_const_expr_optimiser(&Rc::new(Expression::FunctionCall(FunctionCall {
                is_infix: false,
                id: IADD_ID,
                arguments: vec![
                    Rc::new(Expression::Integer(12)),
                    Rc::new(Expression::Integer(11)),
                ],
            }))),
            Rc::new(Expression::Integer(23)),
        );
    }

    #[test]
    pub fn test_const_expr_optimise_fmul() {
        assert_eq!(
            expression_const_expr_optimiser(&Rc::new(Expression::FunctionCall(FunctionCall {
                is_infix: false,
                id: FMUL_ID,
                arguments: vec![
                    Rc::new(Expression::Float(12.0)),
                    Rc::new(Expression::Float(11.0)),
                ],
            }))),
            Rc::new(Expression::Float(132.0)),
        );
    }

    // func -> iadd(12 11)
    // func() becomes iadd(12 11)
    #[test]
    pub fn test_inline_optimiser_no_recursion_no_arguments() {
        let function_id = 987;
        let mut program = Program {
            functions: InsertionOrderHashMap::from([(
                function_id,
                Rc::new(FunctionDefinition {
                    id: function_id,
                    arguments: vec![],
                    bodies: vec![(
                        Pattern::empty(),
                        Rc::new(Expression::FunctionCall(FunctionCall {
                            is_infix: false,
                            id: IADD_ID,
                            arguments: vec![
                                Rc::new(Expression::Integer(12)),
                                Rc::new(Expression::Integer(11)),
                            ],
                        })),
                    )],
                }),
            )]),
            dispatches: InsertionOrderHashMap::new(),
            infixes: InsertionOrderHashMap::new(),
            types: IntMap::default(),
            identifier_id_map: IdentifierIdMap::new(),
        };

        assert_eq!(
            expression_inline_optimiser(
                &mut program,
                &TypeInfo::new(),
                &999,
                &HashSet::from([123]),
                &IntMap::default(),
                &[],
                &Rc::new(Expression::FunctionCall(FunctionCall {
                    is_infix: false,
                    id: function_id,
                    arguments: vec![],
                }))
            ),
            Rc::new(Expression::FunctionCall(FunctionCall {
                is_infix: false,
                id: IADD_ID,
                arguments: vec![
                    Rc::new(Expression::Integer(12)),
                    Rc::new(Expression::Integer(11)),
                ],
            })),
        );
    }

    // func(x) -> iadd(x 11)
    // func(3) becomes iadd(3 11)
    #[test]
    pub fn test_inline_optimiser_no_recursion_one_arg() {
        let function_id = 987;
        let x_id = function_id + 1;
        let mut program = Program {
            functions: InsertionOrderHashMap::from([(
                function_id,
                Rc::new(FunctionDefinition {
                    id: function_id,
                    arguments: vec![FunctionArgument {
                        identifier: x_id,
                        typing: Rc::new(Type::PrimitiveType(INT_ID)),
                    }],
                    bodies: vec![(
                        Pattern::empty(),
                        Rc::new(Expression::FunctionCall(FunctionCall {
                            is_infix: false,
                            id: IADD_ID,
                            arguments: vec![
                                Rc::new(Expression::Identifier(x_id)),
                                Rc::new(Expression::Integer(11)),
                            ],
                        })),
                    )],
                }),
            )]),
            dispatches: InsertionOrderHashMap::new(),
            infixes: InsertionOrderHashMap::new(),
            types: IntMap::default(),
            identifier_id_map: IdentifierIdMap::new(),
        };

        assert_eq!(
            expression_inline_optimiser(
                &mut program,
                &TypeInfo::new(),
                &999,
                &HashSet::from([123]),
                &IntMap::default(),
                &[],
                &Rc::new(Expression::FunctionCall(FunctionCall {
                    is_infix: false,
                    id: function_id,
                    arguments: vec![Rc::new(Expression::Integer(3))],
                }))
            ),
            Rc::new(Expression::FunctionCall(FunctionCall {
                is_infix: false,
                id: IADD_ID,
                arguments: vec![
                    Rc::new(Expression::Integer(3)),
                    Rc::new(Expression::Integer(11)),
                ],
            })),
        );
    }

    #[test]
    pub fn test_inline_optimiser_arity_for_no_argument_call() {
        let function_id = 987;
        let x_id = function_id + 1;
        let mut program = Program {
            functions: InsertionOrderHashMap::from([(
                function_id,
                Rc::new(FunctionDefinition {
                    id: function_id,
                    arguments: vec![FunctionArgument {
                        identifier: x_id,
                        typing: Rc::new(Type::PrimitiveType(INT_ID)),
                    }],
                    bodies: vec![(Pattern::empty(), Rc::new(Expression::Identifier(x_id)))],
                }),
            )]),
            dispatches: InsertionOrderHashMap::new(),
            infixes: InsertionOrderHashMap::new(),
            types: IntMap::default(),
            identifier_id_map: IdentifierIdMap::new(),
        };

        assert_eq!(
            expression_inline_optimiser(
                &mut program,
                &TypeInfo::new(),
                &999,
                &HashSet::from([123]),
                &IntMap::default(),
                &[],
                &Rc::new(Expression::FunctionCall(FunctionCall {
                    is_infix: false,
                    id: function_id,
                    arguments: vec![],
                }))
            ),
            Rc::new(Expression::FunctionCall(FunctionCall {
                is_infix: false,
                id: function_id,
                arguments: vec![],
            })),
        );
    }

    // func -> iadd(12 func())
    // func() becomes iadd(12 func())
    #[test]
    pub fn test_inline_optimiser_simple_recursion() {
        let function_id = 987;
        let mut program = Program {
            functions: InsertionOrderHashMap::from([(
                function_id,
                Rc::new(FunctionDefinition {
                    id: function_id,
                    arguments: vec![],
                    bodies: vec![(
                        Pattern::empty(),
                        Rc::new(Expression::FunctionCall(FunctionCall {
                            is_infix: false,
                            id: IADD_ID,
                            arguments: vec![
                                Rc::new(Expression::Integer(12)),
                                Rc::new(Expression::FunctionCall(FunctionCall {
                                                                     is_infix: false,
                                    id: function_id,
                                    arguments: vec![],
                                })),
                            ],
                        })),
                    )],
                }),
            )]),
            dispatches: InsertionOrderHashMap::new(),
            infixes: InsertionOrderHashMap::new(),
            types: IntMap::default(),
            identifier_id_map: IdentifierIdMap::new(),
        };

        assert_eq!(
            expression_inline_optimiser(
                &mut program,
                &TypeInfo::new(),
                &999,
                &HashSet::from([123]),
                &IntMap::default(),
                &[],
                &Rc::new(Expression::FunctionCall(FunctionCall {
                    is_infix: false,
                    id: function_id,
                    arguments: vec![],
                }))
            ),
            Rc::new(Expression::FunctionCall(FunctionCall {
                is_infix: false,
                id: IADD_ID,
                arguments: vec![
                    Rc::new(Expression::Integer(12)),
                    Rc::new(Expression::FunctionCall(FunctionCall {
                                                         is_infix: false,
                        id: function_id,
                        arguments: vec![],
                    })),
                ],
            })),
        );
    }

    #[test]
    pub fn test_inline_optimiser_recursion_in_another_call() {
        let mut program = setup(
            "
            type List['T] -> Empty | List 'T List['T]
            fn empty -> List::Empty()
            fn cons x:'T xs:List['T] -> List::List(x xs)
            fn singleton x:'T -> cons(x empty())
            fn concat xs:List['T] ys:List['T] =
                _, Empty -> xs
                Empty , _ -> ys
                List x xs , _ -> cons(x concat(xs ys))
            ",
        ).unwrap();
        let concat_id = get_id(&mut program, "concat");
        let singleton_id = get_id(&mut program, "singleton");
        let expression = Rc::new(Expression::FunctionCall(FunctionCall {
                    is_infix: false,
                    id: concat_id,
                    arguments: vec![
                        Rc::new(Expression::FunctionCall(FunctionCall {
                                                             is_infix: false,
                            id: singleton_id,
                            arguments: vec![Rc::new(Expression::Integer(5))]
                        })),
                        Rc::new(Expression::FunctionCall(FunctionCall {
                                                             is_infix: false,
                            id: singleton_id,
                            arguments: vec![Rc::new(Expression::Integer(6))]
                        })),
                    ],
                }),);

        assert_eq!(
            optimise_expression(
                &mut program,
                &TypeInfo::new(),
                &concat_id,
                &HashSet::from([concat_id]),
                &IntMap::default(),
                &[],
                &expression,
            ),
            Rc::new(Expression::FunctionCall(FunctionCall {
                is_infix: false,
                id: concat_id,
                arguments: vec![
                    Rc::new(Expression::FunctionCall(FunctionCall {
                        is_infix: false,
                        id: singleton_id,
                        arguments: vec![Rc::new(Expression::Integer(5))]
                    })),
                    Rc::new(Expression::FunctionCall(FunctionCall {
                        is_infix: false,
                        id: singleton_id,
                        arguments: vec![Rc::new(Expression::Integer(6))]
                    })),
                ],
            }),)
        );
    }

    fn get_id(program: &mut Program, str: &str) -> IdentifierId {
        program.identifier_id_map.get_id(&Rc::new(format!("{}", str)))
    }

    fn setup(code: &str) -> Result<Program, String> {
        let mut id_map = IdentifierIdMap::new();
        let tokens = Lexer::token_stream(code);
        let program_result = grammar::program_parser().parse(&tokens);
        to_repr(&program_result.ast, &mut id_map, None)
    }

    fn dispatch_program() -> (Program, IdentifierId, IdentifierId, IdentifierId) {
        let dispatch_id = 777;
        let x = 555;
        let y = 556;
        let program = Program {
            functions: InsertionOrderHashMap::new(),
            dispatches: InsertionOrderHashMap::from([(dispatch_id,
                Rc::new(DispatchDefinition {
                    id: dispatch_id,
                    arguments: vec![x, y],
                    bodies: vec![
                        (
                            Pattern::new(vec![
                                DestructuringComponent::Identifier(INT_ID),
                                DestructuringComponent::Identifier(INT_ID),
                            ]),
                            Rc::new(Expression::Identifier(x)),
                        ),
                        (
                            Pattern::new(vec![
                                DestructuringComponent::Identifier(FLOAT_ID),
                                DestructuringComponent::Identifier(FLOAT_ID),
                            ]),
                            Rc::new(Expression::Identifier(y)),
                        ),
                    ],
                }),
            )]),
            infixes: InsertionOrderHashMap::new(),
            types: IntMap::default(),
            identifier_id_map: IdentifierIdMap::new(),
        };
        (program, dispatch_id, x, y)
    }

    #[test]
    pub fn test_inline_optimiser_dispatch_inlines_selected_arm() {
        let (mut program, dispatch_id, _x, _y) = dispatch_program();

        // +(1 2) -> Int/Int arm -> first argument
        let result = expression_inline_optimiser(
            &mut program,
            &TypeInfo::new(),
            &999,
            &HashSet::new(),
            &IntMap::default(),
            &[],
            &Rc::new(Expression::FunctionCall(FunctionCall {
                is_infix: false,
                id: dispatch_id,
                arguments: vec![
                    Rc::new(Expression::Integer(1)),
                    Rc::new(Expression::Integer(2)),
                ],
            })),
        );
        assert_eq!(result, Rc::new(Expression::Integer(1)));

        // +(1.5 2.5) -> Float/Float arm -> second argument
        let result = expression_inline_optimiser(
            &mut program,
            &TypeInfo::new(),
            &999,
            &HashSet::new(),
            &IntMap::default(),
            &[],
            &Rc::new(Expression::FunctionCall(FunctionCall {
                is_infix: false,
                id: dispatch_id,
                arguments: vec![
                    Rc::new(Expression::Float(1.5)),
                    Rc::new(Expression::Float(2.5)),
                ],
            })),
        );
        assert_eq!(result, Rc::new(Expression::Float(2.5)));
    }

    #[test]
    pub fn test_inline_optimiser_dispatch_without_matching_arm_keeps_call() {
        let (mut program, dispatch_id, _x, _y) = dispatch_program();

        // +(1 2.5) matches no arm
        let call = Rc::new(Expression::FunctionCall(FunctionCall {
            is_infix: false,
            id: dispatch_id,
            arguments: vec![
                Rc::new(Expression::Integer(1)),
                Rc::new(Expression::Float(2.5)),
            ],
        }));
        assert_eq!(
            expression_inline_optimiser(
                &mut program,
                &TypeInfo::new(),
                &999,
                &HashSet::new(),
                &IntMap::default(),
                &[],
                &call,
            ),
            call
        );
    }

    #[test]
    pub fn test_inline_optimiser_recursive_dispatch_keeps_nested_call() {
        // A self-recursive dispatch: d z: Int -> d(z)
        let dispatch_id = 666;
        let z = 667;
        let mut program = Program {
            functions: InsertionOrderHashMap::new(),
            dispatches: InsertionOrderHashMap::from([(dispatch_id,
                Rc::new(DispatchDefinition {
                    id: dispatch_id,
                    arguments: vec![z],
                    bodies: vec![(
                        Pattern::new(vec![DestructuringComponent::Identifier(INT_ID)]),
                        Rc::new(Expression::FunctionCall(FunctionCall {
                            is_infix: false,
                            id: dispatch_id,
                            arguments: vec![Rc::new(Expression::Identifier(z))],
                        })),
                    )],
                }),
            )]),
            infixes: InsertionOrderHashMap::new(),
            types: IntMap::default(),
            identifier_id_map: IdentifierIdMap::new(),
        };

        // d(3) inlines to d(3): the nested self-call is guarded by the caller set
        let result = expression_inline_optimiser(
            &mut program,
            &TypeInfo::new(),
            &999,
            &HashSet::new(),
            &IntMap::default(),
            &[],
            &Rc::new(Expression::FunctionCall(FunctionCall {
                is_infix: false,
                id: dispatch_id,
                arguments: vec![Rc::new(Expression::Integer(3))],
            })),
        );
        assert_eq!(
            result,
            Rc::new(Expression::FunctionCall(FunctionCall {
                is_infix: false,
                id: dispatch_id,
                arguments: vec![Rc::new(Expression::Integer(3))],
            }))
        );
    }

    #[test]
    pub fn test_inline_optimiser_dispatch_with_block_bindings() {
        // with a = 2 b = 3 -> dispatch(a b)
        // should resolve dispatch call in with block
        let (mut program, dispatch_id, _x, _y) = dispatch_program();
        let a = 888;
        let b = 889;
        let result = expression_inline_optimiser(
            &mut program,
            &TypeInfo::new(),
            &999,
            &HashSet::new(),
            &IntMap::default(),
            &[],
            &Rc::new(Expression::WithBlock(
                vec![
                    (a, Rc::new(Expression::Integer(2))),
                    (b, Rc::new(Expression::Integer(3))),
                ],
                Rc::new(Expression::FunctionCall(FunctionCall {
                    is_infix: false,
                    id: dispatch_id,
                    arguments: vec![
                        Rc::new(Expression::Identifier(a)),
                        Rc::new(Expression::Identifier(b)),
                    ],
                })),
            )),
        );
        assert_eq!(
            result,
            Rc::new(Expression::WithBlock(
                vec![
                    (a, Rc::new(Expression::Integer(2))),
                    (b, Rc::new(Expression::Integer(3))),
                ],
                Rc::new(Expression::Identifier(a)),
            ))
        );
    }
}
