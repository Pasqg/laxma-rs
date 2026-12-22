use std::{
    collections::{HashMap, HashSet},
    rc::Rc,
};

use nohash_hasher::IntMap;

use super::{
    identifier_map::{
        IdentifierId, BOOL_ID, FALSE_ID, FLOAT_ID, INT_ID, STRING_ID, TRUE_ID, UNDECIDED_ID,
        VOID_ID, WILDCARD_ID,
    },
    internal_repr::{
        DispatchDefinition, DestructuringComponent, Expression, FunctionDefinition, Program,
        RcType, Type,
        TypeDefinition, TypeVariant,
    },
    utils::to_int_map,
};

#[derive(Debug, Clone)]
pub(super) struct TypeInfo {
    pub(super) primitive_types: HashSet<IdentifierId>,
    pub(super) user_types: IntMap<IdentifierId, RcType>,
    //todo: function_types and constant_types could be part of the same map
    pub(super) function_types: IntMap<IdentifierId, RcType>,
    pub(super) constant_types: Rc<IntMap<IdentifierId, RcType>>,
}

impl TypeInfo {
    pub fn new() -> Self {
        let primitive_types = HashSet::from([INT_ID, STRING_ID, BOOL_ID, VOID_ID, FLOAT_ID]);
        let bool_type = Rc::new(Type::PrimitiveType(BOOL_ID));
        let void_type = Rc::new(Type::PrimitiveType(VOID_ID));
        let undecided_type = Rc::new(Type::Undecided);
        Self {
            primitive_types,
            user_types: IntMap::default(),
            function_types: IntMap::default(),
            constant_types: Rc::new(to_int_map(HashMap::from([
                (TRUE_ID, Rc::clone(&bool_type)),
                (FALSE_ID, Rc::clone(&bool_type)),
                (VOID_ID, Rc::clone(&void_type)),
                (UNDECIDED_ID, Rc::clone(&undecided_type)),
            ]))),
        }
    }

    pub fn add_user_type(&mut self, type_id: IdentifierId, type_definition: &TypeDefinition) {
        self.user_types
            .insert(type_id, Rc::clone(&type_definition.def));
    }

    pub fn type_exists(&self, type_id: &IdentifierId) -> bool {
        self.primitive_types.contains(type_id) || self.user_types.contains_key(type_id)
    }
}

#[derive(Debug, Clone)]
struct TypeScheme {
    quantified_type_variable_ids: HashSet<IdentifierId>,
    type_expression: RcType,
}

#[derive(Debug, Clone)]
enum TypeEnvironmentBinding {
    MonomorphicType(RcType),
    PolymorphicTypeScheme(TypeScheme),
}

#[derive(Debug, Clone, Default)]
struct TypeEnvironment {
    bindings: IntMap<IdentifierId, TypeEnvironmentBinding>,
}

impl TypeEnvironment {
    fn new(type_info: &TypeInfo) -> Self {
        let mut bindings = IntMap::default();
        for (identifier_id, type_t) in type_info.constant_types.as_ref() {
            bindings.insert(*identifier_id, TypeEnvironmentBinding::MonomorphicType(Rc::clone(type_t)));
        }
        Self { bindings }
    }

    fn from_identifier_types(identifier_types: &Rc<IntMap<IdentifierId, RcType>>) -> Self {
        let mut bindings = IntMap::default();
        for (identifier_id, type_t) in identifier_types.as_ref() {
            bindings.insert(*identifier_id, TypeEnvironmentBinding::MonomorphicType(Rc::clone(type_t)));
        }
        Self { bindings }
    }

    fn monomorphic_snapshot(&self, inference_state: &InferenceState) -> IntMap<IdentifierId, RcType> {
        let mut snapshot = IntMap::default();
        for (identifier_id, binding) in &self.bindings {
            let type_t = match binding {
                TypeEnvironmentBinding::MonomorphicType(type_t) => {
                    inference_state.resolve_type(type_t)
                }
                TypeEnvironmentBinding::PolymorphicTypeScheme(type_scheme) => {
                    inference_state.resolve_type(&type_scheme.type_expression)
                }
            };
            snapshot.insert(*identifier_id, type_t);
        }
        snapshot
    }
}

#[derive(Debug)]
struct InferenceState {
    type_variable_bindings: IntMap<IdentifierId, RcType>,
    next_fresh_type_variable_number: IdentifierId,
    function_ids_being_inferred: Vec<IdentifierId>,
    rigid_type_variable_ids: HashSet<IdentifierId>,
}

impl InferenceState {
    fn new() -> Self {
        Self {
            type_variable_bindings: IntMap::default(),
            next_fresh_type_variable_number: 0,
            function_ids_being_inferred: Vec::new(),
            rigid_type_variable_ids: HashSet::new(),
        }
    }

    fn fresh_type_variable(&mut self, program: &mut Program) -> RcType {
        let name = Rc::new(format!(
            "'fresh_{}",
            self.next_fresh_type_variable_number
        ));
        self.next_fresh_type_variable_number += 1;
        let identifier_id = program.identifier_id_map.get_id(&name);
        Rc::new(Type::UnboundTypeVariable(identifier_id))
    }

    fn resolve_type(&self, type_t: &RcType) -> RcType {
        match type_t.as_ref() {
            Type::UnboundTypeVariable(identifier_id) => {
                match self.type_variable_bindings.get(identifier_id) {
                    Some(bound_type) => self.resolve_type(bound_type),
                    None => Rc::clone(type_t),
                }
            }
            _ => Rc::clone(type_t),
        }
    }

    fn type_variable_occurs_in_type(
        &self,
        type_variable_id: IdentifierId,
        type_t: &RcType,
    ) -> bool {
        match self.resolve_type(type_t).as_ref() {
            Type::UnboundTypeVariable(identifier_id) => *identifier_id == type_variable_id,
            Type::CompositeType(_, component_types) => component_types.iter().any(|component| {
                self.type_variable_occurs_in_type(type_variable_id, component)
            }),
            Type::FunctionType(_, argument_types, return_type, _) => {
                argument_types.iter().any(|argument_type| {
                    self.type_variable_occurs_in_type(type_variable_id, argument_type)
                }) || self.type_variable_occurs_in_type(type_variable_id, return_type)
            }
            _ => false,
        }
    }

    fn unify_types(
        &mut self,
        first_type: &RcType,
        second_type: &RcType,
        program: &mut Program,
    ) -> Result<(), String> {
        let first_type = self.resolve_type(first_type);
        let second_type = self.resolve_type(second_type);

        match (first_type.as_ref(), second_type.as_ref()) {
            (Type::Undecided, _) | (_, Type::Undecided) => Ok(()),
            (Type::UnboundTypeVariable(first_id), Type::UnboundTypeVariable(second_id))
                if first_id == second_id => Ok(()),
            (Type::UnboundTypeVariable(first_id), Type::UnboundTypeVariable(second_id))
                if self.rigid_type_variable_ids.contains(first_id)
                    && !self.rigid_type_variable_ids.contains(second_id) =>
            {
                if self.type_variable_occurs_in_type(*second_id, &first_type) {
                    return Err(format!(
                        "Type variable '{}' cannot be unified with a type that contains it ('{}')",
                        program.var_name(second_id),
                        first_type.full_repr(&program.identifier_id_map),
                    ));
                }
                self.type_variable_bindings.insert(*second_id, Rc::clone(&first_type));
                Ok(())
            }
            (Type::UnboundTypeVariable(first_id), _) => {
                if self.type_variable_occurs_in_type(*first_id, &second_type) {
                    return Err(format!(
                        "Type variable '{}' cannot be unified with a type that contains it ('{}')",
                        program.var_name(first_id),
                        second_type.full_repr(&program.identifier_id_map),
                    ));
                }
                self.type_variable_bindings.insert(*first_id, Rc::clone(&second_type));
                Ok(())
            }
            (_, Type::UnboundTypeVariable(second_id)) => {
                if self.type_variable_occurs_in_type(*second_id, &first_type) {
                    return Err(format!(
                        "Type variable '{}' cannot be unified with a type that contains it ('{}')",
                        program.var_name(second_id),
                        first_type.full_repr(&program.identifier_id_map),
                    ));
                }
                self.type_variable_bindings.insert(*second_id, Rc::clone(&first_type));
                Ok(())
            }
            (Type::PrimitiveType(first_id), Type::PrimitiveType(second_id))
                if first_id == second_id => Ok(()),
            (Type::CompositeType(first_id, first_components), Type::CompositeType(second_id, second_components))
                if first_id == second_id && first_components.len() == second_components.len() =>
            {
                for (first_component, second_component) in
                    first_components.iter().zip(second_components.iter())
                {
                    self.unify_types(first_component, second_component, program)?;
                }
                Ok(())
            }
            (
                Type::FunctionType(_, first_arguments, first_return, _),
                Type::FunctionType(_, second_arguments, second_return, _),
            ) => {
                if first_arguments.len() != second_arguments.len() {
                    return Err(format!(
                        "Cannot unify '{}' with '{}'",
                        first_type.full_repr(&program.identifier_id_map),
                        second_type.full_repr(&program.identifier_id_map),
                    ));
                }
                for (first_argument, second_argument) in
                    first_arguments.iter().zip(second_arguments.iter())
                {
                    self.unify_types(first_argument, second_argument, program)?;
                }
                self.unify_types(first_return, second_return, program)
            }
            _ => Err(format!(
                "Cannot unify '{}' with '{}'",
                first_type.full_repr(&program.identifier_id_map),
                second_type.full_repr(&program.identifier_id_map),
            )),
        }
    }
}

fn fully_resolve_type(type_t: &RcType, inference_state: &InferenceState) -> RcType {
    let resolved_type = inference_state.resolve_type(type_t);
    match resolved_type.as_ref() {
        Type::CompositeType(type_id, component_types) => Rc::new(Type::CompositeType(
            *type_id,
            component_types
                .iter()
                .map(|component| fully_resolve_type(component, inference_state))
                .collect(),
        )),
        Type::FunctionType(function_id, argument_types, return_type, captures) => Rc::new(
            Type::FunctionType(
                *function_id,
                argument_types
                    .iter()
                    .map(|argument_type| fully_resolve_type(argument_type, inference_state))
                    .collect(),
                fully_resolve_type(return_type, inference_state),
                captures.clone(),
            ),
        ),
        _ => resolved_type,
    }
}

fn collect_free_type_variable_ids(
    type_t: &RcType,
    inference_state: &InferenceState,
    collected: &mut HashSet<IdentifierId>,
) {
    match inference_state.resolve_type(type_t).as_ref() {
        Type::UnboundTypeVariable(identifier_id) => {
            collected.insert(*identifier_id);
        }
        Type::CompositeType(_, component_types) => {
            for component in component_types {
                collect_free_type_variable_ids(component, inference_state, collected);
            }
        }
        Type::FunctionType(_, argument_types, return_type, _) => {
            for argument_type in argument_types {
                collect_free_type_variable_ids(argument_type, inference_state, collected);
            }
            collect_free_type_variable_ids(return_type, inference_state, collected);
        }
        _ => {}
    }
}

fn generalize_type_scheme(
    type_expression: &RcType,
    type_environment: &TypeEnvironment,
    external_type_variable_ids: &HashSet<IdentifierId>,
    inference_state: &InferenceState,
) -> TypeScheme {
    let mut quantified_type_variable_ids = HashSet::new();
    collect_free_type_variable_ids(type_expression, inference_state, &mut quantified_type_variable_ids);

    for binding in type_environment.bindings.values() {
        let mut binding_free_variables = HashSet::new();
        match binding {
            TypeEnvironmentBinding::MonomorphicType(binding_type) => {
                collect_free_type_variable_ids(binding_type, inference_state, &mut binding_free_variables);
            }
            TypeEnvironmentBinding::PolymorphicTypeScheme(binding_scheme) => {
                collect_free_type_variable_ids(
                    &binding_scheme.type_expression,
                    inference_state,
                    &mut binding_free_variables,
                );
                for quantified_id in &binding_scheme.quantified_type_variable_ids {
                    binding_free_variables.remove(quantified_id);
                }
            }
        }
        for free_variable in binding_free_variables {
            quantified_type_variable_ids.remove(&free_variable);
        }
    }

    for external_id in external_type_variable_ids {
        quantified_type_variable_ids.remove(external_id);
    }

    TypeScheme {
        quantified_type_variable_ids,
        type_expression: Rc::clone(type_expression),
    }
}

fn instantiate_type_variables(
    type_t: &RcType,
    quantified_type_variable_ids: Option<&HashSet<IdentifierId>>,
    program: &mut Program,
    inference_state: &mut InferenceState,
    fresh_to_declared_type_variable_ids: &mut IntMap<IdentifierId, IdentifierId>,
) -> RcType {
    match type_t.as_ref() {
        Type::UnboundTypeVariable(identifier_id) => {
            if let Some(quantified) = quantified_type_variable_ids {
                if !quantified.contains(identifier_id) {
                    return Rc::clone(type_t);
                }
            }
            let fresh_id = match fresh_to_declared_type_variable_ids
                .iter()
                .find(|(_, declared)| **declared == *identifier_id)
                .map(|(fresh_id, _)| *fresh_id)
            {
                Some(fresh_id) => fresh_id,
                None => {
                    let fresh_variable = inference_state.fresh_type_variable(program);
                    let fresh_id = fresh_variable.id();
                    fresh_to_declared_type_variable_ids.insert(fresh_id, *identifier_id);
                    fresh_id
                }
            };
            Rc::new(Type::UnboundTypeVariable(fresh_id))
        }
        Type::CompositeType(type_id, component_types) => Rc::new(Type::CompositeType(
            *type_id,
            component_types
                .iter()
                .map(|component| {
                    instantiate_type_variables(
                        component,
                        quantified_type_variable_ids,
                        program,
                        inference_state,
                        fresh_to_declared_type_variable_ids,
                    )
                })
                .collect(),
        )),
        Type::FunctionType(function_id, argument_types, return_type, captures) => Rc::new(
            Type::FunctionType(
                *function_id,
                argument_types
                    .iter()
                    .map(|argument_type| {
                        instantiate_type_variables(
                            argument_type,
                            quantified_type_variable_ids,
                            program,
                            inference_state,
                            fresh_to_declared_type_variable_ids,
                        )
                    })
                    .collect(),
                instantiate_type_variables(
                    return_type,
                    quantified_type_variable_ids,
                    program,
                    inference_state,
                    fresh_to_declared_type_variable_ids,
                ),
                captures.clone(),
            ),
        ),
        _ => Rc::clone(type_t),
    }
}

fn instantiate_type_scheme(
    type_scheme: &TypeScheme,
    program: &mut Program,
    inference_state: &mut InferenceState,
    fresh_to_declared_type_variable_ids: &mut IntMap<IdentifierId, IdentifierId>,
) -> RcType {
    instantiate_type_variables(
        &type_scheme.type_expression,
        Some(&type_scheme.quantified_type_variable_ids),
        program,
        inference_state,
        fresh_to_declared_type_variable_ids,
    )
}

fn de_instantiate_type_for_error_message(
    type_t: &RcType,
    inference_state: &InferenceState,
    fresh_to_declared_type_variable_ids: &IntMap<IdentifierId, IdentifierId>,
) -> RcType {
    let resolved_type = inference_state.resolve_type(type_t);
    match resolved_type.as_ref() {
        Type::UnboundTypeVariable(identifier_id) => {
            let declared_id = fresh_to_declared_type_variable_ids
                .get(identifier_id)
                .unwrap_or(identifier_id);
            Rc::new(Type::UnboundTypeVariable(*declared_id))
        }
        Type::CompositeType(type_id, component_types) => Rc::new(Type::CompositeType(
            *type_id,
            component_types
                .iter()
                .map(|component| {
                    de_instantiate_type_for_error_message(
                        component,
                        inference_state,
                        fresh_to_declared_type_variable_ids,
                    )
                })
                .collect(),
        )),
        Type::FunctionType(function_id, argument_types, return_type, captures) => Rc::new(
            Type::FunctionType(
                *function_id,
                argument_types
                    .iter()
                    .map(|argument_type| {
                        de_instantiate_type_for_error_message(
                            argument_type,
                            inference_state,
                            fresh_to_declared_type_variable_ids,
                        )
                    })
                    .collect(),
                de_instantiate_type_for_error_message(
                    return_type,
                    inference_state,
                    fresh_to_declared_type_variable_ids,
                ),
                captures.clone(),
            ),
        ),
        _ => resolved_type,
    }
}

pub fn verify_type_definition(
    program: &mut Program,
    type_info: &TypeInfo,
    type_definition: &TypeDefinition,
) -> Result<(), String> {
    let type_params = type_definition.def.type_parameters();
    let type_id = type_definition.def.id();
    for (id, variant) in &type_definition.variants {
        match variant.as_ref() {
            TypeVariant::Constant(_) => {}
            TypeVariant::Cartesian(_, types) => {
                for t in types {
                    if t.id() != type_id
                        && !type_info.type_exists(&t.id())
                        && !type_params.contains(&t.id())
                    {
                        return Err(format!(
                            "Undefined type '{}' for {}::{}",
                            program.var_name(&t.id()),
                            program.var_name(&type_id),
                            program.var_name(id)
                        ));
                    }
                }
            }
        }
    }

    Ok(())
}

fn undefined_identifier_error(
    program: &Program,
    type_environment: &TypeEnvironment,
    caller_id: &IdentifierId,
    missing_id: &IdentifierId,
) -> String {
    format!(
        "Undefined identifier '{}' in function '{}', known '{:?}'",
        program.var_name(missing_id),
        program.var_name(caller_id),
        type_environment
            .bindings
            .iter()
            .map(|(identifier_id, binding)| {
                let binding_type = match binding {
                    TypeEnvironmentBinding::MonomorphicType(binding_type) => binding_type,
                    TypeEnvironmentBinding::PolymorphicTypeScheme(type_scheme) => {
                        &type_scheme.type_expression
                    }
                };
                (
                    program.var_name(identifier_id),
                    binding_type.full_repr(&program.identifier_id_map),
                )
            })
            .collect::<Vec<(&Rc<String>, Rc<String>)>>()
    )
}

fn function_call_argument_mismatch_error(
    program: &Program,
    inference_state: &InferenceState,
    fresh_to_declared_type_variable_ids: &IntMap<IdentifierId, IdentifierId>,
    function_id: &IdentifierId,
    caller_id: &IdentifierId,
    argument_index: usize,
    declared_argument_type: &RcType,
    expected_argument_type: &RcType,
    provided_type: &RcType,
) -> String {
    format!(
        "Argument {} in function '{}' in caller '{}' expects type {} (bound to {}) but {} (bound to {}) was provided",
        argument_index + 1,
        program.var_name(function_id),
        program.var_name(caller_id),
        de_instantiate_type_for_error_message(
            expected_argument_type,
            inference_state,
            fresh_to_declared_type_variable_ids,
        )
        .full_repr(&program.identifier_id_map),
        declared_argument_type.full_repr(&program.identifier_id_map),
        de_instantiate_type_for_error_message(provided_type, inference_state, fresh_to_declared_type_variable_ids)
            .full_repr(&program.identifier_id_map),
        provided_type.full_repr(&program.identifier_id_map),
    )
}

pub fn infer_expression_type(
    expression: &Expression,
    program: &mut Program,
    type_info: &TypeInfo,
    identifier_types: &Rc<IntMap<IdentifierId, RcType>>,
    external_type_vars: &HashSet<IdentifierId>,
    current_function_id: &IdentifierId,
) -> Result<RcType, String> {
    let mut inference_state = InferenceState::new();
    let type_environment = TypeEnvironment::from_identifier_types(identifier_types);
    let result_type = infer_expression_type_in_environment(
        expression,
        program,
        type_info,
        &type_environment,
        &mut inference_state,
        external_type_vars,
        current_function_id,
    )?;
    Ok(fully_resolve_type(&result_type, &inference_state))
}

pub(super) fn resolve_dispatch_arm(
    program: &mut Program,
    type_info: &TypeInfo,
    current_function_id: &IdentifierId,
    caller_bindings: &IntMap<IdentifierId, Rc<Expression>>,
    local_bindings: &[(IdentifierId, Rc<Expression>)],
    dispatch: &DispatchDefinition,
    call_arguments: &[Rc<Expression>],
) -> Option<usize> {
    let mut environment = TypeEnvironment::new(type_info);
    let mut external_type_variable_ids = HashSet::new();
    if let Some(function_type) = type_info.function_types.get(current_function_id) {
        if let Type::FunctionType(_, argument_types, _, captures) = function_type.as_ref() {
            for argument_type in argument_types {
                for type_parameter in argument_type.type_parameters() {
                    external_type_variable_ids.insert(type_parameter);
                }
            }
            if let Some(function_definition) = program.functions.get(current_function_id) {
                for (argument, argument_type) in
                    function_definition.arguments.iter().zip(argument_types.iter())
                {
                    environment.bindings.insert(
                        argument.identifier,
                        TypeEnvironmentBinding::MonomorphicType(Rc::clone(argument_type)),
                    );
                }
            }
            if let Some(captured_bindings) = captures {
                for (identifier_id, type_t) in captured_bindings.as_ref() {
                    environment.bindings.insert(
                        *identifier_id,
                        TypeEnvironmentBinding::MonomorphicType(Rc::clone(type_t)),
                    );
                }
            }
        }
    }

    let mut inference_state = InferenceState::new();
    inference_state.rigid_type_variable_ids = external_type_variable_ids.clone();

    // Inlined (renamed) parameters may reference each other, so seed them to
    // a fixed point instead of in a single pass.
    let mut passes = 0;
    let mut inferred_any = true;
    while inferred_any && passes <= caller_bindings.len() {
        inferred_any = false;
        passes += 1;
        for (identifier_id, bound_expression) in caller_bindings {
            if environment.bindings.contains_key(identifier_id) {
                continue;
            }
            if let Ok(bound_type) = infer_expression_type_in_environment(
                bound_expression,
                program,
                type_info,
                &environment,
                &mut inference_state,
                &external_type_variable_ids,
                current_function_id,
            ) {
                environment.bindings.insert(
                    *identifier_id,
                    TypeEnvironmentBinding::MonomorphicType(bound_type),
                );
                inferred_any = true;
            }
        }
    }

    for (identifier_id, bound_expression) in local_bindings {
        if let Ok(bound_type) = infer_expression_type_in_environment(
            bound_expression,
            program,
            type_info,
            &environment,
            &mut inference_state,
            &external_type_variable_ids,
            current_function_id,
        ) {
            environment.bindings.insert(
                *identifier_id,
                TypeEnvironmentBinding::MonomorphicType(bound_type),
            );
        }
    }

    if call_arguments.len() != dispatch.arguments.len() {
        return None;
    }
    let mut argument_types = Vec::new();
    for argument in call_arguments {
        let argument_type = infer_expression_type_in_environment(
            argument,
            program,
            type_info,
            &environment,
            &mut inference_state,
            &external_type_variable_ids,
            current_function_id,
        )
        .ok()?;
        argument_types.push(argument_type);
    }

    for (index, (pattern, _)) in dispatch.bodies.iter().enumerate() {
        if pattern.components.len() != dispatch.arguments.len() {
            return None;
        }

        let mut matching_arguments = 0;
        for i in 0..pattern.components.len() {
            match &pattern.components[i] {
                DestructuringComponent::Identifier(type_id) => {
                    if *type_id != WILDCARD_ID
                        && inference_state.resolve_type(&argument_types[i]).id() != *type_id
                    {
                        continue;
                    }
                    matching_arguments += 1
                }
                _ => {
                    return None;
                }
            }
        }

        if matching_arguments == dispatch.arguments.len() {
            return Some(index);
        }
    }

    None
}

fn infer_expression_type_in_environment(
    expression: &Expression,
    program: &mut Program,
    type_info: &TypeInfo,
    type_environment: &TypeEnvironment,
    inference_state: &mut InferenceState,
    external_type_variable_ids: &HashSet<IdentifierId>,
    current_function_id: &IdentifierId,
) -> Result<RcType, String> {
    match expression {
        Expression::Identifier(identifier_id) => {
            if let Some(binding) = type_environment.bindings.get(identifier_id) {
                return match binding {
                    TypeEnvironmentBinding::MonomorphicType(binding_type) => {
                        Ok(Rc::clone(binding_type))
                    }
                    TypeEnvironmentBinding::PolymorphicTypeScheme(type_scheme) => {
                        let mut fresh_to_declared = IntMap::default();
                        Ok(instantiate_type_scheme(
                            type_scheme,
                            program,
                            inference_state,
                            &mut fresh_to_declared,
                        ))
                    }
                };
            }

            if *identifier_id == *current_function_id {
                return Ok(Rc::new(Type::Undecided));
            }

            if let Some(function_definition) = program.functions.get(identifier_id) {
                let function_definition = Rc::clone(function_definition);
                if inference_state
                    .function_ids_being_inferred
                    .contains(identifier_id)
                {
                    return Ok(Rc::new(Type::Undecided));
                }
                let mut fresh_to_declared = IntMap::default();
                let instantiated_arguments: Vec<RcType> = function_definition
                    .arguments
                    .iter()
                    .map(|argument| {
                        instantiate_type_variables(
                            &argument.typing,
                            None,
                            program,
                            inference_state,
                            &mut fresh_to_declared,
                        )
                    })
                    .collect();
                let captured_environment = TypeEnvironment::new(type_info);
                inference_state
                    .function_ids_being_inferred
                    .push(*identifier_id);
                let function_type = infer_function_definition_type_with_argument_types(
                    program,
                    type_info,
                    &function_definition,
                    &instantiated_arguments,
                    &captured_environment,
                    external_type_variable_ids,
                    inference_state,
                );
                inference_state
                    .function_ids_being_inferred
                    .pop();
                return function_type;
            }

            if let Some(builtin_function_type) = type_info.function_types.get(identifier_id) {
                return Ok(Rc::clone(builtin_function_type));
            }

            Err(undefined_identifier_error(
                program,
                type_environment,
                current_function_id,
                identifier_id,
            ))
        }
        Expression::Integer(_) => Ok(Rc::new(Type::PrimitiveType(INT_ID))),
        Expression::String(_) => Ok(Rc::new(Type::PrimitiveType(STRING_ID))),
        Expression::Float(_) => Ok(Rc::new(Type::PrimitiveType(FLOAT_ID))),
        Expression::FunctionCall(function_call) => {
            if *current_function_id == function_call.id {
                return Ok(Rc::new(Type::Undecided));
            }
            if let Some(binding) = type_environment.bindings.get(&function_call.id) {
                let mut fresh_to_declared = IntMap::default();
                let (function_type, declared_arguments) = match binding {
                    TypeEnvironmentBinding::MonomorphicType(binding_type) => (
                        Rc::clone(binding_type),
                        match binding_type.as_ref() {
                            Type::FunctionType(_, arguments, _, _) => arguments.clone(),
                            _ => Vec::new(),
                        },
                    ),
                    TypeEnvironmentBinding::PolymorphicTypeScheme(type_scheme) => {
                        let instantiated = instantiate_type_scheme(
                            type_scheme,
                            program,
                            inference_state,
                            &mut fresh_to_declared,
                        );
                        let declared = match type_scheme.type_expression.as_ref() {
                            Type::FunctionType(_, arguments, _, _) => arguments.clone(),
                            _ => Vec::new(),
                        };
                        (instantiated, declared)
                    }
                };

                match function_type.as_ref() {
                    Type::FunctionType(_, declared_function_arguments, function_return_type, _) => {
                        if function_call.arguments.len() != declared_function_arguments.len() {
                            return Err(format!(
                                "Function '{}' in caller '{}' expects {} arguments but {} were provided",
                                program.var_name(&function_call.id),
                                program.var_name(current_function_id),
                                declared_function_arguments.len(),
                                function_call.arguments.len()
                            ));
                        }

                        for (index, argument_expression) in function_call.arguments.iter().enumerate() {
                            let provided_type = infer_expression_type_in_environment(
                                argument_expression,
                                program,
                                type_info,
                                type_environment,
                                inference_state,
                                external_type_variable_ids,
                                current_function_id,
                            )?;
                            if inference_state
                                .unify_types(
                                    &declared_function_arguments[index],
                                    &provided_type,
                                    program,
                                )
                                .is_err()
                            {
                                return Err(
                                    function_call_argument_mismatch_error(
                                        program,
                                        inference_state,
                                        &fresh_to_declared,
                                        &function_call.id,
                                        current_function_id,
                                        index,
                                        declared_arguments.get(index).unwrap_or(&declared_function_arguments[index]),
                                        &declared_function_arguments[index],
                                        &provided_type,
                                    )
                                );
                            }
                        }

                        return Ok(inference_state.resolve_type(function_return_type));
                    }
                    _ => {
                        return Err(format!(
                            "'{}' with type '{} is not callable",
                            program.var_name(&function_call.id),
                            program.var_name(&inference_state.resolve_type(&function_type).id())
                        ));
                    }
                }
            }

            // 2. A top-level function definition: its declared type parameters
            // are instantiated freshly for this call site, the call arguments
            // are checked against the instantiated signature, and then the
            // body is inferred to obtain the return type.
            if let Some(function_definition) = program.functions.get(&function_call.id) {
                let function_definition = Rc::clone(function_definition);
                if inference_state
                    .function_ids_being_inferred
                    .contains(&function_call.id)
                {
                    return Ok(Rc::new(Type::Undecided));
                }

                if function_call.arguments.len() != function_definition.arguments.len() {
                    return Err(format!(
                        "Function '{}' in caller '{}' expects {} arguments but {} were provided",
                        program.var_name(&function_call.id),
                        program.var_name(current_function_id),
                        function_definition.arguments.len(),
                        function_call.arguments.len()
                    ));
                }

                let mut fresh_to_declared = IntMap::default();
                let instantiated_arguments: Vec<RcType> = function_definition
                    .arguments
                    .iter()
                    .map(|argument| {
                        instantiate_type_variables(
                            &argument.typing,
                            None,
                            program,
                            inference_state,
                            &mut fresh_to_declared,
                        )
                    })
                    .collect();

                for (index, argument_expression) in function_call.arguments.iter().enumerate() {
                    let provided_type = infer_expression_type_in_environment(
                        argument_expression,
                        program,
                        type_info,
                        type_environment,
                        inference_state,
                        external_type_variable_ids,
                        current_function_id,
                    )?;
                    if inference_state
                        .unify_types(
                            &instantiated_arguments[index],
                            &provided_type,
                            program,
                        )
                        .is_err()
                    {
                        return Err(
                            function_call_argument_mismatch_error(
                                program,
                                inference_state,
                                &fresh_to_declared,
                                &function_call.id,
                                current_function_id,
                                index,
                                &function_definition.arguments[index].typing,
                                &instantiated_arguments[index],
                                &provided_type,
                            )
                        );
                    }
                }

                let captured_environment = TypeEnvironment::new(type_info);
                inference_state
                    .function_ids_being_inferred
                    .push(function_call.id);
                let function_type = infer_function_definition_type_with_argument_types(
                    program,
                    type_info,
                    &function_definition,
                    &instantiated_arguments,
                    &captured_environment,
                    external_type_variable_ids,
                    inference_state,
                );
                inference_state.function_ids_being_inferred.pop();
                let function_type = function_type?;

                return match function_type.as_ref() {
                    Type::FunctionType(_, _, function_return_type, _) => {
                        Ok(inference_state.resolve_type(function_return_type))
                    }
                    _ => unreachable!(),
                };
            }

            // 3. A builtin function type registered without a definition.
            if let Some(builtin_function_type) = type_info.function_types.get(&function_call.id) {
                let builtin_function_type = Rc::clone(builtin_function_type);
                if let Type::FunctionType(_, declared_arguments, function_return_type, _) =
                    builtin_function_type.as_ref()
                {
                    if function_call.arguments.len() != declared_arguments.len() {
                        return Err(format!(
                            "Function '{}' in caller '{}' expects {} arguments but {} were provided",
                            program.var_name(&function_call.id),
                            program.var_name(current_function_id),
                            declared_arguments.len(),
                            function_call.arguments.len()
                        ));
                    }

                    let mut fresh_to_declared = IntMap::default();
                    let instantiated_arguments: Vec<RcType> = declared_arguments
                        .iter()
                        .map(|declared_argument| {
                            instantiate_type_variables(
                                declared_argument,
                                None,
                                program,
                                inference_state,
                                &mut fresh_to_declared,
                            )
                        })
                        .collect();
                    let instantiated_return_type = instantiate_type_variables(
                        function_return_type,
                        None,
                        program,
                        inference_state,
                        &mut fresh_to_declared,
                    );

                    for (index, argument_expression) in function_call.arguments.iter().enumerate() {
                        let provided_type = infer_expression_type_in_environment(
                            argument_expression,
                            program,
                            type_info,
                            type_environment,
                            inference_state,
                            external_type_variable_ids,
                            current_function_id,
                        )?;
                        if inference_state
                            .unify_types(&instantiated_arguments[index], &provided_type, program)
                            .is_err()
                        {
                            return Err(
                                function_call_argument_mismatch_error(
                                    program,
                                    inference_state,
                                    &fresh_to_declared,
                                    &function_call.id,
                                    current_function_id,
                                    index,
                                    &declared_arguments[index],
                                    &instantiated_arguments[index],
                                    &provided_type,
                                )
                            );
                        }
                    }

                    return Ok(inference_state.resolve_type(&instantiated_return_type));
                }
            }

            if function_call.is_infix {
                return Err(format!(
                    "Infix '{}' is not defined in function '{}'",
                    program.var_name(&function_call.id),
                    program.var_name(current_function_id),
                ));
            }

            if let Some(dispatch) = program.dispatches.get(&function_call.id) {
                let dispatch = Rc::clone(dispatch);

                if function_call.arguments.len() != dispatch.arguments.len() {
                    return Err(format!(
                        "Dispatch {} expects {} arguments but {} were provided",
                        program.var_name(&function_call.id),
                        dispatch.arguments.len(),
                        function_call.arguments.len(),
                    ));
                }

                let mut argument_types = Vec::new();
                for argument in &function_call.arguments {
                    let argument_type = infer_expression_type_in_environment(
                        argument,
                        program,
                        type_info,
                        type_environment,
                        inference_state,
                        external_type_variable_ids,
                        current_function_id,
                    )?;
                    argument_types.push(argument_type);
                }

                for (pattern, expression) in &dispatch.bodies {
                    if pattern.components.len() != dispatch.arguments.len() {
                        return Err(format!(
                            "Dispatch {} has {} arguments but {} found in pattern",
                            program.var_name(&function_call.id),
                            dispatch.arguments.len(),
                            pattern.components.len(),
                        ));
                    }

                    let mut matching_arguments = 0;
                    for i in 0..pattern.components.len() {
                        match &pattern.components[i] {
                            DestructuringComponent::Identifier(type_id) => {
                                if *type_id != WILDCARD_ID
                                    && inference_state.resolve_type(&argument_types[i]).id() != *type_id
                                {
                                    continue;
                                }
                                matching_arguments += 1
                            }
                            _ => {
                                return Err(format!(
                                    "Expected only type names in dispatch {}",
                                    program.var_name(&function_call.id),
                                ));
                            }
                        }
                    }

                    if matching_arguments == dispatch.arguments.len() {
                        let mut branch_environment = type_environment.clone();
                        for i in 0..dispatch.arguments.len() {
                            branch_environment.bindings.insert(
                                dispatch.arguments[i],
                                TypeEnvironmentBinding::MonomorphicType(inference_state
                                    .resolve_type(&argument_types[i])),
                            );
                        }
                        return infer_expression_type_in_environment(
                            expression,
                            program,
                            type_info,
                            &branch_environment,
                            inference_state,
                            external_type_variable_ids,
                            current_function_id,
                        );
                    }
                }

                return Err(format!(
                    "Dispatch '{}' is not defined for arguments '{}'",
                    program.var_name(&function_call.id),
                    argument_types
                        .iter()
                        .map(|t| program
                            .identifier_id_map
                            .get_identifier(&inference_state.resolve_type(t).id())
                            .unwrap()
                            .as_ref()
                            .to_owned())
                        .collect::<Vec<String>>()
                        .join(", ")
                ));
            }

            Err(undefined_identifier_error(
                program,
                type_environment,
                current_function_id,
                &function_call.id,
            ))
        }
        Expression::TypeConstructor(type_id, variant_id, expressions) => {
            let (type_definition, type_variant) = {
                let definition = program.types.get(type_id);
                if definition.is_none() {
                    return Err(format!(
                        "Undefined type '{}' in function '{}'",
                        program.var_name(type_id),
                        program.var_name(current_function_id),
                    ));
                }

                let definition = definition.unwrap();

                let variant = definition.variants.get(variant_id);
                if variant.is_none() {
                    return Err(format!(
                        "Undefined variant '{}' of type '{}' in function '{}'",
                        program.var_name(variant_id),
                        program.var_name(type_id),
                        program.var_name(current_function_id)
                    ));
                }
                let variant = variant.unwrap();

                let arg_num = match variant.as_ref() {
                    TypeVariant::Constant(_) => 0,
                    TypeVariant::Cartesian(_, items) => items.len(),
                };
                if arg_num != expressions.len() {
                    return Err(format!(
                        "Variant '{}' of type '{}' expects {arg_num} arguments but constructor provided {}",
                        program.var_name(variant_id),
                        program.var_name(type_id),
                        expressions.len()
                    ));
                }

                (Rc::clone(&definition.def), Rc::clone(variant))
            };

            let mut fresh_to_declared = IntMap::default();

            if expressions.is_empty() {
                let instantiated_definition = instantiate_type_variables(
                    &type_definition,
                    None,
                    program,
                    inference_state,
                    &mut fresh_to_declared,
                );
                return Ok(inference_state.resolve_type(&instantiated_definition));
            }

            match type_variant.as_ref() {
                TypeVariant::Cartesian(variant_name, variant_components) => {
                    let instantiated_components: Vec<RcType> = variant_components
                        .iter()
                        .map(|component| {
                            instantiate_type_variables(
                                component,
                                None,
                                program,
                                inference_state,
                                &mut fresh_to_declared,
                            )
                        })
                        .collect();
                    let instantiated_definition = instantiate_type_variables(
                        &type_definition,
                        None,
                        program,
                        inference_state,
                        &mut fresh_to_declared,
                    );

                    let mut field_external_type_variable_ids =
                        external_type_variable_ids.clone();
                    for component in &instantiated_components {
                        collect_free_type_variable_ids(
                            component,
                            inference_state,
                            &mut field_external_type_variable_ids,
                        );
                    }

                    for (index, expression) in expressions.iter().enumerate() {
                        let expression_type = infer_expression_type_in_environment(
                            expression,
                            program,
                            type_info,
                            type_environment,
                            inference_state,
                            &field_external_type_variable_ids,
                            current_function_id,
                        )?;

                        if inference_state
                            .unify_types(&instantiated_components[index], &expression_type, program)
                            .is_err()
                        {
                            return Err(format!(
                                "Expecting {} in constructor for {}::{} but got {}",
                                de_instantiate_type_for_error_message(
                                    &instantiated_components[index],
                                    inference_state,
                                    &fresh_to_declared,
                                )
                                .full_repr(&program.identifier_id_map),
                                program.var_name(type_id),
                                variant_name,
                                de_instantiate_type_for_error_message(
                                    &expression_type,
                                    inference_state,
                                    &fresh_to_declared,
                                )
                                .full_repr(&program.identifier_id_map),
                            ));
                        }
                    }

                    return Ok(inference_state.resolve_type(&instantiated_definition));
                }
                _ => panic!("BUG"),
            }
        }
        Expression::WithBlock(items, expression) => {
            let mut inner_environment = type_environment.clone();
            for (identifier_id, item_expression) in items {
                let item_type = infer_expression_type_in_environment(
                    item_expression,
                    program,
                    type_info,
                    &inner_environment,
                    inference_state,
                    external_type_variable_ids,
                    current_function_id,
                )?;
                let type_scheme = generalize_type_scheme(
                    &item_type,
                    &inner_environment,
                    external_type_variable_ids,
                    inference_state,
                );
                inner_environment.bindings.insert(
                    *identifier_id,
                    TypeEnvironmentBinding::PolymorphicTypeScheme(type_scheme),
                );
            }
            infer_expression_type_in_environment(
                expression.as_ref(),
                program,
                type_info,
                &inner_environment,
                inference_state,
                external_type_variable_ids,
                current_function_id,
            )
        }
        Expression::Cast(expression, type_cast) => {
            let expression_type = infer_expression_type_in_environment(
                expression,
                program,
                type_info,
                type_environment,
                inference_state,
                external_type_variable_ids,
                current_function_id,
            )?;
            if inference_state
                .unify_types(type_cast, &expression_type, program)
                .is_err()
            {
                return Err(format!(
                    "Cannot cast {} as {}",
                    inference_state.resolve_type(&expression_type).full_repr(&program.identifier_id_map),
                    inference_state.resolve_type(type_cast).full_repr(&program.identifier_id_map)
                ));
            }
            Ok(inference_state.resolve_type(type_cast))
        }
        Expression::If(condition, when_true, when_false) => {
            let condition_type = infer_expression_type_in_environment(
                condition,
                program,
                type_info,
                type_environment,
                inference_state,
                external_type_variable_ids,
                current_function_id,
            )?;

            match inference_state.resolve_type(&condition_type).as_ref() {
                Type::PrimitiveType(x) if *x == BOOL_ID => {}
                _ => {
                    return Err(format!(
                        "If condition must be boolean but got '{}'",
                        program.var_name(&inference_state.resolve_type(&condition_type).id())
                    ));
                }
            }

            let true_type = infer_expression_type_in_environment(
                when_true,
                program,
                type_info,
                type_environment,
                inference_state,
                external_type_variable_ids,
                current_function_id,
            )?;
            let false_type = infer_expression_type_in_environment(
                when_false,
                program,
                type_info,
                type_environment,
                inference_state,
                external_type_variable_ids,
                current_function_id,
            )?;

            let is_true_unknown = inference_state.resolve_type(&true_type).is_undecided();
            let is_false_unknown = inference_state.resolve_type(&false_type).is_undecided();
            if is_true_unknown && is_false_unknown {
                return Err(format!(
                    "Could not infer return types of if expression in function '{}'",
                    program.var_name(current_function_id),
                ));
            }
            if is_false_unknown {
                return Ok(true_type);
            }
            if is_true_unknown {
                return Ok(false_type);
            }

            if inference_state
                .unify_types(&true_type, &false_type, program)
                .is_err()
            {
                return Err(format!(
                    "If branches must have same type but got '{}' and '{}'",
                    program.var_name(&inference_state.resolve_type(&true_type).id()),
                    program.var_name(&inference_state.resolve_type(&false_type).id()),
                ));
            }

            Ok(inference_state.resolve_type(&true_type))
        }
        Expression::LambdaExpression(function_definition) => {
            let external_type_variable_ids_for_lambda = {
                let mut lambda_external = external_type_variable_ids.clone();
                for argument in &function_definition.arguments {
                    for type_parameter in argument.typing.type_parameters() {
                        lambda_external.insert(type_parameter);
                    }
                }
                lambda_external
            };
            infer_function_definition_type_with_argument_types(
                program,
                type_info,
                function_definition,
                &function_definition
                    .arguments
                    .iter()
                    .map(|argument| Rc::clone(&argument.typing))
                    .collect::<Vec<RcType>>(),
                type_environment,
                &external_type_variable_ids_for_lambda,
                inference_state,
            )
        }
    }
}

pub fn infer_function_definition_type(
    program: &mut Program,
    type_info: &TypeInfo,
    current_function: &FunctionDefinition,
    captures: Option<Rc<IntMap<IdentifierId, RcType>>>,
) -> Result<RcType, String> {
    let mut inference_state = InferenceState::new();
    let mut captured_environment = TypeEnvironment::new(type_info);
    if let Some(captures) = captures {
        for (identifier_id, type_t) in captures.as_ref() {
            captured_environment.bindings.insert(
                *identifier_id,
                TypeEnvironmentBinding::MonomorphicType(Rc::clone(type_t)),
            );
        }
    }

    let mut external_type_variable_ids = HashSet::new();
    for argument in &current_function.arguments {
        for type_parameter in argument.typing.type_parameters() {
            external_type_variable_ids.insert(type_parameter);
        }
    }
    inference_state.rigid_type_variable_ids = external_type_variable_ids.clone();

    let function_type = infer_function_definition_type_with_argument_types(
        program,
        type_info,
        current_function,
        &current_function
            .arguments
            .iter()
            .map(|argument| Rc::clone(&argument.typing))
            .collect::<Vec<RcType>>(),
        &captured_environment,
        &external_type_variable_ids,
        &mut inference_state,
    )?;

    return match function_type.as_ref() {
        Type::FunctionType(function_id, argument_types, return_type, captures) => Ok(Rc::new(
            Type::FunctionType(
                *function_id,
                argument_types.clone(),
                fully_resolve_type(return_type, &inference_state),
                captures.clone(),
            ),
        )),
        _ => Ok(function_type),
    };
}

fn infer_function_definition_type_with_argument_types(
    program: &mut Program,
    type_info: &TypeInfo,
    current_function: &FunctionDefinition,
    argument_types: &[RcType],
    captured_environment: &TypeEnvironment,
    external_type_variable_ids: &HashSet<IdentifierId>,
    inference_state: &mut InferenceState,
) -> Result<RcType, String> {
    for (argument, _) in current_function.arguments.iter().zip(argument_types.iter()) {
        match &argument.typing.as_ref() {
            Type::UnboundTypeVariable(_) => {}
            Type::PrimitiveType(_) | Type::CompositeType(_, _) => {
                let id = argument.typing.id();
                if !type_info.type_exists(&id) {
                    return Err(format!("Type '{}' doesn't exist", program.var_name(&id)));
                }
            }
            Type::Undecided => panic!(
                "Undecided type is invalid for argument '{}' of function '{}'",
                argument.identifier, current_function.id
            ),
            Type::FunctionType(_, args, return_type, _) => {
                for arg_type in args {
                    if !arg_type.is_type_parameter() && !type_info.type_exists(&arg_type.id()) {
                        return Err(format!(
                            "Type '{}' doesn't exist",
                            program.var_name(&arg_type.id())
                        ));
                    }
                }

                let return_id = return_type.id();
                if !return_type.is_type_parameter() && !type_info.type_exists(&return_id) {
                    return Err(format!(
                        "Type '{}' doesn't exist",
                        program.var_name(&return_id)
                    ));
                }
            }
        }
    }

    let mut type_environment = captured_environment.clone();
    for (argument, argument_type) in current_function.arguments.iter().zip(argument_types.iter()) {
        type_environment.bindings.insert(
            argument.identifier,
            TypeEnvironmentBinding::MonomorphicType(Rc::clone(argument_type)),
        );
    }

    let function_id = &current_function.id;

    if current_function.is_not_pattern_matched() {
        let body_type = infer_expression_type_in_environment(
            &current_function.bodies[0].1,
            program,
            type_info,
            &type_environment,
            inference_state,
            external_type_variable_ids,
            function_id,
        )?;

        if inference_state.resolve_type(&body_type).is_undecided() {
            return Err(format!(
                "Cannot infer return type of function {}",
                program.var_name(function_id),
            ));
        }

        return Ok(Rc::new(Type::create_function_type(
            &mut program.identifier_id_map,
            argument_types.to_vec(),
            fully_resolve_type(&body_type, &inference_state),
            Some(Rc::new(type_environment.monomorphic_snapshot(inference_state))),
        )));
    }

    let mut branch_types: Vec<RcType> = Vec::new();

    for (destructuring, expression) in &current_function.bodies {
        let mut branch_environment = type_environment.clone();

        if destructuring.components.len() != current_function.arguments.len() {
            return Err(format!(
                "Expected {} destructuring components but got {} in function '{}'",
                current_function.arguments.len(),
                destructuring.components.len(),
                program.var_name(function_id),
            ));
        }

        for (index, component) in destructuring.components.iter().enumerate() {
            let argument = &current_function.arguments[index];
            match component {
                DestructuringComponent::Identifier(identifier)
                    if *identifier != WILDCARD_ID =>
                {
                    branch_environment.bindings.insert(
                        *identifier,
                        TypeEnvironmentBinding::MonomorphicType(Rc::clone(&argument_types[index])),
                    );
                }
                DestructuringComponent::Destructuring(destructuring) => {
                    let (type_definition, variant) = {
                        let definition = program.types.get(&argument.typing.id());
                        if definition.is_none() {
                            return Err(format!(
                                "Cannot find type '{}' for argument '{}' of function '{}' when destructuring '{}'",
                                program.var_name(&argument.typing.id()),
                                program.var_name(&argument.identifier),
                                program.var_name(function_id),
                                program.var_name(&destructuring.0),
                            ));
                        }
                        let definition = definition.unwrap();
                        let variant = definition.variants.get(&destructuring.0);
                        if variant.is_none() {
                            return Err(format!(
                                "Cannot find variant '{}' for type '{}' in function '{}'",
                                program.var_name(&destructuring.0),
                                program.var_name(&argument.typing.id()),
                                program.var_name(function_id)
                            ));
                        }
                        (Rc::clone(&definition.def), Rc::clone(variant.unwrap()))
                    };

                    let mut fresh_to_declared = IntMap::default();
                    let instantiated_definition = instantiate_type_variables(
                        &type_definition,
                        None,
                        program,
                        inference_state,
                        &mut fresh_to_declared,
                    );

                    match variant.as_ref() {
                        TypeVariant::Constant(name) => {
                            if destructuring.1.len() != 0 {
                                return Err(format!(
                                    "Variant '{name}' for type '{}' expects 0 components but got {} in function '{}'",
                                    program.var_name(&argument.typing.id()),
                                    destructuring.1.len(),
                                    program.var_name(function_id)
                                ));
                            }
                        }
                        TypeVariant::Cartesian(name, component_types) => {
                            if component_types.len() != destructuring.1.len() {
                                return Err(format!(
                                    "Variant '{name}' for type '{}' expects {} components but got {} in function '{}'",
                                    program.var_name(&argument.typing.id()),
                                    component_types.len(),
                                    destructuring.1.len(),
                                    program.var_name(function_id)
                                ));
                            }

                            if inference_state
                                .unify_types(&argument_types[index], &instantiated_definition, program)
                                .is_err()
                            {
                                return Err(format!(
                                    "Typing error: {} is not subtype of {}",
                                    argument.typing.full_repr(&program.identifier_id_map),
                                    type_definition.full_repr(&program.identifier_id_map),
                                ));
                            }

                            for (k, inner_component) in destructuring.1.iter().enumerate() {
                                match inner_component {
                                    DestructuringComponent::Identifier(identifier)
                                        if *identifier != WILDCARD_ID =>
                                    {
                                        let instantiated_component = instantiate_type_variables(
                                            &component_types[k],
                                            None,
                                            program,
                                            inference_state,
                                            &mut fresh_to_declared,
                                        );
                                        branch_environment.bindings.insert(
                                            *identifier,
                                            TypeEnvironmentBinding::MonomorphicType(
                                                inference_state.resolve_type(&instantiated_component),
                                            ),
                                        );
                                    }
                                    _ => {}
                                }
                            }
                        }
                    }
                }
                _ => {}
            }
        }

        let branch_type = infer_expression_type_in_environment(
            expression,
            program,
            type_info,
            &branch_environment,
            inference_state,
            external_type_variable_ids,
            function_id,
        )?;
        branch_types.push(branch_type);
    }

    let mut unified_branch_type: Option<RcType> = None;
    for branch_type in &branch_types {
        if inference_state.resolve_type(branch_type).is_undecided() {
            continue;
        }
        match &unified_branch_type {
            None => unified_branch_type = Some(Rc::clone(branch_type)),
            Some(previous_branch_type) => {
                if inference_state
                    .unify_types(previous_branch_type, branch_type, program)
                    .is_err()
                {
                    return Err(format!(
                        "Function '{}' has matched patterns with different types: {:?}",
                        program.var_name(function_id),
                        branch_types
                    ));
                }
            }
        }
    }

    let return_type = match unified_branch_type {
        Some(return_type) => fully_resolve_type(&return_type, &inference_state),
        None => {
            return Err(format!(
                "Cannot infer type of function {}, possibly infinite recursion?",
                program.var_name(function_id),
            ))
        }
    };

    Ok(Rc::new(Type::create_function_type(
        &mut program.identifier_id_map,
        argument_types.to_vec(),
        return_type,
        Some(Rc::new(type_environment.monomorphic_snapshot(inference_state))),
    )))
}

#[cfg(test)]
mod tests {
    use std::collections::HashSet;

    use super::*;
    use crate::compiler::{
        identifier_map::{LIST_ID, REPL_ID},
        internal_repr::{
            Destructuring, DispatchDefinition, FunctionArgument, FunctionCall, InfixDefinition,
            Pattern,
        },
        optimiser::desugar_infixes,
    };

    fn test_program() -> (Program, TypeInfo) {
        (Program::new(), TypeInfo::new())
    }

    fn identifier_id(program: &mut Program, name: &str) -> IdentifierId {
        program.identifier_id_map.get_id(&Rc::new(name.to_string()))
    }

    fn function_call_expression(
        function_id: IdentifierId,
        arguments: Vec<Rc<Expression>>,
    ) -> Rc<Expression> {
        Rc::new(Expression::FunctionCall(FunctionCall {
            id: function_id,
            arguments,
            is_infix: false,
        }))
    }

    fn infer_in_repl_scope(
        expression: &Expression,
        program: &mut Program,
        type_info: &TypeInfo,
    ) -> Result<RcType, String> {
        infer_expression_type(
            expression,
            program,
            type_info,
            &type_info.constant_types,
            &HashSet::new(),
            &REPL_ID,
        )
    }

    #[test]
    fn test_literal_expressions_get_primitive_types() {
        let (mut program, type_info) = test_program();
        assert_eq!(
            infer_in_repl_scope(&Expression::Integer(1), &mut program, &type_info)
                .unwrap()
                .full_repr(&program.identifier_id_map)
                .as_str(),
            "Int"
        );
        assert_eq!(
            infer_in_repl_scope(&Expression::Float(1.5), &mut program, &type_info)
                .unwrap()
                .full_repr(&program.identifier_id_map)
                .as_str(),
            "Float"
        );
        assert_eq!(
            infer_in_repl_scope(&Expression::String(Rc::new("s".to_string())), &mut program, &type_info)
                .unwrap()
                .full_repr(&program.identifier_id_map)
                .as_str(),
            "String"
        );
    }

    #[test]
    fn test_unify_binds_unbound_type_variable_to_concrete_type() {
        let (mut program, _type_info) = test_program();
        let mut inference_state = InferenceState::new();
        let type_variable = inference_state.fresh_type_variable(&mut program);
        let int_type = Rc::new(Type::PrimitiveType(INT_ID));
        inference_state
            .unify_types(&type_variable, &int_type, &mut program)
            .unwrap();
        assert_eq!(
            inference_state.resolve_type(&type_variable).id(),
            INT_ID
        );
    }

    #[test]
    fn test_unify_detects_occurs_check_cycle() {
        let (mut program, _type_info) = test_program();
        let mut inference_state = InferenceState::new();
        let type_variable = inference_state.fresh_type_variable(&mut program);
        let type_containing_variable =
            Rc::new(Type::CompositeType(LIST_ID, vec![Rc::clone(&type_variable)]));
        let result = inference_state.unify_types(&type_variable, &type_containing_variable, &mut program);
        assert!(result.is_err());
    }

    #[test]
    fn test_unify_rejects_mismatched_primitive_types() {
        let (mut program, _type_info) = test_program();
        let mut inference_state = InferenceState::new();
        let result = inference_state.unify_types(
            &Rc::new(Type::PrimitiveType(INT_ID)),
            &Rc::new(Type::PrimitiveType(FLOAT_ID)),
            &mut program,
        );
        assert!(result.is_err());
    }

    #[test]
    fn test_unify_unifies_composite_types_component_wise() {
        let (mut program, _type_info) = test_program();
        let mut inference_state = InferenceState::new();
        let type_variable = inference_state.fresh_type_variable(&mut program);
        let list_of_variable = Rc::new(Type::CompositeType(
            LIST_ID,
            vec![Rc::clone(&type_variable)],
        ));
        let list_of_int = Rc::new(Type::CompositeType(
            LIST_ID,
            vec![Rc::new(Type::PrimitiveType(INT_ID))],
        ));
        inference_state
            .unify_types(&list_of_variable, &list_of_int, &mut program)
            .unwrap();
        assert_eq!(inference_state.resolve_type(&type_variable).id(), INT_ID);
    }

    #[test]
    fn test_undecided_unifies_with_any_type_without_binding() {
        let (mut program, _type_info) = test_program();
        let mut inference_state = InferenceState::new();
        let undecided = Rc::new(Type::Undecided);
        inference_state
            .unify_types(&undecided, &Rc::new(Type::PrimitiveType(INT_ID)), &mut program)
            .unwrap();
        assert!(inference_state.type_variable_bindings.is_empty());
    }

    #[test]
    fn test_fresh_type_variables_get_distinct_identifiers() {
        let (mut program, _type_info) = test_program();
        let mut inference_state = InferenceState::new();
        let first = inference_state.fresh_type_variable(&mut program);
        let second = inference_state.fresh_type_variable(&mut program);
        assert_ne!(first.id(), second.id());
        assert!(program.identifier_id_map.get_identifier(&first.id()).is_some());
        assert!(program.identifier_id_map.get_identifier(&second.id()).is_some());
    }

    #[test]
    fn test_instantiating_a_scheme_produces_fresh_type_variables_on_every_use() {
        let (mut program, _type_info) = test_program();
        let mut inference_state = InferenceState::new();
        let type_parameter = identifier_id(&mut program, "'T");
        let type_scheme = TypeScheme {
            quantified_type_variable_ids: HashSet::from([type_parameter]),
            type_expression: Rc::new(Type::create_function_type(
                &mut program.identifier_id_map,
                vec![Rc::new(Type::UnboundTypeVariable(type_parameter))],
                Rc::new(Type::UnboundTypeVariable(type_parameter)),
                None,
            )),
        };

        let mut first_fresh_to_declared = IntMap::default();
        let first_instantiation = instantiate_type_scheme(
            &type_scheme,
            &mut program,
            &mut inference_state,
            &mut first_fresh_to_declared,
        );
        let mut second_fresh_to_declared = IntMap::default();
        let second_instantiation = instantiate_type_scheme(
            &type_scheme,
            &mut program,
            &mut inference_state,
            &mut second_fresh_to_declared,
        );

        let first_argument_id = match first_instantiation.as_ref() {
            Type::FunctionType(_, first_arguments, _, _) => first_arguments[0].id(),
            _ => panic!("expected a function type"),
        };
        let second_argument_id = match second_instantiation.as_ref() {
            Type::FunctionType(_, second_arguments, _, _) => second_arguments[0].id(),
            _ => panic!("expected a function type"),
        };
        assert_ne!(first_argument_id, second_argument_id);
        assert_eq!(
            first_fresh_to_declared.get(&first_argument_id),
            Some(&type_parameter)
        );
        assert_eq!(
            second_fresh_to_declared.get(&second_argument_id),
            Some(&type_parameter)
        );
    }

    #[test]
    fn test_generalization_does_not_quantify_variables_free_in_the_environment() {
        let (mut program, _type_info) = test_program();
        let inference_state = InferenceState::new();
        let type_parameter_p = identifier_id(&mut program, "'P");
        let type_parameter_t = identifier_id(&mut program, "'T");

        let mut type_environment = TypeEnvironment::new(&TypeInfo::new());
        type_environment.bindings.insert(
            identifier_id(&mut program, "x"),
            TypeEnvironmentBinding::MonomorphicType(Rc::new(Type::UnboundTypeVariable(
                type_parameter_p,
            ))),
        );

        let type_expression = Rc::new(Type::create_function_type(
            &mut program.identifier_id_map,
            vec![
                Rc::new(Type::UnboundTypeVariable(type_parameter_p)),
                Rc::new(Type::UnboundTypeVariable(type_parameter_t)),
            ],
            Rc::new(Type::PrimitiveType(INT_ID)),
            None,
        ));

        let type_scheme = generalize_type_scheme(
            &type_expression,
            &type_environment,
            &HashSet::new(),
            &inference_state,
        );
        assert!(!type_scheme.quantified_type_variable_ids.contains(&type_parameter_p));
        assert!(type_scheme.quantified_type_variable_ids.contains(&type_parameter_t));
    }

    #[test]
    fn test_monomorphic_function_definition_and_call() {
        let (mut program, type_info) = test_program();
        let x = identifier_id(&mut program, "x");
        let function_id = identifier_id(&mut program, "double");
        let definition = Rc::new(FunctionDefinition {
            id: function_id,
            arguments: vec![FunctionArgument {
                identifier: x,
                typing: Rc::new(Type::PrimitiveType(INT_ID)),
            }],
            bodies: vec![(Pattern::empty(), Rc::new(Expression::Identifier(x)))],
        });
        program.functions.insert(function_id, Rc::clone(&definition));

        let function_type =
            infer_function_definition_type(&mut program, &type_info, &definition, None).unwrap();
        assert_eq!(
            function_type.full_repr(&program.identifier_id_map).as_str(),
            "(Int) -> Int"
        );

        let call = function_call_expression(function_id, vec![Rc::new(Expression::Integer(2))]);
        assert_eq!(
            infer_in_repl_scope(&call, &mut program, &type_info)
                .unwrap()
                .full_repr(&program.identifier_id_map)
                .as_str(),
            "Int"
        );
    }

    #[test]
    fn test_parametrised_function_is_instantiated_per_call_within_one_expression() {
        let (mut program, type_info) = test_program();
        let x = identifier_id(&mut program, "x");
        let type_parameter = identifier_id(&mut program, "'T");
        let function_id = identifier_id(&mut program, "identity");
        let definition = FunctionDefinition {
            id: function_id,
            arguments: vec![FunctionArgument {
                identifier: x,
                typing: Rc::new(Type::UnboundTypeVariable(type_parameter)),
            }],
            bodies: vec![(Pattern::empty(), Rc::new(Expression::Identifier(x)))],
        };
        program.functions.insert(function_id, Rc::new(definition));

        let a = identifier_id(&mut program, "a");
        let b = identifier_id(&mut program, "b");
        let with_block = Rc::new(Expression::WithBlock(
            vec![
                (
                    a,
                    function_call_expression(function_id, vec![Rc::new(Expression::Integer(1))]),
                ),
                (
                    b,
                    function_call_expression(function_id, vec![Rc::new(Expression::Float(2.2))]),
                ),
            ],
            Rc::new(Expression::Integer(0)),
        ));

        assert_eq!(
            infer_in_repl_scope(&with_block, &mut program, &type_info)
                .unwrap()
                .full_repr(&program.identifier_id_map)
                .as_str(),
            "Int"
        );
    }

    #[test]
    fn test_call_site_reports_argument_type_mismatch() {
        let (mut program, type_info) = test_program();
        let x = identifier_id(&mut program, "x");
        let function_id = identifier_id(&mut program, "identity_int");
        let definition = FunctionDefinition {
            id: function_id,
            arguments: vec![FunctionArgument {
                identifier: x,
                typing: Rc::new(Type::PrimitiveType(INT_ID)),
            }],
            bodies: vec![(Pattern::empty(), Rc::new(Expression::Identifier(x)))],
        };
        program.functions.insert(function_id, Rc::new(definition));

        let call = function_call_expression(function_id, vec![Rc::new(Expression::Float(2.2))]);
        let error = infer_in_repl_scope(&call, &mut program, &type_info).unwrap_err();
        assert_eq!(
            error,
            "Argument 1 in function 'identity_int' in caller 'REPL' expects type Int (bound to Int) but Float (bound to Float) was provided"
        );
    }

    #[test]
    fn test_call_site_reports_arity_mismatch() {
        let (mut program, type_info) = test_program();
        let x = identifier_id(&mut program, "x");
        let function_id = identifier_id(&mut program, "identity_int");
        let definition = FunctionDefinition {
            id: function_id,
            arguments: vec![FunctionArgument {
                identifier: x,
                typing: Rc::new(Type::PrimitiveType(INT_ID)),
            }],
            bodies: vec![(Pattern::empty(), Rc::new(Expression::Identifier(x)))],
        };
        program.functions.insert(function_id, Rc::new(definition));

        let call = function_call_expression(function_id, vec![]);
        let error = infer_in_repl_scope(&call, &mut program, &type_info).unwrap_err();
        assert_eq!(
            error,
            "Function 'identity_int' in caller 'REPL' expects 1 arguments but 0 were provided"
        );
    }

    #[test]
    fn test_call_site_argument_error_is_reported_before_function_body_error() {
        let (mut program, type_info) = test_program();
        let x = identifier_id(&mut program, "x");
        let y = identifier_id(&mut program, "y");
        let type_parameter = identifier_id(&mut program, "'T");
        let iadd_id = identifier_id(&mut program, "iadd");
        let test_id = identifier_id(&mut program, "test");

        let test_definition = FunctionDefinition {
            id: test_id,
            arguments: vec![
                FunctionArgument {
                    identifier: x,
                    typing: Rc::new(Type::UnboundTypeVariable(type_parameter)),
                },
                FunctionArgument {
                    identifier: y,
                    typing: Rc::new(Type::UnboundTypeVariable(type_parameter)),
                },
            ],
            bodies: vec![(
                Pattern::empty(),
                function_call_expression(
                    iadd_id,
                    vec![Rc::new(Expression::Identifier(x)), Rc::new(Expression::Identifier(y))],
                ),
            )],
        };
        program.functions.insert(test_id, Rc::new(test_definition));

        let call = function_call_expression(
            test_id,
            vec![Rc::new(Expression::Float(2.2)), Rc::new(Expression::Integer(1))],
        );
        let error = infer_in_repl_scope(&call, &mut program, &type_info).unwrap_err();
        assert_eq!(
            error,
            "Argument 2 in function 'test' in caller 'REPL' expects type Float (bound to 'T) but Int (bound to Int) was provided"
        );
    }

    #[test]
    fn test_undefined_identifier_error_lists_known_bindings() {
        let (mut program, type_info) = test_program();
        let missing = identifier_id(&mut program, "missing_identifier");
        let error =
            infer_in_repl_scope(&Expression::Identifier(missing), &mut program, &type_info)
                .unwrap_err();
        assert!(error.starts_with("Undefined identifier 'missing_identifier' in function 'REPL', known '["));
        assert!(error.contains("(\"Undecided\", \"Undecided\")"));
        assert!(error.contains("(\"Void\", \"Void\")"));
        assert!(error.contains("(\"true\", \"Bool\")"));
        assert!(error.contains("(\"false\", \"Bool\")"));
    }

    #[test]
    fn test_infix_tagged_call_to_undefined_infix_error() {
        let (mut program, type_info) = test_program();
        let u = identifier_id(&mut program, "u");
        let call = Rc::new(Expression::FunctionCall(FunctionCall {
            id: u,
            arguments: vec![Rc::new(Expression::Integer(7))],
            is_infix: true,
        }));
        let error = infer_in_repl_scope(&call, &mut program, &type_info).unwrap_err();
        assert_eq!(error, "Infix 'u' is not defined in function 'REPL'");
    }

    #[test]
    fn test_if_condition_must_be_boolean() {
        let (mut program, type_info) = test_program();
        let if_expression = Rc::new(Expression::If(
            Rc::new(Expression::Integer(1)),
            Rc::new(Expression::Integer(2)),
            Rc::new(Expression::Integer(3)),
        ));
        let error = infer_in_repl_scope(&if_expression, &mut program, &type_info).unwrap_err();
        assert_eq!(error, "If condition must be boolean but got 'Int'");
    }

    #[test]
    fn test_if_branches_must_have_same_type() {
        let (mut program, type_info) = test_program();
        let if_expression = Rc::new(Expression::If(
            Rc::new(Expression::Identifier(TRUE_ID)),
            Rc::new(Expression::Integer(2)),
            Rc::new(Expression::String(Rc::new("s".to_string()))),
        ));
        let error = infer_in_repl_scope(&if_expression, &mut program, &type_info).unwrap_err();
        assert_eq!(
            error,
            "If branches must have same type but got 'Int' and 'String'"
        );
    }

    #[test]
    fn test_cast_incompatible_types_error() {
        let (mut program, type_info) = test_program();
        let cast = Rc::new(Expression::Cast(
            Rc::new(Expression::Integer(1)),
            Rc::new(Type::PrimitiveType(FLOAT_ID)),
        ));
        let error = infer_in_repl_scope(&cast, &mut program, &type_info).unwrap_err();
        assert_eq!(error, "Cannot cast Int as Float");
    }

    #[test]
    fn test_type_constructor_field_type_error() {
        let (mut program, mut type_info) = test_program();
        let a = identifier_id(&mut program, "A");
        let a_variant = identifier_id(&mut program, "A");
        let mut variants = IntMap::default();
        variants.insert(
            a_variant,
            Rc::new(TypeVariant::Cartesian(
                "A".to_string(),
                vec![Rc::new(Type::PrimitiveType(INT_ID))],
            )),
        );
        let definition = TypeDefinition {
            def: Rc::new(Type::PrimitiveType(a)),
            variants,
        };
        program.types.insert(a, definition.clone());
        type_info.add_user_type(a, &definition);

        let constructor = Rc::new(Expression::TypeConstructor(
            a,
            a_variant,
            vec![Rc::new(Expression::Float(0.5))],
        ));
        let error = infer_in_repl_scope(&constructor, &mut program, &type_info).unwrap_err();
        assert_eq!(
            error,
            "Expecting Int in constructor for A::A but got Float"
        );
    }

    #[test]
    fn test_type_constructor_instantiates_parameters_per_occurrence() {
        let (mut program, mut type_info) = test_program();
        let list = LIST_ID;
        let type_parameter = identifier_id(&mut program, "'T");
        let empty_variant = identifier_id(&mut program, "Empty");
        let list_variant = identifier_id(&mut program, "List");

        let mut variants = IntMap::default();
        variants.insert(
            empty_variant,
            Rc::new(TypeVariant::Constant("Empty".to_string())),
        );
        variants.insert(
            list_variant,
            Rc::new(TypeVariant::Cartesian(
                "List".to_string(),
                vec![
                    Rc::new(Type::UnboundTypeVariable(type_parameter)),
                    Rc::new(Type::CompositeType(
                        list,
                        vec![Rc::new(Type::UnboundTypeVariable(type_parameter))],
                    )),
                ],
            )),
        );
        let definition = TypeDefinition {
            def: Rc::new(Type::CompositeType(
                list,
                vec![Rc::new(Type::UnboundTypeVariable(type_parameter))],
            )),
            variants,
        };
        program.types.insert(list, definition.clone());
        type_info.add_user_type(list, &definition);

        // List::List(1, List::Empty()) : List[Int]
        let constructor = Rc::new(Expression::TypeConstructor(
            list,
            list_variant,
            vec![
                Rc::new(Expression::Integer(1)),
                Rc::new(Expression::TypeConstructor(list, empty_variant, vec![])),
            ],
        ));
        assert_eq!(
            infer_in_repl_scope(&constructor, &mut program, &type_info)
                .unwrap()
                .full_repr(&program.identifier_id_map)
                .as_str(),
            "List[Int]"
        );

        let float_constructor = Rc::new(Expression::TypeConstructor(
            list,
            list_variant,
            vec![
                Rc::new(Expression::Float(1.5)),
                Rc::new(Expression::TypeConstructor(list, empty_variant, vec![])),
            ],
        ));
        assert_eq!(
            infer_in_repl_scope(&float_constructor, &mut program, &type_info)
                .unwrap()
                .full_repr(&program.identifier_id_map)
                .as_str(),
            "List[Float]"
        );
    }

    #[test]
    fn test_pattern_matched_function_binds_destructured_variant_components() {
        let (mut program, mut type_info) = test_program();
        let maybe = identifier_id(&mut program, "Maybe");
        let nothing_variant = identifier_id(&mut program, "Nothing");
        let just_variant = identifier_id(&mut program, "Just");
        let type_parameter = identifier_id(&mut program, "'T");
        let m = identifier_id(&mut program, "m");
        let value = identifier_id(&mut program, "value");
        let function_id = identifier_id(&mut program, "get");

        let mut variants = IntMap::default();
        variants.insert(
            nothing_variant,
            Rc::new(TypeVariant::Constant("Nothing".to_string())),
        );
        variants.insert(
            just_variant,
            Rc::new(TypeVariant::Cartesian(
                "Just".to_string(),
                vec![Rc::new(Type::UnboundTypeVariable(type_parameter))],
            )),
        );
        let definition = TypeDefinition {
            def: Rc::new(Type::CompositeType(
                maybe,
                vec![Rc::new(Type::UnboundTypeVariable(type_parameter))],
            )),
            variants,
        };
        program.types.insert(maybe, definition.clone());
        type_info.add_user_type(maybe, &definition);

        let function_definition = FunctionDefinition {
            id: function_id,
            arguments: vec![FunctionArgument {
                identifier: m,
                typing: Rc::new(Type::CompositeType(
                    maybe,
                    vec![Rc::new(Type::UnboundTypeVariable(type_parameter))],
                )),
            }],
            bodies: vec![
                (
                    Pattern::new(vec![DestructuringComponent::Destructuring(Destructuring(
                        nothing_variant,
                        vec![],
                    ))]),
                    Rc::new(Expression::Integer(0)),
                ),
                (
                    Pattern::new(vec![DestructuringComponent::Destructuring(Destructuring(
                        just_variant,
                        vec![DestructuringComponent::Identifier(value)],
                    ))]),
                    Rc::new(Expression::Identifier(value)),
                ),
            ],
        };

        let function_type =
            infer_function_definition_type(&mut program, &type_info, &function_definition, None)
                .unwrap();
        assert_eq!(
            function_type.full_repr(&program.identifier_id_map).as_str(),
            "(Maybe['T]) -> Int"
        );
    }

    #[test]
    fn test_polymorphic_call_return_type_resolves_to_declared_parameter() {
        let (mut program, mut type_info) = test_program();
        let list = LIST_ID;
        let type_parameter = identifier_id(&mut program, "'T");
        let empty_variant = identifier_id(&mut program, "Empty");
        let list_variant = identifier_id(&mut program, "List");

        let mut variants = IntMap::default();
        variants.insert(
            empty_variant,
            Rc::new(TypeVariant::Constant("Empty".to_string())),
        );
        variants.insert(
            list_variant,
            Rc::new(TypeVariant::Cartesian(
                "List".to_string(),
                vec![
                    Rc::new(Type::UnboundTypeVariable(type_parameter)),
                    Rc::new(Type::CompositeType(
                        list,
                        vec![Rc::new(Type::UnboundTypeVariable(type_parameter))],
                    )),
                ],
            )),
        );
        let definition = TypeDefinition {
            def: Rc::new(Type::CompositeType(
                list,
                vec![Rc::new(Type::UnboundTypeVariable(type_parameter))],
            )),
            variants,
        };
        program.types.insert(list, definition.clone());
        type_info.add_user_type(list, &definition);

        let empty_id = identifier_id(&mut program, "empty");
        let cons_id = identifier_id(&mut program, "cons");
        let singleton_id = identifier_id(&mut program, "singleton");
        let x = identifier_id(&mut program, "x");
        let xs = identifier_id(&mut program, "xs");

        // fn empty -> List::Empty()
        let empty_definition = Rc::new(FunctionDefinition {
            id: empty_id,
            arguments: vec![],
            bodies: vec![(
                Pattern::empty(),
                Rc::new(Expression::TypeConstructor(list, empty_variant, vec![])),
            )],
        });

        // fn cons x:'T xs:List['T] -> List::List(x xs)
        let cons_definition = Rc::new(FunctionDefinition {
            id: cons_id,
            arguments: vec![
                FunctionArgument {
                    identifier: x,
                    typing: Rc::new(Type::UnboundTypeVariable(type_parameter)),
                },
                FunctionArgument {
                    identifier: xs,
                    typing: Rc::new(Type::CompositeType(
                        list,
                        vec![Rc::new(Type::UnboundTypeVariable(type_parameter))],
                    )),
                },
            ],
            bodies: vec![(
                Pattern::empty(),
                Rc::new(Expression::TypeConstructor(
                    list,
                    list_variant,
                    vec![
                        Rc::new(Expression::Identifier(x)),
                        Rc::new(Expression::Identifier(xs)),
                    ],
                )),
            )],
        });

        program.functions.insert(empty_id, Rc::clone(&empty_definition));
        program.functions.insert(cons_id, Rc::clone(&cons_definition));

        // fn singleton x:'T -> cons(x, empty())
        let singleton_definition = FunctionDefinition {
            id: singleton_id,
            arguments: vec![FunctionArgument {
                identifier: x,
                typing: Rc::new(Type::UnboundTypeVariable(type_parameter)),
            }],
            bodies: vec![(
                Pattern::empty(),
                function_call_expression(
                    cons_id,
                    vec![
                        Rc::new(Expression::Identifier(x)),
                        function_call_expression(empty_id, vec![]),
                    ],
                ),
            )],
        };

        let empty_type =
            infer_function_definition_type(&mut program, &type_info, &empty_definition, None)
                .unwrap();
        let cons_type =
            infer_function_definition_type(&mut program, &type_info, &cons_definition, None)
                .unwrap();
        let singleton_type =
            infer_function_definition_type(&mut program, &type_info, &singleton_definition, None)
                .unwrap();
        println!("empty: {}", empty_type.full_repr(&program.identifier_id_map));
        println!("cons: {}", cons_type.full_repr(&program.identifier_id_map));
        println!(
            "singleton: {}",
            singleton_type.full_repr(&program.identifier_id_map)
        );

        assert_eq!(
            singleton_type.full_repr(&program.identifier_id_map).as_str(),
            "('T) -> List['T]"
        );
    }

    #[test]
    fn test_recursive_call_type_is_undecided_and_absorbed_by_other_branches() {
        let (mut program, type_info) = test_program();
        let x = identifier_id(&mut program, "x");
        let function_id = identifier_id(&mut program, "count");

        let definition = FunctionDefinition {
            id: function_id,
            arguments: vec![FunctionArgument {
                identifier: x,
                typing: Rc::new(Type::PrimitiveType(INT_ID)),
            }],
            bodies: vec![
                (
                    Pattern::new(vec![DestructuringComponent::Identifier(x)]),
                    Rc::new(Expression::Integer(0)),
                ),
                (
                    Pattern::new(vec![DestructuringComponent::Identifier(x)]),
                    function_call_expression(function_id, vec![Rc::new(Expression::Identifier(x))]),
                ),
            ],
        };

        let function_type =
            infer_function_definition_type(&mut program, &type_info, &definition, None).unwrap();
        assert_eq!(
            function_type.full_repr(&program.identifier_id_map).as_str(),
            "(Int) -> Int"
        );
    }

    #[test]
    fn test_lambda_type_captures_environment() {
        let (mut program, type_info) = test_program();
        let x = identifier_id(&mut program, "x");
        let lambda = Rc::new(FunctionDefinition {
            id: identifier_id(&mut program, "lambda"),
            arguments: vec![FunctionArgument {
                identifier: x,
                typing: Rc::new(Type::PrimitiveType(INT_ID)),
            }],
            bodies: vec![(Pattern::empty(), Rc::new(Expression::Identifier(x)))],
        });
        let lambda_expression = Rc::new(Expression::LambdaExpression(lambda));
        let lambda_type = infer_in_repl_scope(&lambda_expression, &mut program, &type_info).unwrap();
        match lambda_type.as_ref() {
            Type::FunctionType(_, arguments, return_type, captures) => {
                assert_eq!(arguments.len(), 1);
                assert_eq!(return_type.id(), INT_ID);
                assert!(captures.is_some());
                assert!(captures.as_ref().unwrap().contains_key(&x));
            }
            _ => panic!("expected a function type"),
        }
    }

    #[test]
    fn test_non_function_binding_is_not_callable() {
        let (mut program, type_info) = test_program();
        let not_a_function = identifier_id(&mut program, "not_a_function");
        let with_block = Rc::new(Expression::WithBlock(
            vec![(
                not_a_function,
                Rc::new(Expression::Integer(1)),
            )],
            function_call_expression(not_a_function, vec![]),
        ));
        let error = infer_in_repl_scope(&with_block, &mut program, &type_info).unwrap_err();
        assert_eq!(
            error,
            "'not_a_function' with type 'Int is not callable"
        );
    }

    #[test]
    fn test_dispatch_selects_branch_by_argument_type() {
        let (mut program, type_info) = test_program();
        let dispatch_id = identifier_id(&mut program, "describe");
        let a = identifier_id(&mut program, "a");
        let b = identifier_id(&mut program, "b");

        program.dispatches.insert(
            dispatch_id,
            Rc::new(DispatchDefinition {
                id: dispatch_id,
                arguments: vec![a, b],
                bodies: vec![
                    (
                        Pattern::new(vec![
                            DestructuringComponent::Identifier(INT_ID),
                            DestructuringComponent::Identifier(STRING_ID),
                        ]),
                        Rc::new(Expression::Identifier(a)),
                    ),
                    (
                        Pattern::new(vec![
                            DestructuringComponent::Identifier(WILDCARD_ID),
                            DestructuringComponent::Identifier(INT_ID),
                        ]),
                        Rc::new(Expression::Identifier(b)),
                    ),
                ],
            }),
        );

        let call = function_call_expression(
            dispatch_id,
            vec![Rc::new(Expression::Integer(1)), Rc::new(Expression::String(Rc::new("s".to_string())))],
        );
        assert_eq!(
            infer_in_repl_scope(&call, &mut program, &type_info)
                .unwrap()
                .full_repr(&program.identifier_id_map)
                .as_str(),
            "Int"
        );

        let unmatched_call = function_call_expression(
            dispatch_id,
            vec![Rc::new(Expression::Float(1.5)), Rc::new(Expression::Float(2.5))],
        );
        let error = infer_in_repl_scope(&unmatched_call, &mut program, &type_info).unwrap_err();
        assert_eq!(
            error,
            "Dispatch 'describe' is not defined for arguments 'Float, Float'"
        );
    }

    fn infix_call_expression(
        function_id: IdentifierId,
        arguments: Vec<Rc<Expression>>,
    ) -> Rc<Expression> {
        Rc::new(Expression::FunctionCall(FunctionCall {
            id: function_id,
            arguments,
            is_infix: true,
        }))
    }

    fn sum_dispatch_program() -> (Program, TypeInfo) {
        let (mut program, type_info) = test_program();
        let plus = identifier_id(&mut program, "+");
        let x = identifier_id(&mut program, "x");
        let y = identifier_id(&mut program, "y");

        program.dispatches.insert(
            plus,
            Rc::new(DispatchDefinition {
                id: plus,
                arguments: vec![x, y],
                bodies: vec![
                    (
                        Pattern::new(vec![
                            DestructuringComponent::Identifier(INT_ID),
                            DestructuringComponent::Identifier(INT_ID),
                        ]),
                        Rc::new(Expression::Integer(3)),
                    ),
                    (
                        Pattern::new(vec![
                            DestructuringComponent::Identifier(FLOAT_ID),
                            DestructuringComponent::Identifier(FLOAT_ID),
                        ]),
                        Rc::new(Expression::Float(3.5)),
                    ),
                    (
                        Pattern::new(vec![
                            DestructuringComponent::Identifier(STRING_ID),
                            DestructuringComponent::Identifier(STRING_ID),
                        ]),
                        Rc::new(Expression::String(Rc::new("ss".to_string()))),
                    ),
                ],
            }),
        );
        program.infixes.insert(
            plus,
            Rc::new(InfixDefinition {
                op: plus,
                function_name: plus,
            }),
        );

        (program, type_info)
    }

    #[test]
    fn test_infix_dispatch_call_desugars_to_plain_dispatch_call() {
        let (mut program, type_info) = sum_dispatch_program();
        let plus = identifier_id(&mut program, "+");

        let call = infix_call_expression(
            plus,
            vec![Rc::new(Expression::Integer(1)), Rc::new(Expression::Integer(2))],
        );
        let desugared = desugar_infixes(&program, &call);
        match desugared.as_ref() {
            Expression::FunctionCall(function_call) => {
                assert!(!function_call.is_infix);
                assert_eq!(function_call.id, plus);
            }
            other => panic!("expected a function call, got {:?}", other),
        }

        assert_eq!(
            infer_in_repl_scope(&desugared, &mut program, &type_info)
                .unwrap()
                .full_repr(&program.identifier_id_map)
                .as_str(),
            "Int"
        );
    }

    #[test]
    fn test_infix_dispatch_selects_branch_by_argument_type() {
        let (mut program, type_info) = sum_dispatch_program();
        let plus = identifier_id(&mut program, "+");

        let float_call = desugar_infixes(
            &program,
            &infix_call_expression(
                plus,
                vec![Rc::new(Expression::Float(1.5)), Rc::new(Expression::Float(2.5))],
            ),
        );
        assert_eq!(
            infer_in_repl_scope(&float_call, &mut program, &type_info)
                .unwrap()
                .full_repr(&program.identifier_id_map)
                .as_str(),
            "Float"
        );

        let string_call = desugar_infixes(
            &program,
            &infix_call_expression(
                plus,
                vec![
                    Rc::new(Expression::String(Rc::new("a".to_string()))),
                    Rc::new(Expression::String(Rc::new("b".to_string()))),
                ],
            ),
        );
        assert_eq!(
            infer_in_repl_scope(&string_call, &mut program, &type_info)
                .unwrap()
                .full_repr(&program.identifier_id_map)
                .as_str(),
            "String"
        );

        let unmatched_call = desugar_infixes(
            &program,
            &infix_call_expression(
                plus,
                vec![Rc::new(Expression::Integer(1)), Rc::new(Expression::Float(2.5))],
            ),
        );
        let error = infer_in_repl_scope(&unmatched_call, &mut program, &type_info).unwrap_err();
        assert_eq!(
            error,
            "Dispatch '+' is not defined for arguments 'Int, Float'"
        );
    }

    #[test]
    fn test_prefix_call_to_infix_dispatch_matches_infix() {
        let (mut program, type_info) = sum_dispatch_program();
        let plus = identifier_id(&mut program, "+");

        let prefix_call = function_call_expression(
            plus,
            vec![Rc::new(Expression::Integer(1)), Rc::new(Expression::Integer(2))],
        );
        assert_eq!(
            infer_in_repl_scope(&prefix_call, &mut program, &type_info)
                .unwrap()
                .full_repr(&program.identifier_id_map)
                .as_str(),
            "Int"
        );
    }

    #[test]
    fn test_unresolved_infix_call_reports_error() {
        let (mut program, type_info) = sum_dispatch_program();
        let unknown = identifier_id(&mut program, "%");

        let call = desugar_infixes(
            &program,
            &infix_call_expression(
                unknown,
                vec![Rc::new(Expression::Integer(1)), Rc::new(Expression::Integer(2))],
            ),
        );
        match call.as_ref() {
            Expression::FunctionCall(function_call) => {
                // An unresolved tagged call keeps its tag for the type checker.
                assert!(function_call.is_infix);
            }
            other => panic!("expected a function call, got {:?}", other),
        }

        let error = infer_in_repl_scope(&call, &mut program, &type_info).unwrap_err();
        assert_eq!(
            error,
            "Infix '%' is not defined in function 'REPL'"
        );
    }
}