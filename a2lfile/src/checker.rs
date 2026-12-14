use crate::{
    A2lError, ItemList,
    module::{AnyCompuTab, AnyObject, AnyTypedef},
    specification::*,
};
use std::collections::{HashMap, hash_map::Entry};

#[derive(Debug, Clone, Copy, PartialEq)]
enum CharacteristicWrapper<'a> {
    Characteristic(&'a Characteristic),
    TypedefCharacteristic(&'a TypedefCharacteristic),
}

#[must_use]
// check the cross references between various elements
pub fn check(a2l_file: &A2lFile) -> Vec<A2lError> {
    let mut results = Vec::new();

    for module in &a2l_file.project.module {
        let compu_tabs = module.compu_tabs();
        let objects = module.objects();
        let typedefs = module.typedefs();

        check_duplicate_names(module, &objects, &typedefs, &compu_tabs, &mut results);

        for axis_pts in &module.axis_pts {
            check_axis_pts(axis_pts, module, &objects, &typedefs, &mut results);
        }

        for t_axis in &module.typedef_axis {
            check_typedef_axis(t_axis, module, &objects, &typedefs, &mut results);
        }

        for characteristic in &module.characteristic {
            check_characteristic(characteristic, module, &objects, &typedefs, &mut results);
        }

        for t_characteristic in &module.typedef_characteristic {
            // a TYPEDEF_CHARACTERISTIC is directly used if it is used in an INSTANCE
            // indirect use is if it is used as a STRUCTURE_COMPONENT in a TYPEDEF_STRUCTURE
            // directly used TYPEDEF_CHARACTERISTICs cannot use THIS
            let is_directly_used = module
                .instance
                .iter()
                .any(|instance| instance.type_ref == t_characteristic.name);
            // build a list of TYPEDEF_STRUCTUREs that use this TYPEDEF_CHARACTERISTIC as a STRUCTURE_COMPONENT
            // indirectly used TYPEDEF_CHARACTERISTICs can use THIS in their AXIS_DESCRs to refer to the
            // containing structure
            let containing_structures: Vec<&TypedefStructure> = module
                .typedef_structure
                .iter()
                .filter(|ts| {
                    ts.structure_component
                        .iter()
                        .any(|sc| sc.component_type == t_characteristic.name)
                })
                .collect();
            check_typedef_characteristic(
                t_characteristic,
                module,
                &objects,
                is_directly_used,
                &containing_structures,
                &typedefs,
                &mut results,
            );
        }

        for compu_method in &module.compu_method {
            check_compu_method(compu_method, module, &compu_tabs, &mut results);
        }

        for function in &module.function {
            check_function(function, module, &objects, &typedefs, &mut results);
        }

        for group in &module.group {
            check_group(group, module, &objects, &typedefs, &mut results);
        }
        check_group_structure(&module.group, &mut results);

        for measurement in &module.measurement {
            check_measurement(measurement, module, &typedefs, &mut results);
        }

        for t_measurement in &module.typedef_measurement {
            check_typedef_measurement(t_measurement, module, &mut results);
        }

        for transformer in &module.transformer {
            check_transformer(transformer, module, &objects, &typedefs, &mut results);
        }

        for instance in &module.instance {
            check_instance(instance, &typedefs, &mut results);
        }

        for typedef_structure in &module.typedef_structure {
            check_typedef_structure(typedef_structure, &typedefs, &mut results);
        }
    }

    results
}

#[must_use]
// check that no two CHARACTERISTICs or AXIS_PTS use the same memory
// with allow_aliases, objects that use exactly the same memory are not reported
pub fn check_overlapping_addresses(a2l_file: &A2lFile, allow_aliases: bool) -> Vec<A2lError> {
    let mut results = Vec::new();

    for module in &a2l_file.project.module {
        check_module_overlapping_addresses(module, allow_aliases, &mut results);
    }

    results
}

fn check_axis_descr(
    idx: usize,
    parent_name: &str,
    axis_descr: &AxisDescr,
    module: &Module,
    objects: &ItemList<AnyObject>,
    typedefs: &ItemList<AnyTypedef>,
    log_msgs: &mut Vec<A2lError>,
) {
    let line = axis_descr.get_line();
    check_limit_order(
        parent_name,
        format_args!("AXIS_DESCR[{idx}] of CHARACTERISTIC"),
        line,
        axis_descr.lower_limit,
        axis_descr.upper_limit,
        log_msgs,
    );

    if axis_descr.input_quantity != "NO_INPUT_QUANTITY"
        && !objects.contains_key(&axis_descr.input_quantity)
        && module
            .find_instance_component(&axis_descr.input_quantity, typedefs)
            .is_none()
    {
        log_msgs.push(A2lError::CrossReferenceError {
            source_type: format!("AXIS_DESCR[{idx}] of CHARACTERISTIC"),
            source_name: parent_name.to_string(),
            source_line: line,
            target_type: "MEASUREMENT".to_string(),
            target_name: axis_descr.input_quantity.to_string(),
        });
    }

    if axis_descr.conversion != "NO_COMPU_METHOD"
        && !module.compu_method.contains_key(&axis_descr.conversion)
    {
        log_msgs.push(A2lError::CrossReferenceError {
            source_type: format!("AXIS_DESCR[{idx}] of CHARACTERISTIC"),
            source_name: parent_name.to_string(),
            source_line: line,
            target_type: "COMPU_METHOD".to_string(),
            target_name: axis_descr.conversion.to_string(),
        });
    }

    // type is (COM_AXIS, RES_AXIS) XOR AXIS_PTS_REF is present
    match (axis_descr.attribute, axis_descr.axis_pts_ref.is_some()) {
        (AxisDescrAttribute::ComAxis, false) | (AxisDescrAttribute::ResAxis, false) => {
            log_msgs.push(A2lError::ContentError {
                item_name: parent_name.to_string(),
                blockname: format!("AXIS_DESCR[{idx}] of CHARACTERISTIC"),
                line,
                description: format!("{} requires an AXIS_PTS_REF.", axis_descr.attribute),
            });
        }
        (AxisDescrAttribute::StdAxis, true) | (AxisDescrAttribute::FixAxis, true) => {
            log_msgs.push(A2lError::ContentError {
                item_name: parent_name.to_string(),
                blockname: format!("AXIS_DESCR[{idx}] of CHARACTERISTIC"),
                line,
                description: format!("{} does not use AXIS_PTS_REF.", axis_descr.attribute),
            });
        }
        // other combinations are valid
        _ => {}
    }

    // CURVE_AXIS_REF is only allowed for AXIS_DESCR of type CURVE_AXIS
    if axis_descr.attribute != AxisDescrAttribute::CurveAxis && axis_descr.curve_axis_ref.is_some()
    {
        log_msgs.push(A2lError::ContentError {
            item_name: parent_name.to_string(),
            blockname: format!("AXIS_DESCR[{idx}] of CHARACTERISTIC"),
            line,
            description: "Only AXIS_DESCR of type CURVE_AXIS can have a CURVE_AXIS_REF."
                .to_string(),
        });
    } else if axis_descr.attribute == AxisDescrAttribute::CurveAxis
        && axis_descr.curve_axis_ref.is_none()
    {
        log_msgs.push(A2lError::ContentError {
            item_name: parent_name.to_string(),
            blockname: format!("AXIS_DESCR[{idx}] of CHARACTERISTIC"),
            line,
            description: "AXIS_DESCR of type CURVE_AXIS must have a CURVE_AXIS_REF.".to_string(),
        });
    }
}

// check axis_pts_ref and curve_axis_ref, which both have the special feature
// of potentially referencing structure components using THIS.
#[allow(clippy::too_many_arguments)]
fn check_axis_descr_refs(
    module: &Module,
    idx: usize,
    parent_name: &str,
    axis_descr: &AxisDescr,
    objects: &ItemList<AnyObject>,
    is_directly_used: bool,
    containing_structures: &[&TypedefStructure],
    typedefs: &ItemList<AnyTypedef>,
    log_msgs: &mut Vec<A2lError>,
) {
    // AXIS_DESCR.AXIS_PTS_REF
    if let Some(axis_pts_ref) = &axis_descr.axis_pts_ref {
        let apr_line = axis_pts_ref.get_line();
        if !is_directly_used
            && !containing_structures.is_empty()
            && axis_pts_ref.axis_points.starts_with("THIS.")
        {
            let structure_component = axis_pts_ref.axis_points.strip_prefix("THIS.").unwrap();
            // is there any containing structure which does not have a component with the given name?
            if !is_valid_structure_component(structure_component, containing_structures) {
                // if so, the THIS reference is invalid
                log_msgs.push(A2lError::CrossReferenceError {
                    source_type: format!("AXIS_DESCR[{idx}] of CHARACTERISTIC"),
                    source_name: parent_name.to_string(),
                    source_line: apr_line,
                    target_type: "STRUCTURE_COMPONENT".to_string(),
                    target_name: structure_component.to_string(),
                });
            }
        } else if !objects.contains_key(&axis_pts_ref.axis_points)
            && module
                .find_instance_component(&axis_pts_ref.axis_points, typedefs)
                .is_none()
        {
            log_msgs.push(A2lError::CrossReferenceError {
                source_type: format!("AXIS_DESCR[{idx}] of CHARACTERISTIC"),
                source_name: parent_name.to_string(),
                source_line: apr_line,
                target_type: "AXIS_PTS".to_string(),
                target_name: axis_pts_ref.axis_points.to_string(),
            });
        }
    }

    // AXIS_DESCR.CURVE_AXIS_REF
    if let Some(curve_axis_ref) = &axis_descr.curve_axis_ref {
        let car_line = curve_axis_ref.get_line();
        if !is_directly_used
            && !containing_structures.is_empty()
            && curve_axis_ref.curve_axis.starts_with("THIS.")
        {
            let structure_component = curve_axis_ref.curve_axis.strip_prefix("THIS.").unwrap();
            // is there any containing structure which does not have a component with the given name?
            if !is_valid_structure_component(structure_component, containing_structures) {
                // if so, the THIS reference is invalid
                log_msgs.push(A2lError::CrossReferenceError {
                    source_type: format!("AXIS_DESCR[{idx}] of CHARACTERISTIC"),
                    source_name: parent_name.to_string(),
                    source_line: car_line,
                    target_type: "STRUCTURE_COMPONENT".to_string(),
                    target_name: structure_component.to_string(),
                });
            }
        } else if !objects.contains_key(&curve_axis_ref.curve_axis)
            && module
                .find_instance_component(&curve_axis_ref.curve_axis, typedefs)
                .is_none()
        {
            log_msgs.push(A2lError::CrossReferenceError {
                source_type: format!("AXIS_DESCR[{idx}] of CHARACTERISTIC"),
                source_name: parent_name.to_string(),
                source_line: car_line,
                target_type: "CHARACTERISTIC".to_string(),
                target_name: curve_axis_ref.curve_axis.to_string(),
            });
        }
    }
}

fn is_valid_structure_component(
    structure_component: &str,
    containing_structures: &[&TypedefStructure],
) -> bool {
    // all containing structures must have a structure_component with the given name
    containing_structures.iter().all(|td_struct| {
        td_struct
            .structure_component
            .iter()
            .any(|sc| sc.name == structure_component)
    })
}

fn check_typedef_axis(
    t_axis: &TypedefAxis,
    module: &Module,
    objects: &ItemList<AnyObject>,
    typedefs: &ItemList<AnyTypedef>,
    log_msgs: &mut Vec<A2lError>,
) {
    let name = t_axis.get_name();
    let line = t_axis.get_line();
    check_limit_order(
        name,
        "TYPEDEF_AXIS",
        line,
        t_axis.lower_limit,
        t_axis.upper_limit,
        log_msgs,
    );

    if t_axis.input_quantity != "NO_INPUT_QUANTITY"
        && !objects.contains_key(&t_axis.input_quantity)
        && module
            .find_instance_component(&t_axis.input_quantity, typedefs)
            .is_none()
    {
        log_msgs.push(A2lError::CrossReferenceError {
            source_type: "TYPEDEF_AXIS".to_string(),
            source_name: name.to_string(),
            source_line: line,
            target_type: "MEASUREMENT".to_string(),
            target_name: t_axis.input_quantity.to_string(),
        });
    }

    if !module.record_layout.contains_key(&t_axis.record_layout) {
        log_msgs.push(A2lError::CrossReferenceError {
            source_type: "TYPEDEF_AXIS".to_string(),
            source_name: name.to_string(),
            source_line: line,
            target_type: "RECORD_LAYOUT".to_string(),
            target_name: t_axis.record_layout.to_string(),
        });
    }

    if t_axis.conversion != "NO_COMPU_METHOD"
        && !module.compu_method.contains_key(&t_axis.conversion)
    {
        log_msgs.push(A2lError::CrossReferenceError {
            source_type: "TYPEDEF_AXIS".to_string(),
            source_name: name.to_string(),
            source_line: line,
            target_type: "COMPU_METHOD".to_string(),
            target_name: t_axis.conversion.to_string(),
        });
    }
}

fn check_axis_pts(
    axis_pts: &AxisPts,
    module: &Module,
    objects: &ItemList<AnyObject>,
    typedefs: &ItemList<AnyTypedef>,
    log_msgs: &mut Vec<A2lError>,
) {
    let name = &axis_pts.name;
    let line = axis_pts.get_line();
    check_limit_order(
        name,
        "AXIS_PTS",
        line,
        axis_pts.lower_limit,
        axis_pts.upper_limit,
        log_msgs,
    );

    if axis_pts.conversion != "NO_COMPU_METHOD"
        && !module.compu_method.contains_key(&axis_pts.conversion)
    {
        log_msgs.push(A2lError::CrossReferenceError {
            source_type: "AXIS_PTS".to_string(),
            source_name: name.to_string(),
            source_line: line,
            target_type: "COMPU_METHOD".to_string(),
            target_name: axis_pts.conversion.to_string(),
        });
    }

    if axis_pts.input_quantity != "NO_INPUT_QUANTITY"
        && !objects.contains_key(&axis_pts.input_quantity)
        && module
            .find_instance_component(&axis_pts.input_quantity, typedefs)
            .is_none()
    {
        log_msgs.push(A2lError::CrossReferenceError {
            source_type: "AXIS_PTS".to_string(),
            source_name: name.to_string(),
            source_line: line,
            target_type: "MEASUREMENT".to_string(),
            target_name: axis_pts.input_quantity.to_string(),
        });
    }

    if let Some(rl) = module.record_layout.get(&axis_pts.deposit_record) {
        if let Some(axis_pts_x) = &rl.axis_pts_x {
            let opt_compu_method = module.compu_method.get(&axis_pts.conversion);
            let calculated_limits = calc_compu_method_limits(opt_compu_method, axis_pts_x.datatype);
            let existing_limits = (axis_pts.lower_limit, axis_pts.upper_limit);
            if !check_limits_valid(existing_limits, calculated_limits) {
                log_msgs.push(A2lError::LimitCheckError {
                    item_name: name.to_string(),
                    blockname: "AXIS_PTS".to_string(),
                    line,
                    lower_limit: axis_pts.lower_limit,
                    upper_limit: axis_pts.upper_limit,
                    calculated_lower_limit: calculated_limits.0,
                    calculated_upper_limit: calculated_limits.1,
                });
            }
        } else {
            log_msgs.push(A2lError::ContentError {
                item_name: name.to_string(),
                blockname: "AXIS_PTS".to_string(),
                line,
                description: format!(
                    "Referenced RECORD_LAYOUT {} does not have AXIS_PTS_X.",
                    axis_pts.deposit_record
                ),
            });
        }
    } else {
        log_msgs.push(A2lError::CrossReferenceError {
            source_type: "AXIS_PTS".to_string(),
            source_name: name.to_string(),
            source_line: line,
            target_type: "RECORD_LAYOUT".to_string(),
            target_name: axis_pts.deposit_record.to_string(),
        });
    }

    check_function_list(
        &axis_pts.name,
        &axis_pts.function_list,
        module,
        typedefs,
        log_msgs,
    );
    check_ref_memory_segment(&axis_pts.ref_memory_segment, module, log_msgs);
}

fn check_characteristic(
    characteristic: &Characteristic,
    module: &Module,
    objects: &ItemList<AnyObject>,
    typedefs: &ItemList<AnyTypedef>,
    results: &mut Vec<A2lError>,
) {
    check_characteristic_common(
        CharacteristicWrapper::Characteristic(characteristic),
        module,
        objects,
        true, // all CHARACTERISTICs are directly used, indirect use only exists for TYPEDEF_CHARACTERISTICs
        &[],
        typedefs,
        results,
    );

    if let Some(comparison_quantity) = &characteristic.comparison_quantity {
        let cqline = comparison_quantity.get_line();
        if !objects.contains_key(&comparison_quantity.name)
            && module
                .find_instance_component(&comparison_quantity.name, typedefs)
                .is_none()
        {
            results.push(A2lError::CrossReferenceError {
                source_type: "CHARACTERISTIC".to_string(),
                source_name: characteristic.name.to_string(),
                source_line: cqline,
                target_type: "MEASUREMENT".to_string(),
                target_name: comparison_quantity.name.to_string(),
            });
        }
    }

    if let Some(dependent_characteristic) = &characteristic.dependent_characteristic {
        let depline = dependent_characteristic.get_line();
        check_reference_list(
            "DEPENDENT_CHARACTERISTIC",
            &characteristic.name,
            "CHARACTERISTIC",
            depline,
            &dependent_characteristic.characteristic_list,
            Some(module),
            objects,
            typedefs,
            results,
        );
    }

    if let Some(map_list) = &characteristic.map_list {
        let ml_line = map_list.get_line();
        check_reference_list(
            "MAP_LIST",
            &characteristic.name,
            "CHARACTERISTIC",
            ml_line,
            &map_list.name_list,
            Some(module),
            objects,
            typedefs,
            results,
        );
    }

    if let Some(virtual_characteristic) = &characteristic.virtual_characteristic {
        let vc_line = virtual_characteristic.get_line();
        check_reference_list(
            "VIRTUAL_CHARACTERISTIC",
            &characteristic.name,
            "CHARACTERISTIC",
            vc_line,
            &virtual_characteristic.characteristic_list,
            Some(module),
            objects,
            typedefs,
            results,
        );
    }

    check_function_list(
        &characteristic.name,
        &characteristic.function_list,
        module,
        typedefs,
        results,
    );
    check_ref_memory_segment(&characteristic.ref_memory_segment, module, results);
}

fn check_typedef_characteristic(
    t_characteristic: &TypedefCharacteristic,
    module: &Module,
    objects: &ItemList<AnyObject>,
    is_directly_used: bool,
    containing_structures: &[&TypedefStructure],
    typedefs: &ItemList<AnyTypedef>,
    log_msgs: &mut Vec<A2lError>,
) {
    check_characteristic_common(
        CharacteristicWrapper::TypedefCharacteristic(t_characteristic),
        module,
        objects,
        is_directly_used,
        containing_structures,
        typedefs,
        log_msgs,
    );
}

// check the items that are shared between CHARACTERISTIC and TYPEDEF_CHARACTERISTIC
fn check_characteristic_common(
    characteristic: CharacteristicWrapper,
    module: &Module,
    objects: &ItemList<AnyObject>,
    is_directly_used: bool,
    containing_structures: &[&TypedefStructure],
    typedefs: &ItemList<AnyTypedef>,
    log_msgs: &mut Vec<A2lError>,
) {
    let kind = characteristic.kind();
    let name = characteristic.name();
    let line = characteristic.line();
    check_limit_order(
        name,
        kind,
        line,
        characteristic.lower_limit(),
        characteristic.upper_limit(),
        log_msgs,
    );
    let (matrix_dim, number) = characteristic.dimensions();
    check_dimensions(name, kind, matrix_dim, number, log_msgs);

    if characteristic.conversion() != "NO_COMPU_METHOD"
        && !module
            .compu_method
            .contains_key(characteristic.conversion())
    {
        log_msgs.push(A2lError::CrossReferenceError {
            source_type: kind.to_string(),
            source_name: name.to_string(),
            source_line: line,
            target_type: "COMPU_METHOD".to_string(),
            target_name: characteristic.conversion().to_string(),
        });
    }

    for (idx, axis_descr) in characteristic.axis_descr().iter().enumerate() {
        check_axis_descr(idx, name, axis_descr, module, objects, typedefs, log_msgs);
        check_axis_descr_refs(
            module,
            idx,
            name,
            axis_descr,
            objects,
            is_directly_used,
            containing_structures,
            typedefs,
            log_msgs,
        );
    }

    let mut expected_axis_count = match characteristic.characteristic_type() {
        CharacteristicType::Value | CharacteristicType::ValBlk | CharacteristicType::Ascii => 0,
        CharacteristicType::Curve => 1,
        CharacteristicType::Map => 2,
        CharacteristicType::Cuboid => 3,
        CharacteristicType::Cube4 => 4,
        CharacteristicType::Cube5 => 5,
    };
    // If the characteristic is a CUBOID and has a MAP_LIST, then it only has one axis, while the referenced MAPs each provide the other two axes.
    if characteristic.characteristic_type() == CharacteristicType::Cuboid
        && characteristic.map_list().is_some()
    {
        expected_axis_count = 1; // MAP_LIST defines the x and y axis, only the z axis remains
    }
    if characteristic.axis_descr().len() != expected_axis_count {
        log_msgs.push(A2lError::ContentError {
            item_name: name.to_string(),
            blockname: kind.to_string(),
            line,
            description: format!(
                "Expected {expected_axis_count} AXIS_DESCR for type {}, found {}",
                characteristic.characteristic_type(),
                characteristic.axis_descr().len()
            ),
        });
    }

    let rl_name = characteristic.record_layout();
    if let Some(record_layout) = module.record_layout.get(rl_name) {
        if let Some(fnc_values) = &record_layout.fnc_values {
            // check the limits of the characteristic based on the compu method
            // Not all characteristics have a compu method, since it can be NO_COMPU_METHOD
            let opt_compu_method = module.compu_method.get(characteristic.conversion());
            let calculated_limits = calc_compu_method_limits(opt_compu_method, fnc_values.datatype);
            let existing_limits = (characteristic.lower_limit(), characteristic.upper_limit());
            if !check_limits_valid(existing_limits, calculated_limits) {
                log_msgs.push(A2lError::LimitCheckError {
                    item_name: name.to_string(),
                    blockname: kind.to_string(),
                    line,
                    lower_limit: characteristic.lower_limit(),
                    upper_limit: characteristic.upper_limit(),
                    calculated_lower_limit: calculated_limits.0,
                    calculated_upper_limit: calculated_limits.1,
                });
            }
        } else {
            log_msgs.push(A2lError::ContentError {
                item_name: name.to_string(),
                blockname: kind.to_string(),
                line,
                description: format!(
                    "Referenced RECORD_LAYOUT {rl_name} does not have FNC_VALUES."
                ),
            });
        }

        // make an array of references to the axis_pts fields in the record layout, some or all of which may be None
        let axis_refs = [
            &record_layout.axis_pts_x,
            &record_layout.axis_pts_y,
            &record_layout.axis_pts_z,
            &record_layout.axis_pts_4,
            &record_layout.axis_pts_5,
        ];
        let axis_pts_names = ["X", "Y", "Z", "4", "5"];
        for (idx, axis_descr) in characteristic.axis_descr().iter().enumerate() {
            if idx >= axis_refs.len() {
                // Prevent an out-of bounds panic if the characteristic has more axes than the record layout supports.
                // There is already a warning about the number of axes above, no further action required.
                break;
            }
            if axis_descr.attribute == AxisDescrAttribute::StdAxis {
                // an STD_AXIS must be described by the record layout - should this also apply to CURVE_AXIS?
                if let Some(axis_pts_dim) = axis_refs[idx] {
                    // the compu method is optional, it could be set to NO_COMPU_METHOD
                    let opt_compu_method = module.compu_method.get(&axis_descr.conversion);
                    let calculated_limits =
                        calc_compu_method_limits(opt_compu_method, axis_pts_dim.datatype);
                    let existing_limits = (axis_descr.lower_limit, axis_descr.upper_limit);
                    if !check_limits_valid(existing_limits, calculated_limits) {
                        let ad_line = axis_descr.get_line();
                        log_msgs.push(A2lError::LimitCheckError {
                            item_name: name.to_string(),
                            blockname: "AXIS_DESCR".to_string(),
                            line: ad_line,
                            lower_limit: axis_descr.lower_limit,
                            upper_limit: axis_descr.upper_limit,
                            calculated_lower_limit: calculated_limits.0,
                            calculated_upper_limit: calculated_limits.1,
                        });
                    }
                } else {
                    log_msgs.push(A2lError::ContentError {
                        item_name: name.to_string(),
                        blockname: kind.to_string(),
                        line,
                        description: format!(
                            "Referenced RECORD_LAYOUT {rl_name} does not have AXIS_PTS_{}.",
                            axis_pts_names[idx]
                        ),
                    });
                }
            }
        }
    } else {
        log_msgs.push(A2lError::CrossReferenceError {
            source_type: kind.to_string(),
            source_name: name.to_string(),
            source_line: line,
            target_type: "RECORD_LAYOUT".to_string(),
            target_name: rl_name.to_string(),
        });
    }
}

fn check_compu_method(
    compu_method: &CompuMethod,
    module: &Module,
    compu_tabs: &ItemList<AnyCompuTab>,
    log_msgs: &mut Vec<A2lError>,
) {
    let line = compu_method.get_line();
    let uses_table = compu_method.conversion_type == ConversionType::TabIntp
        || compu_method.conversion_type == ConversionType::TabNointp
        || compu_method.conversion_type == ConversionType::TabVerb;

    // a COMPU_METHOD with conversion type TAB_* must have a COMPU_TAB_REF, others must not have it
    if uses_table && compu_method.compu_tab_ref.is_none() {
        log_msgs.push(A2lError::ContentError {
            item_name: compu_method.name.to_string(),
            blockname: "COMPU_METHOD".to_string(),
            line,
            description: format!(
                "COMPU_METHOD with conversion type {} must have a COMPU_TAB_REF.",
                compu_method.conversion_type
            ),
        });
    } else if !uses_table && compu_method.compu_tab_ref.is_some() {
        log_msgs.push(A2lError::ContentError {
            item_name: compu_method.name.to_string(),
            blockname: "COMPU_METHOD".to_string(),
            line,
            description: format!(
                "COMPU_METHOD with conversion type {} must not have a COMPU_TAB_REF.",
                compu_method.conversion_type
            ),
        });
    }

    // a COMPU_METHOD with conversion type LINEAR must have COEFFS_LINEAR
    if compu_method.conversion_type == ConversionType::Linear
        && compu_method.coeffs_linear.is_none()
    {
        log_msgs.push(A2lError::ContentError {
            item_name: compu_method.name.to_string(),
            blockname: "COMPU_METHOD".to_string(),
            line,
            description: "COMPU_METHOD with conversion type LINEAR must have COEFFS_LINEAR."
                .to_string(),
        });
    } else if compu_method.conversion_type != ConversionType::Linear
        && compu_method.coeffs_linear.is_some()
    {
        log_msgs.push(A2lError::ContentError {
            item_name: compu_method.name.to_string(),
            blockname: "COMPU_METHOD".to_string(),
            line,
            description: format!(
                "COMPU_METHOD with conversion type {} must not have COEFFS_LINEAR.",
                compu_method.conversion_type
            ),
        });
    }

    // a COMPU_METHOD with conversion type RATIONAL must have COEFFS
    if compu_method.conversion_type == ConversionType::RatFunc && compu_method.coeffs.is_none() {
        log_msgs.push(A2lError::ContentError {
            item_name: compu_method.name.to_string(),
            blockname: "COMPU_METHOD".to_string(),
            line,
            description: "COMPU_METHOD with conversion type RATIONAL must have COEFFS.".to_string(),
        });
    } else if compu_method.conversion_type != ConversionType::RatFunc
        && compu_method.coeffs.is_some()
    {
        log_msgs.push(A2lError::ContentError {
            item_name: compu_method.name.to_string(),
            blockname: "COMPU_METHOD".to_string(),
            line,
            description: format!(
                "COMPU_METHOD with conversion type {} must not have COEFFS.",
                compu_method.conversion_type
            ),
        });
    }

    // a COMPU_METHOD with conversion type FORM must have FORMULA
    if compu_method.conversion_type == ConversionType::Form && compu_method.formula.is_none() {
        log_msgs.push(A2lError::ContentError {
            item_name: compu_method.name.to_string(),
            blockname: "COMPU_METHOD".to_string(),
            line,
            description: "COMPU_METHOD with conversion type FORM must have FORMULA.".to_string(),
        });
    } else if compu_method.conversion_type != ConversionType::Form && compu_method.formula.is_some()
    {
        log_msgs.push(A2lError::ContentError {
            item_name: compu_method.name.to_string(),
            blockname: "COMPU_METHOD".to_string(),
            line,
            description: format!(
                "COMPU_METHOD with conversion type {} must not have FORMULA.",
                compu_method.conversion_type
            ),
        });
    }

    if let Some(compu_tab_ref) = &compu_method.compu_tab_ref
        && !compu_tabs.contains_key(&compu_tab_ref.conversion_table)
    {
        log_msgs.push(A2lError::CrossReferenceError {
            source_type: "COMPU_METHOD".to_string(),
            source_name: compu_method.name.to_string(),
            source_line: line,
            target_type: "COMPU_TAB".to_string(),
            target_name: compu_tab_ref.conversion_table.to_string(),
        });
    }

    if let Some(ref_unit) = &compu_method.ref_unit
        && !module.unit.contains_key(&ref_unit.unit)
    {
        log_msgs.push(A2lError::CrossReferenceError {
            source_type: "COMPU_METHOD".to_string(),
            source_name: compu_method.name.to_string(),
            source_line: line,
            target_type: "UNIT".to_string(),
            target_name: ref_unit.unit.to_string(),
        });
    }

    if let Some(status_string_ref) = &compu_method.status_string_ref
        && !compu_tabs.contains_key(&status_string_ref.conversion_table)
    {
        log_msgs.push(A2lError::CrossReferenceError {
            source_type: "COMPU_METHOD".to_string(),
            source_name: compu_method.name.to_string(),
            source_line: line,
            target_type: "COMPU_VTAB".to_string(),
            target_name: status_string_ref.conversion_table.to_string(),
        });
    }
}

fn check_function(
    function: &Function,
    module: &Module,
    objects: &ItemList<AnyObject>,
    typedefs: &ItemList<AnyTypedef>,
    log_msgs: &mut Vec<A2lError>,
) {
    if let Some(in_measurement) = &function.in_measurement {
        let line = in_measurement.get_line();
        check_reference_list(
            "IN_MEASUREMENT",
            &function.name,
            "MEASUREMENT",
            line,
            &in_measurement.identifier_list,
            Some(module),
            objects,
            typedefs,
            log_msgs,
        );
    }

    if let Some(loc_measurement) = &function.loc_measurement {
        let line = loc_measurement.get_line();
        check_reference_list(
            "LOC_MEASUREMENT",
            &function.name,
            "MEASUREMENT",
            line,
            &loc_measurement.identifier_list,
            Some(module),
            objects,
            typedefs,
            log_msgs,
        );
    }

    if let Some(out_measurement) = &function.out_measurement {
        let line = out_measurement.get_line();
        check_reference_list(
            "OUT_MEASUREMENT",
            &function.name,
            "MEASUREMENT",
            line,
            &out_measurement.identifier_list,
            Some(module),
            objects,
            typedefs,
            log_msgs,
        );
    }

    if let Some(def_characteristic) = &function.def_characteristic {
        let line = def_characteristic.get_line();
        check_reference_list(
            "DEF_CHARACTERISTIC",
            &function.name,
            "CHARACTERISTIC",
            line,
            &def_characteristic.identifier_list,
            Some(module),
            objects,
            typedefs,
            log_msgs,
        );
    }

    if let Some(ref_characteristic) = &function.ref_characteristic {
        let line = ref_characteristic.get_line();
        check_reference_list(
            "REF_CHARACTERISTIC",
            &function.name,
            "CHARACTERISTIC",
            line,
            &ref_characteristic.identifier_list,
            Some(module),
            objects,
            typedefs,
            log_msgs,
        );
    }

    if let Some(sub_function) = &function.sub_function {
        let line = sub_function.get_line();
        check_reference_list(
            "SUB_FUNCTION",
            &function.name,
            "FUNCTION",
            line,
            &sub_function.identifier_list,
            None, // functions can't be instance components, so no need to pass module here
            &module.function,
            typedefs,
            log_msgs,
        );
    }
}

fn check_function_list(
    source_name: &str,
    opt_function_list: &Option<FunctionList>,
    module: &Module,
    typedefs: &ItemList<AnyTypedef>,
    log_msgs: &mut Vec<A2lError>,
) {
    if let Some(function_list) = opt_function_list {
        let line = function_list.get_line();
        check_reference_list(
            "FUNCTION_LIST",
            source_name,
            "FUNCTION",
            line,
            &function_list.name_list,
            None, // functions can't be instance components, so no need to pass module here
            &module.function,
            typedefs,
            log_msgs,
        );
    }
}

fn check_group(
    group: &Group,
    module: &Module,
    objects: &ItemList<AnyObject>,
    typedefs: &ItemList<AnyTypedef>,
    log_msgs: &mut Vec<A2lError>,
) {
    if let Some(ref_characteristic) = &group.ref_characteristic {
        let line = ref_characteristic.get_line();
        check_reference_list(
            "REF_CHARACTERISTIC",
            &group.name,
            "CHARACTERISTIC",
            line,
            &ref_characteristic.identifier_list,
            Some(module),
            objects,
            typedefs,
            log_msgs,
        );
    }

    if let Some(ref_measurement) = &group.ref_measurement {
        let line = ref_measurement.get_line();
        check_reference_list(
            "REF_MEASUREMENT",
            &group.name,
            "MEASUREMENT",
            line,
            &ref_measurement.identifier_list,
            Some(module),
            objects,
            typedefs,
            log_msgs,
        );
    }

    if let Some(function_list) = &group.function_list {
        let line = function_list.get_line();
        check_reference_list(
            "FUNCTION_LIST",
            &group.name,
            "FUNCTION",
            line,
            &function_list.name_list,
            None, // functions can't be instance components, so no need to pass module here
            &module.function,
            typedefs,
            log_msgs,
        );
    }

    if let Some(sub_group) = &group.sub_group {
        let line = sub_group.get_line();
        check_reference_list(
            "SUB_GROUP",
            &group.name,
            "GROUP",
            line,
            &sub_group.identifier_list,
            None, // groups can't be instance components, so no need to pass module here
            &module.group,
            typedefs,
            log_msgs,
        );
    }
}

fn check_measurement(
    measurement: &Measurement,
    module: &Module,
    typedefs: &ItemList<AnyTypedef>,
    log_msgs: &mut Vec<A2lError>,
) {
    let name = &measurement.name;
    let line = measurement.get_line();
    check_limit_order(
        name,
        "MEASUREMENT",
        line,
        measurement.lower_limit,
        measurement.upper_limit,
        log_msgs,
    );
    check_dimensions(
        name,
        "MEASUREMENT",
        measurement.matrix_dim.as_ref(),
        None,
        log_msgs,
    );

    if measurement.conversion != "NO_COMPU_METHOD"
        && !module.compu_method.contains_key(&measurement.conversion)
    {
        log_msgs.push(A2lError::CrossReferenceError {
            source_type: "MEASUREMENT".to_string(),
            source_name: name.to_string(),
            source_line: line,
            target_type: "COMPU_METHOD".to_string(),
            target_name: measurement.conversion.to_string(),
        });
    }

    let opt_compu_method = module.compu_method.get(&measurement.conversion);
    let calculated_limits = calc_compu_method_limits(opt_compu_method, measurement.datatype);
    let existing_limits = (measurement.lower_limit, measurement.upper_limit);
    if !check_limits_valid(existing_limits, calculated_limits) {
        log_msgs.push(A2lError::LimitCheckError {
            item_name: name.to_string(),
            blockname: "MEASUREMENT".to_string(),
            line,
            lower_limit: measurement.lower_limit,
            upper_limit: measurement.upper_limit,
            calculated_lower_limit: calculated_limits.0,
            calculated_upper_limit: calculated_limits.1,
        });
    }

    check_ref_memory_segment(&measurement.ref_memory_segment, module, log_msgs);
    check_function_list(
        &measurement.name,
        &measurement.function_list,
        module,
        typedefs,
        log_msgs,
    );
}

fn check_typedef_measurement(
    t_measurement: &TypedefMeasurement,
    module: &Module,
    log_msgs: &mut Vec<A2lError>,
) {
    let name = &t_measurement.name;
    let line = t_measurement.get_line();
    check_limit_order(
        name,
        "TYPEDEF_MEASUREMENT",
        line,
        t_measurement.lower_limit,
        t_measurement.upper_limit,
        log_msgs,
    );
    check_dimensions(
        name,
        "TYPEDEF_MEASUREMENT",
        t_measurement.matrix_dim.as_ref(),
        None,
        log_msgs,
    );

    if t_measurement.conversion != "NO_COMPU_METHOD"
        && !module.compu_method.contains_key(&t_measurement.conversion)
    {
        log_msgs.push(A2lError::CrossReferenceError {
            source_type: "TYPEDEF_MEASUREMENT".to_string(),
            source_name: name.to_string(),
            source_line: line,
            target_type: "COMPU_METHOD".to_string(),
            target_name: t_measurement.conversion.to_string(),
        });
    }

    let opt_compu_method = module.compu_method.get(&t_measurement.conversion);
    let (lower_limit, upper_limit) =
        calc_compu_method_limits(opt_compu_method, t_measurement.datatype);
    if lower_limit > t_measurement.lower_limit || upper_limit < t_measurement.upper_limit {
        log_msgs.push(A2lError::LimitCheckError {
            item_name: name.to_string(),
            blockname: "TYPEDEF_MEASUREMENT".to_string(),
            line,
            lower_limit: t_measurement.lower_limit,
            upper_limit: t_measurement.upper_limit,
            calculated_lower_limit: lower_limit,
            calculated_upper_limit: upper_limit,
        });
    }
}

fn check_transformer(
    transformer: &Transformer,
    module: &Module,
    objects: &ItemList<AnyObject>,
    typedefs: &ItemList<AnyTypedef>,
    log_msgs: &mut Vec<A2lError>,
) {
    let name = &transformer.name;
    let line = transformer.get_line();

    if transformer.inverse_transformer != "NO_INVERSE_TRANSFORMER"
        && !module
            .transformer
            .contains_key(&transformer.inverse_transformer)
    {
        log_msgs.push(A2lError::CrossReferenceError {
            source_type: "TRANSFORMER".to_string(),
            source_name: name.to_string(),
            source_line: line,
            target_type: "inverse TRANSFORMER".to_string(),
            target_name: transformer.inverse_transformer.to_string(),
        });
    }

    if let Some(transformer_in_objects) = &transformer.transformer_in_objects {
        let line = transformer_in_objects.get_line();
        check_reference_list(
            "TRANSFORMER_IN_OBJECTS",
            &transformer.name,
            "CHARACTERISTIC / BLOB / INSTANCE",
            line,
            &transformer_in_objects.identifier_list,
            Some(module),
            objects,
            typedefs,
            log_msgs,
        );
    }

    if let Some(transformer_out_objects) = &transformer.transformer_out_objects {
        let line = transformer_out_objects.get_line();
        check_reference_list(
            "TRANSFORMER_OUT_OBJECTS",
            &transformer.name,
            "CHARACTERISTIC / BLOB / INSTANCE",
            line,
            &transformer_out_objects.identifier_list,
            Some(module),
            objects,
            typedefs,
            log_msgs,
        );
    }
}

fn check_ref_memory_segment(
    opt_ref_memory_segment: &Option<RefMemorySegment>,
    module: &Module,
    log_msgs: &mut Vec<A2lError>,
) {
    if let Some(ref_memory_segment) = opt_ref_memory_segment {
        let line = ref_memory_segment.get_line();

        let valid_ref = module
            .mod_par
            .as_ref()
            .map(|mod_par| {
                mod_par
                    .memory_segment
                    .contains_key(&ref_memory_segment.name)
            })
            .unwrap_or(false);

        if !valid_ref {
            log_msgs.push(A2lError::CrossReferenceError {
                source_type: "REF_MEMORY_SEGMENT".to_string(),
                source_name: ref_memory_segment.name.to_string(),
                source_line: line,
                target_type: "MEMORY_SEGMENT".to_string(),
                target_name: ref_memory_segment.name.to_string(),
            });
        }
    }
}

#[allow(clippy::too_many_arguments)]
fn check_reference_list<T: A2lObjectName>(
    container_type: &str,
    source_name: &str,
    ref_type: &str,
    line: u32,
    identifier_list: &[String],
    opt_module: Option<&Module>,
    map: &ItemList<T>,
    typedefs: &ItemList<AnyTypedef>,
    log_msgs: &mut Vec<A2lError>,
) {
    for ident in identifier_list {
        if map.get(ident).is_none()
            && opt_module
                .and_then(|m| m.find_instance_component(ident, typedefs))
                .is_none()
        {
            log_msgs.push(A2lError::CrossReferenceError {
                source_type: container_type.to_string(),
                source_name: source_name.to_string(),
                source_line: line,
                target_type: ref_type.to_string(),
                target_name: ident.to_string(),
            });
        }
    }
}

struct GroupInfo<'a> {
    is_root: bool,
    parents: Vec<&'a str>,
}

fn check_group_structure(grouplist: &ItemList<Group>, log_msgs: &mut Vec<A2lError>) {
    let mut groupinfo: HashMap<String, GroupInfo> = HashMap::new();

    for group in grouplist {
        groupinfo.insert(
            group.name.clone(),
            GroupInfo {
                is_root: group.root.is_some(),
                parents: Vec::new(),
            },
        );
    }

    for group in grouplist {
        if let Some(sub_group) = &group.sub_group {
            for sg in &sub_group.identifier_list {
                if let Some(gi) = groupinfo.get_mut(sg) {
                    gi.parents.push(&group.name);
                } else {
                    // nonexistent sub-group
                    log_msgs.push(A2lError::CrossReferenceError {
                        source_type: "GROUP".to_string(),
                        source_name: group.name.clone(),
                        source_line: group.get_line(),
                        target_type: "GROUP".to_string(),
                        target_name: sg.clone(),
                    });
                }
            }
        }
    }

    for group in grouplist {
        let gi = groupinfo
            .get(&group.name)
            .expect("all groups should be in the groupinfo map");
        if gi.is_root && gi.parents.len() > 1 {
            log_msgs.push(A2lError::GroupStructureError {
                group_name: group.name.clone(),
                line: group.get_line(),
                description: format!(
                    "has the ROOT attribute, but is also referenced as a sub-group by GROUPs {}",
                    gi.parents.join(", ")
                ),
            });
        } else if gi.is_root && gi.parents.len() == 1 {
            log_msgs.push(A2lError::GroupStructureError {
                group_name: group.name.clone(),
                line: group.get_line(),
                description: format!(
                    "has the ROOT attribute, but is also referenced as a sub-group by GROUP {}",
                    gi.parents[0]
                ),
            });
        } else if !gi.is_root && gi.parents.len() > 1 {
            log_msgs.push(A2lError::GroupStructureError {
                group_name: group.name.clone(),
                line: group.get_line(),
                description: format!(
                    "is referenced as a sub-group by multiple groups: {}",
                    gi.parents.join(", ")
                ),
            });
        } else if !gi.is_root && gi.parents.is_empty() {
            log_msgs.push(A2lError::GroupStructureError {
                group_name: group.name.clone(),
                line: group.get_line(),
                description: "does not have the ROOT attribute, and is not referenced as a sub-group by any other group".to_string(),
            });
        }
    }
}

fn check_instance(
    instance: &Instance,
    typedefs: &ItemList<AnyTypedef>,
    log_msgs: &mut Vec<A2lError>,
) {
    let name = &instance.name;
    let line = instance.get_line();
    check_dimensions(
        name,
        "INSTANCE",
        instance.matrix_dim.as_ref(),
        None,
        log_msgs,
    );

    if !typedefs.contains_key(&instance.type_ref) {
        log_msgs.push(A2lError::CrossReferenceError {
            source_type: "INSTANCE".to_string(),
            source_name: name.to_string(),
            source_line: line,
            target_type: "TYPEDEF_<x>".to_string(),
            target_name: instance.type_ref.to_string(),
        });
    }
}

fn check_typedef_structure(
    typedef_structure: &TypedefStructure,
    typedefs: &ItemList<AnyTypedef>,
    log_msgs: &mut Vec<A2lError>,
) {
    let name = &typedef_structure.name;
    let line = typedef_structure.get_line();

    for sc in &typedef_structure.structure_component {
        if !typedefs.contains_key(&sc.component_type) {
            log_msgs.push(A2lError::CrossReferenceError {
                source_type: format!("STRUCTURE_COMPONENT {} of TYPEDEF_STRUCTURE", sc.name),
                source_name: name.to_string(),
                source_line: line,
                target_type: "TYPEDEF_<x>".to_string(),
                target_name: sc.component_type.clone(),
            });
        }
    }
}

// names must be unique within each namespace of a module
fn check_duplicate_names(
    module: &Module,
    objects: &ItemList<AnyObject>,
    typedefs: &ItemList<AnyTypedef>,
    compu_tabs: &ItemList<AnyCompuTab>,
    log_msgs: &mut Vec<A2lError>,
) {
    let object_kind = |object: &AnyObject| match object {
        AnyObject::AxisPts(_) => "AXIS_PTS",
        AnyObject::Blob(_) => "BLOB",
        AnyObject::Characteristic(_) => "CHARACTERISTIC",
        AnyObject::Instance(_) => "INSTANCE",
        AnyObject::Measurement(_) => "MEASUREMENT",
    };
    let typedef_kind = |typedef: &AnyTypedef| match typedef {
        AnyTypedef::TypedefAxis(_) => "TYPEDEF_AXIS",
        AnyTypedef::TypedefBlob(_) => "TYPEDEF_BLOB",
        AnyTypedef::TypedefCharacteristic(_) => "TYPEDEF_CHARACTERISTIC",
        AnyTypedef::TypedefMeasurement(_) => "TYPEDEF_MEASUREMENT",
        AnyTypedef::TypedefStructure(_) => "TYPEDEF_STRUCTURE",
    };
    let compu_tab_kind = |compu_tab: &AnyCompuTab| match compu_tab {
        AnyCompuTab::CompuTab(_) => "COMPU_TAB",
        AnyCompuTab::CompuVtab(_) => "COMPU_VTAB",
        AnyCompuTab::CompuVtabRange(_) => "COMPU_VTAB_RANGE",
    };

    check_namespace(objects, object_kind, AnyObject::get_line, log_msgs);
    check_namespace(typedefs, typedef_kind, AnyTypedef::get_line, log_msgs);
    check_namespace(compu_tabs, compu_tab_kind, AnyCompuTab::get_line, log_msgs);
    check_namespace(
        &module.compu_method,
        |_| "COMPU_METHOD",
        CompuMethod::get_line,
        log_msgs,
    );
    check_namespace(&module.frame, |_| "FRAME", Frame::get_line, log_msgs);
    check_namespace(
        &module.function,
        |_| "FUNCTION",
        Function::get_line,
        log_msgs,
    );
    check_namespace(&module.group, |_| "GROUP", Group::get_line, log_msgs);
    check_namespace(
        &module.record_layout,
        |_| "RECORD_LAYOUT",
        RecordLayout::get_line,
        log_msgs,
    );
    check_namespace(
        &module.transformer,
        |_| "TRANSFORMER",
        Transformer::get_line,
        log_msgs,
    );
    check_namespace(&module.unit, |_| "UNIT", Unit::get_line, log_msgs);
}

// report each item whose name is already used by an earlier item in the namespace
fn check_namespace<T: A2lObjectName>(
    namespace: &ItemList<T>,
    kind: impl Fn(&T) -> &'static str,
    line: impl Fn(&T) -> u32,
    log_msgs: &mut Vec<A2lError>,
) {
    let mut seen = HashMap::with_capacity(namespace.len());
    for item in namespace {
        let name = item.get_name();
        let first = match seen.entry(name) {
            Entry::Vacant(entry) => {
                entry.insert(item);
                continue;
            }
            Entry::Occupied(entry) => *entry.get(),
        };
        if kind(first) == kind(item) {
            log_msgs.push(A2lError::NameCollisionError {
                item_name: name.to_string(),
                blockname: kind(item).to_string(),
                line_1: line(first),
                line_2: line(item),
            });
        } else {
            log_msgs.push(A2lError::NameCollisionError2 {
                item_name: name.to_string(),
                blockname_1: kind(first).to_string(),
                line_1: line(first),
                blockname_2: kind(item).to_string(),
                line_2: line(item),
            });
        }
    }
}

fn check_limit_order(
    item_name: &str,
    blockname: impl std::fmt::Display,
    line: u32,
    lower_limit: f64,
    upper_limit: f64,
    log_msgs: &mut Vec<A2lError>,
) {
    if lower_limit > upper_limit {
        log_msgs.push(A2lError::ContentError {
            item_name: item_name.to_string(),
            blockname: blockname.to_string(),
            line,
            description: format!(
                "Lower limit {lower_limit} is greater than upper limit {upper_limit}."
            ),
        });
    }
}

// a dimension of 0 means that the object has no memory at all
fn check_dimensions(
    item_name: &str,
    blockname: &str,
    matrix_dim: Option<&MatrixDim>,
    number: Option<&Number>,
    log_msgs: &mut Vec<A2lError>,
) {
    if let Some(matrix_dim) = matrix_dim
        && matrix_dim.dim_list.contains(&0)
    {
        log_msgs.push(A2lError::ContentError {
            item_name: item_name.to_string(),
            blockname: blockname.to_string(),
            line: matrix_dim.get_line(),
            description: "MATRIX_DIM contains a dimension of 0.".to_string(),
        });
    }
    if let Some(number) = number
        && number.number == 0
    {
        log_msgs.push(A2lError::ContentError {
            item_name: item_name.to_string(),
            blockname: blockname.to_string(),
            line: number.get_line(),
            description: "NUMBER is 0.".to_string(),
        });
    }
}

// calculate the limits of a characteristic based on the compu method
fn calc_compu_method_limits(
    opt_compu_method: Option<&CompuMethod>,
    datatype: DataType,
) -> (f64, f64) {
    let (mut lower_limit, mut upper_limit) = get_datatype_limits(datatype);

    if let Some(cm) = opt_compu_method {
        match cm.conversion_type {
            ConversionType::Form => {
                // In order to handle this textual formula, we would need to parse it and evaluate it.
                // For now, we just allow any value.
                lower_limit = f64::MIN;
                upper_limit = f64::MAX;
            }
            ConversionType::Linear => {
                // for a linear compu method, the limits are physical values
                // f(x)=ax + b; PHYS = f(INT)
                if let Some(c) = &cm.coeffs_linear {
                    if c.a >= 0.0 {
                        lower_limit = c.a * lower_limit + c.b;
                        upper_limit = c.a * upper_limit + c.b;
                    } else {
                        // factor a is negative, so the lower and upper limits are swapped
                        upper_limit = c.a * lower_limit + c.b;
                        lower_limit = c.a * upper_limit + c.b;
                    }
                }
            }
            ConversionType::RatFunc => {
                // f(x)=(ax^2 + bx + c)/(dx^2 + ex + f); INT = f(PHYS)
                if let Some(c) = &cm.coeffs {
                    // we're only handling the simple linear case here
                    if c.a == 0.0 && c.d == 0.0 && c.e == 0.0 && c.f != 0.0 {
                        // now the rational function is reduced to
                        //   y = (bx + c) / f
                        // which can be inverted to
                        //   x = (fy - c) / b
                        // this is rewritten to, to fix the edge case where f is f64::MAX, y > 1, but y/b < 1
                        //   x = (f * (y/b)) - c/b
                        let func = |y: f64| c.f * (y / c.b) - (c.c / c.b);
                        lower_limit = func(lower_limit);
                        upper_limit = func(upper_limit);
                        if lower_limit > upper_limit {
                            std::mem::swap(&mut lower_limit, &mut upper_limit);
                        }
                    } else {
                        // complex formula:
                        // deriving the limits from the coefficients is not implemented here, so allow any value
                        lower_limit = f64::MIN;
                        upper_limit = f64::MAX;
                    }
                }
            }
            ConversionType::Identical
            | ConversionType::TabIntp
            | ConversionType::TabNointp
            | ConversionType::TabVerb => {
                // identical and all table-based compu methods have direct int-to-phys mapping:
                // The compu method does not modify the limits given by the datatype.
            }
        }
    }

    (lower_limit, upper_limit)
}

// Compare the existing limits with the calculated limits
// Returns true if the existing limits are inside the calculated limits
//
// This should be simple, but is made more difficult by precision issues ...
fn check_limits_valid(existing: (f64, f64), calculated: (f64, f64)) -> bool {
    // calculated lower limit should be less than or equal to the existing lower limit
    // calculated upper limit should be greater than or equal to the existing upper limit

    // In order to allow for floating point precision issues and imprecise data entry in the A2L file,
    // we allow for a tolerance of 0.0001% of the calculated value.
    let epsilon_lower = (calculated.0 * 1E-6).abs();
    let epsilon_upper = (calculated.1 * 1E-6).abs();
    (calculated.0 - existing.0) <= epsilon_lower && (existing.1 - calculated.1) <= epsilon_upper
}

fn check_module_overlapping_addresses(
    module: &Module,
    allow_aliases: bool,
    log_msgs: &mut Vec<A2lError>,
) {
    let mut ranges = Vec::new();
    for characteristic in &module.characteristic {
        // a BIT_MASK shares memory on purpose, a VIRTUAL_CHARACTERISTIC has none
        if characteristic.bit_mask.is_none()
            && characteristic.virtual_characteristic.is_none()
            && let Some(size) = characteristic_size(characteristic, module)
            && let start = u64::from(characteristic.address)
            && let Some(end) = start.checked_add(size)
        {
            let extension = extension_value(&characteristic.ecu_address_extension);
            let line = characteristic.get_line();
            let item = ("CHARACTERISTIC", &characteristic.name, line);
            ranges.push(((extension, start, end), item));
        }
    }
    for axis_pts in &module.axis_pts {
        let axes = [(axis_pts.max_axis_points, true)];
        if let Some(rl) = module.record_layout.get(&axis_pts.deposit_record)
            && let Some(size) = record_layout_size(rl, &axes, Some(0))
            && let start = u64::from(axis_pts.address)
            && let Some(end) = start.checked_add(size)
        {
            let extension = extension_value(&axis_pts.ecu_address_extension);
            let item = ("AXIS_PTS", &axis_pts.name, axis_pts.get_line());
            ranges.push(((extension, start, end), item));
        }
    }
    // address 0 is a placeholder for objects without a known address
    ranges.retain(|((_, start, end), _)| *start != 0 && end > start);
    ranges.sort_by_key(|(range, _)| *range);

    // the objects of a group are aliases: they use exactly the same memory
    // compare each group with the preceding object that reaches furthest
    let mut furthest: Option<&((i16, u64, u64), _)> = None;
    for group in ranges.chunk_by(|(range, _), (next_range, _)| range == next_range) {
        let first = &group[0];
        let ((extension, start, end), _) = first;
        let overlapped = furthest.filter(|((other_extension, _, other_end), _)| {
            other_extension == extension && start < other_end
        });
        for (index, (_, (blockname, name, line))) in group.iter().enumerate() {
            let other = if index > 0 && !allow_aliases {
                Some(first)
            } else {
                overlapped
            };
            if let Some(((_, other_start, _), (other_blockname, other_name, other_line))) = other {
                log_msgs.push(A2lError::ContentError {
                    item_name: name.to_string(),
                    blockname: blockname.to_string(),
                    line: *line,
                    description: format!(
                        "Memory at 0x{start:X} overlaps {other_blockname} {other_name} at 0x{other_start:X} on line {other_line}."
                    ),
                });
            }
        }
        if overlapped.is_none_or(|((_, _, other_end), _)| end > other_end) {
            furthest = Some(first);
        }
    }
}

fn extension_value(extension: &Option<EcuAddressExtension>) -> i16 {
    extension
        .as_ref()
        .map_or(0, |extension| extension.extension)
}

fn characteristic_size(characteristic: &Characteristic, module: &Module) -> Option<u64> {
    if characteristic.map_list.is_some() {
        return None;
    }
    let rl = module.record_layout.get(&characteristic.deposit)?;
    let mut axes = Vec::new();
    for axis_descr in &characteristic.axis_descr {
        let std_axis = axis_descr.attribute == AxisDescrAttribute::StdAxis;
        let mut points = axis_descr.max_axis_points;
        if let Some(par) = &axis_descr.fix_axis_par {
            points = par.number_apo;
        } else if let Some(par) = &axis_descr.fix_axis_par_dist {
            points = par.number_apo;
        } else if let Some(list) = &axis_descr.fix_axis_par_list {
            points = u16::try_from(list.axis_pts_value_list.len()).unwrap_or(u16::MAX);
        }
        axes.push((points, std_axis));
    }
    let mut values: u64 = 1;
    match characteristic.characteristic_type {
        CharacteristicType::Value => {}
        CharacteristicType::ValBlk | CharacteristicType::Ascii => {
            if let Some(matrix_dim) = &characteristic.matrix_dim {
                // unused dimensions are often given as 0 instead of 1 (e.g. MATRIX_DIM 4 0 0)
                for dim in &matrix_dim.dim_list {
                    values = values.checked_mul(u64::from(*dim).max(1))?;
                }
            } else if let Some(number) = &characteristic.number {
                values = u64::from(number.number);
            }
        }
        // one value per combination of axis points
        _ => return record_layout_size(rl, &axes, None),
    }
    record_layout_size(rl, &axes, Some(values))
}

// Lower bound of the memory reserved for an object: axes are (axis point count, is STD_AXIS), values None
// means one value per axis point. Only values, axis points and NO_AXIS_PTS are counted.
// Returns None if the size is unknown or does not fit in a u64.
fn record_layout_size(rl: &RecordLayout, axes: &[(u16, bool)], values: Option<u64>) -> Option<u64> {
    let axis_layouts = [
        (&rl.axis_pts_x, &rl.no_axis_pts_x, &rl.fix_no_axis_pts_x),
        (&rl.axis_pts_y, &rl.no_axis_pts_y, &rl.fix_no_axis_pts_y),
        (&rl.axis_pts_z, &rl.no_axis_pts_z, &rl.fix_no_axis_pts_z),
        (&rl.axis_pts_4, &rl.no_axis_pts_4, &rl.fix_no_axis_pts_4),
        (&rl.axis_pts_5, &rl.no_axis_pts_5, &rl.fix_no_axis_pts_5),
    ];
    let mut size: u64 = 0;
    let mut axis_points_product: u64 = 1;
    for ((count, std_axis), (axis_pts, no_axis_pts, fix_no_axis_pts)) in
        axes.iter().zip(axis_layouts)
    {
        let mut points = u64::from(*count);
        if let Some(fix_no_axis_pts) = fix_no_axis_pts {
            points = u64::from(fix_no_axis_pts.number_of_axis_points);
        }
        axis_points_product = axis_points_product.checked_mul(points)?;
        if let Some(no_axis_pts) = no_axis_pts {
            size = size.checked_add(datatype_size(no_axis_pts.datatype))?;
        }
        // only a STD_AXIS stores its points inside the object
        if *std_axis && let Some(axis_pts) = axis_pts {
            if axis_pts.addressing != AddrType::Direct {
                return None;
            }
            let axis_size = datatype_size(axis_pts.datatype).checked_mul(points)?;
            size = size.checked_add(axis_size)?;
        }
    }
    let values = values.unwrap_or(axis_points_product);
    if values > 0
        && let Some(fnc_values) = &rl.fnc_values
    {
        if fnc_values.address_type != AddrType::Direct {
            return None;
        }
        let values_size = datatype_size(fnc_values.datatype).checked_mul(values)?;
        size = size.checked_add(values_size)?;
    }
    Some(size)
}

fn datatype_size(datatype: DataType) -> u64 {
    match datatype {
        DataType::Ubyte | DataType::Sbyte => 1,
        DataType::Uword | DataType::Sword | DataType::Float16Ieee => 2,
        DataType::Ulong | DataType::Slong | DataType::Float32Ieee => 4,
        DataType::AUint64 | DataType::AInt64 | DataType::Float64Ieee => 8,
    }
}

fn get_datatype_limits(a2l_datatype: DataType) -> (f64, f64) {
    match a2l_datatype {
        DataType::Ubyte => (0.0, 255.0),
        DataType::Sbyte => (-128.0, 127.0),
        DataType::Uword => (0.0, 65535.0),
        DataType::Sword => (-32768.0, 32767.0),
        DataType::Ulong => (0.0, 4294967295.0),
        DataType::Slong => (-2147483648.0, 2147483647.0),
        DataType::AUint64 => (0.0, 18446744073709551615.0),
        DataType::AInt64 => (-9223372036854775808.0, 9223372036854775807.0),
        DataType::Float16Ieee => (-6.5504e+4_f64, 6.5504e+4_f64),
        DataType::Float32Ieee => (f32::MIN as f64, f32::MAX as f64),
        DataType::Float64Ieee => (f64::MIN, f64::MAX),
    }
}

impl CharacteristicWrapper<'_> {
    fn name(&self) -> &str {
        match self {
            CharacteristicWrapper::Characteristic(c) => &c.name,
            CharacteristicWrapper::TypedefCharacteristic(tc) => &tc.name,
        }
    }

    fn line(&self) -> u32 {
        match self {
            CharacteristicWrapper::Characteristic(c) => c.get_line(),
            CharacteristicWrapper::TypedefCharacteristic(tc) => tc.get_line(),
        }
    }

    fn axis_descr(&self) -> &[AxisDescr] {
        match self {
            CharacteristicWrapper::Characteristic(c) => &c.axis_descr,
            CharacteristicWrapper::TypedefCharacteristic(tc) => &tc.axis_descr,
        }
    }

    fn map_list(&self) -> Option<&MapList> {
        match self {
            CharacteristicWrapper::Characteristic(c) => c.map_list.as_ref(),
            CharacteristicWrapper::TypedefCharacteristic(_) => None,
        }
    }

    fn conversion(&self) -> &str {
        match self {
            CharacteristicWrapper::Characteristic(c) => &c.conversion,
            CharacteristicWrapper::TypedefCharacteristic(tc) => &tc.conversion,
        }
    }

    fn record_layout(&self) -> &str {
        match self {
            CharacteristicWrapper::Characteristic(c) => &c.deposit,
            CharacteristicWrapper::TypedefCharacteristic(tc) => &tc.record_layout,
        }
    }

    fn characteristic_type(&self) -> CharacteristicType {
        match self {
            CharacteristicWrapper::Characteristic(c) => c.characteristic_type,
            CharacteristicWrapper::TypedefCharacteristic(tc) => tc.characteristic_type,
        }
    }

    fn lower_limit(&self) -> f64 {
        match self {
            CharacteristicWrapper::Characteristic(c) => c.lower_limit,
            CharacteristicWrapper::TypedefCharacteristic(tc) => tc.lower_limit,
        }
    }

    fn upper_limit(&self) -> f64 {
        match self {
            CharacteristicWrapper::Characteristic(c) => c.upper_limit,
            CharacteristicWrapper::TypedefCharacteristic(tc) => tc.upper_limit,
        }
    }

    fn dimensions(&self) -> (Option<&MatrixDim>, Option<&Number>) {
        match self {
            Self::Characteristic(c) => (c.matrix_dim.as_ref(), c.number.as_ref()),
            Self::TypedefCharacteristic(tc) => (tc.matrix_dim.as_ref(), tc.number.as_ref()),
        }
    }

    fn kind(&self) -> &str {
        match self {
            CharacteristicWrapper::Characteristic(_) => "CHARACTERISTIC",
            CharacteristicWrapper::TypedefCharacteristic(_) => "TYPEDEF_CHARACTERISTIC",
        }
    }
}

#[cfg(test)]
mod test {
    use crate::*;

    #[test]
    fn check_axis_descr() {
        static A2L_TEXT: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin CHARACTERISTIC c "" CURVE 0x1234 rl 0 NO_COMPU_METHOD 0.0 1.0
                /begin AXIS_DESCR COM_AXIS input_quantity conversion 1 0 100
                    AXIS_PTS_REF axis_points
                    CURVE_AXIS_REF curve_axis
                /end AXIS_DESCR
            /end CHARACTERISTIC
            /begin RECORD_LAYOUT rl
                FNC_VALUES 0 FLOAT32_IEEE ROW_DIR DIRECT
            /end RECORD_LAYOUT
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);

        // invalid input quantity, conversion, axis points ref, and curve axis ref. Additionally, CURVE_AXIS_REF is not allowed for COM_AXIS
        assert_eq!(log_msgs.len(), 5);

        // error: COM_AXIS should have an AXIS_PTS_REF
        static A2L_TEXT2: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin CHARACTERISTIC c "" CURVE 0x1234 rl 0 NO_COMPU_METHOD 0.0 1.0
                /begin AXIS_DESCR COM_AXIS NO_INPUT_QUANTITY NO_COMPU_METHOD 1 0 100
                /end AXIS_DESCR
            /end CHARACTERISTIC
            /begin RECORD_LAYOUT rl
                FNC_VALUES 0 FLOAT32_IEEE ROW_DIR DIRECT
            /end RECORD_LAYOUT
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT2, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);
        assert_eq!(log_msgs.len(), 1);

        // error: STD_AXIS should not have an AXIS_PTS_REF
        static A2L_TEXT3: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin CHARACTERISTIC c "" CURVE 0x1234 rl 0 NO_COMPU_METHOD 0.0 1.0
                /begin AXIS_DESCR STD_AXIS meas cm 1 0 100
                    AXIS_PTS_REF axis_points
                /end AXIS_DESCR
            /end CHARACTERISTIC
            /begin AXIS_PTS axis_points "" 0x2000 NO_INPUT_QUANTITY rl 0 NO_COMPU_METHOD 3 0.0 10.0
            /end AXIS_PTS
            /begin RECORD_LAYOUT rl
                FNC_VALUES 0 FLOAT32_IEEE ROW_DIR DIRECT
                AXIS_PTS_X 0 FLOAT32_IEEE INDEX_INCR DIRECT
            /end RECORD_LAYOUT
            /begin COMPU_METHOD cm "" IDENTICAL "%4.2" "unit" /end COMPU_METHOD
            /begin MEASUREMENT meas "" FLOAT32_IEEE cm  1 1.0 0 100
            /end MEASUREMENT
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT3, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);
        // for msg in &log_msgs {
        //     println!("{msg}");
        // }
        assert_eq!(log_msgs.len(), 1);

        // valid input, no errors to report
        static A2L_TEXT4: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin CHARACTERISTIC c "" CURVE 0x1234 rl 0 NO_COMPU_METHOD 0.0 1.0
                /begin AXIS_DESCR STD_AXIS meas cm 1 0 100
                /end AXIS_DESCR
            /end CHARACTERISTIC
            /begin RECORD_LAYOUT rl
                FNC_VALUES 0 FLOAT32_IEEE ROW_DIR DIRECT
                AXIS_PTS_X 1 FLOAT32_IEEE INDEX_INCR DIRECT
            /end RECORD_LAYOUT
            /begin COMPU_METHOD cm "" IDENTICAL "%4.2" "unit" /end COMPU_METHOD
            /begin MEASUREMENT meas "" FLOAT32_IEEE cm  1 1.0 0 100
            /end MEASUREMENT
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT4, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);

        // invalid input quantity
        assert_eq!(log_msgs.len(), 0);

        // error: CURVE_AXIS must have a CURVE_AXIS_REF
        static A2L_TEXT5: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin CHARACTERISTIC c "" CURVE 0x1234 rl 0 NO_COMPU_METHOD 0.0 1.0
                /begin AXIS_DESCR CURVE_AXIS NO_INPUT_QUANTITY NO_COMPU_METHOD 1 0 100
                /end AXIS_DESCR
            /end CHARACTERISTIC
            /begin RECORD_LAYOUT rl
                FNC_VALUES 0 FLOAT32_IEEE ROW_DIR DIRECT
            /end RECORD_LAYOUT
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT5, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);
        assert_eq!(log_msgs.len(), 1);
    }

    #[test]
    fn check_typedef_axis() {
        static A2L_TEXT: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin TYPEDEF_AXIS typedef_axis_name "" input_quantity record_layout 0 conversion 1 0 100
            /end TYPEDEF_AXIS
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);

        // invalid input quantity, record layout and conversion
        assert_eq!(log_msgs.len(), 3);

        // valid input, no errors to report
        static A2L_TEXT2: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin TYPEDEF_AXIS typedef_axis_name "" meas rl 0 cm 1 0 100
            /end TYPEDEF_AXIS
            /begin MEASUREMENT meas "" FLOAT32_IEEE cm 1 1.0 0 100
            /end MEASUREMENT
            /begin RECORD_LAYOUT rl /end RECORD_LAYOUT
            /begin COMPU_METHOD cm "" IDENTICAL "%4.2" "unit" /end COMPU_METHOD
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT2, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);

        assert_eq!(log_msgs.len(), 0);
    }

    #[test]
    fn check_axis_pts() {
        static A2L_TEXT: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin AXIS_PTS axis_pts_name "" 0x1234 input_qty record_layout 0 conversion 3 0.0 10.0
            /end AXIS_PTS
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);

        // invalid input quantity, record layout (aka deposit_record), and conversion
        assert_eq!(log_msgs.len(), 3);

        // AXIS_PTS_X is missing from the record layout
        static A2L_TEXT2: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin AXIS_PTS axis_pts_name "" 0x1234 NO_INPUT_QUANTITY rl 0 NO_COMPU_METHOD 3 0.0 10.0
            /end AXIS_PTS
            /begin RECORD_LAYOUT rl
            /end RECORD_LAYOUT
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT2, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);
        assert_eq!(log_msgs.len(), 1);

        // valid input, no errors to report
        static A2L_TEXT3: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin AXIS_PTS axis_pts_name "" 0x1234 meas rl 0 cm 3 0.0 10.0
            /end AXIS_PTS
            /begin MEASUREMENT meas "" FLOAT32_IEEE cm 1 1.0 0 100
            /end MEASUREMENT
            /begin RECORD_LAYOUT rl
                AXIS_PTS_X 0 FLOAT32_IEEE INDEX_INCR DIRECT
            /end RECORD_LAYOUT
            /begin COMPU_METHOD cm "" IDENTICAL "%4.2" "unit" /end COMPU_METHOD
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT3, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);
        assert_eq!(log_msgs.len(), 0);
    }

    #[test]
    fn check_characteristic() {
        // invalid conversion, record layout, comparison quantity, memory segment,
        // dependent characteristic, function, map list, and virtual characteristic
        static A2L_TEXT: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin CHARACTERISTIC c "" VALUE 0x1234 rl 0 conversion 0.0 1.0
                COMPARISON_QUANTITY comp_qty
                REF_MEMORY_SEGMENT mem_seg
                /begin DEPENDENT_CHARACTERISTIC "formula"
                    name
                /end DEPENDENT_CHARACTERISTIC
                /begin FUNCTION_LIST
                    name
                /end FUNCTION_LIST
                /begin MAP_LIST
                    name
                /end MAP_LIST
                /begin VIRTUAL_CHARACTERISTIC "virt_char"
                    name
                /end VIRTUAL_CHARACTERISTIC
            /end CHARACTERISTIC
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);
        assert_eq!(log_msgs.len(), 8);

        // record layout exists, but lacks FNC_VALUES
        static A2L_TEXT2: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin CHARACTERISTIC c "" VALUE 0x1234 rl 0 NO_COMPU_METHOD 0.0 1.0
            /end CHARACTERISTIC
            /begin RECORD_LAYOUT rl
            /end RECORD_LAYOUT
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT2, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);
        assert_eq!(log_msgs.len(), 1);

        // invalid axis descr
        static A2L_TEXT3: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin CHARACTERISTIC c "" VALUE 0x1234 rl 0 NO_COMPU_METHOD 0.0 1.0
                /begin AXIS_DESCR STD_AXIS NO_INPUT_QUANTITY NO_COMPU_METHOD 1 0 100
                /end AXIS_DESCR
            /end CHARACTERISTIC
            /begin CHARACTERISTIC c2 "" MAP 0x2000 rl 0 NO_COMPU_METHOD 0.0 1.0
            /end CHARACTERISTIC
            /begin RECORD_LAYOUT rl
                FNC_VALUES 0 FLOAT32_IEEE ROW_DIR DIRECT
                AXIS_PTS_X 1 FLOAT32_IEEE INDEX_INCR DIRECT
            /end RECORD_LAYOUT
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT3, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);
        // invalid axis descr for c, no axis descr for c2
        assert_eq!(log_msgs.len(), 2);

        // valid input, no errors to report
        static A2L_TEXT4: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin CHARACTERISTIC c "" VALUE 0x1234 rl 0 cm 0.0 1.0
            /end CHARACTERISTIC
            /begin RECORD_LAYOUT rl
                FNC_VALUES 0 FLOAT32_IEEE ROW_DIR DIRECT
            /end RECORD_LAYOUT
            /begin COMPU_METHOD cm "" IDENTICAL "%4.2" "unit" /end COMPU_METHOD
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT4, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);
        assert_eq!(log_msgs.len(), 0);

        // record layout exists and has FNC_VALUES, but is missing AXIS_PTS_X for the STD_AXIS
        static A2L_TEXT5: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin CHARACTERISTIC c "" CURVE 0x1234 rl 0 NO_COMPU_METHOD 0.0 1.0
                /begin AXIS_DESCR STD_AXIS NO_INPUT_QUANTITY NO_COMPU_METHOD 1 0 100
                /end AXIS_DESCR
            /end CHARACTERISTIC
            /begin RECORD_LAYOUT rl
                FNC_VALUES 0 FLOAT32_IEEE ROW_DIR DIRECT
            /end RECORD_LAYOUT
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT5, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);
        assert_eq!(log_msgs.len(), 1);
    }

    #[test]
    fn check_typedef_axis_descr_count() {
        static A2L_TEXT: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin CHARACTERISTIC name "" CUBE_5 0x1234 rl 0 cm 0.0 1.0
                /begin AXIS_DESCR STD_AXIS NO_INPUT_QUANTITY NO_COMPU_METHOD 1 0 100
                /end AXIS_DESCR
                /begin AXIS_DESCR STD_AXIS NO_INPUT_QUANTITY NO_COMPU_METHOD 1 0 100
                /end AXIS_DESCR
                /begin AXIS_DESCR STD_AXIS NO_INPUT_QUANTITY NO_COMPU_METHOD 1 0 100
                /end AXIS_DESCR
                /begin AXIS_DESCR STD_AXIS NO_INPUT_QUANTITY NO_COMPU_METHOD 1 0 100
                /end AXIS_DESCR
                /begin AXIS_DESCR STD_AXIS NO_INPUT_QUANTITY NO_COMPU_METHOD 1 0 100
                /end AXIS_DESCR
                // axis #6: invalid, too many axis descrs
                /begin AXIS_DESCR STD_AXIS NO_INPUT_QUANTITY NO_COMPU_METHOD 1 0 100
                /end AXIS_DESCR
            /end CHARACTERISTIC
            /begin RECORD_LAYOUT rl
                FNC_VALUES 0 FLOAT32_IEEE ROW_DIR DIRECT
                AXIS_PTS_X 1 FLOAT32_IEEE INDEX_INCR DIRECT
                AXIS_PTS_Y 2 FLOAT32_IEEE INDEX_INCR DIRECT
                AXIS_PTS_Z 3 FLOAT32_IEEE INDEX_INCR DIRECT
                AXIS_PTS_4 4 FLOAT32_IEEE INDEX_INCR DIRECT
                AXIS_PTS_5 5 FLOAT32_IEEE INDEX_INCR DIRECT
            /end RECORD_LAYOUT
            /begin COMPU_METHOD cm "" IDENTICAL "%4.2" "unit" /end COMPU_METHOD
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);
        // Warning: Expected 5 AXIS_DESCR for type CUBE_5, found 6
        assert_eq!(log_msgs.len(), 1);
    }

    #[test]
    fn check_typedef_characteristic() {
        // invalid record layout and conversion, additionally the axis descr check reports invalid input quantity and conversion
        static A2L_TEXT: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin TYPEDEF_CHARACTERISTIC name "" CURVE record_layout 0 conversion 0 100
                /begin AXIS_DESCR STD_AXIS input_quantity conversion 1 0 100
                /end AXIS_DESCR
            /end TYPEDEF_CHARACTERISTIC
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);
        assert_eq!(log_msgs.len(), 4);

        // missing axis descr
        static A2L_TEXT2: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin TYPEDEF_CHARACTERISTIC name "" CUBOID rl 0 NO_COMPU_METHOD 0 100
            /end TYPEDEF_CHARACTERISTIC
            /begin RECORD_LAYOUT rl
                FNC_VALUES 0 FLOAT32_IEEE ROW_DIR DIRECT
            /end RECORD_LAYOUT
            /begin COMPU_METHOD cm "" IDENTICAL "%4.2" "unit" /end COMPU_METHOD
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT2, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);
        // invalid axis descr
        assert_eq!(log_msgs.len(), 1);

        // valid input, no errors to report
        static A2L_TEXT3: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin TYPEDEF_CHARACTERISTIC name "" VALUE rl 0 cm 0 100
            /end TYPEDEF_CHARACTERISTIC
            /begin RECORD_LAYOUT rl
                FNC_VALUES 0 FLOAT32_IEEE ROW_DIR DIRECT
            /end RECORD_LAYOUT
            /begin COMPU_METHOD cm "" IDENTICAL "%4.2" "unit" /end COMPU_METHOD
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT3, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);
        assert_eq!(log_msgs.len(), 0);
    }

    #[test]
    fn check_compu_method() {
        static A2L_TEXT: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin COMPU_METHOD cm "" TAB_VERB "%4.2" "unit"
                COMPU_TAB_REF compu_tab_ref
                REF_UNIT ref_unit
                STATUS_STRING_REF status_string_ref
            /end COMPU_METHOD
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);

        // invalid compu tab ref, ref unit, and status string ref
        assert_eq!(log_msgs.len(), 3);

        // valid input, no errors to report
        static A2L_TEXT2: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin COMPU_METHOD cm "" IDENTICAL "%4.2" "unit"
            /end COMPU_METHOD
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT2, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);
        assert_eq!(log_msgs.len(), 0);

        // error: a non-table conversion type must not have a COMPU_TAB_REF
        static A2L_TEXT3: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin COMPU_METHOD cm "" IDENTICAL "%4.2" "unit"
                COMPU_TAB_REF compu_tab_ref
            /end COMPU_METHOD
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT3, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);
        // COMPU_TAB_REF is not allowed here, and it also refers to a non-existent COMPU_TAB
        assert_eq!(log_msgs.len(), 2);

        // error: LINEAR must have COEFFS_LINEAR
        static A2L_TEXT4: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin COMPU_METHOD cm "" LINEAR "%4.2" "unit"
            /end COMPU_METHOD
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT4, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);
        assert_eq!(log_msgs.len(), 1);

        // error: RAT_FUNC must have COEFFS
        static A2L_TEXT5: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin COMPU_METHOD cm "" RAT_FUNC "%4.2" "unit"
            /end COMPU_METHOD
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT5, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);
        assert_eq!(log_msgs.len(), 1);

        // error: FORM must have FORMULA
        static A2L_TEXT6: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin COMPU_METHOD cm "" FORM "%4.2" "unit"
            /end COMPU_METHOD
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT6, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);
        assert_eq!(log_msgs.len(), 1);
    }

    #[test]
    fn check_function() {
        static A2L_TEXT: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin FUNCTION f ""
                /begin IN_MEASUREMENT
                    name
                /end IN_MEASUREMENT
                /begin LOC_MEASUREMENT
                    name
                /end LOC_MEASUREMENT
                /begin OUT_MEASUREMENT
                    name
                /end OUT_MEASUREMENT
                /begin DEF_CHARACTERISTIC
                    name
                /end DEF_CHARACTERISTIC
                /begin REF_CHARACTERISTIC
                    name
                /end REF_CHARACTERISTIC
                /begin SUB_FUNCTION
                    name
                /end SUB_FUNCTION
            /end FUNCTION
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);

        // invalid in measurement, loc measurement, out measurement, def characteristic,
        // ref characteristic, and sub function
        assert_eq!(log_msgs.len(), 6);

        // valid input, no errors to report
        static A2L_TEXT2: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin FUNCTION f ""
            /end FUNCTION
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT2, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);
        assert_eq!(log_msgs.len(), 0);
    }

    #[test]
    fn check_group() {
        static A2L_TEXT: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin GROUP g ""
                /begin REF_CHARACTERISTIC
                    name
                /end REF_CHARACTERISTIC
                /begin REF_MEASUREMENT
                    name
                /end REF_MEASUREMENT
                /begin FUNCTION_LIST
                    name
                /end FUNCTION_LIST
                /begin SUB_GROUP
                    name
                /end SUB_GROUP
            /end GROUP
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);

        // invalid ref characteristic, ref measurement, function list, and sub group
        // additionally the group consistency check reports that the group is not a root group, and refereces a non-existent sub-group
        assert_eq!(log_msgs.len(), 6);
    }

    #[test]
    fn check_group_structure() {
        // grp1 is a root group, but is also referenced as a sub-group by grp2
        static A2L_TEXT: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin GROUP grp1 "" ROOT
            /end GROUP
            /begin GROUP grp2 "" ROOT
                /begin SUB_GROUP
                    grp1
                /end SUB_GROUP
            /end GROUP
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);
        assert_eq!(log_msgs.len(), 1);

        // grp1 is a root group, but is also referenced as a sub-group by grp2 and grp3
        static A2L_TEXT2: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin GROUP grp1 "" ROOT
            /end GROUP
            /begin GROUP grp2 "" ROOT
                /begin SUB_GROUP
                    grp1
                /end SUB_GROUP
            /end GROUP
            /begin GROUP grp3 "" ROOT
                /begin SUB_GROUP
                    grp1
                /end SUB_GROUP
            /end GROUP
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT2, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);
        assert_eq!(log_msgs.len(), 1);

        // grp1 (not a root group) is referenced as a sub-group by grp2 and grp3
        static A2L_TEXT3: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin GROUP grp1 ""
            /end GROUP
            /begin GROUP grp2 "" ROOT
                /begin SUB_GROUP
                    grp1
                /end SUB_GROUP
            /end GROUP
            /begin GROUP grp3 "" ROOT
                /begin SUB_GROUP
                    grp1
                /end SUB_GROUP
            /end GROUP
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT3, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);
        assert_eq!(log_msgs.len(), 1);
    }

    #[test]
    fn check_measurement() {
        static A2L_TEXT: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin MEASUREMENT m "" FLOAT32_IEEE conversion 1 1.0 0 100
                REF_MEMORY_SEGMENT mem_seg
                /begin FUNCTION_LIST
                    name
                /end FUNCTION_LIST
            /end MEASUREMENT
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);

        // invalid conversion, memory segment, and function list
        assert_eq!(log_msgs.len(), 3);
    }

    #[test]
    fn check_typedef_measurement() {
        static A2L_TEXT: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin TYPEDEF_MEASUREMENT tm "" UBYTE conversion 1 1 0 100
            /end TYPEDEF_MEASUREMENT
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);

        // invalid conversion
        assert_eq!(log_msgs.len(), 1);
    }

    #[test]
    fn check_transformer() {
        static A2L_TEXT: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin TRANSFORMER transformer_name "version string" "dll32" "dll64" 1 ON_CHANGE inverse_transformer
                /begin TRANSFORMER_IN_OBJECTS
                    name
                /end TRANSFORMER_IN_OBJECTS
                /begin TRANSFORMER_OUT_OBJECTS
                    name
                /end TRANSFORMER_OUT_OBJECTS
            /end TRANSFORMER
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);

        // invalid inverse transformer, transformer in objects, and transformer out objects
        assert_eq!(log_msgs.len(), 3);

        // valid input, no errors to report
        static A2L_TEXT2: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin TRANSFORMER transformer_name "version string" "dll32" "dll64" 1 ON_CHANGE NO_INVERSE_TRANSFORMER
            /end TRANSFORMER
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT2, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);
        assert_eq!(log_msgs.len(), 0);
    }

    #[test]
    fn check_instance() {
        static A2L_TEXT: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin INSTANCE i "" type_ref 0x1234
            /end INSTANCE
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);

        // invalid type ref
        assert_eq!(log_msgs.len(), 1);
    }

    #[test]
    fn check_typedef_structure() {
        static A2L_TEXT: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin TYPEDEF_STRUCTURE ts "" 1
                /begin STRUCTURE_COMPONENT component_name component_type 1
                /end STRUCTURE_COMPONENT
            /end TYPEDEF_STRUCTURE
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);

        // invalid component type
        assert_eq!(log_msgs.len(), 1);
    }

    #[test]
    fn check_duplicate_names() {
        static A2L_TEXT: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin MEASUREMENT same_kind "" UBYTE NO_COMPU_METHOD 0 0 0 100 /end MEASUREMENT
            /begin MEASUREMENT same_kind "" UBYTE NO_COMPU_METHOD 0 0 0 100 /end MEASUREMENT
            /begin MEASUREMENT cross_kind "" UBYTE NO_COMPU_METHOD 0 0 0 100 /end MEASUREMENT
            /begin BLOB cross_kind "" 0x1000 16 /end BLOB
            /begin COMPU_METHOD cm "" IDENTICAL "%4.2" "" /end COMPU_METHOD
            /begin COMPU_METHOD cm "" IDENTICAL "%4.2" "" /end COMPU_METHOD
            /begin COMPU_METHOD cm "" IDENTICAL "%4.2" "" /end COMPU_METHOD
        /end MODULE /end PROJECT"#;
        let (mut a2lfile, _) = load_from_string(A2L_TEXT, None, true).unwrap();
        // Removing one duplicate can invalidate the ItemList name index.
        a2lfile.project.module[0].compu_method.pop().unwrap();
        let log_msgs = super::check(&a2lfile);

        let messages: Vec<String> = log_msgs.iter().map(|msg| msg.to_string()).collect();
        assert_eq!(
            messages,
            [
                r#"Name collision: MEASUREMENT blocks on line 2 and 3 both use the name "same_kind""#,
                r#"Name collision: BLOB on line 5 and MEASUREMENT on line 4 both use the name "cross_kind""#,
                r#"Name collision: COMPU_METHOD blocks on line 6 and 7 both use the name "cm""#,
            ]
        );
    }

    #[test]
    fn check_shared_namespaces() {
        static A2L_TEXT: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin RECORD_LAYOUT rl
                AXIS_PTS_X 1 UBYTE INDEX_INCR DIRECT
                FNC_VALUES 2 UBYTE ROW_DIR DIRECT
            /end RECORD_LAYOUT
            /begin AXIS_PTS x "" 0x1000 NO_INPUT_QUANTITY rl 0 NO_COMPU_METHOD 5 0 100 /end AXIS_PTS
            /begin CHARACTERISTIC x "" VALUE 0x2000 rl 0 NO_COMPU_METHOD 0 100 /end CHARACTERISTIC
            /begin INSTANCE x "" tm 0x3000 /end INSTANCE
            /begin TYPEDEF_MEASUREMENT tm "" UBYTE NO_COMPU_METHOD 0 0 0 100 /end TYPEDEF_MEASUREMENT
            /begin TYPEDEF_AXIS x "" NO_INPUT_QUANTITY rl 0 NO_COMPU_METHOD 5 0 100 /end TYPEDEF_AXIS
            /begin TYPEDEF_BLOB x "" 1 /end TYPEDEF_BLOB
            /begin TYPEDEF_CHARACTERISTIC x "" VALUE rl 0 NO_COMPU_METHOD 0 100 /end TYPEDEF_CHARACTERISTIC
            /begin TYPEDEF_MEASUREMENT x "" UBYTE NO_COMPU_METHOD 0 0 0 100 /end TYPEDEF_MEASUREMENT
            /begin TYPEDEF_STRUCTURE x "" 1 /end TYPEDEF_STRUCTURE
            /begin COMPU_TAB x "" TAB_NOINTP 1 0 0 /end COMPU_TAB
            /begin COMPU_VTAB x "" TAB_VERB 1 0 "off" /end COMPU_VTAB
            /begin COMPU_VTAB_RANGE x "" 1 0 1 "off" /end COMPU_VTAB_RANGE
        /end MODULE /end PROJECT"#;
        let (file, _) = load_from_string(A2L_TEXT, None, true).unwrap();
        let errors = file.check();
        let expected = [
            ("AXIS_PTS", "CHARACTERISTIC"),
            ("AXIS_PTS", "INSTANCE"),
            ("TYPEDEF_AXIS", "TYPEDEF_BLOB"),
            ("TYPEDEF_AXIS", "TYPEDEF_CHARACTERISTIC"),
            ("TYPEDEF_AXIS", "TYPEDEF_MEASUREMENT"),
            ("TYPEDEF_AXIS", "TYPEDEF_STRUCTURE"),
            ("COMPU_TAB", "COMPU_VTAB"),
            ("COMPU_TAB", "COMPU_VTAB_RANGE"),
        ];
        assert_eq!(errors.len(), expected.len());
        for (first, other) in expected {
            assert!(
                errors.iter().any(|error| matches!(
                    error,
                    A2lError::NameCollisionError2 { blockname_1, blockname_2, .. }
                        if blockname_1 == first && blockname_2 == other
                )),
                "Missing collision: {first} and {other}"
            );
        }
    }

    #[test]
    fn check_separate_namespaces() {
        for (kind, fields) in [
            ("FRAME", "\"\" 1 2"),
            ("FUNCTION", "\"\""),
            ("GROUP", "\"\" ROOT"),
            ("RECORD_LAYOUT", "FNC_VALUES 1 UBYTE ROW_DIR DIRECT"),
            (
                "TRANSFORMER",
                r#""v" "dll32" "dll64" 1 ON_CHANGE NO_INVERSE_TRANSFORMER"#,
            ),
            ("UNIT", r#""" "V" DERIVED"#),
        ] {
            let block = format!("/begin {kind} x {fields} /end {kind}");
            let text = format!(
                r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
                    /begin MEASUREMENT x "" UBYTE NO_COMPU_METHOD 0 0 0 100 /end MEASUREMENT
                    {block}
                    {block}
                /end MODULE /end PROJECT"#
            );
            let (file, _) = load_from_string(&text, None, true).unwrap();
            let errors = file.check();
            assert!(
                matches!(
                    errors.as_slice(),
                    [A2lError::NameCollisionError { blockname, item_name, .. }]
                        if blockname == kind && item_name == "x"
                ),
                "{kind}: {errors:?}"
            );
        }
    }

    #[test]
    fn check_limit_order() {
        static A2L_TEXT: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin RECORD_LAYOUT rl FNC_VALUES 1 UBYTE ROW_DIR DIRECT /end RECORD_LAYOUT
            /begin RECORD_LAYOUT rl_axis AXIS_PTS_X 1 UBYTE INDEX_INCR DIRECT /end RECORD_LAYOUT
            /begin RECORD_LAYOUT rl_curve
                FNC_VALUES 1 UBYTE ROW_DIR DIRECT
                AXIS_PTS_X 2 UBYTE INDEX_INCR DIRECT
            /end RECORD_LAYOUT
            /begin CHARACTERISTIC c "" VALUE 0x1000 rl 0 NO_COMPU_METHOD 100 10 /end CHARACTERISTIC
            /begin CHARACTERISTIC curve "" CURVE 0x2000 rl_curve 0 NO_COMPU_METHOD 0 100
                /begin AXIS_DESCR STD_AXIS NO_INPUT_QUANTITY NO_COMPU_METHOD 5 100 10 /end AXIS_DESCR
            /end CHARACTERISTIC
            /begin AXIS_PTS ap "" 0x3000 NO_INPUT_QUANTITY rl_axis 0 NO_COMPU_METHOD 5 100 10 /end AXIS_PTS
            /begin MEASUREMENT meas "" UBYTE NO_COMPU_METHOD 0 0 100 10 /end MEASUREMENT
            /begin MEASUREMENT equal "" UBYTE NO_COMPU_METHOD 0 0 10 10 /end MEASUREMENT
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);

        // c, the axis of curve, ap and meas; equal limits are valid
        assert_eq!(log_msgs.len(), 4);
        for msg in &log_msgs {
            assert!(
                msg.to_string()
                    .contains("Lower limit 100 is greater than upper limit 10.")
            );
        }
    }

    #[test]
    fn check_dimensions() {
        static A2L_TEXT: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin RECORD_LAYOUT rl FNC_VALUES 1 UBYTE ROW_DIR DIRECT /end RECORD_LAYOUT
            /begin CHARACTERISTIC dim0 "" VAL_BLK 0x1000 rl 0 NO_COMPU_METHOD 0 100
                MATRIX_DIM 0
            /end CHARACTERISTIC
            /begin CHARACTERISTIC number0 "" VAL_BLK 0x2000 rl 0 NO_COMPU_METHOD 0 100
                NUMBER 0
            /end CHARACTERISTIC
            /begin CHARACTERISTIC valid "" VAL_BLK 0x3000 rl 0 NO_COMPU_METHOD 0 100
                MATRIX_DIM 2 3
            /end CHARACTERISTIC
            /begin MEASUREMENT meas "" UBYTE NO_COMPU_METHOD 0 0 0 100
                MATRIX_DIM 2 0
            /end MEASUREMENT
            /begin TYPEDEF_MEASUREMENT tm "" UBYTE NO_COMPU_METHOD 0 0 0 100 /end TYPEDEF_MEASUREMENT
            /begin INSTANCE inst "" tm 0x4000
                MATRIX_DIM 0
            /end INSTANCE
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);

        let messages: Vec<String> = log_msgs.iter().map(|msg| msg.to_string()).collect();
        assert_eq!(messages.len(), 4);
        assert!(messages[0].contains("dim0") && messages[0].contains("MATRIX_DIM"));
        assert!(messages[1].contains("number0") && messages[1].contains("NUMBER is 0"));
        assert!(messages[2].contains("meas") && messages[2].contains("MATRIX_DIM"));
        assert!(messages[3].contains("inst") && messages[3].contains("MATRIX_DIM"));
    }

    #[test]
    fn check_calc_limits() {
        // Compu method type FORM: limits are set to f64::MIN and f64::MAX
        let cm = CompuMethod::new(
            "".to_string(),
            "".to_string(),
            ConversionType::Form,
            "format".to_string(),
            "unit".to_string(),
        );
        let datatype = DataType::Ubyte;
        let (lower_limit, upper_limit) = super::calc_compu_method_limits(Some(&cm), datatype);
        // FORM conversion type: any value is allowed, because the formula is not evaluated
        assert_eq!(lower_limit, f64::MIN);
        assert_eq!(upper_limit, f64::MAX);

        // Compu method type LINEAR: limits are calculated
        let mut cm = CompuMethod::new(
            "".to_string(),
            "".to_string(),
            ConversionType::Linear,
            "format".to_string(),
            "unit".to_string(),
        );
        cm.coeffs_linear = Some(CoeffsLinear::new(33.0, 2.0));
        let datatype = DataType::Sbyte;
        let (lower_limit, upper_limit) = super::calc_compu_method_limits(Some(&cm), datatype);
        // linear conversion type: lower and upper limits are physical values
        assert_eq!(lower_limit, 33.0 * -128.0 + 2.0);
        assert_eq!(upper_limit, 33.0 * 127.0 + 2.0);

        // Compu method type RAT_FUNC, with a restricted formula: limits are calculated
        let mut cm = CompuMethod::new(
            "".to_string(),
            "".to_string(),
            ConversionType::RatFunc,
            "format".to_string(),
            "unit".to_string(),
        );
        cm.coeffs = Some(Coeffs::new(0.0, 3.5, 4.44, 0.0, 0.0, 2.0));
        let datatype = DataType::Slong;
        let (lower_limit, upper_limit) = super::calc_compu_method_limits(Some(&cm), datatype);
        // rational function conversion type: lower and upper limits are physical values
        // y = (3.5x + 4.44) / 2 -> x = (2y - 4.44) / 3.5
        assert_eq!(lower_limit, (2.0 * -2147483648.0 - 4.44) / 3.5);
        assert_eq!(upper_limit, (2.0 * 2147483647.0 - 4.44) / 3.5);

        // Compu method type RAT_FUNC, with a restricted formula for f64 values: limits are calculated
        // In this calculation, the value could go to INFINITY if the operations are done in the wrong order
        let mut cm = CompuMethod::new(
            "".to_string(),
            "".to_string(),
            ConversionType::RatFunc,
            "format".to_string(),
            "unit".to_string(),
        );
        cm.coeffs = Some(Coeffs::new(0.0, -3.5, 4.44, 0.0, 0.0, 2.0));
        let datatype = DataType::Float64Ieee;
        let (lower_limit, upper_limit) = super::calc_compu_method_limits(Some(&cm), datatype);
        // min and max values are not f64::MIN, f64::MAX, -f64::INFINITY or f64::INFINITY
        assert_ne!(lower_limit, f64::MIN);
        assert_ne!(upper_limit, f64::MAX);
        assert_ne!(lower_limit, -f64::INFINITY);
        assert_ne!(upper_limit, f64::INFINITY);

        // Compu method type RAT_FUNC, with a full formula: limits are set to f64::MIN and f64::MAX
        let mut cm = CompuMethod::new(
            "".to_string(),
            "".to_string(),
            ConversionType::RatFunc,
            "format".to_string(),
            "unit".to_string(),
        );
        cm.coeffs = Some(Coeffs::new(1.0, 3.5, 4.44, 2.0, 3.0, 4.0));
        let datatype = DataType::Slong;
        let (lower_limit, upper_limit) = super::calc_compu_method_limits(Some(&cm), datatype);
        assert_eq!(lower_limit, f64::MIN);
        assert_eq!(upper_limit, f64::MAX);

        // Compu method type IDENTICAL: limits are set to the datatype limits
        let cm = CompuMethod::new(
            "".to_string(),
            "".to_string(),
            ConversionType::Identical,
            "format".to_string(),
            "unit".to_string(),
        );
        let datatype = DataType::Float32Ieee;
        let (lower_limit, upper_limit) = super::calc_compu_method_limits(Some(&cm), datatype);
        // identical conversion type: any value is allowed, because the compu method does not modify the limits given by the datatype
        assert_eq!(lower_limit, f32::MIN as f64);
        assert_eq!(upper_limit, f32::MAX as f64);
    }

    #[test]
    fn check_limits() {
        static A2L_TEXT: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin CHARACTERISTIC c "" CURVE 0x1234 rl 0 cm 0 100000
                /begin AXIS_DESCR STD_AXIS NO_INPUT_QUANTITY NO_COMPU_METHOD 1 -1E39 1E39
                /end AXIS_DESCR
            /end CHARACTERISTIC
            /begin AXIS_PTS axis_points "" 0x2000 NO_INPUT_QUANTITY rl2 0 cm2 3 -100000.0 100000.0
            /end AXIS_PTS
            /begin MEASUREMENT m "" ULONG cm3 1 1.0 -1000000 1000000
            /end MEASUREMENT
            /begin RECORD_LAYOUT rl
                FNC_VALUES 0 UWORD ROW_DIR DIRECT
                AXIS_PTS_X 0 FLOAT32_IEEE INDEX_INCR DIRECT
            /end RECORD_LAYOUT
            /begin RECORD_LAYOUT rl2
                AXIS_PTS_X 0 SWORD INDEX_INCR DIRECT
            /end RECORD_LAYOUT
            /begin COMPU_METHOD cm "" LINEAR "%4.2" "unit"
                COEFFS_LINEAR 0.5 0
            /end COMPU_METHOD
            /begin COMPU_METHOD cm2 "" RAT_FUNC "%4.2" "unit"
                COEFFS 0 500 4000 0 0 2.222
            /end COMPU_METHOD
            /begin COMPU_METHOD cm3 "" IDENTICAL "%4.2" "unit"
            /end COMPU_METHOD
        /end MODULE /end PROJECT"#;
        let (mut a2lfile, _) = load_from_string(A2L_TEXT, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);
        // invalid limits for each of CHARACTERISTIC, AXIS_DESCR, AXIS_PTS, and MEASUREMENT
        assert_eq!(log_msgs.len(), 4);

        // fix the errors in each item, now no errors should be reported
        a2lfile.project.module[0].characteristic[0].upper_limit = u16::MAX as f64 * 0.5;
        a2lfile.project.module[0].characteristic[0].axis_descr[0].upper_limit = f32::MAX as f64;
        a2lfile.project.module[0].characteristic[0].axis_descr[0].lower_limit = f32::MIN as f64;
        a2lfile.project.module[0].axis_pts[0].upper_limit =
            ((i16::MAX as f64 * 2.222) - 4000.0) / 500.0;
        a2lfile.project.module[0].axis_pts[0].lower_limit =
            ((i16::MIN as f64 * 2.222) - 4000.0) / 500.0;
        a2lfile.project.module[0].measurement[0].lower_limit = u32::MIN as f64;
        let log_msgs = super::check(&a2lfile);
        assert_eq!(log_msgs.len(), 0);
    }

    #[test]
    fn axis_pts_with_this() {
        // if an AXIS is defined inside a TYPEDEF_STRUCTURE, then the AXIS_PTS_REF may refer to a structure component using THIS.component_name
        // valid THIS reference
        static A2L_TEXT: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin TYPEDEF_AXIS lookup_axis_type "LookUpTable axis" NO_INPUT_QUANTITY F32 0 NO_COMPU_METHOD 16 -1E32 1E32
            /end TYPEDEF_AXIS
            /begin TYPEDEF_CHARACTERISTIC lookup_values_type "LookUpTable values" MAP F32 0 NO_COMPU_METHOD -1E32 1E32
                /begin AXIS_DESCR COM_AXIS NO_INPUT_QUANTITY NO_COMPU_METHOD 16 0.0 0.0
                    AXIS_PTS_REF THIS.lookup_axis
                /end AXIS_DESCR
                /begin AXIS_DESCR CURVE_AXIS NO_INPUT_QUANTITY NO_COMPU_METHOD 16 0.0 0.0
                    CURVE_AXIS_REF THIS.lookup_axis
                /end AXIS_DESCR
            /end TYPEDEF_CHARACTERISTIC
            /begin TYPEDEF_STRUCTURE LookUpTable "" 128 CONSISTENT_EXCHANGE
                /begin STRUCTURE_COMPONENT lookup_axis lookup_axis_type 0 /end STRUCTURE_COMPONENT
                /begin STRUCTURE_COMPONENT lookup_values lookup_values_type 64 /end STRUCTURE_COMPONENT
            /end TYPEDEF_STRUCTURE
            /begin INSTANCE lockup_table "" LookUpTable 0x80010000 /end INSTANCE
            /begin RECORD_LAYOUT F32
                FNC_VALUES 0 FLOAT32_IEEE ROW_DIR DIRECT
            /end RECORD_LAYOUT
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);
        assert_eq!(log_msgs.len(), 0);

        // invalid THIS reference
        static A2L_TEXT2: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin TYPEDEF_CHARACTERISTIC lookup_values_type "LookUpTable values" CURVE F32 0 NO_COMPU_METHOD -1E32 1E32
                /begin AXIS_DESCR COM_AXIS NO_INPUT_QUANTITY NO_COMPU_METHOD 16 0.0 0.0
                    AXIS_PTS_REF THIS.lookup_axis
                    CURVE_AXIS_REF THIS.lookup_axis
                /end AXIS_DESCR
            /end TYPEDEF_CHARACTERISTIC
            /begin TYPEDEF_STRUCTURE LookUpTable "" 128 CONSISTENT_EXCHANGE
                /begin STRUCTURE_COMPONENT lookup_values lookup_values_type 64 /end STRUCTURE_COMPONENT
            /end TYPEDEF_STRUCTURE
            /begin INSTANCE lockup_table "" LookUpTable 0x80010000 /end INSTANCE
            /begin RECORD_LAYOUT F32
                FNC_VALUES 0 FLOAT32_IEEE ROW_DIR DIRECT
            /end RECORD_LAYOUT
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT2, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);
        assert_eq!(log_msgs.len(), 3);
    }

    #[test]
    fn check_instance_references() {
        // a CHARACTERISTIC that uses a structure component in an INSTANCE as the input of its AXIS_DESCR
        static A2L_TEXT2: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin TYPEDEF_MEASUREMENT td_measurement "" UBYTE NO_COMPU_METHOD 1 1 0 100
            /end TYPEDEF_MEASUREMENT
            /begin TYPEDEF_STRUCTURE td_struct "" 128 CONSISTENT_EXCHANGE
                /begin STRUCTURE_COMPONENT item td_measurement 1 /end STRUCTURE_COMPONENT
            /end TYPEDEF_STRUCTURE
            /begin INSTANCE inst "" td_struct 0x80010000 /end INSTANCE
            /begin RECORD_LAYOUT F32
                FNC_VALUES 0 FLOAT32_IEEE ROW_DIR DIRECT
            /end RECORD_LAYOUT
            /begin CHARACTERISTIC char "" CURVE 0x1234 rl 0 NO_COMPU_METHOD 0.0 1.0
                /begin AXIS_DESCR STD_AXIS inst.item NO_COMPU_METHOD 1 0 100
                /end AXIS_DESCR
            /end CHARACTERISTIC
            /begin RECORD_LAYOUT rl
                FNC_VALUES 0 FLOAT32_IEEE ROW_DIR DIRECT
                AXIS_PTS_X 1 FLOAT32_IEEE INDEX_INCR DIRECT
            /end RECORD_LAYOUT
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT2, None, true).unwrap();
        let log_msgs = super::check(&a2lfile);
        assert_eq!(log_msgs.len(), 0);
    }

    #[test]
    fn check_overlapping_addresses() {
        static A2L_TEXT: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin RECORD_LAYOUT rl_word FNC_VALUES 1 UWORD ROW_DIR DIRECT /end RECORD_LAYOUT
            /begin RECORD_LAYOUT rl_axis
                NO_AXIS_PTS_X 1 UWORD
                AXIS_PTS_X 2 FLOAT32_IEEE INDEX_INCR DIRECT
            /end RECORD_LAYOUT
            /begin RECORD_LAYOUT rl_curve
                NO_AXIS_PTS_X 1 UBYTE
                AXIS_PTS_X 2 UWORD INDEX_INCR DIRECT
                FNC_VALUES 3 UWORD COLUMN_DIR DIRECT
            /end RECORD_LAYOUT
            /begin CHARACTERISTIC block "" VAL_BLK 0x1000 rl_word 0 NO_COMPU_METHOD 0 100 NUMBER 4 /end CHARACTERISTIC
            /begin CHARACTERISTIC block_alias "" VAL_BLK 0x1000 rl_word 0 NO_COMPU_METHOD 0 100 NUMBER 4 /end CHARACTERISTIC
            /begin CHARACTERISTIC in_block "" VALUE 0x1004 rl_word 0 NO_COMPU_METHOD 0 100 /end CHARACTERISTIC
            /begin CHARACTERISTIC in_block_alias "" VALUE 0x1004 rl_word 0 NO_COMPU_METHOD 0 100 /end CHARACTERISTIC
            /begin CHARACTERISTIC after_block "" VALUE 0x1008 rl_word 0 NO_COMPU_METHOD 0 100 /end CHARACTERISTIC
            /begin CHARACTERISTIC bit "" VALUE 0x1004 rl_word 0 NO_COMPU_METHOD 0 1 BIT_MASK 0x1 /end CHARACTERISTIC
            /begin CHARACTERISTIC ext "" VALUE 0x1004 rl_word 0 NO_COMPU_METHOD 0 100 ECU_ADDRESS_EXTENSION 1 /end CHARACTERISTIC
            /begin CHARACTERISTIC no_addr "" VALUE 0 rl_word 0 NO_COMPU_METHOD 0 100 /end CHARACTERISTIC
            /begin AXIS_PTS axis "" 0x2000 NO_INPUT_QUANTITY rl_axis 0 NO_COMPU_METHOD 4 0 100 /end AXIS_PTS
            /begin CHARACTERISTIC in_axis "" VALUE 0x2010 rl_word 0 NO_COMPU_METHOD 0 100 /end CHARACTERISTIC
            /begin CHARACTERISTIC curve "" CURVE 0x3000 rl_curve 0 NO_COMPU_METHOD 0 100
                /begin AXIS_DESCR STD_AXIS NO_INPUT_QUANTITY NO_COMPU_METHOD 3 0 100 /end AXIS_DESCR
            /end CHARACTERISTIC
            /begin CHARACTERISTIC in_curve "" VALUE 0x300C rl_word 0 NO_COMPU_METHOD 0 100 /end CHARACTERISTIC
            /begin CHARACTERISTIC after_curve "" VALUE 0x300E rl_word 0 NO_COMPU_METHOD 0 100 /end CHARACTERISTIC
            /begin CHARACTERISTIC fix_curve "" CURVE 0x4000 rl_word 0 NO_COMPU_METHOD 0 100
                /begin AXIS_DESCR FIX_AXIS NO_INPUT_QUANTITY NO_COMPU_METHOD 8 0 10 FIX_AXIS_PAR_DIST 0 1 3 /end AXIS_DESCR
            /end CHARACTERISTIC
            /begin CHARACTERISTIC after_fix_curve "" VALUE 0x4006 rl_word 0 NO_COMPU_METHOD 0 100 /end CHARACTERISTIC
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT, None, true).unwrap();
        let overlapping = |allow_aliases| {
            let mut names = Vec::new();
            for msg in super::check_overlapping_addresses(&a2lfile, allow_aliases) {
                if let A2lError::ContentError { item_name, .. } = msg {
                    names.push(item_name);
                }
            }
            names
        };
        // sizes: block 4 * 2, axis 2 + 4 * 4, curve 1 + 3 * 2 + 3 * 2, fix_curve 3 * 2
        assert_eq!(
            overlapping(false),
            [
                "block_alias",
                "in_block",
                "in_block_alias",
                "in_axis",
                "in_curve"
            ]
        );
        // in_block_alias is still reported: it also overlaps block, which is not an alias
        assert_eq!(
            overlapping(true),
            ["in_block", "in_block_alias", "in_axis", "in_curve"]
        );
    }

    #[test]
    fn check_overlapping_addresses_2() {
        static A2L_TEXT: &str = r#"ASAP2_VERSION 1 71 /begin PROJECT p "" /begin MODULE m ""
            /begin RECORD_LAYOUT rl_word FNC_VALUES 1 UWORD ROW_DIR DIRECT /end RECORD_LAYOUT
            /begin RECORD_LAYOUT rl_f64 FNC_VALUES 1 FLOAT64_IEEE ROW_DIR DIRECT /end RECORD_LAYOUT
            /begin RECORD_LAYOUT rl_axis
                NO_AXIS_PTS_X 1 UWORD
                AXIS_PTS_X 2 FLOAT64_IEEE INDEX_INCR DIRECT
                FNC_VALUES 3 FLOAT64_IEEE COLUMN_DIR DIRECT
            /end RECORD_LAYOUT
            /begin CHARACTERISTIC huge_blk "" VAL_BLK 0x1000 rl_f64 0 NO_COMPU_METHOD 0 100
                MATRIX_DIM 65535 65535 65535 65535 65535
            /end CHARACTERISTIC
            /begin CHARACTERISTIC huge_cube "" CUBE_5 0x2000 rl_axis 0 NO_COMPU_METHOD 0 100
                /begin AXIS_DESCR STD_AXIS NO_INPUT_QUANTITY NO_COMPU_METHOD 65535 0 100 /end AXIS_DESCR
                /begin AXIS_DESCR STD_AXIS NO_INPUT_QUANTITY NO_COMPU_METHOD 65535 0 100 /end AXIS_DESCR
                /begin AXIS_DESCR STD_AXIS NO_INPUT_QUANTITY NO_COMPU_METHOD 65535 0 100 /end AXIS_DESCR
                /begin AXIS_DESCR STD_AXIS NO_INPUT_QUANTITY NO_COMPU_METHOD 65535 0 100 /end AXIS_DESCR
                /begin AXIS_DESCR STD_AXIS NO_INPUT_QUANTITY NO_COMPU_METHOD 65535 0 100 /end AXIS_DESCR
            /end CHARACTERISTIC
            /begin CHARACTERISTIC zero_dim_blk "" VAL_BLK 0x3000 rl_word 0 NO_COMPU_METHOD 0 100
                MATRIX_DIM 4 0 0
            /end CHARACTERISTIC
            /begin CHARACTERISTIC in_zero_dim_blk "" VALUE 0x3006 rl_word 0 NO_COMPU_METHOD 0 100 /end CHARACTERISTIC
            /begin CHARACTERISTIC after_zero_dim_blk "" VALUE 0x3008 rl_word 0 NO_COMPU_METHOD 0 100 /end CHARACTERISTIC
        /end MODULE /end PROJECT"#;
        let (a2lfile, _) = load_from_string(A2L_TEXT, None, false).unwrap();
        let mut names = Vec::new();
        // objects whose size overflows u64 must be skipped instead of causing a panic
        for msg in super::check_overlapping_addresses(&a2lfile, false) {
            if let A2lError::ContentError { item_name, .. } = msg {
                names.push(item_name);
            }
        }
        // a dimension of 0 in MATRIX_DIM counts as 1, so zero_dim_blk has 4 * 2 bytes
        assert_eq!(names, ["in_zero_dim_blk"]);
    }
}
