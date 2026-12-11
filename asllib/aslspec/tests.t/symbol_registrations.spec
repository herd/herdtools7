typedef TestContainer[[T]] = TestLeaf(value: T);
typedef RegistrationRecord = [
  item_value: Z,
  custom_value: Z @math_macro \CustomField
];
typedef ExplicitType @math_macro \ExternalType;
constant leaf_label: ASTLabels @math_macro \TestLeaf;
operator custom_operator(x: Z, y: Z, z: Z) -> Z
  @custom @math_macro \ExternalOperator;

function get_field(r: RegistrationRecord) -> Z =
  --
  r.item_value;
;

render rule get_field;
