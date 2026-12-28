import copy
from .parser import stmt
from .field_group import FieldGroup
def parse_file(
    filename:str,
    normalize_occurs=True,
    normalize_duplicate_field_names=True,
    calculate_positions=True,
    *,
    fixed_format=False
) -> FieldGroup:
    if hasattr(filename, "read"):
        contents = filename.read()
    else:
        with open(filename, encoding="utf-8") as source:
            contents = source.read()
    return parse_string(
        contents,
        normalize_occurs=normalize_occurs,
        normalize_duplicate_field_names=normalize_duplicate_field_names,
        calculate_positions=calculate_positions,
        fixed_format=fixed_format,
    )

def parse_string(
    contents:str,
    normalize_occurs=True,
    normalize_duplicate_field_names=True,
    calculate_positions=True,
    *,
    fixed_format=False
) -> FieldGroup:
    if fixed_format:
        # Keep physical line and column numbers for parser error messages.
        contents = "\n".join(
            "" if line[6:7] == "*" else " " * 7 + line[7:72]
            for line in contents.splitlines()
        )
    result:FieldGroup = stmt.parseString(contents,parseAll=True)
    # rearrange in a tree structure
    return _post_process(
        result,
        normalize_occurs=normalize_occurs,
        normalize_duplicate_field_names=normalize_duplicate_field_names,
        calculate_positions=calculate_positions
    )

# utility function to rearrange the fields in a tree structure based on the field IDs
def _relocate_field(root,field_list):
    root.children = []
    field_list.pop(0)
    while len(field_list)>0:
        field = field_list[0]
        # print(f"{field} under root: {root}")
        if field.level > root.level:
            root.children.append(_relocate_field(copy.copy(field),field_list))
        else:
            break
    return root

def _list_to_tree(field_list):
    return _relocate_field(copy.copy(field_list[0]),field_list.copy())

def _pprint_tree(root:FieldGroup,level=0):
    indent = "".join(['  ']*level)
    print(f"{indent}{root.title}")
    if type(root)==FieldGroup:
        for child in root.children:
            _pprint_tree(child,level+1)

def _post_process(
    result:FieldGroup,
    normalize_occurs:bool,
    normalize_duplicate_field_names:bool,
    calculate_positions:bool
) -> FieldGroup:
    root = _list_to_tree(result)
    if calculate_positions:
        root.calculate_positions()
    elif normalize_occurs:
        # calculate_positions normalizes occurs by default
        root._normalize_occurs()
    return root

