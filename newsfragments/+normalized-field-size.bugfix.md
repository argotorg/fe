`size_of` of a struct or enum whose field is written as an associated type, such as `f: <A as Tr>::Out`, now has the field's size instead of failing.
