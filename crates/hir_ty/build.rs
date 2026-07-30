#![expect(clippy::unimplemented, reason = "build script, best tool for the job")]

use itertools::Itertools as _;
use std::{
    collections::BTreeMap,
    env, error,
    ffi::os_str::Display,
    fmt,
    fs::{self, File},
    io,
    path::PathBuf,
    str::FromStr,
};

trait SerializeToRust {
    fn to_rust(&self) -> String;
}

#[derive(Default)]
struct Builtin {
    overloads: Vec<Overload>,
}

enum Generic {
    VecSize,
    Type,
    TexelFormat,
    OverrideExpression(OverrideExpression),
}

impl SerializeToRust for Generic {
    fn to_rust(&self) -> String {
        match self {
            Generic::VecSize => "Generic::VecSize".to_owned(),
            Generic::Type => "Generic::Type".to_owned(),
            Generic::TexelFormat => "Generic::TexelFormat".to_owned(),
            Generic::OverrideExpression(override_expression) => {
                format!(
                    "Generic::OverrideExpression(OverrideExpression({}))",
                    override_expression.0
                )
            },
        }
    }
}

#[derive(Clone)]
struct OverrideExpression(String);

struct Overload {
    generics: KnownGenerics,
    return_type: Option<TypeKind>,
    parameters: Vec<(TypeKind, Option<String>)>,
}

enum TypeKind {
    AbstractFloat,
    AbstractInt,
    Vec(VecSize, Box<Self>),
    Matrix(VecSize, VecSize, Box<Self>),
    Texture(TextureType),
    Sampler {
        comparison: bool,
    },
    Bool,
    F16,
    F32,
    I32,
    U32,
    RuntimeArray(Box<Self>),
    Pointer(Box<Self>),
    Atomic(Box<Self>),
    Bound(usize),
    StorageTypeOfTexelFormat(usize),
    /// `(name, field names and types)`.
    BuiltinStruct(Name, Vec<(String, Box<Self>)>),
    // must be an override-expression
    Buffer(OverrideExpression),
    RuntimeBuffer,

    // naga extensions
    /// This is from naga's `SHADER_INT64` extension.
    I64,
    /// This is from naga's `SHADER_INT64` extension.
    U64,
}

struct Name(String);

impl SerializeToRust for Name {
    fn to_rust(&self) -> String {
        format!(r#""{}".to_owned()"#, self.0)
    }
}

enum VecSize {
    Two,
    Three,
    Four,
    Bound(usize),
}

impl SerializeToRust for VecSize {
    fn to_rust(&self) -> String {
        match self {
            Self::Two => format!("VecSize::Two"),
            Self::Three => format!("VecSize::Three"),
            Self::Four => format!("VecSize::Four"),
            Self::Bound(variable) => {
                format!("VecSize::BoundVariable(BoundVariable {{ index: {variable} }})")
            },
        }
    }
}

struct TextureType {
    pub dimension: TextureDimensionality,
    pub arrayed: bool,
    pub multisampled: bool,
    pub kind: TextureKind,
}

#[derive(Debug)]
enum TexelFormat {
    Any,
    Bound(usize),
}

impl SerializeToRust for TexelFormat {
    fn to_rust(&self) -> String {
        match self {
            TexelFormat::Any => "TexelFormat::Any".to_owned(),
            TexelFormat::Bound(variable) => {
                format!("TexelFormat::BoundVariable(BoundVariable {{ index: {variable} }})")
            },
        }
    }
}

#[derive(Debug)]
enum AccessMode {
    ReadWrite,
    Read,
    Write,
}

impl SerializeToRust for AccessMode {
    fn to_rust(&self) -> String {
        match self {
            AccessMode::ReadWrite => "AccessMode::ReadWrite".to_owned(),
            AccessMode::Read => "AccessMode::Read".to_owned(),
            AccessMode::Write => "AccessMode::Write".to_owned(),
        }
    }
}

impl FromStr for AccessMode {
    type Err = ();

    fn from_str(string: &str) -> Result<Self, Self::Err> {
        Ok(match string {
            "read_write" | "_" => Self::ReadWrite,
            "read" => Self::Read,
            "write" => Self::Write,
            _ => return Err(()),
        })
    }
}

enum TextureKind {
    Sampled(Box<TypeKind>),
    Storage(TexelFormat, AccessMode),
    Depth,
    External,
}

impl SerializeToRust for TextureKind {
    fn to_rust(&self) -> String {
        match self {
            TextureKind::Sampled(inner) => format!("TextureKind::Sampled({})", inner.to_rust()),
            TextureKind::Storage(texel_format, access_mode) => {
                format!(
                    "TextureKind::Storage({}, {})",
                    texel_format.to_rust(),
                    access_mode.to_rust(),
                )
            },
            TextureKind::Depth => "TextureKind::Depth".to_owned(),
            TextureKind::External => "TextureKind::External".to_owned(),
        }
    }
}

#[derive(Debug)]
enum TextureDimensionality {
    D1,
    D2,
    D3,
    Cube,
}

impl SerializeToRust for TextureDimensionality {
    fn to_rust(&self) -> String {
        match self {
            TextureDimensionality::D1 => "TextureDimensionality::D1".to_owned(),
            TextureDimensionality::D2 => "TextureDimensionality::D2".to_owned(),
            TextureDimensionality::D3 => "TextureDimensionality::D3".to_owned(),
            TextureDimensionality::Cube => "TextureDimensionality::Cube".to_owned(),
        }
    }
}

fn main() -> Result<(), Box<dyn error::Error>> {
    println!("cargo::rerun-if-changed=builtins.wgsl.txt");

    let directory = PathBuf::from(env::var("OUT_DIR")?).join("generated");
    fs::create_dir_all(&directory)?;
    let path = directory.join("builtins.rs");
    let mut file = File::create(path)?;

    let mut builtins: BTreeMap<String, Builtin> = BTreeMap::new();

    let builtins_file = fs::read_to_string("builtins.wgsl.txt")?;
    for line in builtins_file.lines() {
        if line.is_empty() || line.starts_with("//") {
            continue;
        }
        let (name, overload) = parse_line(line);
        let builtin = builtins.entry(name.to_owned()).or_default();
        builtin.overloads.push(overload);
    }

    // panic!("{:#?}", builtins);

    for (name, builtin) in &builtins {
        builtin_to_rust(&mut file, name, builtin)?;
    }
    foo(&mut file, &builtins)?;

    Ok(())
}

fn foo(
    destination: &mut dyn io::Write,
    builtins: &BTreeMap<String, Builtin>,
) -> io::Result<()> {
    write!(
        destination,
        r#"
#[allow(warnings)]
#[allow(nonstandard_style)]
#[allow(clippy::all, reason = "generated code")]
#[allow(clippy::nursery, reason = "generated code")]
#[allow(clippy::pedantic, reason = "generated code")]
#[allow(clippy::restriction, reason = "generated code")]
#[allow(rustc::all, reason = "generated code")]
impl Builtin {{
    pub fn for_name(database: &dyn HirDatabase, name: &Name) -> Option<Builtin> {{
        match name.as_str() {{"#
    )?;

    for name in builtins.keys() {
        if name.starts_with("op") {
            continue;
        }

        write!(
            destination,
            r#""{name}" => Some(Builtin::builtin_{name}(database)),"#
        )?;
    }
    write!(
        destination,
        "_ => None,
        }}
    }}
}}
    "
    )?;

    write!(
        destination,
        r#"
#[allow(warnings)]
#[allow(nonstandard_style)]
#[allow(clippy::all, reason = "generated code")]
#[allow(clippy::nursery, reason = "generated code")]
#[allow(clippy::pedantic, reason = "generated code")]
#[allow(clippy::restriction, reason = "generated code")]
#[allow(rustc::all, reason = "generated code")]
impl Builtin {{
    pub const ALL_BUILTINS: &'static [&'static str] = &["#
    )?;

    for name in builtins.keys() {
        if name.starts_with("op") {
            continue;
        }
        write!(destination, r#""{name}", "#)?;
    }

    write!(destination, "    ];\n}}")?;

    Ok(())
}

fn parse_line(line: &str) -> (&str, Overload) {
    let (name, line) = line
        .split_once('(')
        .expect("all builtins are functions, so each line should have parentheses");
    let (parameters, line) = line
        .split_once(')')
        .expect("all builtins are functions, so each line should have parentheses");
    let return_type = line.trim_start_matches(" ->").trim();

    let mut generics = KnownGenerics::default();
    let parameters: Vec<_> = parameters
        .split(',')
        .filter(|parameter| !parameter.is_empty())
        .map(|r#type| match r#type.find(':') {
            Some(index) if !r#type[index..].starts_with("::") => {
                let (name, r#type) = r#type.split_at(index);
                let r#type = &r#type[1..];
                let name = name.trim();
                let name = (!name.is_empty()).then(|| name.to_owned());
                (parse_type(&mut generics, r#type.trim()), name)
            },
            // TODO remove this branch
            _ => (parse_type(&mut generics, r#type.trim()), None),
        })
        .collect();

    let return_type = match return_type {
        "" => None,
        _ => Some(parse_type(&mut generics, return_type.trim())),
    };

    (
        name,
        Overload {
            generics,
            return_type,
            parameters,
        },
    )
}

fn parse_generic(r#type: &str) -> Option<(&str, &str)> {
    let (r#type, rest) = r#type.split_once('<')?;
    let inner = rest.strip_suffix('>')?;
    Some((r#type, inner))
}

fn parse_vec_size(
    generics: &mut KnownGenerics,
    size: char,
) -> VecSize {
    match size {
        '2' => VecSize::Two,
        '3' => VecSize::Three,
        '4' => VecSize::Four,
        other => {
            let length = generics.len();
            let (index, _) = generics
                .entry(other.to_string())
                .or_insert((length, Generic::VecSize));
            VecSize::Bound(*index)
        },
    }
}

fn parse_texel_format(
    generics: &mut KnownGenerics,
    format: char,
) -> TexelFormat {
    match format {
        '_' => TexelFormat::Any,
        other => {
            let length = generics.len();
            let (index, _) = generics
                .entry(other.to_string())
                .or_insert((length, Generic::TexelFormat));
            TexelFormat::Bound(*index)
        },
    }
}

fn only_char(input: &str) -> char {
    let mut characters = input.chars();
    let value = characters.next().unwrap();
    assert!(characters.next().is_none());

    value
}

type KnownGenerics = BTreeMap<String, (usize, Generic)>;

fn parse_type(
    generics: &mut KnownGenerics,
    r#type: &str,
) -> TypeKind {
    if let Some((r#type, inner)) = parse_generic(r#type) {
        if let Some(size) = r#type.strip_prefix("vec") {
            let size = only_char(size);
            let size = parse_vec_size(generics, size);
            let inner = parse_type(generics, inner.trim());
            return TypeKind::Vec(size, Box::new(inner));
        } else if let Some(texture_storage) = r#type.strip_prefix("texture_storage_") {
            let (format, mode) = inner.split_once(';').unwrap();
            let format = parse_texel_format(generics, only_char(format));
            let mode = mode.parse().unwrap();
            let texture_storage_type = texture_storage_type(format, mode, texture_storage, r#type);
            return TypeKind::Texture(texture_storage_type);
        } else if let Some(texture) = r#type.strip_prefix("texture_") {
            let inner = parse_type(generics, inner.trim());
            let texture_type = texture_type(inner, texture, r#type);
            return TypeKind::Texture(texture_type);
        } else if let Some(size) = r#type.strip_prefix("mat") {
            let mut characters = size.chars();
            let columns = characters.next().unwrap();
            assert_eq!(characters.next().unwrap(), 'x');
            let rows = characters.next().unwrap();
            assert!(characters.next().is_none());
            let columns = parse_vec_size(generics, columns);
            let rows = parse_vec_size(generics, rows);
            let inner = parse_type(generics, inner.trim());
            return TypeKind::Matrix(columns, rows, Box::new(inner));
        } else if r#type == "array" {
            let inner = parse_type(generics, inner.trim());
            return TypeKind::RuntimeArray(Box::new(inner));
        } else if r#type == "ptr" {
            let inner = parse_type(generics, inner.trim());
            return TypeKind::Pointer(Box::new(inner));
        } else if r#type == "atomic" {
            let inner = parse_type(generics, inner.trim());
            return TypeKind::Atomic(Box::new(inner));
        } else if r#type == "buffer" {
            if let Some((key, value)) = generics.first_key_value() {
                return match &value.1 {
                    Generic::Type | Generic::TexelFormat | Generic::VecSize => {
                        panic!("{key} is not an override expression")
                    },
                    Generic::OverrideExpression(override_expression) => {
                        TypeKind::Buffer(override_expression.clone())
                    },
                };
            }
            return TypeKind::RuntimeBuffer;
        }
        unimplemented!("{}", r#type);
    }

    if let Some(texture) = r#type.strip_prefix("texture_") {
        #[rustfmt::skip]
        let texture_type = match texture {
            "depth_2d" => TextureType { dimension: TextureDimensionality::D2, arrayed: false, multisampled: false, kind: TextureKind::Depth },
            "depth_2d_array" => TextureType { dimension: TextureDimensionality::D2, arrayed: true, multisampled: false, kind: TextureKind::Depth },
            "depth_cube" => TextureType { dimension: TextureDimensionality::Cube, arrayed: false, multisampled: false, kind: TextureKind::Depth },
            "depth_cube_array" => TextureType { dimension: TextureDimensionality::Cube, arrayed: true, multisampled: false, kind: TextureKind::Depth },
            "depth_multisampled_2d" => TextureType { dimension: TextureDimensionality::D2, arrayed: false, multisampled: true, kind: TextureKind::Depth },
            "external" => TextureType { dimension: TextureDimensionality::D2, arrayed: false, multisampled: false, kind: TextureKind::External },
            _ => unimplemented!("{}", r#type),
        };
        return TypeKind::Texture(texture_type);
    }

    // Parse builtin struct types.
    // format: struct __name { field1: type1, field2: type2 }
    if let Some(struct_pos) = r#type.find("struct ") {
        let brace_pos = r#type[struct_pos..].find('{').unwrap();
        let name = &r#type[..brace_pos];
        let fields_str = r#type[brace_pos + 1..].strip_suffix('}').unwrap();
        let fields = fields_str
            .trim()
            .split(',')
            .map(str::trim)
            .filter(|member| !member.is_empty())
            .map(|member| {
                let (field_name, field_type) = member.split_once(':').unwrap();
                (
                    field_name.trim().to_owned(),
                    Box::new(parse_type(generics, field_type.trim())),
                )
            })
            .collect();
        return TypeKind::BuiltinStruct(Name(name.to_owned()), fields);
    }

    match r#type {
        "bool" => TypeKind::Bool,
        "f16" => TypeKind::F16,
        "f32" => TypeKind::F32,
        "AbstractFloat" => TypeKind::AbstractFloat,
        "AbstractInt" => TypeKind::AbstractInt,
        "i32" => TypeKind::I32,
        "u32" => TypeKind::U32,
        "i64" => TypeKind::I64,
        "u64" => TypeKind::U64,
        "sampler" => TypeKind::Sampler { comparison: false },
        "sampler_comparison" => TypeKind::Sampler { comparison: true },
        "F::StorageType" => {
            let variable = generics.get("F").unwrap().0;
            TypeKind::StorageTypeOfTexelFormat(variable)
        },
        "buffer" => match generics.first_entry() {
            Some(entry) => match &entry.get().1 {
                Generic::VecSize => panic!("wrong generic"),
                Generic::Type => panic!("wrong generic"),
                Generic::TexelFormat => panic!("wrong generic"),
                Generic::OverrideExpression(override_expression) => {
                    TypeKind::Buffer(override_expression.clone())
                },
            },
            None => TypeKind::RuntimeBuffer,
        },
        other if other.len() == 1 => {
            let generic = r#type.chars().next().unwrap();
            let length = generics.len();
            let (index, _) = generics
                .entry(generic.to_string())
                .or_insert((length, Generic::Type));
            return TypeKind::Bound(*index);
        },
        other => unimplemented!(
            "type: {type}, generics: {}",
            generics
                .iter()
                .map(|generic| format!("{} {}", generic.0, generic.1.1.to_rust()))
                .join(", ")
        ),
    }
}

fn texture_type(
    inner: TypeKind,
    texture: &str,
    r#type: &str,
) -> TextureType {
    #[rustfmt::skip]
    let r#type = match texture {
        "1d" => TextureType { dimension: TextureDimensionality::D1, arrayed: false, multisampled: false, kind: TextureKind::Sampled(Box::new(inner)) },
        "2d" => TextureType { dimension: TextureDimensionality::D2, arrayed: false, multisampled: false, kind: TextureKind::Sampled(Box::new(inner)) },
        "2d_array" => TextureType { dimension: TextureDimensionality::D2, arrayed: true, multisampled: false, kind: TextureKind::Sampled(Box::new(inner)) },
        "3d" => TextureType { dimension: TextureDimensionality::D3, arrayed: false, multisampled: false, kind: TextureKind::Sampled(Box::new(inner)) },
        "cube" => TextureType { dimension: TextureDimensionality::Cube, arrayed: false, multisampled: false, kind: TextureKind::Sampled(Box::new(inner)) },
        "cube_array" => TextureType { dimension: TextureDimensionality::Cube, arrayed: true, multisampled: false, kind: TextureKind::Sampled(Box::new(inner)) },
        "multisampled_2d" => TextureType { dimension: TextureDimensionality::D2, arrayed: false, multisampled: true, kind: TextureKind::Sampled(Box::new(inner)) },
        _ => unimplemented!("{}", r#type),
    };
    r#type
}

fn texture_storage_type(
    format: TexelFormat,
    mode: AccessMode,
    texture: &str,
    r#type: &str,
) -> TextureType {
    #[rustfmt::skip]
    let r#type = match texture {
        "1d" => TextureType { dimension: TextureDimensionality::D1, arrayed: false, multisampled: false, kind: TextureKind::Storage(format, mode) },
        "2d" => TextureType { dimension: TextureDimensionality::D2, arrayed: false, multisampled: false, kind: TextureKind::Storage(format, mode) },
        "2d_array" => TextureType { dimension: TextureDimensionality::D2, arrayed: true, multisampled: false, kind: TextureKind::Storage(format, mode) },
        "3d" => TextureType { dimension: TextureDimensionality::D3, arrayed: false, multisampled: false, kind: TextureKind::Storage(format, mode) },
        _ => unimplemented!("{}", r#type),
    };
    r#type
}

impl SerializeToRust for TypeKind {
    fn to_rust(&self) -> String {
        match self {
            TypeKind::Vec(size, component_type) => format!(
                "TypeKind::Vector(crate::ty::VectorType {{ size: {}, component_type: {} }}).intern(database)",
                size.to_rust(),
                component_type.to_rust()
            ),
            TypeKind::Matrix(columns, rows, inner) => format!(
                "TypeKind::Matrix(crate::ty::MatrixType {{ columns: {}, rows: {}, inner: {} }}).intern(database)",
                columns.to_rust(),
                rows.to_rust(),
                inner.to_rust()
            ),
            TypeKind::Bool => {
                format!("TypeKind::Scalar(ScalarType::Bool).intern(database)")
            },
            TypeKind::AbstractFloat => {
                format!("TypeKind::Scalar(ScalarType::AbstractFloat).intern(database)")
            },
            TypeKind::AbstractInt => {
                format!("TypeKind::Scalar(ScalarType::AbstractInt).intern(database)")
            },
            TypeKind::F32 => {
                format!("TypeKind::Scalar(ScalarType::F32).intern(database)")
            },
            TypeKind::I32 => {
                format!("TypeKind::Scalar(ScalarType::I32).intern(database)")
            },
            TypeKind::U32 => {
                format!("TypeKind::Scalar(ScalarType::U32).intern(database)")
            },
            TypeKind::F16 => {
                format!("TypeKind::Scalar(ScalarType::F16).intern(database)")
            },
            TypeKind::U64 => {
                format!("TypeKind::Scalar(ScalarType::U64).intern(database)")
            },
            TypeKind::I64 => {
                format!("TypeKind::Scalar(ScalarType::I64).intern(database)")
            },
            TypeKind::Bound(index) => {
                format!(
                    "TypeKind::BoundVariable(BoundVariable {{ index: {index} }}).intern(database)"
                )
            },
            TypeKind::Texture(texture) => {
                format!(
                    "TypeKind::Texture(TextureType {{
                            kind: {},
                            arrayed: {},
                            multisampled: {},
                            dimension: {},
                        }}).intern(database)",
                    texture.kind.to_rust(),
                    texture.arrayed,
                    texture.multisampled,
                    texture.dimension.to_rust(),
                )
            },
            TypeKind::Sampler { comparison: true } => {
                "TypeKind::Sampler(SamplerType::SamplerComparison).intern(database)".to_owned()
            },
            TypeKind::Sampler { comparison: false } => {
                "TypeKind::Sampler(SamplerType::Sampler).intern(database)".to_owned()
            },
            TypeKind::RuntimeArray(inner) => format!(
                "TypeKind::Array(ArrayType {{ size: {}, binding_array: false, inner: {} }}).intern(database)",
                "ArraySize::Dynamic",
                inner.to_rust()
            ),
            TypeKind::Pointer(inner) => format!(
                "TypeKind::Pointer(Pointer {{ address_space: {}, inner: {}, access_mode: {} }}).intern(database)",
                "AddressSpace::Private",
                inner.to_rust(),
                "AccessMode::ReadWrite",
            ),
            TypeKind::Atomic(inner) => format!(
                "TypeKind::Atomic(AtomicType {{ inner: {} }}).intern(database)",
                inner.to_rust()
            ),
            TypeKind::StorageTypeOfTexelFormat(variable) => {
                format!(
                    "TypeKind::StorageTypeOfTexelFormat(BoundVariable {{ index: {variable} }}).intern(database)"
                )
            },
            TypeKind::BuiltinStruct(name, fields) => {
                let fields_code: Vec<String> = fields
                    .iter()
                    .map(|(field_name, field_type)| {
                        format!("(\"{field_name}\".to_owned(), {})", field_type.to_rust())
                    })
                    .collect();
                format!(
                    "TypeKind::BuiltinStruct(crate::ty::BuiltinStruct {{ name: {}, fields: vec![{}] }}).intern(database)",
                    name.to_rust(),
                    fields_code.join(", ")
                )
            },
            Self::Buffer(length) => {
                format!("TypeKind::Buffer.intern(database)")
            },
            Self::RuntimeBuffer => {
                format!("TypeKind::RuntimeBuffer.intern(database)")
            },
        }
    }
}

fn builtin_to_rust(
    sink: &mut dyn io::Write,
    name: &str,
    builtin: &Builtin,
) -> io::Result<()> {
    write!(
        sink,
        r#"
#[allow(warnings)]
#[allow(nonstandard_style)]
#[allow(clippy::all, reason = "generated code")]
#[allow(clippy::nursery, reason = "generated code")]
#[allow(clippy::pedantic, reason = "generated code")]
#[allow(clippy::restriction, reason = "generated code")]
#[allow(rustc::all, reason = "generated code")]
impl Builtin {{
    pub fn builtin_{name}(database: &dyn HirDatabase) -> Self {{
        let name = Name::from("{name}");
        let overloads = vec!["#
    )?;

    for overload in &builtin.overloads {
        write!(
            sink,
            "
            BuiltinOverload {{
                generics: vec![{generics}],
                r#type: FunctionDetails {{
                    name: name.clone(),
                    return_type: {return_type},
                    parameters: vec![",
            return_type = overload.return_type.as_ref().map_or_else(
                || "None".to_owned(),
                |r#type| format!("Some({})", r#type.to_rust())
            ),
            generics = overload
                .generics
                .values()
                .map(|value| match &value.1 {
                    Generic::VecSize => "GenericArgKind::VecSize",
                    Generic::Type => "GenericArgKind::Type",
                    Generic::TexelFormat => "GenericArgKind::TexelFormat",
                    Generic::OverrideExpression(expression) => "GenericArgKind::OverrideExpression",
                })
                .join(", ")
        )?;
        for (parameter, name) in &overload.parameters {
            write!(
                sink,
                "
                        ({type}, {name}),",
                r#type = parameter.to_rust(),
                name = match name {
                    Some(name) => format!("Name::from({name:?})"),
                    None => "Name::missing()".to_owned(),
                }
            )?;
        }
        write!(
            sink,
            "
                    ],
                }}
                .intern(database),
            }},",
        )?;
    }

    write!(
        sink,
        "
        ];
        Builtin {{ name, overloads }}
    }}
}}
",
    )
}
