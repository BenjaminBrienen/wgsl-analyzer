#![expect(clippy::too_many_lines, reason = "snapshot test data")]

use expect_test::expect;
use syntax::ExtensionsConfig;

use crate::tests::check_infer;

#[test]
fn arrayLength() {
    check_infer(
        ExtensionsConfig {
            f16: true,
            ..Default::default()
        },
        "
struct S {
    data: array<vec4<f32>>,
};

@group(0) @binding(0)
var<storage, read> storage_read: S;

@group(0) @binding(1)
var<storage, read_write> storage_rw: S;

fn f() {
    let runtime_readonly = arrayLength(&storage_read.data);

    let runtime_readwrite = arrayLength(&storage_rw.data);

    let uniform_view = bufferView<S>(0);
    let from_buffer_view = arrayLength(&uniform_view.data);

    let workgroup_view = bufferArrayView<S>(0);
    let from_buffer_array_view = arrayLength(&workgroup_view.data);
}
",
        expect![[r#"
            85..97 'storage_read': ref<storage, S, read>
            150..160 'storage_rw': ref<storage, S, read_write>
            183..199 'runtim...adonly': u32
            202..233 'arrayL....data)': u32
            214..232 '&stora...d.data': ptr<storage, array<vec4<f32>>, read>
            215..227 'storage_read': ref<storage, S, read>
            215..232 'storag...d.data': ref<storage, array<vec4<f32>>, read>
            244..261 'runtim...dwrite': u32
            264..293 'arrayL....data)': u32
            276..292 '&stora...w.data': ptr<storage, array<vec4<f32>>, read_write>
            277..287 'storage_rw': ref<storage, S, read_write>
            277..292 'storage_rw.data': ref<storage, array<vec4<f32>>, read_write>
            304..316 'uniform_view': [error]
            319..335 'buffer...<S>(0)': [error]
            333..334 '0': integer
            345..361 'from_b...r_view': [error]
            364..395 'arrayL....data)': [error]
            376..394 '&unifo...w.data': [error]
            377..389 'uniform_view': [error]
            377..394 'unifor...w.data': [error]
            406..420 'workgroup_view': [error]
            423..444 'buffer...<S>(0)': [error]
            442..443 '0': integer
            454..476 'from_b...y_view': [error]
            479..512 'arrayL....data)': [error]
            491..511 '&workg...w.data': [error]
            492..506 'workgroup_view': [error]
            492..511 'workgr...w.data': [error]
            319..335 'buffer...<S>(0)': `bufferView` not found in scope
            423..444 'buffer...<S>(0)': `bufferArrayView` not found in scope
        "#]],
    );
}
