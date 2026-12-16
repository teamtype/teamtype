// SPDX-FileCopyrightText: 2024 blinry <mail@blinry.org>
// SPDX-FileCopyrightText: 2024 zormit <nt4u@kpvn.de>
// SPDX-FileCopyrightText: 2026 Caleb Maclennan <caleb@alerque.com>
//
// SPDX-License-Identifier: AGPL-3.0-or-later

#[cfg(unix)]
use e2e_tests::actors::*;
use e2e_tests::init_logging;
use pretty_assertions::assert_eq;
use serial_test::serial;
use teamtype::{
    editor_protocol::{
        EditorProtocolMessageFromEditor, EditorProtocolMessageToEditor, IncomingMessage,
        OutgoingMessage,
    },
    types::{EditorTextDelta, EditorTextOp, Position, Range, factories::*},
};
use tokio::time::{Duration, timeout};

#[tokio::test]
async fn plugin_loaded() {
    init_logging();
    let nvim = Neovim::new(None).await.nvim;
    nvim.command("TeamtypeInfo")
        .await
        .expect("Failed to run TeamtypeInfo");
}

#[tokio::test]
async fn nvim_sends_something_to_listener() {
    init_logging();
    let (_nvim, _test_file, mut listener, _project_dir) = Neovim::new_teamtype_enabled("hi").await;
    timeout(Duration::from_secs(1), async {
        listener.acknowledge_open().await;
    })
    .await
    .expect("sends_something test timed out");
}

#[tokio::test]
#[serial]
async fn nvim_displays_remote_cursor_after_multibyte_character_at_eol() {
    init_logging();
    let (nvim, test_file, mut listener, _project_dir) =
        Neovim::new_teamtype_enabled("ä").await;
    listener.acknowledge_open().await;

    let editor_message = EditorProtocolMessageToEditor::Cursor {
        userid: "peer".to_string(),
        name: Some("Peer".to_string()),
        uri: format!("file://{}", test_file.display()),
        ranges: vec![Range {
            start: Position {
                line: 0,
                character: 1,
            },
            end: Position {
                line: 0,
                character: 1,
            },
        }],
    };
    let payload = OutgoingMessage::Notification(editor_message)
        .to_jsonrpc()
        .expect("Could not serialize remote cursor");
    listener.send(&format!("{payload}\n")).await;

    tokio::time::sleep(Duration::from_millis(100)).await;
    nvim.command(
        "lua assert(#vim.api.nvim_buf_get_extmarks(0, vim.api.nvim_get_namespaces().Teamtype, 0, -1, {}) > 0)",
    )
    .await
    .expect("Remote cursor extmark was not created");
}

async fn assert_nvim_deltas_yield_content(
    initial_content: &str,
    deltas: Vec<EditorTextOp>,
    expected_content: &str,
) {
    let (nvim, test_file, mut listener, _project_dir) =
        Neovim::new_teamtype_enabled(initial_content).await;
    listener.acknowledge_open().await;

    for op in &deltas {
        let editor_message = EditorProtocolMessageToEditor::Edit {
            uri: format!("file://{}", test_file.display()),
            revision: 0,
            delta: EditorTextDelta(vec![op.clone()]),
        };
        let payload = OutgoingMessage::Notification(editor_message)
            .to_jsonrpc()
            .expect("Could not serialize EditorTextDelta");
        listener.send(&format!("{payload}\n")).await;
    }

    tokio::time::sleep(Duration::from_millis(100)).await;

    let actual_content = nvim.content().await;
    assert_eq!(
        expected_content, actual_content,
        "Different content when we start with content '{:?}' and apply deltas '{:?}'. Expected '{:?}', actual '{:?}'.",
        initial_content, deltas, expected_content, actual_content
    );
}

#[tokio::test]
#[serial]
async fn nvim_processes_deltas_correctly() {
    init_logging();
    assert_nvim_deltas_yield_content("", vec![replace_ed((0, 0), (0, 0), "a")], "a").await;
    assert_nvim_deltas_yield_content("x\n", vec![replace_ed((0, 1), (1, 0), "")], "x").await;
    assert_nvim_deltas_yield_content("x\n", vec![replace_ed((0, 1), (1, 0), "y")], "xy").await;
    assert_nvim_deltas_yield_content("x\n", vec![replace_ed((0, 1), (1, 0), "\n")], "x\n").await;
    assert_nvim_deltas_yield_content("x\n", vec![replace_ed((0, 1), (1, 0), "\n\n")], "x\n\n")
        .await;
    assert_nvim_deltas_yield_content("x\n123\nz", vec![replace_ed((1, 1), (2, 1), "y")], "x\n1y")
        .await;
    assert_nvim_deltas_yield_content("x", vec![replace_ed((0, 1), (0, 1), "\n")], "x\n").await;

    assert_nvim_deltas_yield_content(
        "bananas",
        vec![
            replace_ed((0, 2), (0, 3), ""),
            replace_ed((0, 3), (0, 4), ""),
        ],
        "baaas",
    )
    .await;

    // typos:ignore-next-line
    assert_nvim_deltas_yield_content("ba\nna\nnas", vec![replace_ed((0, 1), (2, 1), "")], "bas")
        .await;

    assert_nvim_deltas_yield_content(
        "hi\n",
        vec![replace_ed((1, 0), (1, 0), "there\n")],
        "hi\nthere\n",
    )
    .await;

    assert_nvim_deltas_yield_content(
        "hi\n",
        vec![replace_ed((1, 0), (1, 0), "there\n\n")],
        "hi\nthere\n\n",
    )
    .await;

    assert_nvim_deltas_yield_content("hi\n", vec![replace_ed((1, 0), (1, 0), "\n")], "hi\n\n")
        .await;
}

async fn assert_nvim_input_yields_replacements(
    initial_content: &str,
    input: &str,
    mut expected_replacements: Vec<EditorTextOp>,
) {
    timeout(Duration::from_secs(5), async {
                let (nvim, _test_file, mut listener, _project_dir) = Neovim::new_teamtype_enabled(initial_content).await;
                listener.acknowledge_open().await;

                {
                    let input = input.to_string();
                    tokio::spawn(async move {
                        nvim.input(&input).await;
                    });
                }

                // Note: This doesn't check whether there are more replacements pending than the
                // expected ones.
                while !expected_replacements.is_empty() {
                    let msg = listener.recv().await;
                    let message: IncomingMessage = serde_json::from_str(&msg.to_string())
                        .expect("Could not parse EditorProtocolMessage");
                    let IncomingMessage::Request{
                        payload: EditorProtocolMessageFromEditor::Edit{ delta, ..},
                        ..
                    } = message else {continue;};
                    let expected_replacement = expected_replacements.remove(0);
                    let operations = delta.0;
                    assert_eq!(vec![expected_replacement], operations, "Different replacements when applying input '{}' to content '{:?}'", input, initial_content);
                }
            })
            .await
            .unwrap_or_else(|_| {
                panic!(
                    "Nvim test for input '{input}' on '{initial_content:?}' timed out. Maybe increase timeout to make sure nvim started fast enough. We probably received too few messages?"
                )
            });
}

#[tokio::test]
#[serial]
async fn nvim_sends_correct_delta() {
    init_logging();
    // Edits on a single line.
    assert_nvim_input_yields_replacements("", "ia", vec![replace_ed((0, 0), (0, 0), "a")]).await;
    assert_nvim_input_yields_replacements("a\n", "x", vec![replace_ed((0, 0), (0, 1), "")]).await;
    assert_nvim_input_yields_replacements("abc\n", "lx", vec![replace_ed((0, 1), (0, 2), "")])
        .await;
    assert_nvim_input_yields_replacements("abc\n", "vd", vec![replace_ed((0, 0), (0, 1), "")])
        .await;
    assert_nvim_input_yields_replacements("abc\n", "vlld", vec![replace_ed((0, 0), (0, 3), "")])
        .await;
    assert_nvim_input_yields_replacements("a\n", "rb", vec![replace_ed((0, 0), (0, 1), "b")]).await;
    // To add to end of line, the existence of a newline should not matter.
    assert_nvim_input_yields_replacements("a", "Ab", vec![replace_ed((0, 1), (0, 1), "b")]).await;
    assert_nvim_input_yields_replacements("a\n", "Ab", vec![replace_ed((0, 1), (0, 1), "b")]).await;
    assert_nvim_input_yields_replacements("a\n", "Ib", vec![replace_ed((0, 0), (0, 0), "b")]).await;

    // Edits involving multiple lines.
    assert_nvim_input_yields_replacements("a\n", "O", vec![replace_ed((0, 0), (0, 0), "\n")]).await;
    // Indentation matters.
    assert_nvim_input_yields_replacements(
        "    a\n",
        "O",
        vec![replace_ed((0, 0), (0, 0), "    \n")],
    )
    .await;
    assert_nvim_input_yields_replacements("a\nb\n", "dd", vec![replace_ed((0, 0), (1, 0), "")])
        .await;
    assert_nvim_input_yields_replacements("a\nb\n", "jdd", vec![replace_ed((1, 0), (2, 0), "")])
        .await;
    // Also works without \n at the end.
    assert_nvim_input_yields_replacements("a\nb", "jdd", vec![replace_ed((0, 1), (1, 1), "")])
        .await;
    // 'eol' will still be on, so let's keep the newline.
    assert_nvim_input_yields_replacements("a\n", "dd", vec![replace_ed((0, 0), (0, 1), "")]).await;
    // Our design goal: produce something, that works without any implicit newlines.
    assert_nvim_input_yields_replacements("a", "dd", vec![replace_ed((0, 0), (0, 1), "")]).await;
    // Test what happens when we start with empty buffer:
    // The eol option can be "true" unexpectedly.
    assert_nvim_input_yields_replacements(
        "",
        "ia<Esc>dd",
        vec![
            replace_ed((0, 0), (0, 0), "a"),
            replace_ed((0, 0), (0, 1), ""),
        ],
    )
    .await;

    assert_nvim_input_yields_replacements("", "i<CR>", vec![replace_ed((0, 0), (0, 0), "\n")])
        .await;
    assert_nvim_input_yields_replacements(
        "",
        "i<CR>i",
        vec![
            replace_ed((0, 0), (0, 0), "\n"),
            replace_ed((1, 0), (1, 0), "i"),
        ],
    )
    .await;
    assert_nvim_input_yields_replacements(
        "",
        "ia<CR>a",
        vec![
            replace_ed((0, 0), (0, 0), "a"),
            replace_ed((0, 1), (0, 1), "\n"),
            replace_ed((1, 0), (1, 0), "a"),
        ],
    )
    .await;

    assert_nvim_input_yields_replacements(
        "a\n",
        ":s/a/b<CR>",
        vec![replace_ed((0, 0), (0, 1), "b")],
    )
    .await;

    assert_nvim_input_yields_replacements(
        "",
        "i<CR><BS>",
        vec![
            replace_ed((0, 0), (0, 0), "\n"),
            replace_ed((0, 0), (1, 0), ""),
        ],
    )
    .await;

    assert_nvim_input_yields_replacements("a\nbcd", "ggdG", vec![replace_ed((0, 0), (1, 3), "")])
        .await;

    assert_nvim_input_yields_replacements(
        "a\n",
        "ddix<CR><BS>",
        vec![
            replace_ed((0, 0), (0, 1), ""),
            replace_ed((0, 0), (0, 0), "x"),  // d: "x\n"
            replace_ed((1, 0), (1, 0), "\n"), // d: "x\n\n"
            replace_ed((1, 0), (2, 0), ""),
        ],
    )
    .await;

    assert_nvim_input_yields_replacements(
        "hello\nworld\n",
        "llvjd",
        vec![
            replace_ed((0, 2), (0, 5), ""), // d: llo
            replace_ed((1, 0), (1, 3), ""), // d: wor
            replace_ed((0, 2), (0, 2), "ld"),
            replace_ed((1, 0), (2, 0), ""), // d: ld\n
        ],
    )
    .await;

    assert_nvim_input_yields_replacements(
        "",
        "ox",
        vec![
            replace_ed((0, 0), (0, 0), "\n"),
            replace_ed((1, 0), (1, 0), "x"),
        ],
    )
    .await;

    assert_nvim_input_yields_replacements(
        "a\n",
        "ddo",
        vec![
            replace_ed((0, 0), (0, 1), ""), // 'eol' is still on, so we keep the newline.
            replace_ed((1, 0), (1, 0), "\n"),
        ],
    )
    .await;

    assert_nvim_input_yields_replacements("a\n", "o", vec![replace_ed((1, 0), (1, 0), "\n")]).await;

    // Unicode tests
    assert_nvim_input_yields_replacements("ä\nü\n", "dd", vec![replace_ed((0, 0), (1, 0), "")])
        .await;
    assert_nvim_input_yields_replacements("ä💚🥕", "vlld", vec![replace_ed((0, 0), (0, 3), "")])
        .await;
    assert_nvim_input_yields_replacements("ä", "dd", vec![replace_ed((0, 0), (0, 1), "")]).await;

    assert_nvim_input_yields_replacements("a\n", "yyp", vec![replace_ed((1, 0), (1, 0), "a\n")])
        .await;
    assert_nvim_input_yields_replacements("🥕\n", "yyp", vec![replace_ed((1, 0), (1, 0), "🥕\n")])
        .await;
    assert_nvim_input_yields_replacements("a", "yyp", vec![replace_ed((0, 1), (0, 1), "\na")])
        .await;

    assert_nvim_input_yields_replacements(
        "a\n🥕\n",
        "jyyp",
        vec![replace_ed((2, 0), (2, 0), "🥕\n")],
    )
    .await;

    assert_nvim_input_yields_replacements("a", "o", vec![replace_ed((0, 1), (0, 1), "\n")]).await;

    assert_nvim_input_yields_replacements(
        "eins\ntwo\n",
        "jo",
        vec![replace_ed((2, 0), (2, 0), "\n")],
    )
    .await;

    assert_nvim_input_yields_replacements(
        "eins\ntwo",
        "jo",
        vec![replace_ed((1, 3), (1, 3), "\n")],
    )
    .await;

    // Tests where Neovim behaves a bit weirdly.

    // A direct replace_ed((0, 1), (1, 0), " ") would be nicer.
    assert_nvim_input_yields_replacements(
        "a\nb\n",
        "J",
        vec![
            replace_ed((0, 1), (0, 1), " b"),
            replace_ed((1, 0), (2, 0), ""),
        ],
    )
    .await;

    assert_nvim_input_yields_replacements(
        "a\nb",
        "J",
        vec![
            replace_ed((0, 1), (0, 1), " b"),
            replace_ed((0, 3), (1, 1), ""),
        ],
    )
    .await;

    // Visual on multiple lines.
    assert_nvim_input_yields_replacements(
        "abc\nde\nf\n",
        "jVjd",
        vec![replace_ed((1, 0), (3, 0), "")],
    )
    .await;

    // Same test without eol.
    assert_nvim_input_yields_replacements(
        "abc\nde\nf",
        "jVjd",
        vec![replace_ed((0, 3), (2, 1), "")],
    )
    .await;

    // Delete stuff down to a single line when 'eol' is on.
    assert_nvim_input_yields_replacements("\n\n", "ggdG", vec![replace_ed((1, 0), (2, 0), "")])
        .await;
    assert_nvim_input_yields_replacements("\n\n", "ggdd", vec![replace_ed((0, 0), (1, 0), "")])
        .await;

    // Insert after last line when 'eol' is off.
    assert_nvim_input_yields_replacements(
        "",
        "ix<CR><Esc>ggyyjp",
        vec![
            replace_ed((0, 0), (0, 0), "x"),
            replace_ed((0, 1), (0, 1), "\n"),
            replace_ed((1, 0), (1, 0), "\nx"),
        ],
    )
    .await;
}
