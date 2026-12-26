// -----------------------------------------------------------------------------
// ThurstoneLab
// A jamovi module for Thurstonian forced-choice measurement and evidence-based
// methodological decision support on block design.
//
// Copyright (C) 2026 Arquímedes De León Chacón Chacón
//
// This file is part of ThurstoneLab, licensed under the GNU General Public
// License, version 3 or later. See https://www.gnu.org/licenses/.
// -----------------------------------------------------------------------------

const ace = require('brace');
require('brace/mode/text');

// -----------------------------------------------------------------------------
// Text of several lines. jamovi has no such control, so each text has an empty
// CustomControl in which this script builds an Ace editor with line numbers, as in
// ItemSemanticLab. The text is kept in a hidden option (designText, desirability),
// written when the person leaves the editor, so half a line is never analyzed.
// One editor is shared by all the analyses of the session: each analysis keeps its
// own edit session, filled in `update`, when its saved options are known.
// ES: Texto de varias líneas. jamovi no tiene ese control, así que cada texto tiene
// un CustomControl vacío en el que este script construye un editor Ace con números
// de línea, como en ItemSemanticLab. El texto se guarda en una opción oculta
// (designText, desirability), que se escribe al salir del editor, para no analizar
// nunca media línea. Todos los análisis de la sesión comparten un editor: cada uno
// tiene su propia sesión de edición, que se llena en `update`, cuando ya se conocen
// sus opciones guardadas.
// -----------------------------------------------------------------------------
const EDITORS = {
    design: {
        control: 'designEditor', option: 'designText', height: '240px',
        example: 'Trait A: a1, a2, -a3\nTrait B: b1, -b2, b3\nTrait C: -c1, c2, c3\n\n' +
            'a1, b1, c1\na2, b2, c2\na3, b3, c3'
    },
    desirability: {
        control: 'desirabilityEditor', option: 'desirability', height: '180px',
        example: 'a1: 4.2\nb1: 3.9\nc1: 4.0\n...'
    }
};

const buildEditor = function(ui, spec) {
    const root = ui[spec.control].el;
    Object.assign(root.style, { width: '100%', minWidth: '330px', boxSizing: 'border-box' });
    const box = document.createElement('div');
    Object.assign(box.style, {
        position: 'relative', width: '100%', minWidth: '330px', height: spec.height,
        overflow: 'hidden', boxSizing: 'border-box', marginBottom: '6px' });
    const editor = document.createElement('div');
    editor.className = 'tl-editor';
    Object.assign(editor.style, {
        position: 'absolute', top: '0', left: '0', right: '0', bottom: '0',
        border: '1px solid #AAAAAA', fontSize: '13px' });
    const example = document.createElement('div');
    example.className = 'tl-example';
    Object.assign(example.style, {
        position: 'absolute', top: '2px', left: '56px', right: '20px', color: '#999999',
        fontFamily: "Consolas, 'Courier New', monospace", fontSize: '13px', lineHeight: '1.3',
        whiteSpace: 'pre-wrap', pointerEvents: 'none', zIndex: '5' });
    example.textContent = spec.example;
    box.appendChild(editor);
    box.appendChild(example);
    root.appendChild(box);
};

const startEditor = function(ui, spec) {
    const root = ui[spec.control].el;
    const example = root.querySelector('.tl-example');
    const editor = ace.edit(root.querySelector('.tl-editor'));
    const state = { spec, ui, editor, sessions: {} };
    editor.$blockScrolling = Infinity;
    editor.setShowPrintMargin(false);
    editor.setHighlightActiveLine(false);
    state.showExample = () => {
        example.style.display = editor.getValue().length === 0 ? 'block' : 'none';
    };
    editor.on('change', state.showExample);
    editor.on('changeSession', state.showExample);
    // A closed section has no size: Ace must measure again when it opens.
    // ES: Una sección cerrada no tiene tamaño: Ace debe medir de nuevo al abrirse.
    if (window.ResizeObserver)
        new window.ResizeObserver(() => editor.resize(true)).observe(editor.container);
    editor.on('blur', () => {
        const option = state.ui[spec.option];
        if ((option.value() || '') !== editor.getValue())
            option.setValue(editor.getValue());
    });
    return state;
};

const showText = function(state, ui, id) {
    const text = ui[state.spec.option].value() || '';
    state.ui = ui;
    if ( ! state.sessions[id]) {
        state.sessions[id] = ace.createEditSession(text, 'ace/mode/text');
        state.sessions[id].setUseWrapMode(true);
    }
    else if (state.sessions[id].getValue() !== text && ! state.editor.isFocused())
        state.sessions[id].setValue(text);
    if (state.editor.getSession() !== state.sessions[id])
        state.editor.setSession(state.sessions[id]);
    state.editor.resize();
    state.showExample();
};

module.exports = { EDITORS, buildEditor, startEditor, showText };
