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

// Panel behavior of the block entry: default trait names, the statements
// offered by each block drop-down, the "Generate blocks in order" button and the
// text boxes of several lines.
// ES: Comportamiento del panel de bloques: nombres de rasgo por defecto, las
// afirmaciones que ofrece cada desplegable, el botón "Generar bloques en
// orden" y las cajas de texto de varias líneas.

const ace = require('brace');
require('brace/mode/text');

const SLOTS = ['s1', 's2', 's3', 's4'];
const SIZES = { two: 2, three: 3, four: 4 };
const blockSize = (ui) => SIZES[ui.blockSize.value()] || 3;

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

// The design editor only counts when the design is declared as text.
// ES: El editor del diseño solo cuenta si el diseño se declara como texto.
const refreshText = function(context, ui, id) {
    if (id !== undefined)
        context.tlId = id;
    Object.values(context.tlEditors || {}).forEach((state) =>
        showText(state, ui, context.tlId === undefined ? 'first' : context.tlId));
    const design = context.tlEditors && context.tlEditors.design;
    if (design) {
        const active = ui.declare.value() === 'text';
        design.editor.setReadOnly( ! active);
        design.editor.container.parentNode.style.opacity = active ? '1' : '0.5';
    }
};

// Names of the statements, block after block: from the boxes, or from the lines of
// the design as text.
// ES: Nombres de las afirmaciones, bloque tras bloque: de las cajas, o de las líneas
// del diseño como texto.
const statementNames = function(ui) {
    let names = [];
    if (ui.declare.value() === 'text') {
        const lines = (ui.designText.value() || '').split('\n').map((line) => line.trim())
            .filter((line) => line && ! line.startsWith('#'));
        const split = (line) => line.split(/[,;\t]/)
            .map((name) => name.trim().replace(/^[-\u2212\u2013]\s*/, '')).filter((name) => name);
        lines.filter((line) => ! line.includes(':')).forEach((line) => names.push(...split(line)));
        lines.filter((line) => line.includes(':'))
            .forEach((line) => names.push(...split(line.slice(line.indexOf(':') + 1))));
    }
    else {
        const size = blockSize(ui);
        (ui.blocks.value() || []).forEach((block) =>
            SLOTS.slice(0, size).forEach((slot) => names.push(block[slot])));
        names = names.concat(declaredStatements(ui).map((s) => s.name));
    }
    return Array.from(new Set(names.filter((name) => name)));
};

// One line per statement, "name: ", keeping the lines that are already written.
// ES: Una línea por afirmación, "nombre: ", conservando las que ya están escritas.
const listStatements = function(names, text) {
    const lines = text.split('\n').filter((line) => line.trim());
    const used = new Set();
    const result = names.map((name) => {
        const at = lines.findIndex((line, i) => ! used.has(i) && line.trim().startsWith(name) &&
            /^\s*([:;=,\t]|\s|$)/.test(line.trim().slice(name.length)));
        if (at < 0)
            return `${ name }: `;
        used.add(at);
        return lines[at];
    });
    return result.concat(lines.filter((line, i) => ! used.has(i))).join('\n');
};

// Statements declared in the trait boxes, each once, with its trait name.
// ES: Afirmaciones declaradas en las cajas de rasgo, cada una una vez, con el
// nombre de su rasgo.
const declaredStatements = function(ui) {
    const seen = new Set();
    const statements = [];
    (ui.traits.value() || []).forEach((trait, index) => {
        const label = (trait.label || '').trim() || _('Trait {0}').replace('{0}', index + 1);
        (trait.vars || []).concat(trait.reversed || []).forEach((name) => {
            if ( ! seen.has(name)) {
                seen.add(name);
                statements.push({ name, trait: label, traitIndex: index });
            }
        });
    });
    return statements;
};

// The list of blocks shows only the columns of the block size, all inside the panel:
// jamovi gives each column the width of its longest text, which cut the last one. A
// column beyond the size stays while a block keeps a statement there. A name that
// does not fit is shown in full when the pointer rests on it.
// ES: La lista de bloques muestra solo las columnas del tamaño de bloque, todas dentro
// del panel: jamovi da a cada columna el ancho de su texto más largo, y cortaba la
// última. Una columna que sobra se conserva mientras un bloque tenga ahí una
// afirmación. Un nombre que no cabe se ve entero al dejar el puntero encima.
const BLOCK_STYLE = [2, 3, 4].map((size) => `
    .tl-blocks-${ size } { grid-template-columns:
        repeat(${ size }, minmax(0, 1fr)) repeat(${ 4 - size }, 0px) !important; }`
    .replace(' repeat(0, 0px)', '')).join('') + `
    .tl-blocks-2 > [style*="/ 3 / span"], .tl-blocks-2 > [style*="/ 4 / span"],
    .tl-blocks-3 > [style*="/ 4 / span"] { display: none !important; }
    .tl-blocks .multi-cell-wrapper {
        grid-template-columns: minmax(0, 1fr) !important; min-width: 0; }
    .tl-blocks .silky-layout-cell { min-width: 0; }
    .tl-blocks select { width: 100%; min-width: 0; text-overflow: ellipsis; }
    .tl-blocks-2 > [style*="/ 2 / span"] select, .tl-blocks-3 > [style*="/ 3 / span"] select,
    .tl-blocks-4 > [style*="/ 4 / span"] select { width: calc(100% - 9px); }
    .tl-blocks-4 .multi-cell-wrapper, .tl-blocks-4 .multi-cell-wrapper > * {
        margin-left: 0; margin-right: 0; padding-left: 1px; padding-right: 1px; }
    .tl-blocks-4 select { font-size: 11px; padding-left: 0; padding-right: 0; }`;

const fitBlocks = function(ui, size) {
    const list = ui.blocks.el;
    if ( ! document.getElementById('tl-blocks-style')) {
        const style = document.createElement('style');
        style.id = 'tl-blocks-style';
        style.textContent = BLOCK_STYLE;
        document.head.appendChild(style);
    }
    const used = (ui.blocks.value() || []).reduce((most, block) =>
        Math.max(most, ...SLOTS.map((slot, i) => (block && block[slot] ? i + 1 : 0))), size);
    list.classList.add('tl-blocks');
    [2, 3, 4].forEach((n) => list.classList.toggle(`tl-blocks-${ n }`, n === used));
    list.onmouseover = (event) => {
        const select = event.target;
        if (select.tagName === 'SELECT' && select.selectedIndex >= 0)
            select.title = select.options[select.selectedIndex].text;
    };
};


// Offer only declared statements in every drop-down. A statement that is in a
// block but no longer in any trait stays listed and marked, so removing it
// from a trait never changes a block silently.
// ES: Ofrecer solo afirmaciones declaradas en cada desplegable. Una afirmación
// que está en un bloque pero ya no en ningún rasgo sigue en la lista, marcada,
// para que quitarla de un rasgo nunca cambie un bloque en silencio.
const refreshChoices = function(ui) {
    const choices = [{ name: null, title: '–' }].concat(
        declaredStatements(ui).map((s) => ({ name: s.name, title: `${ s.name } (${ s.trait })` })));
    const names = new Set(choices.map((c) => c.name));
    const blocks = ui.blocks.value() || [];
    const size = blockSize(ui);
    fitBlocks(ui, size);

    ui.blocks.applyToItems(0, (item, row, column) => {
        const current = blocks[row] ? blocks[row][SLOTS[column]] : null;
        // The drop-downs beyond the block size offer nothing.
        // ES: Los desplegables que sobran para el tamaño de bloque no ofrecen nada.
        const options = column < size ? choices.slice() : choices.slice(0, 1);
        if (current && ! names.has(current))
            options.push({ name: current, title: `${ current } (${ _('no trait') })` });
        const key = JSON.stringify(options);
        if (item.tlChoices !== key) {
            item.tlChoices = key;
            item.setPropertyValue('options', options);
        }
    });
};

// Statements in the order they are cut into blocks. "columns" follows the data
// set, which is the order of the questionnaire when its columns were not
// moved; "turns" takes the first statement of each trait in that order, then the
// second... Positive and reverse-keyed statements are in separate lists, so the
// order of the lists would put all the reverse-keyed ones in the last blocks.
// ES: Afirmaciones en el orden en que se cortan en bloques. "columns" sigue
// los datos, que es el orden del cuestionario si no se movieron sus columnas;
// "turns" toma la primera afirmación de cada rasgo en ese orden, luego la
// segunda... Las positivas y las inversas están en listas separadas, así que el
// orden de las listas dejaría todas las inversas en los últimos bloques.
const orderStatements = function(statements, order, columnNames) {
    const position = new Map(columnNames.map((name, index) => [name, index]));
    const sorted = statements.slice()
        .sort((a, b) => position.get(a.name) - position.get(b.name));
    if (order === 'turns') {
        const turn = {};
        return sorted
            .map((s) => {
                turn[s.traitIndex] = (turn[s.traitIndex] || 0) + 1;
                return { name: s.name, turn: turn[s.traitIndex], traitIndex: s.traitIndex };
            })
            .sort((a, b) => a.turn - b.turn || a.traitIndex - b.traitIndex)
            .map((s) => s.name);
    }
    return sorted.map((s) => s.name);
};

// True for a column that holds ranks of a block: its values are exactly 1, 2...
// up to the block size. Used only for columns that are in no trait.
// ES: Verdadero si la columna contiene rangos de un bloque: sus valores son
// exactamente 1, 2... hasta el tamaño de bloque. Solo se usa con columnas que no
// están en ningún rasgo.
const holdsRanks = function(data, size) {
    const values = (data.levels || []).map((level) => String(level.label)).sort();
    return values.length === size && values.every((value, i) => value === String(i + 1));
};

// Add the statements that were probably forgotten. Without them, one missing
// statement would shift every block after it. They keep their place in the
// block, are marked "(no trait)", and the block is left out until they are
// placed in a trait.
//   - Between two declared columns: every column that holds ranks.
//   - Before the first or after the last one, only to complete a multiple of
//     the block size, only next to the declared columns, and only if one side can do it.
// ES: Agregar las afirmaciones que probablemente se olvidaron. Sin ellas, una
// sola afirmación ausente desplazaría todos los bloques siguientes. Conservan
// su lugar en el bloque, se marcan "(sin rasgo)" y el bloque queda fuera hasta
// que se pongan en un rasgo.
//   - Entre dos columnas declaradas: toda columna que contenga rangos.
//   - Antes de la primera o después de la última, solo para completar un
//     múltiplo del tamaño de bloque, solo junto a las declaradas y solo si un único lado
//     puede hacerlo.
const addForgotten = function(names, columnNames, ranked, size) {
    const chosen = new Set(names);
    const places = columnNames.map((name, i) => i).filter((i) => chosen.has(columnNames[i]));
    const first = places[0];
    const last = places[places.length - 1];
    const result = columnNames.slice(first, last + 1)
        .filter((name) => chosen.has(name) || ranked.has(name));

    const needed = (size - result.length % size) % size;
    if (needed === 0)
        return result;
    const before = columnNames.slice(Math.max(0, first - needed), first);
    const after = columnNames.slice(last + 1, last + 1 + needed);
    const completes = (side) => side.length === needed && side.every((name) => ranked.has(name));
    if (completes(before) && ! completes(after))
        return before.concat(result);
    if (completes(after) && ! completes(before))
        return result.concat(after);
    return result;
};

const cutIntoBlocks = function(names, size) {
    const blocks = [];
    for (let i = 0; i < names.length; i += size) {
        const block = {};
        SLOTS.forEach((slot, k) => { block[slot] = (k < size && names[i + k]) || null; });
        blocks.push(block);
    }
    return blocks;
};

const events = {

    creatingDesign: function(ui) {
        buildEditor(ui, EDITORS.design);
    },

    creatingDesirability: function(ui) {
        buildEditor(ui, EDITORS.desirability);
    },

    loaded: function(ui) {
        this.tlEditors = {};
        Object.keys(EDITORS).forEach((key) => {
            this.tlEditors[key] = startEditor(ui, EDITORS[key]);
        });
        refreshText(this, ui);
        refreshChoices(ui);
    },

    update: function(ui, event) {
        refreshText(this, ui, event && event.id !== undefined ? event.id : 'first');
        refreshChoices(ui);
    },

    onDeclareChanged: function(ui) {
        refreshText(this, ui);
        if (ui.declare.value() === 'text' && ui.designTextBox && ui.designTextBox.expand)
            ui.designTextBox.expand();
    },

    onListStatements: function(ui) {
        if ( ! ui.listStatements.value())
            return;
        const names = statementNames(ui);
        if (names.length > 0) {
            ui.desirability.setValue(listStatements(names, ui.desirability.value() || ''));
            refreshText(this, ui);
        }
        ui.listStatements.setValue(false);
    },

    onTraitsChanged: function(ui) {
        ui.traits.applyToItems(0, (item, index) => {
            const value = item.controls[0].value();
            if ( ! value || value.trim() === '')
                item.controls[0].setValue(_('Trait {0}').replace('{0}', index + 1));
        });
        refreshChoices(ui);
    },

    onBlocksChanged: function(ui) {
        refreshChoices(ui);
    },

    onGenerateBlocks: function(ui) {
        if ( ! ui.generateBlocks.value())
            return;
        const statements = declaredStatements(ui);
        const order = ui.blockOrder.value();
        const size = blockSize(ui);
        this.requestData('columns', null).then((data) => {
            const columnNames = data.columns.map((column) => column.name);
            const names = orderStatements(statements, order, columnNames);
            if (order === 'turns' || names.length === 0)
                return names;
            const declared = new Set(names);
            const others = columnNames.filter((name) => name && ! declared.has(name));
            const requests = others.map((name) =>
                this.requestData('column', { columnName: name, properties: ['levels'] }));
            return Promise.all(requests).then((found) => {
                const ranked = new Set(others.filter((name, i) => holdsRanks(found[i], size)));
                return addForgotten(names, columnNames, ranked, size);
            });
        }).then((names) => {
            if (names.length > 0) {
                ui.blocks.setValue(cutIntoBlocks(names, size));
                refreshChoices(ui);
            }
        }).finally(() => ui.generateBlocks.setValue(false));
    }
};

module.exports = events;
