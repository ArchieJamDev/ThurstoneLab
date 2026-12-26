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

const { EDITORS, buildEditor, startEditor, showText } = require('./text-editor');

const SLOTS = ['s1', 's2', 's3', 's4'];
const SIZES = { two: 2, three: 3, four: 4 };
const blockSize = (ui) => SIZES[ui.blockSize.value()] || 3;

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
//
// The styles are set only on the elements of this list, so nothing outside it changes.
// jamovi sets the width of the columns again when a row is added or removed, so they
// are set again after each of its changes.
// ES: La lista de bloques muestra solo las columnas del tamaño de bloque, todas dentro
// del panel: jamovi da a cada columna el ancho de su texto más largo, y cortaba la
// última. Una columna que sobra se conserva mientras un bloque tenga ahí una
// afirmación. Un nombre que no cabe se ve entero al dejar el puntero encima.
//
// Los estilos se ponen solo en los elementos de esta lista, así que nada fuera de ella
// cambia. jamovi vuelve a fijar el ancho de las columnas al agregar o quitar una fila,
// así que se ponen otra vez después de cada uno de sus cambios.
//
// jamovi puts the button that deletes a block in the cell of the last column. When the
// block size leaves that column over, it stays with the button alone.
// ES: jamovi pone el botón que borra un bloque en la celda de la última columna. Si esa
// columna sobra para el tamaño de bloque, se queda solo con el botón.
const DELETE_WIDTH = '22px';

const fitCell = function(cell, column, used) {
    const remove = cell.querySelector('.list-item-delete-button');
    const spare = column > used;
    cell.style.display = spare && remove === null ? 'none' : '';
    cell.style.minWidth = '0';
    if (remove !== null)
        Array.from(remove.parentElement.children).forEach((part) => {
            if (part !== remove)
                part.style.display = spare ? 'none' : '';
        });
    if (spare)
        return;
    const select = cell.querySelector('select');
    if (select === null)
        return;
    // Four columns need all the room there is.
    // ES: Cuatro columnas necesitan todo el espacio que hay.
    const tight = used === 4;
    for (let part = select.parentElement; part !== cell; part = part.parentElement) {
        part.style.minWidth = '0';
        if (part.style.gridTemplateColumns)
            part.style.gridTemplateColumns = 'minmax(0px, 1fr)';
        part.style.marginInline = part.style.paddingInline = tight ? '1px' : '';
    }
    Object.assign(select.style, {
        width: column === used ? `calc(100% - ${ tight ? 14 : 9 }px)` : '100%', minWidth: '0',
        textOverflow: 'ellipsis', fontSize: tight ? '11px' : '', paddingInline: tight ? '0' : '' });
};

// The button of jamovi 28.21 stops with an error in this kind of list
// (getSelectedRowIndices does not exist there), so the block is removed here. The first
// row of the grid is the header.
// ES: El botón de jamovi 28.21 se detiene con un error en este tipo de lista
// (getSelectedRowIndices no existe ahí), así que el bloque se quita aquí. La primera fila
// de la cuadrícula es el encabezado.
const removeBlock = function(ui, event) {
    const button = event.target.closest('.list-item-delete-button');
    if (button === null)
        return;
    event.stopPropagation();
    const row = parseInt(button.closest('.list-item-cell').style.gridRowStart) - 2;
    ui.blocks.setValue((ui.blocks.value() || []).filter((block, i) => i !== row));
};

const fitBlocks = function(ui, size) {
    const list = ui.blocks.el;
    list.tlUsed = (ui.blocks.value() || []).reduce((most, block) =>
        Math.max(most, ...SLOTS.map((slot, i) => (block && block[slot] ? i + 1 : 0))), size);
    if ( ! list.tlObserver) {
        list.tlObserver = new MutationObserver(() => list.tlFit());
        list.tlFit = () => {
            const used = list.tlUsed;
            list.tlObserver.disconnect();
            list.style.gridTemplateColumns = SLOTS.map((slot, i) =>
                (i < used ? 'minmax(0px, 1fr)' : (i === SLOTS.length - 1 ? DELETE_WIDTH : '0px'))).join(' ');
            Array.from(list.children).forEach((cell) => {
                const column = parseInt(cell.style.gridColumnStart);
                if (column)
                    fitCell(cell, column, used);
            });
            list.tlObserver.observe(list, {
                childList: true, subtree: true, attributes: true, attributeFilter: ['style'] });
        };
        list.addEventListener('click', (event) => removeBlock(ui, event), true);
        list.addEventListener('mouseover', (event) => {
            const select = event.target;
            if (select.tagName === 'SELECT' && select.selectedIndex >= 0)
                select.title = select.options[select.selectedIndex].text;
        });
    }
    list.tlFit();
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
        // The next step opens once there are statements to put in blocks.
        // ES: El paso siguiente se abre cuando ya hay afirmaciones que poner en bloques.
        if (declaredStatements(ui).length > 0 && (ui.blocks.value() || []).length === 0)
            ui.blocksBox.expand();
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
