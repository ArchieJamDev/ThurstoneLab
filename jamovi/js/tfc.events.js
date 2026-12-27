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

// Only one way of declaring the design is on view: the boxes with the list of
// blocks, or the text with the columns of the answers. What was written in the other
// one is kept, and comes back with it.
// ES: Solo una forma de declarar el diseño está a la vista: las cajas con la lista de
// bloques, o el texto con las columnas de las respuestas. Lo escrito en la otra se
// conserva y vuelve con ella.
const setShown = function(element, shown) {
    if (element.tlDisplay === undefined)
        element.tlDisplay = element.style.display;
    element.style.display = shown ? element.tlDisplay : 'none';
};

// A box for variables is three cells of the grid of the supplier: its title in one row,
// and the arrow and the list in the next one. The first column is the supplier.
// ES: Una caja de variables son tres celdas de la cuadrícula del selector: su título en una
// fila, y la flecha y la lista en la siguiente. La primera columna es el selector.
const showVariables = function(list, shown) {
    let cell = list.el;
    while (cell && ! cell.matches('jmv-suppliergrid > *'))
        cell = cell.parentElement;
    if ( ! cell)
        return;
    const row = parseInt(cell.style.gridRowStart);
    Array.from(cell.parentElement.children)
        .filter((one) => parseInt(one.style.gridColumnStart) > 1 &&
            [row - 1, row].includes(parseInt(one.style.gridRowStart)))
        .forEach((one) => setShown(one, shown));
};

const showWay = function(ui) {
    const text = ui.declare.value() === 'text';
    showVariables(ui.traits, ! text);
    showVariables(ui.answers, text);
    setShown(ui.blocksBox.el, ! text);
    setShown(ui.designTextBox.el, text);
};

// A message in the panel, with buttons if it asks something. Without text it takes
// no room.
// ES: Un mensaje en el panel, con botones si pregunta algo. Sin texto no ocupa sitio.
const buildNotice = function(control) {
    const root = control.el;
    root.setAttribute('role', 'status');
    Object.assign(root.style, {
        display: 'none', boxSizing: 'border-box', width: '100%', padding: '6px 8px',
        margin: '4px 0', color: '#5C3B00', backgroundColor: '#FFF4DC',
        borderLeft: '3px solid #C77700', whiteSpace: 'normal', overflowWrap: 'anywhere' });
};

const showNotice = function(control, text, buttons) {
    const root = control.el;
    root.replaceChildren();
    root.style.display = text ? 'block' : 'none';
    if ( ! text)
        return;
    const message = document.createElement('div');
    message.textContent = text;
    root.appendChild(message);
    (buttons || []).forEach(([label, action]) => {
        const button = document.createElement('button');
        button.type = 'button';
        button.textContent = label;
        Object.assign(button.style, { margin: '6px 8px 0 0', padding: '3px 10px', cursor: 'pointer' });
        button.addEventListener('click', action);
        root.appendChild(button);
    });
};

// Every place in which a statement is declared: { name, place }, from the boxes or from
// the lines of the traits in the text.
// ES: Cada lugar en que se declara una afirmación, de las cajas o de las líneas de los
// rasgos en el texto.
const traitName = (trait, index) =>
    (trait.label || '').trim() || _('Trait {0}').replace('{0}', index + 1);

const placesInBoxes = function(ui) {
    const places = [];
    (ui.traits.value() || []).forEach((trait, index) => {
        const add = (names, kind) => (names || []).forEach((name) =>
            places.push({ name, place: `${ traitName(trait, index) }, ${ kind }` }));
        add(trait.vars, _('positive'));
        add(trait.reversed, _('reverse-keyed'));
    });
    return places;
};

const placesInText = function(text) {
    const places = [];
    text.split('\n').map((line) => line.trim())
        .filter((line) => line.includes(':') && ! line.startsWith('#'))
        .forEach((line) => {
            const colon = line.indexOf(':');
            line.slice(colon + 1).split(/[,;\t]/).map((part) => part.trim())
                .filter((part) => part).forEach((part) => {
                    const name = part.replace(/^[-\u2212\u2013]\s*/, '');
                    places.push({ name, place: `${ line.slice(0, colon).trim() }, ${
                        name === part ? _('positive') : _('reverse-keyed') }` });
                });
        });
    return places;
};

// jamovi only refuses a repeated statement inside one list, so a statement in two lists
// is named here as soon as it is declared. It is not moved: only the person knows which
// list is the right one.
// ES: jamovi solo rechaza una afirmación repetida dentro de una lista, así que una
// afirmación en dos listas se nombra aquí en cuanto se declara. No se mueve: solo la
// persona sabe cuál es la lista correcta.
const showRepeated = function(control, places) {
    const found = new Map();
    places.forEach((one) => found.set(one.name, (found.get(one.name) || []).concat(one.place)));
    const repeated = Array.from(found).filter(([, where]) => where.length > 1)
        .map(([name, where]) => `${ name } (${ where.join('; ') })`);
    showNotice(control, repeated.length === 0 ? '' :
        _('Declared more than once: {0}. Each statement goes in one list only: remove it from the others. Until then only the first one counts.')
            .replace('{0}', () => repeated.join(', ')));
};

const refreshRepeated = function(context, ui) {
    showRepeated(ui.traitsNotice, placesInBoxes(ui));
    const design = context.tlEditors && context.tlEditors.design;
    showRepeated(ui.textNotice, placesInText(design ? design.editor.getValue() : ui.designText.value() || ''));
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
        const label = traitName(trait, index);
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
// Only with the blocks in column order. In turns, the place of a statement comes from
// its trait, and a forgotten one has none, so nothing can be added: the panel says so.
//   - Between two declared columns: every column that holds ranks.
//   - Before the first or after the last one, only to complete a multiple of
//     the block size, only next to the declared columns, and only if one side can do it.
// ES: Agregar las afirmaciones que probablemente se olvidaron. Sin ellas, una
// sola afirmación ausente desplazaría todos los bloques siguientes. Conservan
// su lugar en el bloque, se marcan "(sin rasgo)" y el bloque queda fuera hasta
// que se pongan en un rasgo.
// Solo con los bloques en el orden de las columnas. Por turnos, el lugar de una
// afirmación sale de su rasgo, y una olvidada no tiene, así que no se puede agregar nada:
// el panel lo dice.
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

// The blocks as they are compared: only the statements of each one, without empty blocks.
// ES: Los bloques como se comparan: solo las afirmaciones de cada uno, sin bloques vacíos.
const blocksKey = (blocks) => JSON.stringify((blocks || [])
    .map((block) => SLOTS.map((slot) => (block && block[slot]) || null))
    .filter((block) => block.some((name) => name)));

// The blocks in order for the statements declared now, and the columns that hold ranks and
// are in no trait.
// ES: Los bloques en orden para las afirmaciones declaradas ahora, y las columnas que
// contienen rangos y no están en ningún rasgo.
const makeBlocks = function(context, ui) {
    const statements = declaredStatements(ui);
    const order = ui.blockOrder.value();
    const size = blockSize(ui);
    return context.requestData('columns', null).then((data) => {
        const columnNames = data.columns.map((column) => column.name);
        const names = orderStatements(statements, order, columnNames);
        if (names.length === 0)
            return { blocks: [], forgotten: [] };
        const declared = new Set(names);
        const others = columnNames.filter((name) => name && ! declared.has(name));
        const requests = others.map((name) =>
            context.requestData('column', { columnName: name, properties: ['levels'] }));
        return Promise.all(requests).then((found) => {
            const ranked = new Set(others.filter((name, i) => holdsRanks(found[i], size)));
            return order === 'turns' ?
                { blocks: cutIntoBlocks(names, size), forgotten: Array.from(ranked) } :
                { blocks: cutIntoBlocks(addForgotten(names, columnNames, ranked, size), size),
                    forgotten: [] };
        });
    });
};

// Blocks that this button wrote are replaced at once. Any others, edited by hand or saved
// in the file, only if the person says so.
// ES: Los bloques que escribió este botón se reemplazan sin más. Los demás, editados a
// mano o guardados en el archivo, solo si la persona lo confirma.
const generate = function(context, ui, confirmed) {
    const id = context.tlId;
    context.tlGenerated = context.tlGenerated || {};
    return makeBlocks(context, ui).then(({ blocks, forgotten }) => {
        // Another analysis was opened meanwhile. ES: Entretanto se abrió otro análisis.
        if (blocks.length === 0 || context.tlId !== id)
            return;
        const now = blocksKey(ui.blocks.value());
        if ( ! confirmed && now !== '[]' && now !== context.tlGenerated[id] && now !== blocksKey(blocks)) {
            showNotice(ui.generateNotice,
                _('This replaces the blocks in the list, with any change made by hand.'), [
                    [_('Replace the blocks'), () => generate(context, ui, true)],
                    [_('Keep the blocks'), () => showNotice(ui.generateNotice, '')]]);
            return;
        }
        ui.blocks.setValue(blocks);
        context.tlGenerated[id] = blocksKey(blocks);
        refreshChoices(ui);
        showNotice(ui.generateNotice, forgotten.length === 0 ? '' :
            _('Columns with ranks that are in no trait: {0}. In turns they cannot be given a place, so if one is a forgotten statement the blocks are wrong: put it in its trait and generate again.')
                .replace('{0}', () => forgotten.join(', ')));
    });
};

const events = {

    creatingDesign: function(ui) {
        buildEditor(ui, EDITORS.design);
    },

    creatingDesirability: function(ui) {
        buildEditor(ui, EDITORS.desirability);
    },

    creatingTraitsNotice: function(ui) {
        buildNotice(ui.traitsNotice);
    },

    creatingTextNotice: function(ui) {
        buildNotice(ui.textNotice);
    },

    creatingGenerateNotice: function(ui) {
        buildNotice(ui.generateNotice);
    },

    loaded: function(ui) {
        this.tlEditors = {};
        Object.keys(EDITORS).forEach((key) => {
            this.tlEditors[key] = startEditor(ui, EDITORS[key]);
        });
        const design = this.tlEditors.design;
        ['change', 'changeSession'].forEach((name) =>
            design.editor.on(name, () => refreshRepeated(this, design.ui)));
        showWay(ui);
        refreshText(this, ui);
        refreshChoices(ui);
        refreshRepeated(this, ui);
    },

    update: function(ui, event) {
        showNotice(ui.generateNotice, '');
        showWay(ui);
        refreshText(this, ui, event && event.id !== undefined ? event.id : 'first');
        refreshChoices(ui);
        refreshRepeated(this, ui);
    },

    onDeclareChanged: function(ui) {
        const text = ui.declare.value() === 'text';
        showWay(ui);
        const box = text ? ui.designTextBox : ui.blocksBox;
        if (text || declaredStatements(ui).length > 0)
            box.expand();
        refreshText(this, ui);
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
        showNotice(ui.generateNotice, '');
        refreshChoices(ui);
        refreshRepeated(this, ui);
    },

    onBlocksChanged: function(ui) {
        showNotice(ui.generateNotice, '');
        refreshChoices(ui);
    },

    onOrderChanged: function(ui) {
        showNotice(ui.generateNotice, '');
    },

    onGenerateBlocks: function(ui) {
        if (ui.generateBlocks.value())
            generate(this, ui, false).finally(() => ui.generateBlocks.setValue(false));
    }
};

module.exports = events;
