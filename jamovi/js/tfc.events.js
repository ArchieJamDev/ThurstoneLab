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

const SLOTS = ['s1', 's2', 's3', 's4'];
const SIZES = { two: 2, three: 3, four: 4 };
const blockSize = (ui) => SIZES[ui.blockSize.value()] || 3;

// Text of several lines. jamovi has no such control, so the one-line box of the
// option is hidden and a text area writes to it.
// ES: Texto de varias líneas. jamovi no tiene ese control, así que la caja de una
// línea de la opción se oculta y un área de texto escribe en ella.
const multiline = function(control, rows, example) {
    if ( ! control || control.tlArea)
        return;
    const root = control.el || (control.$el && control.$el[0]);
    const input = control.input || (control.$input && control.$input[0]) ||
        (root && root.querySelector && root.querySelector('input'));
    if ( ! input || ! input.parentNode)
        return;
    const area = document.createElement('textarea');
    area.rows = rows;
    area.placeholder = example;
    area.spellcheck = false;
    area.style.cssText = 'width: 100%; min-width: 330px; box-sizing: border-box; resize: vertical;'
        + ' font-family: monospace; font-size: 12px; padding: 4px;';
    area.value = control.value() || '';
    area.disabled = input.disabled;
    // Written when the person leaves the box, so half a line is not analyzed.
    // ES: Se escribe al salir de la caja, para no analizar media línea.
    area.addEventListener('change', () => control.setValue(area.value));
    area.addEventListener('keydown', (event) => event.stopPropagation());
    input.style.display = 'none';
    input.parentNode.insertBefore(area, input.nextSibling);
    control.tlArea = area;
    control.tlInput = input;
};

const refreshText = function(ui) {
    [ui.designText, ui.desirability].forEach((control) => {
        if (control && control.tlArea) {
            const value = control.value() || '';
            if (document.activeElement !== control.tlArea && control.tlArea.value !== value)
                control.tlArea.value = value;
        }
    });
    if (ui.designText.tlArea)
        ui.designText.tlArea.disabled = ui.declare.value() !== 'text';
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

    loaded: function(ui) {
        multiline(ui.designText, 12,
            'Trait A: a1, a2, -a3\nTrait B: b1, -b2, b3\nTrait C: -c1, c2, c3\n\na1, b1, c1\na2, b2, c2\na3, b3, c3');
        multiline(ui.desirability, 6, 'a1, 4.2\nb1, 3.9\nc1, 4.0');
        refreshText(ui);
        refreshChoices(ui);
    },

    update: function(ui) {
        refreshText(ui);
        refreshChoices(ui);
    },

    onDeclareChanged: function(ui) {
        refreshText(ui);
        if (ui.declare.value() === 'text' && ui.designTextBox && ui.designTextBox.expand)
            ui.designTextBox.expand();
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
