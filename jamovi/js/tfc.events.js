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
// offered by each block drop-down, and the "Generate blocks in order" button.
// ES: Comportamiento del panel de bloques: nombres de rasgo por defecto, las
// afirmaciones que ofrece cada desplegable y el botón "Generar bloques en
// orden".

const BLOCK_SIZE = 3;
const SLOTS = ['s1', 's2', 's3'];

// Statements declared in the trait boxes, each once, with its trait name.
// ES: Afirmaciones declaradas en las cajas de rasgo, cada una una vez, con el
// nombre de su rasgo.
const declaredStatements = function(ui) {
    const seen = new Set();
    const statements = [];
    (ui.traits.value() || []).forEach((trait, index) => {
        const label = (trait.label || '').trim() || _('Trait {0}').replace('{0}', index + 1);
        (trait.vars || []).forEach((name) => {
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

    ui.blocks.applyToItems(0, (item, row, column) => {
        const current = blocks[row] ? blocks[row][SLOTS[column]] : null;
        const options = choices.slice();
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
// moved; "turns" takes the first statement of each trait, then the second...
// ES: Afirmaciones en el orden en que se cortan en bloques. "columns" sigue
// los datos, que es el orden del cuestionario si no se movieron sus columnas;
// "turns" toma la primera afirmación de cada rasgo, luego la segunda...
const orderStatements = function(statements, order, columnNames) {
    if (order === 'turns') {
        const turn = {};
        return statements
            .map((s) => {
                turn[s.traitIndex] = (turn[s.traitIndex] || 0) + 1;
                return { name: s.name, turn: turn[s.traitIndex], traitIndex: s.traitIndex };
            })
            .sort((a, b) => a.turn - b.turn || a.traitIndex - b.traitIndex)
            .map((s) => s.name);
    }
    const position = new Map(columnNames.map((name, index) => [name, index]));
    return statements
        .map((s) => s.name)
        .sort((a, b) => position.get(a) - position.get(b));
};

const cutIntoBlocks = function(names) {
    const blocks = [];
    for (let i = 0; i < names.length; i += BLOCK_SIZE) {
        const block = {};
        SLOTS.forEach((slot, k) => { block[slot] = names[i + k] || null; });
        blocks.push(block);
    }
    return blocks;
};

const events = {

    loaded: function(ui) {
        refreshChoices(ui);
    },

    update: function(ui) {
        refreshChoices(ui);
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
        this.requestData('columns', null).then((data) => {
            if (statements.length > 0) {
                const columnNames = data.columns.map((column) => column.name);
                const names = orderStatements(statements, ui.blockOrder.value(), columnNames);
                ui.blocks.setValue(cutIntoBlocks(names));
                refreshChoices(ui);
            }
            ui.generateBlocks.setValue(false);
        });
    }
};

module.exports = events;
