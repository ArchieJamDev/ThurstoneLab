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

// Panel of the simulation: the text editor of the design, the same as in
// Thurstonian Forced-Choice.
// ES: Panel de la simulación: el editor de texto del diseño, el mismo que en
// Thurstonian Forced-Choice.

const { EDITORS, buildEditor, startEditor, showText } = require('./text-editor');

const refresh = function(context, ui, id) {
    if (id !== undefined)
        context.tlId = id;
    const state = context.tlDesign;
    if ( ! state)
        return;
    showText(state, ui, context.tlId === undefined ? 'first' : context.tlId);
    const active = ui.declare.value() === 'text';
    state.editor.setReadOnly( ! active);
    state.editor.container.parentNode.style.opacity = active ? '1' : '0.5';
};

module.exports = {

    creatingDesign: function(ui) {
        buildEditor(ui, EDITORS.design);
    },

    loaded: function(ui) {
        this.tlDesign = startEditor(ui, EDITORS.design);
        refresh(this, ui);
    },

    update: function(ui, event) {
        refresh(this, ui, event && event.id !== undefined ? event.id : 'first');
    },

    onDeclareChanged: function(ui) {
        refresh(this, ui);
        if (ui.declare.value() === 'text' && ui.designTextBox && ui.designTextBox.expand)
            ui.designTextBox.expand();
    }
};
