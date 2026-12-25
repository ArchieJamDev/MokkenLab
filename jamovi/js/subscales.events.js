// -----------------------------------------------------------------------------
// MokkenLab
// A jamovi module for Mokken scale analysis and evidence-based methodological
// decision support on nonparametric item response theory.
//
// Copyright (C) 2026 Arquímedes De León Chacón Chacón
//
// This file is part of MokkenLab, licensed under the GNU General Public
// License, version 3 or later. See https://www.gnu.org/licenses/.
// -----------------------------------------------------------------------------

// Theoretical subscales: give every subscale a default name ("Subscale 2",
// ...) when the user adds it, as jamovi's own CFA does with factors.
// ES: Subescalas teóricas: da a cada subescala un nombre por defecto
// ("Subscale 2", ...) cuando el usuario la agrega, como el CFA de jamovi.

const events = {

    onSubscalesChanged: function(ui) {
        ui.subscales.applyToItems(0, (item, index) => {
            let value = item.controls[0].value();
            if ( ! value || value.trim() === '')
                item.controls[0].setValue(_('Subscale {0}').replace('{0}', index + 1));
        });
    }
};

module.exports = events;
