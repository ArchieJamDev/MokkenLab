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
// ...) when the user adds it, as jamovi's own CFA does with factors. The
// number is the first one no other subscale uses, so deleting a subscale and
// adding another never repeats a name.
// ES: Subescalas teóricas: da a cada subescala un nombre por defecto
// ("Subscale 2", ...) cuando el usuario la agrega, como el CFA de jamovi. El
// número es el primero que ninguna otra subescala usa, así que borrar una y
// agregar otra nunca repite un nombre.

const events = {

    onSubscalesChanged: function(ui) {
        let used = new Set();
        let empty = [];
        ui.subscales.applyToItems(0, (item, index) => {
            let value = item.controls[0].value();
            if ( ! value || value.trim() === '')
                empty.push(item);
            else
                used.add(value.trim());
        });
        let n = 1;
        for (let item of empty) {
            let name = _('Subscale {0}').replace('{0}', n);
            while (used.has(name)) {
                n++;
                name = _('Subscale {0}').replace('{0}', n);
            }
            used.add(name);
            item.controls[0].setValue(name);
        }
    }
};

module.exports = events;
