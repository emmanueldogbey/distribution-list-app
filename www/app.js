$(document).ready(function () {
    // Store selected IDs
    var selectedIds = new Set();

    // Function to update Shiny input
    function updateShinyInput() {
        Shiny.setInputValue('db_selected_ids', Array.from(selectedIds));
    }

    // Handle checkbox clicks (using delegation for dynamic elements)
    $(document).on('change', '.custom-checkbox', function () {
        var id = $(this).val();
        if (this.checked) {
            selectedIds.add(id);
        } else {
            selectedIds.delete(id);
        }
        updateShinyInput();
    });

    // Handle DataTables draw event (pagination, sort, search)
    // We need to re-apply the checked state to the new rows
    $(document).on('draw.dt', function (e, settings) {
        // Only for the db_table
        if ($(settings.nTable).closest('#db_table').length === 0) return;

        // Hide loading overlay when table is drawn
        $('#db_loading').hide();

        // Restore checkbox states
        $('.custom-checkbox').each(function () {
            var id = $(this).val();
            if (selectedIds.has(id)) {
                $(this).prop('checked', true);
            }
        });
    });

    // Custom message handler to clear selection from Shiny
    Shiny.addCustomMessageHandler('clear_selection', function (message) {
        selectedIds.clear();
        $('.custom-checkbox').prop('checked', false);
        updateShinyInput();
    });
});
