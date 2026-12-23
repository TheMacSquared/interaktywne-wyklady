document.addEventListener('click', event => {
  const button = event.target.closest('.pg-folds .lc-action');
  if (!button) return;
  const card = button.closest('.pg-folds');
  card.querySelectorAll('.pg-fold').forEach(row => {
    row.open = button.id.endsWith('_all') ||
      (button.id.endsWith('_new') && row.classList.contains('is-new'));
  });
});
