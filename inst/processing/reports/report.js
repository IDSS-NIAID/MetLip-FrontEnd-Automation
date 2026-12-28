// Optional enhancement: the report remains readable without JavaScript.
document.addEventListener('DOMContentLoaded', () => {
  // Keep one overview. Its original location is also the print and no-script fallback.
  const overview = document.getElementById('run-overview');
  const sidebar = document.querySelector('#quarto-sidebar-toc-left');
  const main = document.querySelector('#quarto-document-content');
  if (overview && sidebar && main) {
    const origin = overview.parentElement;
    const wide = window.matchMedia('(min-width: 768px)');
    let printing = false;
    const placeOverview = () => {
      if (printing) return;
      const inSidebar = wide.matches && getComputedStyle(sidebar).display !== 'none';
      (inSidebar ? sidebar : main).prepend(overview);
      overview.open = inSidebar;
    };
    placeOverview();
    wide.addEventListener('change', placeOverview);
    // Chrome also fires a width change when it switches to paper dimensions.
    window.addEventListener('beforeprint', () => {
      printing = true;
      origin.append(overview);
    });
    window.addEventListener('afterprint', () => {
      printing = false;
      placeOverview();
    });
  }
  document.querySelectorAll('a[href="#data-index"]').forEach(link => {
    link.addEventListener('click', () => { document.getElementById('data-index').open = true; });
  });
  if (typeof HTMLDialogElement !== 'undefined') {
    const dialog = document.createElement('dialog');
    dialog.className = 'report-dialog';
    dialog.setAttribute('aria-label', 'Enlarged report figure');
    const close = document.createElement('button');
    close.type = 'button';
    close.className = 'report-dialog-close';
    close.textContent = 'Close figure';
    close.addEventListener('click', () => dialog.close());
    const content = document.createElement('div');
    dialog.append(close, content);
    document.body.append(dialog);
    document.querySelectorAll('[data-enlarge-figure]').forEach(button => {
      button.hidden = false;
      button.addEventListener('click', () => {
        const figure = button.closest('figure');
        content.replaceChildren(figure.querySelector('.metlip-figure').cloneNode(true));
        const caption = figure.querySelector('figcaption').cloneNode(true);
        caption.removeAttribute('id');
        content.append(caption);
        dialog.showModal();
        close.focus();
      });
    });
  }
  let collapsed = [];
  window.addEventListener('beforeprint', () => {
    collapsed = Array.from(document.querySelectorAll('details:not([open])'));
    collapsed.forEach(element => { element.open = true; });
  });
  window.addEventListener('afterprint', () => {
    collapsed.forEach(element => { element.open = false; });
    collapsed = [];
  });
});
