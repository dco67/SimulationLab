/* Le clic Shiny commande l'état ; on attend que le DOM reflète cet état
   avant de déplacer la vue. Aucune simulation n'est relancée. */
window.SimulationLabNav = (() => {
  let generation = 0;
  function visible(el) {
    return !!(el && el.getClientRects().length && el.getBoundingClientRect().height > 0);
  }
  function go(open) {
    const token = ++generation;
    const until = performance.now() + 8000;
    function check() {
      if (token !== generation) return;
      const detail = document.getElementById('ped-resultats-detail');
      const target = open ? detail : document.getElementById('ped_read');
      const control = document.getElementById(open ? 'ped_hide_top' : 'ped_show_details');
      if (visible(detail) === open && visible(target) && visible(control)) {
        control.focus({preventScroll:true});
        target.scrollIntoView({block:'start', behavior:'instant'});
      } else if (performance.now() < until) {
        requestAnimationFrame(check);
      }
    }
    requestAnimationFrame(check);
  }
  return {go};
})();
