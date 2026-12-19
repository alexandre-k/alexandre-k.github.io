(function(){
  Promise.all([
    fetch("assets/globe-body-1.js").then(function(r){ return r.text(); }),
    fetch("assets/globe-body-2.js").then(function(r){ return r.text(); })
  ]).then(function(parts){
    (0, eval)(parts[0] + parts[1]);
  }).catch(function(err){
    console.error("[globe] failed to load Stitch Earth", err);
  });
})();
