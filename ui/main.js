var backendReady = false;
    var jsonReady = false;
    
    var currentSpell = null;
    var nameToSymbol = {};
    var nameToDevelop = {};
    var nameToFactorize = {};
    var symbolToName = {};
    var isPositional = {};
    var sigils = {};
    var symbolToDescription = {};    

    var db = ""

    const rows = dbsrc.trim().split('\n').map(row => row.split(','));
    rows.forEach(i => { sigils[i[0]] = i[7]; });
    rows.forEach(i => { nameToSymbol[i[0]] = i[1]; });
    rows.forEach(i => { nameToDevelop[i[0]] = i[3]; });
    rows.forEach(i => { nameToFactorize[i[0]] = i[4]; });
    rows.forEach(i => { symbolToName[i[1]] = i[0]; });
    rows.forEach(i => { symbolToDescription[i[1]] = i[6]; });
    rows.forEach(i => { db += i[1] + '\n'; });
    db = db.substring(0, db.length - 1) + '|';
    rows.forEach(i => { db += i[3] + '\n'; });
    db = db.substring(0, db.length - 1) + '|';
    rows.forEach(i => { db += i[4] + '\n'; });
    db = db.substring(0, db.length - 1) + '|';
    rows.forEach(i => { db += i[5] + '\n'; });
    db = db.substring(0, db.length - 1) + '|';
    rows.forEach(i => { db += i[2] + '\n'; });
    db = db.substring(0, db.length - 1);

    const svgLink = 'http://www.w3.org/2000/svg'
    const svgId = document.getElementById("spellSVG");
    const jsonInput = document.getElementById("jsonInput");
    const radiusRef = 45;
    const circleCenter = { x : 50, y : 50 };
    var maxId = 0;
    var inkUsed = 0;

    let camera = { x: -circleCenter.x, y: -circleCenter.y, zoom: 3 };
    let isDragging = false;
    let lastMouse = { x: 0, y: 0 };
    let isPendingUpdate = false;
    var hoveredSubspell = null;
    var hoveredSigilWhat = null;
    var hoveredSigilNodeId = null;

    let modifyMode = false;
    const modifyBtn = document.getElementById("modify");

    function modifyModeClicked() {
        modifyMode = !modifyMode;
        modifyBtn.innerText = "Modify Mode: " + (modifyMode ? "ON" : "OFF");
        modifyBtn.style.backgroundColor = modifyMode ? "#ffcccc" : "";
    }

    svgId.addEventListener('contextmenu', e => e.preventDefault());

    function updateCamera() {
        const rect = svgId.getBoundingClientRect();
        const w = rect.width / camera.zoom;
        const h = rect.height / camera.zoom;
        
        svgId.setAttribute('viewBox', `${camera.x} ${camera.y} ${w} ${h}`);
        isPendingUpdate = false;
    }

    function requestRender() {
        if (!isPendingUpdate) {
            isPendingUpdate = true;
            requestAnimationFrame(updateCamera);
        }
    }
    
    svgId.addEventListener('wheel', (e) => {
        e.preventDefault();
        
        const zoomFactor = e.deltaY < 0 ? 1.1 : 0.9;
        const newZoom = Math.min(Math.max(camera.zoom * zoomFactor, 0.01), Number.MAX_SAFE_INTEGER);
        
        const rect = svgId.getBoundingClientRect();
        
        const svgX = camera.x + (e.clientX - rect.left) / camera.zoom;
        const svgY = camera.y + (e.clientY - rect.top) / camera.zoom;
        
        camera.zoom = newZoom;
        
        camera.x = svgX - (e.clientX - rect.left) / camera.zoom;
        camera.y = svgY - (e.clientY - rect.top) / camera.zoom;
        
        requestRender();
    }, { passive: false });

    svgId.addEventListener('mousedown', (e) => {
        // --- Modify Mode Intercept ---
        if (modifyMode && e.button === 0 && hoveredSigilNodeId) {
            let targetNode = findNodeById(currentSpell, hoveredSigilNodeId);
            if (!targetNode) return;
            
            const action = prompt(`Modification du symbole '${targetNode.what}' :\nEntre le nom du nouveau symbole (ex : \"eau\") ici : `, targetNode.what);
            
            if (action === "SUPPR" || action === "suppr") {
                deleteNodeById(currentSpell, hoveredSigilNodeId);
                fullReRender();
            } else if (action && action !== targetNode.what) {
                if (sigils[action] !== undefined) {
                    targetNode.what = action;
                    fullReRender();
                } else {
                    alert("C quoi ce symbole frr : " + action);
                }
            }
            return;
        }

        // --- Standard Logic ---
        if(e.button === 0 && backendReady && jsonReady && hoveredSigilNodeId !== null && !modifyMode) return developSigil();
        if(e.button === 0 && backendReady && jsonReady && hoveredSubspell !== null && !modifyMode) return runOneStep();
        if (e.button !== 2) return;
        isDragging = true;
        lastMouse = { x: e.clientX, y: e.clientY }; 
    });

    window.addEventListener('mousemove', (e) => {
        let hs = e.target.closest('.subspell');
        let sig = e.target.closest('.sigil');
        
        hoveredSubspell = hs ? hs.id : null;
        hoveredSigilNodeId = sig ? sig.id : null;
        hoveredSigilWhat = sig ? sig.classList[1] : null;

        if (!isDragging) return;

        const rect = svgId.getBoundingClientRect();
        const dx = (e.clientX - lastMouse.x);
        const dy = (e.clientY - lastMouse.y);
        
        camera.x -= dx / camera.zoom;
        camera.y -= dy / camera.zoom;
        
        lastMouse = { x: e.clientX, y: e.clientY };
        
        requestRender();
    });

    window.addEventListener('mouseup', (e) => {
        if (e.button !== 2) return;
        isDragging = false;
    });

    // --- Touch Support for Mobile ---
    
    let initialPinchDistance = null;
    let lastTouchCenter = null;
    let touchInteractionState = { startX: 0, startY: 0, isTap: false, target: null };

    svgId.addEventListener('touchstart', (e) => {
        e.preventDefault(); // Prevents default browser behaviors like scrolling

        if (e.touches.length === 1) {
            // One finger down: Prepare for a potential tap OR a pan
            isDragging = true;
            const touch = e.touches[0];
            lastMouse = { x: touch.clientX, y: touch.clientY };
            
            touchInteractionState = { 
                startX: touch.clientX, 
                startY: touch.clientY, 
                isTap: true, 
                target: e.target 
            };
            
            // Because mobile lacks "hover", we deduce the targets at the start of the touch
            let hs = e.target.closest('.subspell');
            let sig = e.target.closest('.sigil');
            hoveredSubspell = hs ? hs.id : null;
            hoveredSigilNodeId = sig ? sig.id : null;
            hoveredSigilWhat = sig ? sig.classList[1] : null;

        } else if (e.touches.length === 2) {
            // Two fingers down: Initiate pinch-to-zoom
            isDragging = false;
            touchInteractionState.isTap = false;
            
            const touch1 = e.touches[0];
            const touch2 = e.touches[1];
            initialPinchDistance = Math.hypot(touch2.clientX - touch1.clientX, touch2.clientY - touch1.clientY);
            lastTouchCenter = {
                x: (touch1.clientX + touch2.clientX) / 2,
                y: (touch1.clientY + touch2.clientY) / 2
            };
        }
    }, { passive: false });

    window.addEventListener('touchmove', (e) => {
        if (e.touches.length === 1 && isDragging) {
            // Panning with one finger
            const touch = e.touches[0];
            const dx = touch.clientX - lastMouse.x;
            const dy = touch.clientY - lastMouse.y;

            // If the finger moves more than 5 pixels, it's a pan, cancel the "tap" interaction
            if (Math.hypot(touch.clientX - touchInteractionState.startX, touch.clientY - touchInteractionState.startY) > 5) {
                touchInteractionState.isTap = false;
            }

            camera.x -= dx / camera.zoom;
            camera.y -= dy / camera.zoom;
            lastMouse = { x: touch.clientX, y: touch.clientY };
            requestRender();
            
        } else if (e.touches.length === 2) {
            // Pinch to zoom and pan simultaneously
            touchInteractionState.isTap = false;
            const touch1 = e.touches[0];
            const touch2 = e.touches[1];
            
            const currentDistance = Math.hypot(touch2.clientX - touch1.clientX, touch2.clientY - touch1.clientY);
            const currentCenter = {
                x: (touch1.clientX + touch2.clientX) / 2,
                y: (touch1.clientY + touch2.clientY) / 2
            };

            // Calculate Zoom
            if (initialPinchDistance) {
                const zoomFactor = currentDistance / initialPinchDistance;
                const newZoom = Math.min(Math.max(camera.zoom * zoomFactor, 0.01), Number.MAX_SAFE_INTEGER);

                const rect = svgId.getBoundingClientRect();
                const svgX = camera.x + (currentCenter.x - rect.left) / camera.zoom;
                const svgY = camera.y + (currentCenter.y - rect.top) / camera.zoom;

                camera.zoom = newZoom;
                camera.x = svgX - (currentCenter.x - rect.left) / camera.zoom;
                camera.y = svgY - (currentCenter.y - rect.top) / camera.zoom;
            }

            // Calculate Drag (while zooming)
            if (lastTouchCenter) {
                const dx = currentCenter.x - lastTouchCenter.x;
                const dy = currentCenter.y - lastTouchCenter.y;
                camera.x -= dx / camera.zoom;
                camera.y -= dy / camera.zoom;
            }

            initialPinchDistance = currentDistance;
            lastTouchCenter = currentCenter;
            requestRender();
        }
    }, { passive: false });

    window.addEventListener('touchend', (e) => {
        // If a single finger was lifted and it didn't move much, treat it as a click/tap
        if (e.changedTouches.length === 1 && touchInteractionState.isTap && e.touches.length === 0) {
            if (modifyMode && hoveredSigilNodeId) {
                let targetNode = findNodeById(currentSpell, hoveredSigilNodeId);
                if (targetNode) {
                    const action = prompt(`Modify symbol '${targetNode.what}'.\nType new symbol name (e.g., 'water') or type 'DELETE' to remove it:`, targetNode.what);
                    if (action === "DELETE") {
                        deleteNodeById(currentSpell, hoveredSigilNodeId);
                        fullReRender();
                    } else if (action && action !== targetNode.what) {
                        if (sigils[action] !== undefined) {
                            targetNode.what = action;
                            fullReRender();
                        } else {
                            alert("Unknown symbol: " + action);
                        }
                    }
                }
            } else if (backendReady && jsonReady && hoveredSigilNodeId !== null && !modifyMode) {
                developSigil();
            } else if (backendReady && jsonReady && hoveredSubspell !== null && !modifyMode) {
                runOneStep();
            }
        }

        // Clean up touch states
        if (e.touches.length === 0) {
            isDragging = false;
            initialPinchDistance = null;
            lastTouchCenter = null;
        } else if (e.touches.length === 1) {
            // Revert back to 1-finger panning if one finger is lifted during a pinch
            isDragging = true;
            lastMouse = { x: e.touches[0].clientX, y: e.touches[0].clientY };
            initialPinchDistance = null;
            lastTouchCenter = null;
        }
    });

    window.addEventListener('touchcancel', () => {
        isDragging = false;
        initialPinchDistance = null;
        lastTouchCenter = null;
    });

    function jsonToCoco(curr)
    {
        const d = curr.x * curr.x + curr.y * curr.y;
        var ans = "";
        if(curr["what"] == "circle")
        {
            ans = "(";
            curr["content"].forEach(i => { ans += jsonToCoco(i); });
            ans += ')';
        }
        else if(nameToSymbol[curr["what"]] != null)
        {
            ans = nameToSymbol[curr["what"]];
        }
        return d <= 0.001 ? ans : ans + ans;
    }

    // Now properly assigns an ID to all types, not just circles.
    function giveNewIds(who, id)
    {               
        var currId = id;
        if(who["what"] == "circle")
        {
            who["id"] = "c" + currId++;
            for(var c of who["content"])
            {
                currId = giveNewIds(c, currId);
            }
        }
        else
        {
            who["id"] = "s" + currId++;
        }
        return currId;
    }

    function gatherSubspells(src, i, seen = new Set())
    {
        if(src[i] == '`')
        {
            var left = gatherSubspells(src, i + 1, seen);
            var right = gatherSubspells(src, left[0], seen);
            if(right[1].length == 1) right[1] = right[1][0];
    
            let r0 = right[0];
            if (seen.has(left[1])) {
                return [r0, [left[1], right[1]]];
            } else {
                seen.add(left[1]);
            }
    
            return [r0, [left[1], ...right[1]]];
        }
    
        return [i + 1, src[i]];
    }


    function harmony(l)
    {
        if(l.length <= 1) return l;
        
        var acc = [];
        const art = [ 
            [4,[0,1,2,3], [-1]],
            [6,[1,2,4,5], [0,3], [-1]],
            [6,[0,2,4],[1,5],[3],[-1]],
            [10,[1,4,6,9],[0,3,7],[2,8],[5],[-1]]
        ];
        const dr = 0.65;
        var d = dr;
        const artNb = art.length + 1;
        const nbEx = l.length - artNb;
        for(let i = 0; i < l.length - artNb; i += 2)
        {
            for(var j = 0; j < l.length - i; j++)
            {
                var newer = structuredClone(l[i]);
                const theta = (j + (i % nbEx) / Math.max(1, nbEx)) * 2 * Math.PI / (l.length - i);
                newer["x"] = d * Math.cos(theta);
                newer["y"] = d * Math.sin(theta);
                newer["angle"] = 90 + theta * 180 / Math.PI;
                newer["scale"] = newer["scale"] * d / dr * 0.75;
                acc.push(newer);
                console.log(l[i].what);
                if(l[i].what === "pluie" || l[i].what === "ruban" || l[i].what === "agrandissement" || l[i].what === "retrecissement") {
                    newer.x = 0;
                    newer.y = 0;
                    break;
                }
            }
            d *= 0.6;
        }
        const start = Math.max(l.length - artNb, 0);
        const which = art[l.length - start - 2];
        for(var i = 0; i < l.length - start; i++)
        {
            const where = which[i + 1];
            for(var j = 0; j < where.length; j++)
            {
                var newer = structuredClone(l[i + start]);
                newer["scale"] = newer["scale"] * d / dr;

                if(i != l.length - start - 1)
                {
                    const theta = where[j] * 2 * Math.PI / which[0];
                    newer["x"] = d * Math.cos(theta);
                    newer["y"] = d * Math.sin(theta);
                    newer["angle"] = 90 + theta * 180 / Math.PI;
                }
                
                acc.push(newer);
                if(l[i].what === "pluie" || l[i].what === "ruban" || l[i].what === "agrandissement" || l[i].what === "retrecissement"){
                    newer.x = 0;
                    newer.y = 0;
                    break;
                }
            }
        }
        return acc;
    }

    function exprToJSON(e)
    {
        if((typeof e) == "string") {
            return {
                "what" : symbolToName[e],
                "x" : 0,
                "y" : 0,
                "scale" : 1.0,
                "angle" : 0
            };
        } else {
            return {
                "what" : "circle",
                "x" : 0,
                "y" : 0,
                "scale" : 0.3,
                "angle" : 0,
                "content" : harmony(e.map(x => exprToJSON(x)))
            };
        }
    }

    function cocoToJSON(src, i = 0)
    {
        var sub = gatherSubspells(src, i)[1];
        if((typeof sub) == "string") sub = [sub];
        console.log(sub);
        var e = exprToJSON(sub);
        return e;
    }

    window.addEventListener('HaskellReady', () => backendReady = true);

    function idOfDiff(a, b, parentId = "c0")
    {
        if(a["what"] == b["what"]
            && a["x"] == b["x"]
            && a["y"] == b["y"]
            && a["scale"] == b["scale"])
        {
            if(a["what"] == "circle")
            {
                var id = a["id"];
                var na = structuredClone(a["content"]) || [];
                var nb = structuredClone(b["content"]) || [];

                if(na.length != nb.length) return id;

                var unmatchedA = [];
                var unmatchedB = [...nb];

                for (var i = 0; i < na.length; i++)
                {
                    var itemA = na[i];
                    var foundMatch = false;

                    for (var j = 0; j < unmatchedB.length; j++)
                    {
                        var itemB = unmatchedB[j];
                        
                        if (idOfDiff(itemA, itemB, id) === null)
                        {
                            unmatchedB.splice(j, 1);
                            foundMatch = true;
                            break;
                        }
                    }

                    if (!foundMatch)
                    {
                        unmatchedA.push(itemA);
                    }
                }

                if (unmatchedA.length === 0)
                {
                    return null;    
                }
                else if (unmatchedA.length === 1 && unmatchedB.length === 1)
                {
                    return idOfDiff(unmatchedA[0], unmatchedB[0], id);
                }

                return id;
            }
            else
            {
                return null;
            }
        }
        else
        {
            return parentId;
        }
    }

    function findCircleOfId(spell, id)
    {
        if(spell["what"] != "circle") return null;
        if(spell["id"] == id) return spell;
        var out = null;
        spell["content"].forEach(g => {
            var next = findCircleOfId(g, id);
            if(next != null) out = next;
        });
        return out;
    }

    function getParentId(spell, id, parent="c0")
    {
        if(spell["what"] != "circle") return null;
        for(var g of spell["content"])
        {
            if(g["what"] == "circle" && g["id"] == id) {
                return spell["id"];
            }
        }
        for(var g of spell["content"])
        {
            var next = getParentId(g, id, spell["id"]);
            if(next != null) return next;
        }
        return null;
    }

    function replaceStar(inwhat, by)
    {
        if(inwhat.indexOf("*") < 0) {
            return inwhat + " le tout appliqué à " + by;
        }
        return inwhat.replace("*", by);
    }

    function findAccuracyOfSymbol(spell, symbolName) {
        if (!spell) return null;
        
        // Si on trouve le symbole, on retourne son accuracy
        if (spell.what === symbolName && spell.accuracy !== undefined) {
            return spell.accuracy;
        }
        
        // Si c'est un cercle, on cherche récursivement dans son contenu
        if (spell.what === "circle" && spell.content) {
            for (let i = 0; i < spell.content.length; i++) {
                let acc = findAccuracyOfSymbol(spell.content[i], symbolName);
                if (acc !== null) return acc;
            }
        }
        return null;
    }

    function read(src, i = 0, acc = "*", isLeft = false)
    {
        if(src[i] == '`')
        {
            var left = read(src, i + 1, "*", true);
            var right = read(src, left[0], left[1], false);
    
            return [right[0], replaceStar(acc, right[1])];
        }
    
        let symName = symbolToName[src[i]];
        let phrasePart = symbolToDescription[src[i]];
        
        // On récupère l'accuracy depuis l'arbre JSON d'origine
        let accuracy = findAccuracyOfSymbol(currentSpell, symName);
        
        let htmlBlock = phrasePart;
        if (accuracy !== null && accuracy !== undefined) {
            // Création d'un bloc inline-flex pour afficher l'accuracy en petit en dessous
            htmlBlock = `<span style="display: inline-flex; flex-direction: column; align-items: center; vertical-align: bottom; margin: 0 4px;">
                <span>${phrasePart}</span>
                <span style="font-size: 0.65em; color: #888; margin-top: -2px;">${accuracy}</span>
            </span>`;
        }
    
        return [i + 1, replaceStar(acc, htmlBlock)];
    }

    function replaceById(spell, id, by)
    {
        if(spell["what"] != "circle") return null;
        for(var i = 0; i < spell["content"].length; i++)
        {
            var g = spell["content"][i];
            if(g["what"] == "circle" && g["id"] == "c" + id) {
                by["x"] = g["x"];
                by["y"] = g["y"];
                by["scale"] = g["scale"];
                by["angle"] = g["angle"];
                spell["content"][i] = by;
                return;
            }
            replaceById(g, id, by);
        }
    }

    // JSON tree helpers for developSigil and Modify Mode
    function findNodeById(spell, id) {
        if (spell["id"] === id) return spell;
        if (spell["what"] === "circle" && spell["content"]) {
            for (let child of spell["content"]) {
                let found = findNodeById(child, id);
                if (found) return found;
            }
        }
        return null;
    }

    function replaceNodeById(spell, targetId, newNode) {
        if (spell["what"] === "circle" && spell["content"]) {
            for (let i = 0; i < spell["content"].length; i++) {
                if (spell["content"][i]["id"] === targetId) {
                    let oldNode = spell["content"][i];
                    newNode["x"] = oldNode["x"];
                    newNode["y"] = oldNode["y"];
                    newNode["scale"] = 0.3 * oldNode["scale"]; 
                    newNode["angle"] = oldNode["angle"];
                    
                    spell["content"][i] = structuredClone(newNode);
                    return true;
                }
                if (replaceNodeById(spell["content"][i], targetId, newNode)) {
                    return true;
                }
            }
        }
        return false;
    }

    function deleteNodeById(spell, targetId) {
        if (spell["what"] === "circle" && spell["content"]) {
            for (let i = 0; i < spell["content"].length; i++) {
                if (spell["content"][i]["id"] === targetId) {
                    spell["content"].splice(i, 1);
                    return true;
                }
                if (deleteNodeById(spell["content"][i], targetId)) {
                    return true;
                }
            }
        }
        return false;
    }

    function fullReRender() {
        while (svgId.firstChild) {
            svgId.removeChild(svgId.firstChild);
        }
        renderSpell(currentSpell);
        requestRender();
    }

    // Now uses properly assigned IDs to develop a specific sigil in the tree
    function developSigil()
    {
        if(!hoveredSigilNodeId) return;
        
        let targetNode = findNodeById(currentSpell, hoveredSigilNodeId);
        if(!targetNode) return;

        var developped = nameToDevelop[targetNode.what];
        if(developped == null || developped === nameToSymbol[targetNode.what]) return;

        var developpedJson = cocoToJSON(developped);
        maxId = giveNewIds(developpedJson, maxId);

        replaceNodeById(currentSpell, hoveredSigilNodeId, developpedJson);
        fullReRender();
    }

    function runOneStep()
    {
        if (window.processWithHaskell)
        {
            backendReady = false;
            var old = structuredClone(findCircleOfId(currentSpell, hoveredSubspell));
            const oldid = old["id"];
            maxId = giveNewIds(old, maxId);
            old["id"] = oldid;
            var s = jsonToCoco(old);
            console.log(s);
            var ans = window.processWithHaskell(db + "|" + s).split(',');

            var red = ans[0];
            if(red == "Type error :(")
            {
                alert("Type error :(");
                return;
            }
            red = red.replace(/Y/g, "`Y");
            red = red.replace(/\^/g, "`^");
            red = red.replace(/:/g, "``:");
            red = red.replace(/P/g, "`P");
            var type = ans[1];
            console.log(`Red : ${red}, Type : ${type}`);
            document.getElementById("description").innerHTML = read(red)[1];
            var currentSpell2 = null;
            var subsp = cocoToJSON(red);
            maxId = giveNewIds(subsp, maxId);
            subsp["id"] = oldid;

            if(hoveredSubspell == "c0")
            {
                currentSpell2 = subsp;
            }
            else
            {
                currentSpell2 = structuredClone(currentSpell);
                replaceById(currentSpell2, Number(old["id"].substr(1)), subsp);
            }
            
            var diffId = idOfDiff(currentSpell, currentSpell2);
            currentSpell2["scale"] = currentSpell["scale"];
            if(diffId == null) { backendReady = true; return; }
            currentSpell = currentSpell2;

            const diffG = document.getElementById(diffId);
            var oldScale = diffG.style.scale;
            diffG.style.scale = 0;
            svgId.addEventListener(
            "transitionend",
                () => {
                    diffG.remove();
                    var cc = findCircleOfId(currentSpell, diffId);
                    var parent = getParentId(currentSpell, diffId);
                    renderSpell(cc, parent, diffId == "c0");
                    setTimeout(() => backendReady = true, 331);
                }, { once: true });
        }
        else
        {
            console.error("Coco backend failed to load.");
        }
    }

    
    function calculateSpellInk(node, accumulatedScale = 1) {
        let ink = 0;
        
        // On multiplie la scale accumulée par la scale du nœud courant (transmission d'enfant en enfant)
        let currentScale = accumulatedScale * node["scale"];
    
        if (node["what"] === "circle") {
            // 1. Calcul de l'encre pour le cercle lui-même
            let circleGroup = document.getElementById(node["id"]);
            if (circleGroup) {
                // Un cercle a un rayon défini par radiusRef (45).
                // Circonférence d'un cercle = 2 * PI * Rayon
                ink += 2 * Math.PI * radiusRef * currentScale;
            }
            
            // 2. On parcourt les éléments contenus dans le cercle
            if (node["content"]) {
                for (let child of node["content"]) {
                    // Appel récursif en passant la nouvelle échelle courante
                    ink += calculateSpellInk(child, currentScale);
                }
            }
        } else {
            // C'est un sigil (symbole)
            let sigilGroup = document.getElementById(node["id"]);
            if (sigilGroup) {
                let path = sigilGroup.querySelector("path");
                
                // On vérifie que le SVG a bien généré le path et on utilise la fonction interne SVG
                if (path && typeof path.getTotalLength === "function") {
                    // getTotalLength() renvoie la taille du tracé de base.
                    // Dans ta fonction 'newSigil', tu divises l'échelle du sigil par 100 : scale(${s / 100}).
                    // L'échelle visuelle finale de ce path est donc :
                    let actualVisualScale = currentScale / 100;
                    
                    // On ajoute la longueur du tracé multipliée par son échelle absolue
                    ink += path.getTotalLength() * actualVisualScale;
                }
            }
        }
        
        return ink;
    }

    function firstSpell(cs) {
        cs["scale"] = 1;
        console.log(JSON.stringify(cs));
        currentSpell = cs;
        maxId = giveNewIds(currentSpell, 0);
    
        renderSpell(currentSpell);
        requestRender();
    
        jsonReady = true;
    
        inkUsed = calculateSpellInk(currentSpell, 1);
        
        document.getElementById("encre").innerText = "Encre utilisée : " + (inkUsed / 120).toFixed(2);
    }

    function newCircle(x, y, s, id, parentTarget)
    {
        const parentG = document.createElementNS(svgLink, 'g');
        parentG.id = id;
        
        parentG.setAttribute('style', 'transition: scale 330ms cubic-bezier(0.23, 0, 0.23, 1);')
        parentG.style.translate = `${x}px ${y}px`;
        parentG.style.scale = 0;
        parentG.classList.add('subspell');

        const circle = document.createElementNS(svgLink, 'circle');
        circle.setAttribute('cx', 0);
        circle.setAttribute('cy', 0);
        circle.setAttribute('r', radiusRef);
        circle.setAttribute('stroke', 'white');
        circle.setAttribute('fill', 'transparent');
        circle.setAttribute('stroke-width', '1');
        circle.classList.add('circle');
        
        parentG.appendChild(circle);

        if (typeof parentTarget === 'string') {
            document.getElementById(parentTarget).appendChild(parentG);
        } else {
            parentTarget.appendChild(parentG);
        }

        parentG.getBoundingClientRect();
        parentG.style.scale = s;
    }


    function newSigil(which, x, y, s, angle, parentTarget, id)
    {
        const group = document.createElementNS(svgLink, 'g');
        group.classList.add('sigil', which);
        group.id = id;
        
        const path = document.createElementNS(svgLink, 'path');
        path.setAttribute('d', sigils[which]);
        path.setAttribute('fill', 'white');
        
        group.appendChild(path);
        
        const parentElement = (typeof parentTarget === 'string') ? document.getElementById(parentTarget) : parentTarget;
        parentElement.appendChild(group);
        
        const bbox = path.getBBox();
        
        const hitBox = document.createElementNS(svgLink, 'rect');
        hitBox.setAttribute('x', bbox.x);
        hitBox.setAttribute('y', bbox.y);
        hitBox.setAttribute('width', bbox.width);
        hitBox.setAttribute('height', bbox.height);
        
        hitBox.style.fill = 'none';
        hitBox.style.pointerEvents = 'all';
        
        group.insertBefore(hitBox, path);
        
        const centerX = bbox.x + bbox.width / 2;
        const centerY = bbox.y + bbox.height / 2;
        
        group.setAttribute('transform', `
            translate(${x}, ${y}) 
            rotate(${angle}) 
            scale(${s / 100}, ${-s / 100})
            translate(${-centerX}, ${-centerY})
        `);
    }

    function renderSpell(data, circleId = "c0", isRoot = true)
    {   
        let x = data["x"] * radiusRef;
        let y = data["y"] * radiusRef;
        
        const s = data["scale"];

        if(data["what"] === "circle")
        {
            const parent = isRoot ? svgId : circleId;
            newCircle(x, y, s, data["id"], parent);
            
            for(let sigil in data["content"])
            {
                renderSpell(data["content"][sigil], data["id"], false);
            }
        }
        else
        {
            const parent = isRoot ? svgId : circleId;
            newSigil(data["what"], x, y, s, data["angle"], parent, data["id"]);
        }
    }

    // Analyseur syntaxique pour convertir l'expression S-expression en tableau imbriqué
function parseSExpr(str) {
    // Sépare les parenthèses et découpe par les espaces
    const tokens = str.replace(/\(/g, ' ( ').replace(/\)/g, ' ) ').trim().split(/\s+/).filter(Boolean);
    let index = 0;

    function parse() {
        if (index >= tokens.length) return null;
        const token = tokens[index++];
        
        if (token === '(') {
            const list = [];
            while (index < tokens.length && tokens[index] !== ')') {
                const item = parse();
                if (item !== null) list.push(item);
            }
            index++; // Consomme la parenthèse fermante ')'
            return list;
        } else if (token === ')') {
            return null;
        } else {
            // Récupère le symbole caractère correspondant au nom (ex: "eau" -> caractère symbole)
            const symbol = nameToSymbol[token];
            if (!symbol) {
                alert("Symbole inconnu : " + token);
            }
            return symbol || token;
        }
    }

    return parse();
}

// Fonction appelée lors du clic sur le bouton
function promptExpression() {
    const input = prompt("Entre l'expression (ex: (colonne levitation (pluie colonne eau))) :");
    if (!input || !input.trim()) return;

    try {
        // 1. Convertit la chaîne en structure de tableaux imbriqués avec les symboles
        const parsedTree = parseSExpr(input);
        if (!parsedTree) return;

        // 2. Transforme l'expression imbriquée en JSON avec harmony() via exprToJSON()
        const spellJSON = exprToJSON(parsedTree);

        // 3. Effectue le rendu du sort généré
        firstSpell(spellJSON);
    } catch (err) {
        alert("Erreur dans le formatage de l'expression : " + err.message);
    }
}