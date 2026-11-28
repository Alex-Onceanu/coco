const rows = dbsrc.trim().split('\n').map(r => r.split(','));
const table = (key, val) => Object.fromEntries(rows.map(r => [r[key], r[val]]));
const nameToSymbol = table(0, 1), nameToDevelop = table(0, 3), sigils = table(0, 7),
      symbolToName = table(1, 0), symbolToDescription = table(1, 6);
const db = [1, 3, 4, 5, 2].map(c => rows.map(r => r[c]).join('\n')).join('|');
const $ = id => document.getElementById(id);
const svg = $("spellSVG"), RADIUS = 45;
const SPECIAL = ["pluie", "ruban", "agrandissement", "retrecissement"];
// Pour 2 à 5 éléments : [nb de positions, positions de chaque élément (le dernier va au centre)]
const ART = [
    [4, [0,1,2,3]], [6, [1,2,4,5], [0,3]],
    [6, [0,2,4], [1,5], [3]], [10, [1,4,6,9], [0,3,7], [2,8], [5]],
];
let currentSpell = null, maxId = 0, backendReady = false, jsonReady = false, modifyMode = false;
window.addEventListener('HaskellReady', () => backendReady = true);

function find(node, test, parent = null) {
    if (test(node)) return { node, parent };
    for (const child of node.content ?? []) {
        const hit = find(child, test, node);
        if (hit) return hit;
    }
}
const findById = (root, id) => find(root, n => n.id === id);
function replaceNode(root, id, by, factor = 1) {
    const { node, parent } = findById(root, id);
    const { x, y, angle, scale } = node;
    parent.content[parent.content.indexOf(node)] = Object.assign(by, { x, y, angle, scale: factor * scale });
}
function giveIds(node) {
    node.id = (node.what === "circle" ? "c" : "s") + maxId++;
    node.content?.forEach(giveIds);
}
// Id du plus petit cercle contenant toutes les différences (null si identiques)
function idOfDiff(a, b, parentId = "c0") {
    if (["what", "x", "y", "scale"].some(k => a[k] !== b[k])) return parentId;
    if (a.what !== "circle") return null;
    if (a.content.length !== b.content.length) return a.id;
    const rest = [...b.content];
    const changed = a.content.filter(child => {
        const i = rest.findIndex(other => idOfDiff(child, other, a.id) === null);
        if (i >= 0) rest.splice(i, 1);
        return i < 0;
    });
    if (!changed.length) return null;
    return changed.length === 1 ? idOfDiff(changed[0], rest[0], a.id) : a.id;
}

function jsonToCoco(node) {
    const s = node.what === "circle" ? `(${node.content.map(jsonToCoco).join('')})` : nameToSymbol[node.what] ?? "";
    return node.x ** 2 + node.y ** 2 <= 0.001 ? s : s + s;
}
function cocoToJSON(src) {
    const seen = new Set();
    let i = 0;
    const parse = () => {
        const c = src[i++];
        if (c !== '`') return c;
        const f = parse(), arg = parse();
        if (seen.has(f)) return [f, arg];
        seen.add(f);
        return [f, ...arg];
    };
    return exprToJSON([].concat(parse()));
}
function exprToJSON(e) {
    const base = { x: 0, y: 0, angle: 0 };
    return typeof e === "string"
        ? { ...base, what: symbolToName[e], scale: 1 }
        : { ...base, what: "circle", scale: 0.3, content: harmony(e.map(exprToJSON)) };
}
function harmony(list) {
    if (list.length <= 1) return list;
    const R = 0.65, extra = list.length - 5, start = Math.max(extra, 0);
    const [slots, ...rings] = ART[list.length - start - 2];
    const out = [];
    let d = R;
    const place = (item, angles, factor, special) => {
        for (const t of angles) {
            const n = structuredClone(item);
            n.scale = n.scale * d / R * factor;
            if (t !== null) Object.assign(n, { x: d * Math.cos(t), y: d * Math.sin(t), angle: 90 + t * 180 / Math.PI });
            out.push(n);
            if (special) { n.x = n.y = 0; break; }
        }
    };
    // Anneaux extérieurs au-delà de 5 éléments
    for (let i = 0; i < extra; i += 2, d *= 0.6) {
        const count = list.length - i;
        const angles = Array.from({ length: count }, (_, j) => (j + i / extra) * 2 * Math.PI / count);
        place(list[i], angles, 0.75, SPECIAL.includes(list[i].what));
    }
    // Les derniers éléments suivent le motif ART
    list.slice(start).forEach((item, i) => {
        const angles = rings[i]?.map(p => p * 2 * Math.PI / slots) ?? [null];
        place(item, angles, 1, SPECIAL.includes(list[i].what));
    });
    return out;
}
// Phrase de description d'une expression
function describe(src) {
    let i = 0;
    const fill = (text, by) => text.includes("*") ? text.replace("*", by) : `${text} le tout appliqué à ${by}`;
    const leaf = symbol => {
        const text = symbolToDescription[symbol];
        const acc = find(currentSpell, n => n.what === symbolToName[symbol] && n.accuracy != null)?.node.accuracy;
        return acc == null ? text : `<span style="display:inline-flex; flex-direction:column; align-items:center; vertical-align:bottom; margin:0 4px">
            <span>${text}</span><span style="font-size:0.65em; color:#888; margin-top:-2px">${acc}</span></span>`;
    };
    const read = acc => fill(acc, src[i++] === '`' ? read(read("*")) : leaf(src[i - 1]));
    return read("*");
}

function svgElement(tag, attributes, parent) {
    const el = document.createElementNS('http://www.w3.org/2000/svg', tag);
    for (const [key, value] of Object.entries(attributes)) el.setAttribute(key, value);
    return parent.appendChild(el);
}
function renderSpell(node, parent = svg) {
    const x = node.x * RADIUS, y = node.y * RADIUS, s = node.scale;
    if (node.what === "circle") {
        const g = svgElement('g', { id: node.id, class: 'subspell' }, parent);
        Object.assign(g.style, { transition: 'scale 330ms cubic-bezier(0.23, 0, 0.23, 1)', translate: `${x}px ${y}px`, scale: 0 });
        svgElement('circle', { class: 'circle', r: RADIUS, stroke: 'white', fill: 'transparent', 'stroke-width': 1 }, g);
        g.getBoundingClientRect(); // force le reflow pour lancer l'animation
        g.style.scale = s;
        node.content.forEach(child => renderSpell(child, g));
    } else {
        const g = svgElement('g', { id: node.id, class: `sigil ${node.what}` }, parent);
        const path = svgElement('path', { d: sigils[node.what], fill: 'white' }, g);
        const { x: bx, y: by, width, height } = path.getBBox();
        const hitBox = svgElement('rect', { x: bx, y: by, width, height, style: 'fill:none; pointer-events:all' }, g);
        g.prepend(hitBox);
        g.setAttribute('transform', `translate(${x}, ${y}) rotate(${node.angle}) scale(${s / 100}, ${-s / 100}) translate(${-(bx + width / 2)}, ${-(by + height / 2)})`);
    }
}
function fullReRender() {
    svg.replaceChildren();
    renderSpell(currentSpell);
    requestRender();
}
function calculateSpellInk(node, parentScale = 1) {
    const scale = parentScale * node.scale, el = $(node.id);
    if (node.what === "circle") {
        const own = el ? 2 * Math.PI * RADIUS * scale : 0;
        return node.content.reduce((sum, child) => sum + calculateSpellInk(child, scale), own);
    }
    return (el?.querySelector("path")?.getTotalLength?.() ?? 0) * scale / 100;
}
function firstSpell(spell) {
    currentSpell = Object.assign(spell, { scale: 1 });
    maxId = 0;
    giveIds(currentSpell);
    fullReRender();
    jsonReady = true;
    $("encre").innerText = "Encre utilisée : " + (calculateSpellInk(currentSpell) / 120).toFixed(2);
}

function modifyModeClicked() {
    modifyMode = !modifyMode;
    const button = $("modify");
    button.innerText = "Modify Mode: " + (modifyMode ? "ON" : "OFF");
    button.style.backgroundColor = modifyMode ? "#ffcccc" : "";
}
function editSigil(id) {
    const hit = findById(currentSpell, id);
    if (!hit) return;
    const { node, parent } = hit;
    const name = prompt(`Modification du symbole '${node.what}' :\nNouveau nom (ex : "eau"), ou SUPPR pour l'effacer`, node.what);
    if (!name || name === node.what) return;
    if (/^(suppr|delete)$/i.test(name)) parent?.content.splice(parent.content.indexOf(node), 1);
    else if (sigils[name] !== undefined) node.what = name;
    else return alert("C quoi ce symbole frr : " + name);
    fullReRender();
}
function developSigil(id) {
    const hit = findById(currentSpell, id);
    if (!hit?.parent) return;
    const developed = nameToDevelop[hit.node.what];
    if (developed == null || developed === nameToSymbol[hit.node.what]) return;
    const sub = cocoToJSON(developed);
    giveIds(sub);
    replaceNode(currentSpell, id, sub, 0.3);
    fullReRender();
}
function runOneStep(id) {
    if (!window.processWithHaskell) return console.error("Coco backend failed to load.");
    const input = jsonToCoco(findById(currentSpell, id).node);
    let [red] = window.processWithHaskell(db + "|" + input).split(',');
    if (red === "Type error :(") return alert(red);
    red = red.replace(/[Y^P:]/g, c => (c === ':' ? "``" : "`") + c);
    $("description").innerHTML = describe(red);
    let sub = cocoToJSON(red);
    giveIds(sub);
    sub.id = id;
    let next = sub;
    if (id !== "c0") {
        next = structuredClone(currentSpell);
        replaceNode(next, id, sub);
    }
    const diffId = idOfDiff(currentSpell, next);
    next.scale = currentSpell.scale;
    if (diffId === null) return;
    currentSpell = next;
    backendReady = false;
    // L'ancien cercle rétrécit, puis le nouveau apparaît
    const old = $(diffId);
    svg.addEventListener("transitionend", () => {
        old.remove();
        const { node, parent } = findById(currentSpell, diffId);
        renderSpell(node, parent ? $(parent.id) : svg);
        setTimeout(() => backendReady = true, 331);
    }, { once: true });
    old.style.scale = 0;
}
function activate(target) {
    const sigil = target.closest('.sigil'), circle = target.closest('.subspell');
    if (modifyMode) {
        if (sigil) editSigil(sigil.id);
    } else if (backendReady && jsonReady) {
        if (sigil) developSigil(sigil.id);
        else if (circle) runOneStep(circle.id);
    }
}

function parseSExpr(str) {
    const tokens = str.match(/[()]|[^\s()]+/g) ?? [];
    let i = 0;
    const parse = () => {
        const token = tokens[i++];
        if (token === ')') return null;
        if (token !== '(') {
            if (!nameToSymbol[token]) alert("Symbole inconnu : " + token);
            return nameToSymbol[token] || token;
        }
        const list = [];
        while (i < tokens.length && tokens[i] !== ')') list.push(parse());
        i++;
        return list;
    };
    return parse();
}
function promptExpression() {
    const input = prompt("Entre l'expression (ex: (colonne levitation (pluie colonne eau))) :");
    if (!input?.trim()) return;
    try {
        const tree = parseSExpr(input);
        if (tree) firstSpell(exprToJSON(tree));
    } catch (err) {
        alert("Erreur dans le formatage de l'expression : " + err.message);
    }
}

const camera = { x: -50, y: -50, zoom: 3 };
const pointers = new Map();
let tap = null, frame = 0;
function requestRender() {
    frame ||= requestAnimationFrame(() => {
        const { width, height } = svg.getBoundingClientRect();
        svg.setAttribute('viewBox', `${camera.x} ${camera.y} ${width / camera.zoom} ${height / camera.zoom}`);
        frame = 0;
    });
}
function zoomAt(clientX, clientY, factor) {
    const rect = svg.getBoundingClientRect(), zoom = Math.max(camera.zoom * factor, 0.01);
    camera.x += (clientX - rect.left) * (1 / camera.zoom - 1 / zoom);
    camera.y += (clientY - rect.top) * (1 / camera.zoom - 1 / zoom);
    camera.zoom = zoom;
    requestRender();
}
// Centre et écartement des doigts (ou position de la souris)
function gesture() {
    const [a, b = a] = pointers.values();
    return { x: (a.clientX + b.clientX) / 2, y: (a.clientY + b.clientY) / 2,
             spread: Math.hypot(a.clientX - b.clientX, a.clientY - b.clientY) };
}
svg.style.touchAction = 'none';
svg.addEventListener('contextmenu', e => e.preventDefault());
svg.addEventListener('wheel', e => {
    e.preventDefault();
    zoomAt(e.clientX, e.clientY, e.deltaY < 0 ? 1.1 : 0.9);
}, { passive: false });
svg.addEventListener('pointerdown', e => {
    const mouse = e.pointerType === 'mouse';
    if (mouse && e.button === 0) return activate(e.target); // clic gauche : action
    if (mouse && e.button !== 2) return;                    // clic droit : déplacement
    pointers.set(e.pointerId, e);
    tap = !mouse && pointers.size === 1 ? { x: e.clientX, y: e.clientY, target: e.target } : null;
});
window.addEventListener('pointermove', e => {
    if (!pointers.has(e.pointerId)) return;
    if (tap && Math.hypot(e.clientX - tap.x, e.clientY - tap.y) > 5) tap = null;
    const before = gesture();
    pointers.set(e.pointerId, e);
    const after = gesture();
    if (before.spread && after.spread) zoomAt(after.x, after.y, after.spread / before.spread);
    camera.x -= (after.x - before.x) / camera.zoom;
    camera.y -= (after.y - before.y) / camera.zoom;
    requestRender();
});
function release(e) {
    if (!pointers.delete(e.pointerId)) return;
    if (tap && e.type === 'pointerup') activate(tap.target);
    tap = null;
}
window.addEventListener('pointerup', release);
window.addEventListener('pointercancel', release);