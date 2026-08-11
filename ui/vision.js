const mirrored = [["broiement", "reconstruction"]]

// Total 26 features: 7 Hu, 4 Geometric, 15 Fourier Descriptors
const NUM_FEATURES = 26; 
const FEATURE_INDICES = Array.from({ length: NUM_FEATURES }, (_, i) => i);
const MIRROR_INVARIANT = false;

const K = 5;
const MIN_COMPONENT_AREA = 120;
const ADAPTIVE_BLOCK_SIZE = 11;
const ADAPTIVE_C = 2;
const MORPH_KERNEL_SIZE = 3;
const MAX_RECOGNITION_DISTANCE = 5.0; 

// Updated circle thresholds to handle jagged hand-drawn edges and strict concavity checks
const CIRCLE_CIRCULARITY_THRESHOLD = 0.75; 
const CIRCLE_SOLIDITY_THRESHOLD = 0.85; 
const CIRCLE_ASPECT_THRESHOLD = 1.20;

let FEATURE_MEAN = [];
let FEATURE_STD = [];

function onOpenCvReady() {
    console.log("ok");
    document.getElementById("fileInput").disabled = false;
    initializeTrainingStatistics();
}

function signedLog(value) {
    if (!Number.isFinite(value) || value === 0) return 0;
    return -Math.sign(value) * Math.log10(Math.abs(value));
}

// --- Fourier Descriptors (Rotation & Scale Invariant Shape Signature) ---
function resampleContour(contourMat, numPoints) {
    const points = [];
    for (let i = 0; i < contourMat.rows; i++) {
        points.push({ x: contourMat.data32S[i * 2], y: contourMat.data32S[i * 2 + 1] });
    }
    if (points.length === 0) return Array(numPoints).fill({ x: 0, y: 0 });

    let totalLength = 0;
    const lengths = [0];
    for (let i = 0; i < points.length; i++) {
        let p1 = points[i];
        let p2 = points[(i + 1) % points.length];
        let dist = Math.hypot(p1.x - p2.x, p1.y - p2.y);
        totalLength += dist;
        lengths.push(totalLength);
    }

    if (totalLength === 0) return points;

    const step = totalLength / numPoints;
    const resampled = [];
    let ptr = 0;

    for (let i = 0; i < numPoints; i++) {
        let targetLen = i * step;
        while (ptr < points.length && lengths[ptr + 1] <= targetLen && ptr < lengths.length - 2) {
            ptr++;
        }
        let p1 = points[ptr];
        let p2 = points[(ptr + 1) % points.length];
        let segLen = lengths[ptr + 1] - lengths[ptr];
        let t = segLen === 0 ? 0 : (targetLen - lengths[ptr]) / segLen;
        resampled.push({
            x: p1.x + t * (p2.x - p1.x),
            y: p1.y + t * (p2.y - p1.y)
        });
    }
    return resampled;
}

function extractFourierDescriptors(contourMat, numCoeffs) {
    const resampled = resampleContour(contourMat, 64);
    const numPoints = resampled.length;

    let cx = 0, cy = 0;
    for (let p of resampled) { cx += p.x; cy += p.y; }
    cx /= numPoints; cy /= numPoints;
    for (let p of resampled) { p.x -= cx; p.y -= cy; }

    const descriptors = [];
    
    for (let k = 1; k <= numCoeffs + 1; k++) {
        let sumRe = 0;
        let sumIm = 0;
        for (let n = 0; n < numPoints; n++) {
            const angle = -2 * Math.PI * k * n / numPoints;
            sumRe += resampled[n].x * Math.cos(angle) - resampled[n].y * Math.sin(angle);
            sumIm += resampled[n].x * Math.sin(angle) + resampled[n].y * Math.cos(angle);
        }
        descriptors.push(Math.sqrt(sumRe * sumRe + sumIm * sumIm)); 
    }

    const f1 = descriptors[0];
    const normalized = [];
    for (let i = 1; i <= numCoeffs; i++) {
        normalized.push(f1 > 1e-6 ? descriptors[i] / f1 : 0);
    }
    return normalized;
}

// --- 26 Parameter Feature Extraction ---
function calculateFeaturesFromMask(mask) {
    let moments = null, hu = null;
    let contours = new cv.MatVector(), hierarchy = new cv.Mat();
    let features = [];

    try {
        moments = cv.moments(mask, true);
        hu = new cv.Mat();
        cv.HuMoments(moments, hu);

        for (let i = 0; i < 7; i++) {
            features.push(signedLog(hu.data64F[i]));
        }

        cv.findContours(mask, contours, hierarchy, cv.RETR_EXTERNAL, cv.CHAIN_APPROX_SIMPLE);

        if (contours.size() === 0) {
            return features.concat(new Array(NUM_FEATURES - 7).fill(0));
        }

        let bestContour = contours.get(0);
        let bestArea = cv.contourArea(bestContour);
        for (let i = 1; i < contours.size(); i++) {
            const contour = contours.get(i);
            const area = cv.contourArea(contour);
            if (area > bestArea) {
                bestArea = area;
                bestContour = contour;
            }
        }

        const perimeter = cv.arcLength(bestContour, true);
        const hull = new cv.Mat();
        cv.convexHull(bestContour, hull, false, true);
        const hullArea = cv.contourArea(hull);
        const hullPerimeter = cv.arcLength(hull, true);

        const rect = cv.minAreaRect(bestContour);
        const maxDim = Math.max(rect.size.width, rect.size.height);
        const minDim = Math.min(rect.size.width, rect.size.height);

        const aspect = maxDim / (minDim + 1e-5);
        const circularity = (perimeter > 0) ? (4 * Math.PI * bestArea) / (perimeter * perimeter) : 0;
        const solidity = (hullArea > 0) ? bestArea / hullArea : 0;
        const convexity = (perimeter > 0) ? hullPerimeter / perimeter : 0;

        features.push(aspect, circularity, solidity, convexity);

        const fd = extractFourierDescriptors(bestContour, 15);
        features = features.concat(fd);

        hull.delete();
        return features;

    } finally {
        if (hu) hu.delete();
        contours.delete();
        hierarchy.delete();
    }
}

function initializeTrainingStatistics() {
    FEATURE_MEAN = new Array(NUM_FEATURES).fill(0);
    FEATURE_STD = new Array(NUM_FEATURES).fill(1);

    if (typeof TEMPLATES === 'undefined' || TEMPLATES.length === 0) return;

    for (let i = 0; i < NUM_FEATURES; i++) {
        let sum = 0;
        for (const template of TEMPLATES) {
            sum += Number(template.features?.[i] || 0); 
        }
        FEATURE_MEAN[i] = sum / TEMPLATES.length;
    }

    for (let i = 0; i < NUM_FEATURES; i++) {
        let sumSq = 0;
        for (const template of TEMPLATES) {
            const val = Number(template.features?.[i] || 0);
            const difference = val - FEATURE_MEAN[i];
            sumSq += difference * difference;
        }
        const std = Math.sqrt(sumSq / TEMPLATES.length);
        FEATURE_STD[i] = std > 1e-12 ? std : 1;
    }
}

function standardizeFeatures(featuresArr) {
    const result = new Array(NUM_FEATURES);
    for (let i = 0; i < NUM_FEATURES; i++) {
        result[i] = (Number(featuresArr[i] || 0) - FEATURE_MEAN[i]) / FEATURE_STD[i];
    }
    return result;
}

function featureDistance(a, b) {
    let sumSq = 0;
    for (const index of FEATURE_INDICES) {
        const difference = a[index] - b[index];
        sumSq += difference * difference;
    }
    return Math.sqrt(sumSq);
}

function bestFeatureDistance(queryRaw, templateRaw) {
    const query = standardizeFeatures(queryRaw);
    const template = standardizeFeatures(templateRaw);
    let normalDistance = featureDistance(query, template);

    if (!MIRROR_INVARIANT) return normalDistance;

    const reflectedRaw = queryRaw.slice();
    reflectedRaw[6] = -reflectedRaw[6]; 
    
    const reflected = standardizeFeatures(reflectedRaw);
    return Math.min(normalDistance, featureDistance(reflected, template));
}

function predictSymbol(featureArray, k = K) {
    if (typeof TEMPLATES === 'undefined' || !TEMPLATES.length) {
        return { name: "Unknown_Symbol", distance: Infinity, neighbours: [] };
    }

    const distances = [];
    for (const template of TEMPLATES) {
        const tFeatures = template.features || template.hu; 
        distances.push({
            name: template.name,
            dist: bestFeatureDistance(featureArray, tFeatures)
        });
    }

    distances.sort((a, b) => a.dist - b.dist);
    const nearest = distances.slice(0, Math.min(k, distances.length));

    if (nearest.length === 0 || nearest[0].dist > MAX_RECOGNITION_DISTANCE) {
        return {
            name: "Unknown_Symbol",
            distance: nearest.length ? nearest[0].dist : Infinity,
            neighbours: nearest
        };
    }

    const scores = {};
    for (const match of nearest) {
        const weight = 1 / (match.dist + 1e-6);
        scores[match.name] = (scores[match.name] || 0) + weight;
    }

    let bestName = "Unknown_Symbol", bestScore = -Infinity;
    for (const [name, score] of Object.entries(scores)) {
        if (score > bestScore) {
            bestScore = score;
            bestName = name;
        }
    }

    return { name: bestName, distance: nearest[0].dist, neighbours: nearest };
}

function preprocessImage(gray) {
    const blurred = new cv.Mat(), thresholded = new cv.Mat(), kernelMat = cv.Mat.ones(MORPH_KERNEL_SIZE, MORPH_KERNEL_SIZE, cv.CV_8U);
    try {
        cv.GaussianBlur(gray, blurred, new cv.Size(3, 3), 0, 0, cv.BORDER_DEFAULT);
        cv.adaptiveThreshold(blurred, thresholded, 255, cv.ADAPTIVE_THRESH_GAUSSIAN_C, cv.THRESH_BINARY_INV, ADAPTIVE_BLOCK_SIZE, ADAPTIVE_C);
        cv.morphologyEx(thresholded, thresholded, cv.MORPH_CLOSE, kernelMat);
        cv.morphologyEx(thresholded, thresholded, cv.MORPH_CLOSE, kernelMat);
        return thresholded.clone();
    } finally {
        blurred.delete(); thresholded.delete(); kernelMat.delete();
    }
}

function extractComponents(binary) {
    const labels = new cv.Mat(), stats = new cv.Mat(), centroids = new cv.Mat();
    const components = [];
    try {
        const numberOfLabels = cv.connectedComponentsWithStats(binary, labels, stats, centroids, 8, cv.CV_32S);
        for (let label = 1; label < numberOfLabels; label++) {
            const area = stats.data32S[label * 5 + 4];
            if (area < MIN_COMPONENT_AREA) continue;

            components.push({
                label,
                x: stats.data32S[label * 5 + 0],
                y: stats.data32S[label * 5 + 1],
                width: stats.data32S[label * 5 + 2],
                height: stats.data32S[label * 5 + 3],
                area,
                centerX: centroids.data64F[label * 2],
                centerY: centroids.data64F[label * 2 + 1]
            });
        }
        return { labels, components };
    } catch (error) {
        labels.delete();
        throw error;
    }
}



function createComponentMask(labels, component) {
    const mask = cv.Mat.zeros(labels.rows, labels.cols, cv.CV_8UC1);
    for (let y = component.y; y < component.y + component.height; y++) {
        for (let x = component.x; x < component.x + component.width; x++) {
            if (labels.intAt(y, x) === component.label) {
                mask.ucharPtr(y, x)[0] = 255;
            }
        }
    }
    return mask;
}

function analyzeShape(mask) {
    const contours = new cv.MatVector(), hierarchy = new cv.Mat();
    try {
        cv.findContours(mask, contours, hierarchy, cv.RETR_EXTERNAL, cv.CHAIN_APPROX_SIMPLE);
        if (contours.size() === 0) return { isCircle: false, circularity: 0, aspect: Infinity, width: 0, height: 0, solidity: 0, angle: 0 };

        let bestContour = contours.get(0), bestArea = cv.contourArea(bestContour);
        for (let i = 1; i < contours.size(); i++) {
            const contour = contours.get(i);
            const area = cv.contourArea(contour);
            if (area > bestArea) { bestArea = area; bestContour = contour; }
        }

        const rect = cv.minAreaRect(bestContour);
        const width = rect.size.width, height = rect.size.height;
        const aspect = Math.max(width, height) / (Math.min(width, height) + 1e-5);
        const angle = rect.angle; // Added rotation angle
        
        const hull = new cv.Mat();
        try {
            cv.convexHull(bestContour, hull, false, true);
            const hullArea = cv.contourArea(hull);
            const perimeter = cv.arcLength(bestContour, true);
            
            // True circularity calculated from the contour directly
            let circularity = (perimeter > 1e-8) ? (4 * Math.PI * bestArea) / (perimeter * perimeter) : 0;
            
            // Solidity measures concavities (star shapes have low solidity, circles have ~1.0)
            let solidity = (hullArea > 1e-8) ? (bestArea / hullArea) : 0;
            
            return {
                isCircle: circularity > CIRCLE_CIRCULARITY_THRESHOLD && 
                          solidity > CIRCLE_SOLIDITY_THRESHOLD && 
                          aspect < CIRCLE_ASPECT_THRESHOLD,
                circularity, aspect, solidity, width, height, angle
            };
        } finally {
            hull.delete();
        }
    } finally {
        contours.delete(); hierarchy.delete();
    }
}

function pointInsideRect(x, y, rect) {
    return (x >= rect.x && x <= rect.x + rect.width && y >= rect.y && y <= rect.y + rect.height);
}

// --- TREE BUILDING & JSON PARSING ---
function buildSpatialTree(nodes) {
    const roots = [];
    for (const node of nodes) {
        let bestParent = null, bestArea = Infinity;
        for (const candidate of nodes) {
            if (candidate === node || !pointInsideRect(node.position.x, node.position.y, candidate.bounds)) continue;
            const area = candidate.bounds.width * candidate.bounds.height;
            const nodeArea = node.bounds.width * node.bounds.height;
            
            // Enforce that parent bounds are strictly larger to encapsulate
            if (area <= nodeArea) continue;
            if (area < bestArea) { bestArea = area; bestParent = candidate; }
        }
        bestParent ? bestParent.content.push(node) : roots.push(node);
    }
    return roots;
}

function distanceSquared(a, b) {
    const dx = a.x - b.x;
    const dy = a.y - b.y;

    return dx * dx + dy * dy;
}

function postProcessSubJson(list) {
    for (let i = 0; i < list.length; i++) {
        const item = list[i];

        if (item["content"] != null) {
            var ll = structuredClone(item.content);
            delete item["content"];

            list.push(...postProcessSubJson(ll));
        }

        if (item.what === "fluide") {
            const positioned = list.filter(obj => obj?.x != null && obj?.y != null);
            const sorted = positioned.toSorted((a, b) => distanceSquared(a, item) - distanceSquared(b, item));
            
            if (sorted[1]?.what === "goutte" && sorted[2]?.what === "goutte") {
                item.what = "eau";
                sorted.push(item);
                
                return postProcessSubJson(sorted.slice(3));
            } else if(sorted.length >= 7) {
                var nbLines = 0;
                var nbDots = 0;
                for(var j = 1; j <= 6; j++) {
                    if(sorted[j].what == "ligne") nbLines++;
                    else if(sorted[j].what == "point") nbDots++;
                }
                if(nbLines >= 3) {
                    item.what = "vent";
                    sorted.push(item);
                    return postProcessSubJson(sorted.slice(7));
                }
                if(nbDots >= 3) {
                    item.what = "air";
                    sorted.push(item);
                    return postProcessSubJson(sorted.slice(7));
                }
            }
        } else if(item.what === "parenthese") {
            const positioned = list.filter(obj => obj?.x != null && obj?.y != null);
            const sorted = positioned.toSorted((a, b) => distanceSquared(a, item) - distanceSquared(b, item));
            
            if (sorted[1]?.what === "colonne" || sorted[1]?.what === "broiement") {
                sorted[1].what = "dispersion";
                return postProcessSubJson(sorted.slice(1));
            } else if(sorted[1]?.what === "ligne" && sorted[2]?.what === "ligne") {
                sorted[2].what = "dispersion";
                sorted.push(sorted[2]);
                return postProcessSubJson(sorted.slice(3));
            }
        } else if(item.what === "presque_terre") {
            const positioned = list.filter(obj => obj?.x != null && obj?.y != null);
            const sorted = positioned.toSorted((a, b) => distanceSquared(a, item) - distanceSquared(b, item));
            if(sorted[1]?.what === "point" && sorted[2]?.what === "point") {
                sorted[2].what = "dispersion";
                item.what = "terre";
                sorted.push(item);
                return postProcessSubJson(sorted.slice(3));
            }
        } else if(item.what === "presque_repetition") {
            const positioned = list.filter(obj => obj?.x != null && obj?.y != null);
            const sorted = positioned.toSorted((a, b) => distanceSquared(a, item) - distanceSquared(b, item));
            if(sorted[1]?.what === "point") {
                item.what = "repetition";
                sorted.push(item);
                return postProcessSubJson(sorted.slice(2));
            }
        }
    }

    var nbL = 0;
    for (let i = 0; i < list.length; i++) {
        const item = list[i];
        if(item.what === "L") {
            nbL++;
            continue;
        }
        if(item.what === "ligne") {
            const positioned = list.filter(obj => obj?.x != null);
            const sorted = positioned.toSorted((a, b) => distanceSquared(a, item) - distanceSquared(b, item));
            var fourdots = true;
            if(list.length >= 5) {
                for(var j = 1; j <= 4; j++) {
                    fourdots = fourdots && (sorted[j]?.what === "point" || sorted[j]?.what === "circle");
                }
            } else fourdots = false;
            if(fourdots) {
                item.what = "refroidissement";
                sorted.push(item);
                return postProcessSubJson(sorted.slice(5));
            } else if(sorted.length >= 4 && sorted[1]?.what === "ligne" && sorted[2]?.what === "ligne" && sorted[3]?.what === "ligne") {
                item.what = "cible";
                sorted.push(item);
                return postProcessSubJson(sorted.slice(4));
            }
        } else if(item.what === "goutte") {
            for(var j = i + 1; j < list.length; j++) {
                if(list[j].what == "goutte") {
                    var middle = { x: 0.5 * (item.x + list[j].x), y: 0.5 * (item.y + list[j].y) };
                    const positioned = list.filter(obj => obj?.x != null && obj?.y != null);
                    const sorted = positioned.toSorted((a, b) => distanceSquared(a, middle) - distanceSquared(b, middle));
                    sorted[0].what = "eau";
                    sorted.push(sorted[0]);
                    return postProcessSubJson(sorted.slice(3));
                }
            }
            for(var j = i + 1; j < list.length; j++) {
                if(list[j].what == "diamant" && Math.sqrt(distanceSquared(list[i], list[j])) < 275) {
                    var middle = { x: 0.5 * (item.x + list[j].x), y: 0.5 * (item.y + list[j].y) };
                    const positioned = list.filter(obj => obj?.x != null && obj?.y != null);
                    const sorted = positioned.toSorted((a, b) => distanceSquared(a, middle) - distanceSquared(b, middle));
                    sorted[0].what = "eau";
                    sorted.push(sorted[0]);
                    return postProcessSubJson(sorted.slice(3));
                }
            }
        }
    }

    for (let i = 0; i < list.length; i++) {
        if(list[i].what === "circle") {
            if(list[i]["content"] == null) {
                list[i].content = []
            } else {
                list[i].content = postProcessSubJson(list[i].content);
            }
        }
    }

    var alreadyDone = [];

    for (var i = 0; i < list.length; i++) {
        if (alreadyDone.includes(list[i].what)) {
            continue;
        }
    
        for (var j = 0; j < mirrored.length; j++) {
            if (list[i].what === mirrored[j][0]) {
    
                var totalCos = 0;
                var totalSin = 0;
                var nbSeen = 0;
    
                for (var k = 0; k < list.length; k++) {
                    if (list[k].what === list[i].what) {
    
                        var radialAngle =
                            Math.atan2(list[k].y, list[k].x) * 180 / Math.PI;
    
                        var rot = list[k].angle + radialAngle - 90;
                        rot = ((rot + 180) % 360) - 180;
    
                        var radians = rot * Math.PI / 180;
                        totalCos += Math.cos(radians);
                        totalSin += Math.sin(radians);
    
                        nbSeen++;
                    }
                }
    
                if (nbSeen > 0) {
                    var avgRot =
                        Math.atan2(totalSin, totalCos) * 180 / Math.PI;
    
                    if (Math.abs(avgRot) >= 90) {
                        for (var k = 0; k < list.length; k++) {
                            if (list[k].what === mirrored[j][0]) {
                                list[k].what = mirrored[j][1];
                            }
                        }
                    }
                }
    
                alreadyDone.push(list[i].what);
                break;
            }
        }
    }

    if(nbL === 12) {
        var lpp = [];
        var acc = 0;
        var psx = 0;
        var psy = 0;

        for(var i of list) {
            if(i.what !== "L") {
                lpp.push(i);
            } else {
                acc += i.accuracy;
                psx += i.x;
                psy += i.y;
            }
        }
        lpp.push({ what: "agrandissement", accuracy: acc / 12, "angle" : 0, x:psx/12,y: psy/12, scale:1 })
        return lpp;
    }

    return list;
}

function postProcessJson(src) {
    let ans = null;

    for (const item of src) {
        if (item.what === "circle") {
            ans = structuredClone(item);
            break;
        }
    }

    if (ans == null) {
        for (const item of src) {
            if (item.content != null) {
                ans = structuredClone(item);
                ans.what = "circle";
                break;
            }
        }
    }

    if (ans?.content != null) {
        ans.content = postProcessSubJson(ans.content);
    }

    return ans;
}

// Leave properties as unscaled pixels temporarily so `distanceSquared` math stays accurate.
function formatTreeToJson(nodes) {
    return nodes.map(node => {
        const obj = {
            what: node.type === "circle" ? "circle" : node.name,
            rawWidth: node.scale.width,     // Temporary container for size
            rawHeight: node.scale.height,   // Temporary container for size
            x: node.position.x,             // Will normalize later 
            y: node.position.y,             // Will normalize later
            angle: parseFloat(node.rotation.toFixed(2)), 
            accuracy: parseFloat(node.accuracy.toFixed(2)) 
        };
        if (node.content && node.content.length > 0) obj.content = formatTreeToJson(node.content);
        return obj;
    });
}

// New function executed after tree transformations to safely map properties relative to the Image Dimensions.
function normalizeFinalJson(node, imgWidth, imgHeight) {
    if (!node) return node;

    if (node.x !== undefined) {
        node.x = parseFloat(((node.x / imgWidth) * 2 - 1).toFixed(4));
    }
    if (node.y !== undefined) {
        node.y = parseFloat(((node.y / imgHeight) * 2 - 1).toFixed(4));
    }
    if (node.rawWidth !== undefined && node.rawHeight !== undefined) {
        // Compute scale between 0 and 1 using the relative width and height average
        node.scale = parseFloat((2 * (node.rawWidth / imgWidth + node.rawHeight / imgHeight)).toFixed(4));
        delete node.rawWidth;
        delete node.rawHeight;
    }

    if (node.content && Array.isArray(node.content)) {
        for (let i = 0; i < node.content.length; i++) {
            normalizeFinalJson(node.content[i], imgWidth, imgHeight);
        }
    }
    return node;
}

function formatDiagnostics(componentIndex, features, prediction, shape) {
    let text = `Component ${componentIndex}\n`;
    text += `------------------------------\n`;
    
    text += `Hu Moments (Scale/Rot/Pos Invariant):\n`;
    for (let i = 0; i < 7; i++) text += `  h${i + 1}: ${features[i].toFixed(6)}\n`;
    
    text += `\nGeometric Ratios:\n`;
    text += `  Aspect Ratio: ${features[7].toFixed(4)}\n`;
    text += `  Circularity:  ${features[8].toFixed(4)}\n`;
    text += `  Solidity:     ${features[9].toFixed(4)}\n`;
    text += `  Convexity:    ${features[10].toFixed(4)}\n`;

    text += `\nFourier Descriptors (Magnitudes F1-F15):\n  `;
    text += features.slice(11).map(f => f.toFixed(4)).join(', ') + '\n';
    
    text += `\nPrediction: ${prediction.name}\n`;
    text += `Distance:   ${prediction.distance.toFixed(4)}\n`;
    
    if (prediction.neighbours.length > 0) {
        text += `\nNearest neighbours:\n`;
        for (const n of prediction.neighbours) {
            text += `  ${n.name.padEnd(20)} ${n.dist.toFixed(4)}\n`;
        }
    }
    return text;
}

document.getElementById("fileInput").addEventListener("change", event => {
    const file = event.target.files[0];
    if (!file) return;

    const rawImage = new Image();
    rawImage.onload = () => {
        const MAX_WIDTH = 1280;
        const MAX_HEIGHT = 1280;

        let width = rawImage.width;
        let height = rawImage.height;

        if (width > height) {
            if (width > MAX_WIDTH) {
                height = Math.round((height * MAX_WIDTH) / width);
                width = MAX_WIDTH;
            }
        } else {
            if (height > MAX_HEIGHT) {
                width = Math.round((width * MAX_HEIGHT) / height);
                height = MAX_HEIGHT;
            }
        }

        const canvas = document.createElement("canvas");
        canvas.width = width;
        canvas.height = height;

        const ctx = canvas.getContext("2d");
        ctx.drawImage(rawImage, 0, 0, width, height);

        URL.revokeObjectURL(rawImage.src);

        const resizedImage = new Image();
        resizedImage.onload = () => {
            processImage(resizedImage);
        };
        resizedImage.src = canvas.toDataURL("image/jpeg", 0.85);
    };

    rawImage.onerror = () => {
        alert("Could not load image.");
    };

    rawImage.src = URL.createObjectURL(file);
});

function processImage(image) {
    let src = null, gray = null, binary = null, componentData = null;
    const nodes = [], diagnosticBlocks = [];

    try {
        src = cv.imread(image);
        gray = new cv.Mat();
        cv.cvtColor(src, gray, cv.COLOR_RGBA2GRAY);
        binary = preprocessImage(gray);
        componentData = extractComponents(binary);

        const { labels, components } = componentData;

        for (let componentIndex = 0; componentIndex < components.length; componentIndex++) {
            const component = components[componentIndex];
            let mask = null;

            try {
                mask = createComponentMask(labels, component);
                const shape = analyzeShape(mask);
                let type, name, prediction = null, features = null, accuracy = 0;

                if (shape.isCircle) {
                    type = "circle";
                    name = "circle";
                    // circle accuracy mapped from its circularity score (max 100%)
                    accuracy = Math.min(100, Math.max(0, shape.circularity * 100));
                } else {
                    type = "Symbol";
                    features = calculateFeaturesFromMask(mask);
                    prediction = predictSymbol(features, K);
                    name = prediction.name;
                    diagnosticBlocks.push(formatDiagnostics(componentIndex, features, prediction, shape));
                    
                    // Symbol accuracy inversely mapped using prediction distance against MAX distance limit
                    if (name === "Unknown_Symbol") {
                        accuracy = 0;
                    } else {
                        accuracy = Math.max(0, Math.min(100, 100 * (1 - prediction.distance / MAX_RECOGNITION_DISTANCE)));
                    }
                }

                // We record the node with the appended rotational angle and accuracy
                nodes.push({
                    id: componentIndex, type, name,
                    position: { x: component.centerX, y: component.centerY },
                    scale: { width: component.width, height: component.height },
                    bounds: { x: component.x, y: component.y, width: component.width, height: component.height },
                    rotation: shape.angle || 0,
                    accuracy: accuracy,
                    content: []
                });

                const color = type === "circle" ? new cv.Scalar(0, 255, 0, 255) : new cv.Scalar(255, 0, 0, 255);
                cv.rectangle(src, new cv.Point(component.x, component.y), new cv.Point(component.x + component.width, component.y + component.height), color, 2);
                cv.putText(src, `${name} (${accuracy.toFixed(0)}%)`, new cv.Point(component.x, Math.max(20, component.y - 5)), cv.FONT_HERSHEY_SIMPLEX, 0.45, color, 2);
            } finally {
                if (mask) mask.delete();
            }
        }

        labels.delete();

        // Build tree with raw coordinates, process the symbols/water drops mathematically, then strictly normalize.
        const rootNodes = buildSpatialTree(nodes);
        var finalJson = postProcessJson(formatTreeToJson(rootNodes));
        
        if (finalJson) {
            normalizeFinalJson(finalJson, src.cols, src.rows);
        }

        firstSpell(finalJson);

    } catch (error) {
        console.error(error);
    } finally {
        if (componentData) {
            try {
                if (componentData.labels && !componentData.labels.isDeleted) componentData.labels.delete();
            } catch (_) { }
        }
        if (binary) binary.delete();
        if (gray) gray.delete();
        if (src) src.delete();
    }
}