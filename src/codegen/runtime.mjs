// Runtime for code emitted by Kip's JavaScript backend.
const tailCall = Symbol("tail call");
const closure = Symbol("function");
const data = Symbol("constructor");
const activeDefinition = Symbol("active definition");
const character = Symbol("character");
const set = Symbol("set");
const dictionary = Symbol("dictionary");

const NOMINATIVE = 0;
const DATIVE = 2;
const GENITIVE = 5;
const INSTRUMENTAL = 6;
const noCases = [];
const consCases = [GENITIVE, DATIVE];
const finalConsCases = [GENITIVE, NOMINATIVE];
const pairCases = [INSTRUMENTAL, NOMINATIVE];

const construct = (name, type, fields = [], cases = noCases) => ({ [data]: true, name, type, fields, cases });
const boolean = value => construct(value ? "doğru" : "yanlış", "doğruluk");
const optional = value => value === undefined
    ? construct("yokluk", "olasılık")
    : construct("varlığı", "olasılık", [value]);
const unit = () => construct("bitimlik", "bitim");
const char = value => ({ [character]: value });
const list = items => items.reduceRight(
    (tail, item, index) => construct("eki", "liste", [item, tail],
        index === items.length - 1 ? finalConsCases : consCases),
    construct("boş", "liste"),
);

function valueKey(value) {
    if (value?.[data]) {
        return JSON.stringify([value.name, value.fields.map(valueKey)]);
    }
    if (value?.[character] !== undefined) return `CharLit ${JSON.stringify(value[character])}`;
    if (typeof value === "bigint") return `IntLit ${value}`;
    if (typeof value === "number") return `FloatLit ${value}`;
    if (typeof value === "string") return `StrLit ${JSON.stringify(value)}`;
    if (value?.[set]) return JSON.stringify([...value[set].keys()].sort());
    if (value?.[dictionary]) return JSON.stringify([...value[dictionary].entries()].map(
        ([key, entry]) => [key, valueKey(entry[1])],
    ));
    return String(value);
}

function matchesType(type, value) {
    if (type === null) return true;
    if (type === "char") return value?.[character] !== undefined;
    if (type === "function") return value?.[closure] === true;
    if (typeof type === "string") return typeof value === type;
    const [name, args] = type;
    if (value?.[set]) return name === "küme";
    if (value?.[dictionary]) return name === "sözlük";
    if (!value?.[data] || value.type !== name) return false;
    if (value.name === "eki" && args?.length === 1) {
        return matchesType(args[0], value.fields[0]);
    }
    if (value.name === "ikilisi" && args?.length === 2) {
        return args.every((type, index) => matchesType(type, value.fields[index]));
    }
    return true;
}

// Match all primary cases in declaration order. An unmatched slot can use
// the first unused nominative argument, with the same penalty as Rust.
function orderByPrimary(cases, args, writtenCase, compatible) {
    const remaining = args.slice();
    const ordered = [];
    let score = 0;
    for (const [domain, expected] of cases.entries()) {
        let index = remaining.findIndex(arg => writtenCase(arg) === expected);
        if (index < 0) index = remaining.findIndex(arg => writtenCase(arg) === NOMINATIVE);
        if (index < 0 || compatible?.(domain, remaining[index]) === false) return undefined;
        const [argument] = remaining.splice(index, 1);
        score += Number(writtenCase(argument) !== expected);
        ordered.push(argument);
    }
    return { score, ordered };
}

function arrange(definition, args) {
    const { parameters } = definition;
    if (parameters.length === args.length) {
        let count = 0;
        while (count < args.length) {
            const parameter = parameters[count];
            const argument = args[count];
            if (parameter[1] !== argument[1][0] || !matchesType(parameter[2], argument[0])) break;
            count++;
        }
        if (count === args.length) {
            const ordered = [];
            for (let index = 0; index < count; index++) ordered.push(args[index][0]);
            return { score: 0, ordered };
        }

        // Without spare nominatives, a successful primary ordering would
        // choose the same arguments at score zero as the general pass.
        let nominatives = 0;
        for (let index = 0; index < args.length; index++) {
            if (args[index][1][0] === NOMINATIVE) nominatives++;
            if (nominatives > definition.nominatives) break;
        }
        if (nominatives > definition.nominatives) {
            const primary = orderByPrimary(
                definition.cases,
                args,
                ([, [written]]) => written,
                (domain, [value]) => matchesType(parameters[domain][2], value),
            );
            if (primary !== undefined) {
                return { score: primary.score, ordered: primary.ordered.map(([value]) => value) };
            }
        }
    }
    const ordered = [];
    let score = 0;
    let available = args;
    let remaining = args.length;
    for (let domain = 0; domain < parameters.length && remaining > 0; domain++) {
        const parameter = parameters[domain];
        const expected = parameter[1];
        const type = parameter[2];
        let selected = -1;
        let bestPenalty = Infinity;
        for (let index = 0; index < args.length; index++) {
            const argument = available[index];
            if (argument === undefined) continue;
            const value = argument[0];
            const forms = argument[1];
            const flexible = argument[2];
            const written = forms[0];
            let penalty;
            if (expected === written) penalty = 0;
            else if (forms.includes(expected)) penalty = 2;
            else if (forms.includes(NOMINATIVE) || expected === 8 && written === 1 || expected === 1 && written === 8) penalty = 3;
            else if (flexible && !(expected === INSTRUMENTAL && written === GENITIVE)) penalty = 4;
            else continue;
            if (!matchesType(type, value)) continue;
            if (penalty < bestPenalty) {
                selected = index;
                bestPenalty = penalty;
            }
            if (penalty === 0) break;
        }
        if (selected >= 0) {
            score += bestPenalty;
            ordered.push(args[selected][0]);
            if (--remaining === 0) return { score, ordered };
            // Preserve argument order for ties, and copy only when other arguments remain.
            if (available === args) available = args.slice();
            available[selected] = undefined;
        }
    }
    if (remaining !== 0) return undefined;
    return { score, ordered };
}

function equal(left, right) {
    if (left === right) return true;
    return left?.[character] !== undefined && left[character] === right?.[character];
}

function isLiteral(value) {
    const type = typeof value;
    return type === "bigint" || type === "number" || type === "string"
        || value?.[character] !== undefined;
}

// Constructor patterns use the declaration's field order. Prefer the written
// case, then a nominative field, and keep positional order if neither fits.
function orderFields(cases, fields) {
    if (cases.length !== fields.length
        || cases.every((expected, index) => fields[index][1] === expected)) return fields;
    return orderByPrimary(cases, fields, ([, written]) => written)?.ordered ?? fields;
}

function match(pattern, value, scope) {
    switch (pattern[0]) {
        case 0: return true;
        case 1:
            scope.set(pattern[1], value);
            return true;
        case 2: return equal(pattern[1], value);
        case 3: {
            const [, name, fields] = pattern;
            if (!value?.[data] || value.name !== name || fields.length !== value.fields.length) return false;
            if (fields.length === 0) return true;
            if (fields.length === 1) return match(fields[0][0], value.fields[0], scope);
            if (fields.length === 2) {
                const cases = value.cases;
                const first = fields[0][1];
                const second = fields[1][1];
                // Swap only when the primary rules select the second field
                // first and the remaining field fits. Otherwise keep order.
                const swap = cases.length === 2 && first !== cases[0]
                    && (second === cases[0] || (first !== NOMINATIVE && second === NOMINATIVE))
                    && (first === cases[1] || first === NOMINATIVE);
                return match(fields[swap ? 1 : 0][0], value.fields[0], scope)
                    && match(fields[swap ? 0 : 1][0], value.fields[1], scope);
            }
            return orderFields(value.cases, fields).every(([field], index) =>
                match(field, value.fields[index], scope));
        }
        case 4: {
            for (const part of pattern[1]) {
                if (!value?.[data] || value.name !== "eki" || !match(part, value.fields[0], scope)) return false;
                value = value.fields[1];
            }
            return value?.[data] === true && value.name === "boş";
        }
        default: throw new TypeError("Invalid Kip pattern");
    }
}

function formatFloat(value) {
    if (!Number.isFinite(value)) return String(value);
    if (Object.is(value, -0)) return "-0.0";
    if (value !== 0 && (Math.abs(value) < 0.1 || Math.abs(value) >= 1e7)) {
        const [coefficient, exponent] = value.toExponential().split("e");
        return `${coefficient.includes(".") ? coefficient : coefficient + ".0"}e${Number(exponent)}`;
    }
    return Number.isInteger(value) ? `${value}.0` : String(value);
}

function divFloor(left, right) {
    if (right === 0n) return 0n;
    const truncated = left / right;
    return (left < 0n) !== (right < 0n) && left % right !== 0n ? truncated - 1n : truncated;
}

// Turkish pairs `i`/`İ` and `ı`/`I`. `İ` may also come as `I` and U+0307.
const uppercase = text => text.replaceAll("i", "İ").toUpperCase();
const lowercase = text => text.replaceAll("I\u0307", "i").replaceAll("İ", "i").replaceAll("I", "ı").toLowerCase();

const trimNumber = value => value.replace(/^\p{White_Space}+|\p{White_Space}+$/gu, "");

function parseDecimal(value) {
    const input = trimNumber(value);
    if (!/^[+-]?(?:[0-9]+(?:\.[0-9]*)?|\.[0-9]+)(?:e[+-]?[0-9]+)?$/iu.test(input)
        && !/^[+-]?(?:nan|inf(?:inity)?)$/iu.test(input)) return undefined;
    return Number(input.replace(/inf(?:inity)?$/iu, "Infinity"));
}

export async function createRuntime(entry) {
    const node = typeof process !== "undefined" && Boolean(process.versions?.node);
    const fs = node ? process.getBuiltinModule?.("fs") ?? await import("node:fs") : null;
    const path = node ? process.getBuiltinModule?.("path") ?? await import("node:path") : null;
    const definitions = new Map();
    const globals = new Map();
    const options = { file: null, globals, list, char };
    let stdin;
    let inputChunk = new Uint8Array();
    let inputOffset = 0;
    const inputDecoder = new TextDecoder("utf-8", { fatal: true, ignoreBOM: true });
    let seed = node && process.env.KIP_RANDOM_SEED !== undefined
        ? Number(process.env.KIP_RANDOM_SEED) >>> 0
        : typeof globalThis.__kip_random_seed === "number" ? globalThis.__kip_random_seed >>> 0 : undefined;

    async function readLine() {
        if (!node) {
            if (typeof globalThis.__kip_read_line === "function") return await globalThis.__kip_read_line();
            return globalThis.prompt?.("Input:") ?? "";
        }
        stdin ??= process.stdin[Symbol.asyncIterator]();
        const parts = [];
        for (;;) {
            if (inputOffset === inputChunk.length) {
                const { done, value } = await stdin.next();
                if (done) break;
                inputChunk = value;
                inputOffset = 0;
            }
            const newline = inputChunk.indexOf(0x0a, inputOffset);
            const last = newline < 0 ? inputChunk.length : newline;
            parts.push(inputChunk.subarray(inputOffset, last));
            inputOffset = newline < 0 ? last : last + 1;
            if (newline >= 0) break;
        }
        // Decode a complete line so split UTF-8 sequences survive chunk boundaries.
        return inputDecoder.decode(parts.length === 1 ? parts[0] : Buffer.concat(parts));
    }

    function readFile(name) {
        if (!node) return undefined;
        if (path.isAbsolute(name)) {
            try { return fs.readFileSync(name, "utf8"); } catch { return undefined; }
        }
        let directory = options.file ? path.dirname(options.file) : process.cwd();
        for (;;) {
            try {
                return fs.readFileSync(path.resolve(directory, name), "utf8");
            } catch {
                const parent = path.dirname(directory);
                if (parent === directory) return undefined;
                directory = parent;
            }
        }
    }

    function writeFile(name, content) {
        if (!node) return false;
        const directory = options.file ? path.dirname(options.file) : process.cwd();
        try {
            fs.writeFileSync(path.resolve(directory, name), content, "utf8");
            return true;
        } catch {
            return false;
        }
    }

    function write(value) {
        const printed = typeof value === "number" ? formatFloat(value)
            : value?.[character] ?? String(value);
        if (!node && typeof globalThis.__kip_write === "function") {
            globalThis.__kip_write(printed);
        } else {
            console.log(printed);
        }
    }

    function primitive(name, args) {
        const [a, b, c] = args;
        switch (name) {
            case "yaz":
                if (args.length === 2) return boolean(writeFile(a, b));
                write(a);
                return unit();
            case "oku": return args.length === 0 ? readLine() : optional(readFile(a));
            case "argüman-oku": return list(node ? [entry, ...process.argv.slice(2)] : []);
            case "çevreden-oku": return optional(node ? process.env[a] : undefined);
            case "dur": return unit();
            case "sayı-çek": {
                if (seed === undefined) seed = Math.floor(Math.random() * 4294967296);
                seed = (Math.imul(seed, 1664525) + 1013904223) >>> 0;
                const [low, high] = a <= b ? [a, b] : [b, a];
                return low + BigInt(seed) % (high - low + 1n);
            }
            case "toplam": return a + b;
            case "fark": return a - b;
            case "çarpım": return a * b;
            case "bölüm": return typeof a === "bigint" ? divFloor(a, b) : b === 0 ? 0 : a / b;
            case "kalan": return typeof a === "bigint"
                ? b === 0n ? 0n : a - divFloor(a, b) * b
                : b === 0 ? 0 : a - Math.floor(a / b) * b;
            case "eşitlik":
                if (!isLiteral(a) || !isLiteral(b)) {
                    throw new TypeError("Invalid operands for Kip primitive: eşitlik");
                }
                return boolean(equal(a, b));
            case "küçüklük": return boolean(a < b);
            case "büyüklük": return boolean(a > b);
            case "küçük-eşitlik": return boolean(a <= b);
            case "büyük-eşitlik": return boolean(a >= b);
            case "karekök": return Math.sqrt(a);
            case "taban": return Number.isFinite(a) ? BigInt(Math.floor(a)) : 0n;
            case "tavan": return Number.isFinite(a) ? BigInt(Math.ceil(a)) : 0n;
            case "uzunluk": return BigInt([...a].length);
            case "ters": return [...a].reverse().join("");
            case "son": return optional(a ? char([...a].at(-1)) : undefined);
            case "boşluk": return boolean(a.length === 0);
            case "öğe": {
                const letter = b >= 0n ? [...a][Number(b)] : undefined;
                return optional(letter === undefined ? undefined : char(letter));
            }
            case "alış": return [...a].slice(0, Number(b < 0n ? 0n : b)).join("");
            case "bırakış": return [...a].slice(Number(b < 0n ? 0n : b)).join("");
            case "satırlar": {
                if (a === "") return list([]);
                const lines = a.split("\n");
                if (lines.at(-1) === "") lines.pop();
                return list(lines);
            }
            case "kelimeler": return list(a.trim() ? a.trim().split(/\s+/u) : []);
            case "büyük-hal": return uppercase(a);
            case "küçük-hal": return lowercase(a);
            case "tam-sayı-hal": {
                if (a?.[character] !== undefined) return BigInt(a[character].codePointAt(0));
                const input = trimNumber(a);
                return optional(/^[+-]?[0-9][0-9_]*$/u.test(input)
                    ? BigInt(input.includes("_") ? input.replaceAll("_", "") : input)
                    : undefined);
            }
            case "ondalık-sayı-hal": {
                if (typeof a === "bigint") return Number(a);
                return optional(parseDecimal(a));
            }
            case "karakter-hal":
                return optional(a >= 0n && a <= 0x10ffffn && !(a >= 0xd800n && a <= 0xdfffn)
                    ? char(String.fromCodePoint(Number(a))) : undefined);
            case "dizge-hal": return typeof a === "number" ? formatFloat(a) : a?.[character] ?? String(a);
            case "büyük": return char([...uppercase(a[character])][0]);
            case "küçük": return char([...lowercase(a[character])][0]);
            case "harflik": return boolean(/^\p{L}$/u.test(a[character]));
            case "rakamlık": return boolean(/^\d$/u.test(a[character]));
            case "harf-rakamlık": return boolean(/^[\p{L}\p{N}]$/u.test(a[character]));
            case "büyük-harflik": return boolean(/^\p{Uppercase}$/u.test(a[character]));
            case "küçük-harflik": return boolean(/^\p{Lowercase}$/u.test(a[character]));
            case "boşlukluk": return boolean(/^\s$/u.test(a[character]));
            case "boş-küme": return { [set]: new Map() };
            case "boş-sözlük": return { [dictionary]: new Map() };
            case "boyut": return BigInt((a[set] ?? a[dictionary]).size);
            case "ek":
                return a[set] ? { [set]: new Map(a[set]).set(valueKey(b), b) }
                    : { [dictionary]: new Map(a[dictionary]).set(valueKey(b), [b, c]) };
            case "çıkarılmış": {
                const field = a[set] ? set : dictionary;
                const copy = new Map(a[field]);
                copy.delete(valueKey(b));
                return { [field]: copy };
            }
            case "üyelik": return boolean(a[set].has(valueKey(b)));
            case "karşılık": return optional(a[dictionary].get(valueKey(b))?.[1]);
            case "birleşim": {
                if (typeof a === "string") return a + b;
                if (a[set]) return { [set]: new Map([...a[set], ...b[set]]) };
                const left = [...a[dictionary]].filter(([key]) => !b[dictionary].has(key));
                return { [dictionary]: new Map([...left, ...b[dictionary]]) };
            }
            case "liste-hal":
                return a[set] ? list([...a[set]].sort(([a], [b]) => a < b ? -1 : a > b ? 1 : 0).map(([, v]) => v))
                    : list([...a[dictionary].values()].map(fields => construct("ikilisi", "çift", fields, pairCases)));
            default: throw new TypeError(`Unknown Kip primitive: ${name}`);
        }
    }

    function register(name, definition) {
        if (!definitions.has(name)) definitions.set(name, []);
        const overloads = definitions.get(name);
        const firstUser = definition.primitive ? 0 : overloads.findIndex(item => !item.primitive);
        const cases = definition.parameters.map(([, expected]) => expected);
        const nominatives = cases.filter(case_ => case_ === NOMINATIVE).length;
        overloads.splice(firstUser < 0 ? overloads.length : firstUser, 0, { name, ...definition, cases, nominatives });
    }

    function resolve(scope, names) {
        for (const name of names) {
            if (scope.has(name)) return scope.get(name);
        }
        const overloads = [];
        for (const name of names) {
            if (globals.has(name)) {
                if (overloads.length === 0) return globals.get(name);
                break;
            }
            const candidates = definitions.get(name);
            if (candidates !== undefined) overloads.push(...candidates);
        }
        if (overloads.length === 0) throw new ReferenceError(`Unknown Kip name: ${names[0]}`);
        const preferred = overloads.indexOf(scope.get(activeDefinition));
        if (preferred > 0) overloads.unshift(...overloads.splice(preferred, 1));
        return { [closure]: true, overloads, applied: [] };
    }

    function call(value, args) {
        if (!value?.[closure]) throw new TypeError("Expected a Kip function");
        const applied = value.applied.length === 0 ? args : [...value.applied, ...args];
        let best;
        const partial = [];
        for (const definition of value.overloads) {
            if (definition.parameters.length < applied.length) continue;
            let ordered = arrange(definition, applied);
            if (ordered === undefined && definition.type !== undefined
                && definition.parameters.length === applied.length
                && definition.parameters.every(([, , type], index) => matchesType(type, applied[index][0]))) {
                ordered = { score: 8, ordered: applied.map(([value]) => value) };
            }
            if (ordered === undefined) continue;
            if (definition.parameters.length === applied.length) {
                if (best === undefined || ordered.score < best.score) {
                    best = { [tailCall]: true, definition, args: ordered.ordered, score: ordered.score };
                    if (ordered.score === 0) return best;
                }
            } else {
                partial.push(definition);
            }
        }
        if (best !== undefined) return best;
        if (partial.length > 0) return { [closure]: true, overloads: partial, applied };
        throw new TypeError(`No matching overload for ${value.overloads[0].name}`);
    }

    async function force(value) {
        value = await value;
        while (value?.[tailCall]) {
            const { definition, args } = value;
            const { name, parameters } = definition;
            if (definition.primitive) return primitive(name, args);
            if (definition.type !== undefined) return construct(name, definition.type, args, definition.cases);
            const environment = new Map(parameters.map(([name], index) => [name, args[index]]));
            environment.set(activeDefinition, definition);
            value = await definition.body(environment);
        }
        return value;
    }

    Object.assign(options, {
        resolve, call, force,
        isBound(scope, names) { return scope !== globals && names.some(name => scope.has(name)); },
        reference(scope, names, defer) {
            const value = resolve(scope, names);
            return value?.[closure] && value.overloads.some(item =>
                item.parameters.length === 0 && (!defer || item.type !== undefined))
                ? call(value, []) : value;
        },
        define(name, parameters, body) { register(name, { parameters, body }); },
        primitive(name, parameters) { register(name, { parameters, primitive: true }); },
        constructor(name, type, parameters) { register(name, { parameters, type }); },
        choose(scope, subject, clauses) {
            for (const [pattern, body] of clauses) {
                if (pattern[0] === 0) return body(scope);
                const environment = new Map(scope);
                if (match(pattern, subject, environment)) return body(environment);
            }
            throw new TypeError("Kip pattern match is not exhaustive");
        },
        sequence(scope, name, value, next) {
            return next(name === null ? scope : new Map(scope).set(name, value));
        },
        bindingError() { throw new TypeError("Kip binding requires a continuation"); },
        close() { return stdin?.return(); },
    });
    return options;
}
