// Source-only fixtures state their expected changes explicitly, independently
// of the target files. Keep the Root type and imports from evolution new.
import fs from 'node:fs';
import path from 'node:path';

export function declareSources(draft, reason, claims) {
  const entry = path.join(draft.path, 'change/Evolution.hs');
  const source = fs.readFileSync(entry, 'utf8');
  const stub = /^evolution = (?:identityEvolution|prepare \(pure \(\)\) \(declare .*)$/m;
  if (!stub.test(source)) throw new Error('Expected a source-only evolution in ' + entry);
  const declaration = 'declare (Rationale ' + JSON.stringify(reason) + ' []) [' + claims.join(', ') + ']';
  fs.writeFileSync(entry, source.replace(stub, () => 'evolution = prepare (pure ()) (' + declaration + ')'));
}
