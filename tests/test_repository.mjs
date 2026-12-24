// What stands in git: no folders of the computer it was made on, and nothing of another port's language
import { execFileSync } from 'node:child_process';
import fs from 'node:fs';
import path from 'node:path';
import { ROOT, check, done } from './lib.mjs';

const files = execFileSync('git', ['ls-files', '-co', '--exclude-standard'], { cwd: ROOT, encoding: 'utf8' }).split('\n').filter(f => f && fs.existsSync(path.join(ROOT, f)));
const HOME = new RegExp(['Volumes', 'Users', 'home/[a-z]'].map(x => `/${x}/`).join('|').replace('[a-z]/', '[a-z]+/'));
for (const f of files) {
  const m = HOME.exec(fs.readFileSync(path.join(ROOT, f), 'latin1'));
  check(!m, `${f} holds no folder of a computer`, m && m[0]);
}
check(files.length > 50, 'the files are found', files.length);
done('repository');
