#!/usr/bin/env node
import { dirname } from 'path';
import { fileURLToPath } from 'url';

import { mainWithRoot } from "./bundle/index.js";

const __dirname = dirname(fileURLToPath(import.meta.url));

mainWithRoot(__dirname)();
