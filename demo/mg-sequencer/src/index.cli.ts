import { Command } from "commander";

import packageJson from "../package.json" with { type: "json" };
import { registerL1AccessOption } from "./commands/l1-access-option.js";
import { loadRuntimeDotenv } from "./runtime-env.js";
import { chalk, ENV_VARS_GUIDE } from "./utils.js";

loadRuntimeDotenv();

const VERSION = packageJson.version;

export const program = new Command();

program
  .name("mg-sequencer")
  .version(VERSION)
  .description(
    `
  ${chalk.red(
    `                       @#
                         @@%#
                        %@@@%#
                       %%%%%%##
                      %%%%%%%%%#
                     %%%%%%%%%%%#
                    %%%%%%%%%%####
                   %%%%%%%%%#######
                  %%%%%%%%  ########
                 %%%%%%%%%  #########
                %%%%%%%%%%  ##########
               %%%%%%%%%%    ##########
              %%%%%%%%%%      ##########
             %%%%%%%%%%        ##########
            %%%%%%%%%%          ##########
           %%%%%%%%%%            ##########
          ###%%%%%%%              ##########
         #########                  #########

   ${chalk.bgGray(
     "    " +
       chalk.bold(
         chalk.whiteBright("A  N  A  S  T  A  S  I  A") +
           "     " +
           chalk.redBright("L  A  B  S"),
       ) +
       "    ",
   )}
  `,
  )}
          ${"Midgard Sequencer (mg-sequencer) – Block Production & DA CLI"}
  ${ENV_VARS_GUIDE}`,
  );

registerL1AccessOption(program);
