#include "opt.h"

char** cmd_run_miser(int argc, char** argv, struct sub_command* cmd) {
  char* script=get_opt("script",0);
  char* program=get_opt("program",0);
  char* image=get_opt("image",0);
  char* arch=uname_m();
  char* os=uname_s();
  char* path=impldir(arch,os,(char*)cmd->name,(char*)cmd->short_name);
  LVal ret=0;
  int i;

  if(strcmp(cmd->short_name,"system")==0) {
    ret=conss(truename(which("miser")),ret);
  } else {
    ret=conss(s_cat(configdir(),q(path),q(DIRSEP "miser" EXE_EXTENTION),NULL),ret);
  }
  s(arch),s(os);

  if(image) {
    ret=conss(s_cat(basedir(),path,q(DIRSEP "dump" DIRSEP),q(image),q(".mir"),NULL),ret);
  } else {
    s(path);
    ret=conss(q("--eval"),ret);
    ret=conss(q("(ignore-errors (require \"asdf\"))"),ret);
    ret=conss(q("--load"),ret);
    ret=conss(s_cat(lispdir(),q("init.lisp"),NULL),ret);
  }
  ret=conss(q("--eval"),ret);
  ret=conss(s_cat(q("(ros:run '("),q(program?program:""),
                  script?cat("(:script ",script,")(:quit ())",NULL):q(""),
                  q("))"),NULL),ret);

  if(!script && !(program && strstr(program,"(:quit)")) && argc<=1)
    ret=conss(q("--interactive"),ret);
  for(i=1;i<argc;++i)
    ret=conss(q(argv[i]),ret);

  return stringlist_array(nreverse(ret));
}
