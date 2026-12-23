#include "opt.h"

#ifdef HAVE_WINDOWS_H
/* %JAVA_HOME%\bin\java.exe when JAVA_HOME is set, else the first java on
   PATH, else "". JAVA_HOME first: the java.exe Oracle's installer puts on
   PATH (Common Files\Oracle\Java\javapath) starts the real one with the
   arguments quoted again, wrongly for a backslash before a quote, and
   every --eval form here has one. */
static char* abcl_java(void) {
  char* home=getenv("JAVA_HOME");
  char* p;
  int i;
  if(home&&home[0]) {
    p=cat(home,"\\bin\\java.exe",NULL);
    if(file_exist_p(p))
      return p;
    s(p);
  }
  p=system_("cmd /c where java");
  if(!p)
    return q("");
  for(i=0;p[i]&&p[i]!='\r'&&p[i]!='\n';++i);
  p[i]='\0';
  return p;
}
#endif

char** cmd_run_abcl(int argc,char** argv,struct sub_command* cmd) {
  char* home=configdir();
  char* arch=uname_m();
  char* os=uname_s();
  char* impl=(char*)cmd->name;
  char* version=(char*)cmd->short_name;
  /*[binpath for abcl] --noinform --noinit --nosystem --eval init.lisp
    [terminating NULL] that total 7 are default. */
  int i;
  char* impl_path=impldir(arch,os,impl, version);
  char* help=get_opt("help",0);
  char* script=get_opt("script",0);
  char* image=get_opt("image",0);
  char* program=get_opt("program",0);
  char* abcl_version=get_opt("version",0);
  LVal ret=0;

  s(arch),s(os);

#ifdef HAVE_WINDOWS_H
  /* The "abcl" launcher the installer writes is a shell script. Windows
     cannot start it, so run java on the jars the same way it does. */
  if(strcmp("system",version)!=0) {
    ret=conss(abcl_java(),ret);
    ret=conss(q("-Xmx4g"),ret);
    ret=conss(q("-cp"),ret);
    ret=conss(cat(home,impl_path,DIRSEP,"abcl-contrib.jar",NULL),ret);
    ret=conss(q("-jar"),ret);
    ret=conss(cat(home,impl_path,DIRSEP,"abcl.jar",NULL),ret);
  }else
#endif
  ret=conss((strcmp("system",version)==0)?truename(which("abcl")):cat(home,impl_path,DIRSEP,"abcl",EXE_EXTENTION,NULL),ret);
  /* runtime options from here */
  ret=conss(q("--noinform"),ret);
  ret=conss(q("--noinit"),ret);
  ret=conss(q("--nosystem"),ret);

  if(abcl_version) {
    ret=conss(q("--eval"),ret);
    ret=conss(q("(progn (format t \"~A ~A~%\" (lisp-implementation-type) (lisp-implementation-version))(extensions:quit))"),ret);
  }
  ret=conss(q("--eval"),ret);
  ret=conss(s_cat(q("(progn #-ros.init(cl:load \""),s_escape_string(lispdir()),q("init.lisp"),q("\"))"),NULL),ret);
  ret=conss(q("--eval"),ret);
  ret=conss(s_cat(q("(ros:run '("),q(program?program:""),
                  script?cat("(:script ",script,")","(:quit ())",NULL):q(""),
                  q("))"),NULL),ret);

  for(i=1;i<argc;++i)
    ret=conss(q(argv[i]),ret);

  s(impl_path);
  cond_printf(1,"\nhelp=%s script=%s\n",help?"t":"nil",script?script:"nil");
  return stringlist_array(nreverse(ret));
}
