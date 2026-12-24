# dag_tikz() lays the nodes out as a matrix with edges between cells

    Code
      cat(dag_tikz(small_dag()))
    Output
      \tikzset{
        every node/.style={ }
      }
      \begin{tikzpicture}[>=latex]
      \matrix(m)[matrix of nodes, row sep=2.6em, column sep=2.8em,text height=1.5ex, text depth=0.25ex]
      {
        E & M & Y  \\
        C & ~ & ~  \\
      };
      \path[->,font=\scriptsize,>=angle 90](m-1-1) edge [>=stealth, bend left = 0, color = Black,thin,solid] node[auto] {$~$} (m-1-2)(m-1-2) edge [>=stealth, bend left = 0, color = Black,thin,solid] node[auto] {$~$} (m-1-3)(m-2-1) edge [>=stealth, bend left = 0, color = Black,thin,solid] node[auto] {$~$} (m-1-1)(m-2-1) edge [>=stealth, bend left = 0, color = Black,thin,solid] node[auto] {$~$} (m-1-3);
      \end{tikzpicture}

# styled and adjusted nodes get a named style

    Code
      cat(dag_tikz(dag))
    Output
      \tikzset{
        every node/.style={ },
        n2/.style={fill=SteelBlue, text=White},
        n4/.style={draw=Black, fill=White, text=Black}
      }
      \begin{tikzpicture}[>=latex]
      \matrix(m)[matrix of nodes, row sep=2.6em, column sep=2.8em,text height=1.5ex, text depth=0.25ex]
      {
        E & |[n2]| $M_1$ & Y  \\
        |[n4]| C & ~ & ~  \\
      };
      \path[->,font=\scriptsize,>=angle 90](m-1-1) edge [>=triangle 45, bend left = 0, color = Black,thin,solid] node[auto] {$~$} (m-1-2)(m-1-2) edge [>=triangle 45, bend left = 0, color = Black,thin,solid] node[auto] {$~$} (m-1-3)(m-2-1) edge [>=triangle 45, bend left = 0, color = Black,thin,solid] node[auto] {$~$} (m-1-1)(m-2-1) edge [>=triangle 45, bend left = -15, color = DarkRed,very thick,dashed] node[auto] {$~$} (m-1-3);
      \end{tikzpicture}

# the bundled examples render the TikZ they did in 1.0

    Code
      cat(dag_tikz(example_dag(slug)))
    Output
      \tikzset{
        every node/.style={ }
      }
      \begin{tikzpicture}[>=latex]
      \matrix(m)[matrix of nodes, row sep=2.6em, column sep=2.8em,text height=1.5ex, text depth=0.25ex]
      {
        C & ~ & E & ~ & Y  \\
      };
      \path[->,font=\scriptsize,>=angle 90](m-1-1) edge [>=stealth, bend left = 45, color = Black,thin,solid] node[auto] {$~$} (m-1-5)(m-1-1) edge [>=stealth, bend left = 0, color = Black,thin,solid] node[auto] {$~$} (m-1-3);
      \end{tikzpicture}

---

    Code
      cat(dag_tikz(example_dag(slug)))
    Output
      \tikzset{
        every node/.style={ },
        n3/.style={draw=Black, fill=White, text=Black}
      }
      \begin{tikzpicture}[>=latex]
      \matrix(m)[matrix of nodes, row sep=2.6em, column sep=2.8em,text height=1.5ex, text depth=0.25ex]
      {
        L & ~ & E & ~ & |[n3]| C & ~ & D  \\
        ~ & ~ & ~ & ~ & ~ & ~ & ~  \\
        U & ~ & ~ & ~ & ~ & ~ & ~  \\
      };
      \path[->,font=\scriptsize,>=angle 90](m-3-1) edge [>=stealth, bend left = 0, color = Black,thin,solid] node[auto] {$~$} (m-1-1)(m-3-1) edge [>=stealth, bend left = -30, color = Black,thin,solid] node[auto] {$~$} (m-1-7)(m-1-1) edge [>=stealth, bend left = -30, color = Black,thin,solid] node[auto] {$~$} (m-1-5)(m-1-3) edge [>=stealth, bend left = 0, color = Black,thin,solid] node[auto] {$~$} (m-1-5);
      \end{tikzpicture}

---

    Code
      cat(dag_tikz(example_dag(slug)))
    Output
      \tikzset{
        every node/.style={ }
      }
      \begin{tikzpicture}[>=latex]
      \matrix(m)[matrix of nodes, row sep=2.6em, column sep=2.8em,text height=1.5ex, text depth=0.25ex]
      {
        E & ~ & M & ~ & Y  \\
        ~ & ~ & ~ & ~ & ~  \\
        C & ~ & ~ & ~ & ~  \\
      };
      \path[->,font=\scriptsize,>=angle 90](m-3-1) edge [>=stealth, bend left = -15, color = Black,thin,solid] node[auto] {$~$} (m-1-5)(m-3-1) edge [>=stealth, bend left = 0, color = Black,thin,solid] node[auto] {$~$} (m-1-1)(m-1-1) edge [>=stealth, bend left = 0, color = Black,thin,solid] node[auto] {$~$} (m-1-3)(m-1-3) edge [>=stealth, bend left = 0, color = Black,thin,solid] node[auto] {$~$} (m-1-5);
      \end{tikzpicture}

---

    Code
      cat(dag_tikz(example_dag(slug)))
    Output
      \tikzset{
        every node/.style={ },
        n3/.style={draw=Black, fill=White, text=Black}
      }
      \begin{tikzpicture}[>=latex]
      \matrix(m)[matrix of nodes, row sep=2.6em, column sep=2.8em,text height=1.5ex, text depth=0.25ex]
      {
        E & ~ & D & ~ & |[n3]| C  \\
      };
      \path[->,font=\scriptsize,>=angle 90](m-1-1) edge [>=stealth, bend left = 30, color = Black,thin,solid] node[auto] {$~$} (m-1-5)(m-1-3) edge [>=stealth, bend left = 0, color = Black,thin,solid] node[auto] {$~$} (m-1-5);
      \end{tikzpicture}

# tikz_document() wraps the picture in a standalone document

    Code
      cat(tikz_document(dag_tikz(small_dag()), font = "sans", padding = 5))
    Output
      \documentclass[tikz,svgnames,border=5pt]{standalone}
      \usetikzlibrary{matrix,arrows,decorations.pathmorphing}
      \renewcommand{\familydefault}{\sfdefault}
      \begin{document}
      \tikzset{
        every node/.style={ }
      }
      \begin{tikzpicture}[>=latex]
      \matrix(m)[matrix of nodes, row sep=2.6em, column sep=2.8em,text height=1.5ex, text depth=0.25ex]
      {
        E & M & Y  \\
        C & ~ & ~  \\
      };
      \path[->,font=\scriptsize,>=angle 90](m-1-1) edge [>=stealth, bend left = 0, color = Black,thin,solid] node[auto] {$~$} (m-1-2)(m-1-2) edge [>=stealth, bend left = 0, color = Black,thin,solid] node[auto] {$~$} (m-1-3)(m-2-1) edge [>=stealth, bend left = 0, color = Black,thin,solid] node[auto] {$~$} (m-1-1)(m-2-1) edge [>=stealth, bend left = 0, color = Black,thin,solid] node[auto] {$~$} (m-1-3);
      \end{tikzpicture}
      \end{document}

