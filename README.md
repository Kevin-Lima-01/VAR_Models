# VAR Models for Monetary Policy Analysis

This repository contains a collection of **Vector Autoregression (VAR)** codes in **R**, developed as part of an **Applied Macroeconometrics** course. The projects focus on estimating the effects of **monetary policy**, addressing key macroeconomic questions related to money neutrality, real and nominal impacts, long-run implications, and the role of **forward guidance**.


## Research Questions

The central objective is to investigate:

- 🔹 **Money Neutrality:** Is money neutral in the long run? Under what conditions?
- 🔹 **Real vs. Nominal Effects:** How are real and nominal variables affected by monetary policy shocks?
- 🔹 **Long-Run Implications:** What are the persistent effects of monetary interventions over time?
- 🔹 **Forward Guidance:** How important is central bank communication in shaping expectations and macroeconomic dynamics?

## Identification Strategy

A core challenge in VAR analysis is the **identification problem**. Each script in this repository takes a **comparative approach**, always applying the **Cholesky decomposition** as an internal benchmark before implementing an alternative identification method. This allows for direct comparison of impulse response functions (IRFs) and a clear assessment of how the identification strategy influences the estimated economic results.

| Method | Description |
|--------|-------------|
| **Cholesky Decomposition** | Baseline recursive identification; assumes a specific causal ordering of variables. |
| **Sign Restrictions** | Imposes theory-driven restrictions on impulse response signs without dictating strict ordering. Used to address the limitations of recursive structures. |
| **Instrumental Variables (Proxy VAR)** | Employs external instruments to identify monetary policy shocks, allowing for more credible causal inference. |

## Impulse Response Analysis

All simulations produce **Impulse Response Functions (IRFs)** from both the Cholesky benchmark and the alternative identification scheme. This comparative visualization highlights how structural assumptions drive the transmission dynamics of monetary policy.

